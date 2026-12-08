;;; Desktop notifications for Rhizome: an org.freedesktop.Notifications
;;; server (Desktop Notifications Specification 1.2).
;;;
;;; The bar process owns the bus name, as it owns the tray watcher's,
;;; and keeps the open notifications: ids, replacement, expiry, and the
;;; NotificationClosed signal. The window manager draws them. The bar
;;; sends each change over the IPC socket as a notification-show or
;;; notification-hide command, and the message window shows the newest
;;; open notification. The notification-dismiss command closes the one
;;; last shown and reports it to the bar with a Dismiss signal on the
;;; private org.rhizome.Notifications interface.
;;;
;;; The "urgency" hint sets each notification's level: low, normal, or
;;; critical. The level sets how long a notification stays (a critical
;;; one stays until it is closed) and, in the window manager, its
;;; colours and border width.
;;;
;;; Close reasons in NotificationClosed: 1 expired, 2 dismissed by the
;;; user, 3 closed by a CloseNotification call.

(in-package #:rhizome)

(defparameter +notify-name+ "org.freedesktop.Notifications")
(defparameter +notify-path+ "/org/freedesktop/Notifications")
(defparameter +notify-iface+ "org.freedesktop.Notifications")
(defparameter +notify-private-iface+ "org.rhizome.Notifications"
  "Interface of the Dismiss signal the window manager emits.")

(defconstant +notification-expired+ 1)
(defconstant +notification-dismissed+ 2)
(defconstant +notification-closed-by-call+ 3)

(defparameter *notification-max-lines* 10
  "Body lines a notification shows; the rest are dropped.")
(defparameter *notification-max-line-length* 200
  "Characters a summary or body line shows; the rest are dropped.")

(defparameter *notification-max-app-length* 64
  "Characters of an application name a notification keeps.")

;;; --- Server state (bar process) ---

(defparameter *notify-conn* nil
  "The bar process's connection serving org.freedesktop.Notifications,
or NIL when the server is off.")

(defparameter *notification-bus-path* nil
  "Socket path of the bus the server and the dismiss signal use; NIL
for the session bus (DBUS-BUS-PATH).")

(defparameter *notification-max-message-bytes* (* 4 1024 1024)
  "Longest message, in bytes, the server's connection parses. A longer
Notify that expects a reply gets an
org.freedesktop.DBus.Error.LimitsExceeded reply; a big-endian one is
dropped with no reply. The limit admits a large image-data hint, which
decodes to an octet vector of its own size.")

(defparameter *notification-max-queued-messages* 64
  "Incoming messages the server's connection queues between drains at
most; past it, new ones are dropped (see DBUS-ENQUEUE).
*NOTIFICATION-MAX-QUEUED-BYTES* bounds their memory.")

(defparameter *notification-max-queued-bytes* (* 8 1024 1024)
  "Wire bytes the messages queued on the server's connection total at
most; a message past it is dropped (see DBUS-ENQUEUE). Byte data inside
variants (av) decodes to about 16 times its wire size, the worst case,
so 8 MiB bounds the decoded queue near 128 MiB.")

(defparameter *notifications* nil
  "Open notifications, newest first. Each is a plist (:ID :APP
:SUMMARY :BODY :LEVEL :EXPIRES :VERSION); :LEVEL is :low, :normal, or
:critical, and :EXPIRES is a NOTIFICATION-NOW-MS time, or NIL for a
notification that stays until it is closed.")

(defparameter *notification-next-id* 1
  "The id the next new notification gets.")

(defparameter *notification-serial* 0
  "The :VERSION the last opened or replaced notification got. One
counter serves every notification, so an (ID . VERSION) pair never
repeats, even for an id closed and reopened between two ticks.")

(defparameter *notification-max-open* 64
  "Open notifications the server keeps. A new notification past this
count closes the oldest with reason 1.")

(defparameter *notification-shown* nil
  "(ID . VERSION) of the notification the window manager was last
asked to show, or NIL.")

(defun notification-now-ms ()
  "Monotonic time in milliseconds."
  (floor (* 1000 (get-internal-real-time))
         internal-time-units-per-second))

(defun notification-find (id)
  "The open notification with ID, or NIL."
  (find id *notifications* :key (lambda (n) (getf n :id))))

(defun notification-signed-32 (value)
  "VALUE, an int32 the wire layer decodes as unsigned, as a signed
integer."
  (if (>= value #x80000000)
      (- value #x100000000)
      value))

(defparameter *notification-levels* '(:low :normal :critical)
  "Urgency levels, least to most urgent, each at the position of its
freedesktop urgency byte: 0 low, 1 normal, 2 critical.")

(defun notification-level (urgency)
  "The level of the freedesktop urgency byte URGENCY; :normal for
anything other than 0, 1, or 2."
  (if (typep urgency '(integer 0 2))
      (nth urgency *notification-levels*)
      :normal))

(defun notification-level-urgency (level)
  "The freedesktop urgency byte of LEVEL; 1 for anything other than
:low, :normal, or :critical."
  (or (position level *notification-levels*) 1))

(defun notification-urgency-level (hints)
  "The level the \"urgency\" entry of the Notify hints HINTS selects.
HINTS is a decoded a{sv}: a list of (KEY (SIGNATURE . VALUE)). An
integer VALUE of 0, 1, or 2 under any integer signature counts; an
absent or malformed entry gives :normal."
  (let* ((entry (and (listp hints)
                     (find-if (lambda (entry)
                                (and (consp entry)
                                     (equal (first entry) "urgency")))
                              hints)))
         (variant (and (consp (rest entry)) (second entry))))
    (if (and (consp variant)
             (member (car variant) '("y" "n" "q" "i" "u" "x" "t")
                     :test #'equal))
        (notification-level (cdr variant))
        :normal)))

(defun notification-level-seconds (level)
  "Seconds a notification at LEVEL that asks for the server's default
stays, or NIL for one that stays until closed. Reads (:notifications
LEVEL :timeout-seconds) when set; otherwise :low takes 3, :normal takes
(:notifications :timeout-seconds), default 5, and :critical takes NIL.
A value that is not a positive real also gives NIL."
  (multiple-value-bind (seconds found)
      (config-get (list :notifications level :timeout-seconds))
    (let ((seconds (cond (found seconds)
                         ((eq level :low) 3)
                         ((eq level :critical) nil)
                         (t (config-getf '(:notifications) :timeout-seconds
                                         :default 5)))))
      (and (realp seconds) (plusp seconds) seconds))))

(defun notification-timeout-ms (timeout &optional (level :normal))
  "Milliseconds a notification at LEVEL with expire_timeout TIMEOUT
stays open, or NIL for one that stays until closed. A :critical
notification ignores TIMEOUT and takes NOTIFICATION-LEVEL-SECONDS,
NIL by default. Otherwise 0 stays, a positive TIMEOUT is the time in
milliseconds, and -1 (any negative value) takes
NOTIFICATION-LEVEL-SECONDS."
  (flet ((level-ms ()
           (let ((seconds (notification-level-seconds level)))
             (and seconds (round (* 1000 seconds))))))
    (cond ((eq level :critical) (level-ms))
          ((zerop timeout) nil)
          ((plusp timeout) timeout)
          (t (level-ms)))))

(defun notification-plain-text (text)
  "TEXT with markup tags removed, the XML entities &lt; &gt; &quot;
&apos; and &amp; decoded, and control characters other than newline
replaced by spaces."
  (let ((plain (cl-ppcre:regex-replace-all "<[^>]*>" (or text "") "")))
    (loop for (entity . char) in '(("&lt;" . "<") ("&gt;" . ">")
                                   ("&quot;" . "\"") ("&apos;" . "'")
                                   ("&amp;" . "&"))
          do (setf plain (cl-ppcre:regex-replace-all entity plain char)))
    (map 'string (lambda (c)
                   (if (and (char/= c #\Newline) (< (char-code c) 32))
                       #\Space
                       c))
         plain)))

(defun notification-id-after (id)
  "The id after ID in the uint32 range 1 to #xFFFFFFFF: #xFFFFFFFF
wraps to 1, and 0 is never returned."
  (if (>= id #xFFFFFFFF) 1 (1+ id)))

(defun notification-prefix (text limit)
  "The first LIMIT characters of TEXT, TEXT itself when it is no
longer, or \"\" when TEXT is NIL."
  (cond ((null text) "")
        ((> (length text) limit) (subseq text 0 limit))
        (t text)))

(defun notification-bound-line (text limit)
  "TEXT as NOTIFICATION-PLAIN-TEXT makes it, cut to LIMIT characters.
Markup removal runs on the first 4 * LIMIT characters only, so its cost
does not grow with TEXT."
  (notification-prefix
    (notification-plain-text (notification-prefix text (* 4 limit)))
    limit))

(defun notification-bound-body (text)
  "TEXT as NOTIFICATION-PLAIN-TEXT makes it, reduced to its first
*NOTIFICATION-MAX-LINES* non-empty lines, each cut to
*NOTIFICATION-MAX-LINE-LENGTH* characters and joined by newlines.
Markup removal runs on at most four times as many lines, each at most
four times as long, so its cost does not grow with TEXT."
  (let ((max-lines *notification-max-lines*)
        (max-length *notification-max-line-length*))
    (flet ((lines-of (string count length)
             ;; the first COUNT non-empty lines of STRING, each cut to
             ;; LENGTH characters
             (let ((lines nil) (taken 0) (start 0))
               (loop while (and (< taken count) (< start (length string)))
                     do (let ((end (or (position #\Newline string
                                                 :start start)
                                       (length string))))
                          (when (> end start)
                            (push (subseq string start
                                          (min end (+ start length)))
                                  lines)
                            (incf taken))
                          (setf start (1+ end))))
               (nreverse lines))))
      (let ((plain (notification-plain-text
                     (format nil "~{~A~^~%~}"
                             (lines-of (or text "") (* 4 max-lines)
                                       (* 4 max-length))))))
        (format nil "~{~A~^~%~}" (lines-of plain max-lines max-length))))))

(defun notification-notify (app-name replaces-id summary body timeout
                            &optional (now (notification-now-ms))
                              (level :normal))
  "Open a notification, or replace the open one with REPLACES-ID, and
return its id. Either way it becomes the newest, the one shown.
A REPLACES-ID of 0 takes a new id. New ids increase within 1 to
#xFFFFFFFF, wrap from #xFFFFFFFF to 1, and skip an id still open.
A nonzero REPLACES-ID is returned as given, and opens a new
notification under that id when none is open; a new id handed out
later follows it. TIMEOUT is the signed expire_timeout in milliseconds
and LEVEL the urgency level, :low, :normal, or :critical (see
NOTIFICATION-TIMEOUT-MS).
APP-NAME is stored cut to *NOTIFICATION-MAX-APP-LENGTH* characters,
and SUMMARY and BODY to the display limits (see NOTIFICATION-BOUND-LINE
and NOTIFICATION-BOUND-BODY). Past
*NOTIFICATION-MAX-OPEN* open notifications, the oldest closes with
reason 1."
  (when (zerop replaces-id)
    (loop while (notification-find *notification-next-id*)
          do (setf *notification-next-id*
                   (notification-id-after *notification-next-id*))))
  (let* ((ms (notification-timeout-ms timeout level))
         (id (if (plusp replaces-id)
                 replaces-id
                 *notification-next-id*))
         (fields (list :app (notification-bound-line
                              app-name *notification-max-app-length*)
                       :summary (notification-bound-line
                                  summary *notification-max-line-length*)
                       :body (notification-bound-body body)
                       :level level
                       :expires (and ms (+ now ms))))
         (existing (notification-find id)))
    (when (or (zerop replaces-id) (>= id *notification-next-id*))
      (setf *notification-next-id* (notification-id-after id)))
    ;; a replacement moves to the front: it is the newest content
    (setf *notifications* (remove existing *notifications*))
    (push (list* :id id
                 :version (incf *notification-serial*)
                 fields)
          *notifications*)
    (loop while (> (length *notifications*) *notification-max-open*)
          do (notification-close (getf (car (last *notifications*)) :id)
                                 +notification-expired+))
    id))

(defun notification-close (id reason)
  "Remove the open notification ID and emit NotificationClosed (ID
REASON). Return T when ID was open, else NIL; a notification that is
not open emits nothing."
  (let ((open (notification-find id)))
    (when open
      (setf *notifications* (remove open *notifications*))
      (when *notify-conn*
        (dbus-emit-signal *notify-conn* +notify-path+ +notify-iface+
                          "NotificationClosed"
                          :signature "uu" :values (list id reason)))
      t)))

(defun notification-truncate (line)
  "LINE cut to *NOTIFICATION-MAX-LINE-LENGTH* characters."
  (if (> (length line) *notification-max-line-length*)
      (subseq line 0 *notification-max-line-length*)
      line))

(defun notification-show-line (notification now)
  "The IPC command line that asks the window manager to show
NOTIFICATION, NOW being the current NOTIFICATION-NOW-MS time. The
argument is a printed plist (:ID :APP :SUMMARY :LINES :SECONDS
:URGENCY) on one line: the body travels as a list of lines, :SECONDS is
NIL for a notification with no expiry, and :URGENCY is the level's
freedesktop urgency byte."
  (let* ((expires (getf notification :expires))
         (plist (list :id (getf notification :id)
                      :app (notification-truncate
                             (substitute #\Space #\Newline
                                         (getf notification :app)))
                      :summary (notification-truncate
                                 (substitute #\Space #\Newline
                                             (getf notification :summary)))
                      :lines (mapcar #'notification-truncate
                                     (let ((lines (remove ""
                                                          (cl-ppcre:split
                                                            "\\n"
                                                            (getf notification
                                                                  :body))
                                                          :test #'string=)))
                                       (subseq lines 0
                                               (min (length lines)
                                                    *notification-max-lines*))))
                      ;; one second past the bar's own expiry: the bar's
                      ;; hide is the one that counts
                      :seconds (and expires
                                    (1+ (max 1 (ceiling (- expires now)
                                                        1000))))
                      :urgency (notification-level-urgency
                                 (getf notification :level)))))
    (format nil "notification-show ~A"
            (with-standard-io-syntax
              (let ((*print-readably* nil))
                (prin1-to-string plist))))))

(defun notifications-tick (&optional (now (notification-now-ms)))
  "Close every expired notification with reason 1, then ask the window
manager to show the newest open notification when it is not the one
last shown, or to hide the last one when none is open."
  (dolist (notification (copy-list *notifications*))
    (let ((expires (getf notification :expires)))
      (when (and expires (<= expires now))
        (notification-close (getf notification :id)
                            +notification-expired+))))
  (let ((newest (first *notifications*)))
    (cond
      ((null newest)
       (when *notification-shown*
         (notification-send-to-wm
           (format nil "notification-hide ~D" (car *notification-shown*)))
         (setf *notification-shown* nil)))
      ((not (equal *notification-shown*
                   (cons (getf newest :id) (getf newest :version))))
       (notification-send-to-wm (notification-show-line newest now))
       (setf *notification-shown*
             (cons (getf newest :id) (getf newest :version)))))))

;;; --- Delivery to the window manager (bar process) ---
;;;
;;; One sender thread writes the lines to the IPC socket in order, so
;;; the bar's loop never waits for the window manager.

(defvar *notification-wm-lines* nil
  "Lines waiting for the sender thread, oldest first.")
(defvar *notification-wm-lock* (bt:make-lock "rhizome-notify-wm"))
(defvar *notification-wm-cond* (bt:make-condition-variable))
(defvar *notification-wm-thread* nil)

(defparameter *notification-wm-backlog* 64
  "Lines the sender holds at most; the oldest are dropped beyond it.")

(defun notification-sender-loop ()
  "Deliver queued lines to the window manager's IPC socket, forever."
  (loop
    (let ((line (bt:with-lock-held (*notification-wm-lock*)
                  (loop until *notification-wm-lines*
                        do (bt:condition-wait *notification-wm-cond*
                                              *notification-wm-lock*))
                  (pop *notification-wm-lines*))))
      (handler-case (ipc-send-command (ipc-socket-path) line)
        (error (e)
          (format t "~&; Rhizome: notifications: window manager ~
unreachable: ~A~%" e))))))

(defun notification-send-to-wm (line)
  "Queue the IPC command LINE for the window manager and return NIL."
  (bt:with-lock-held (*notification-wm-lock*)
    (setf *notification-wm-lines*
          (append *notification-wm-lines* (list line)))
    (when (> (length *notification-wm-lines*) *notification-wm-backlog*)
      (pop *notification-wm-lines*))
    (unless (and *notification-wm-thread*
                 (bt:thread-alive-p *notification-wm-thread*))
      (setf *notification-wm-thread*
            (bt:make-thread #'notification-sender-loop
                            :name "rhizome-notify-sender")))
    (bt:condition-notify *notification-wm-cond*))
  nil)

;;; --- D-Bus methods (bar process) ---

(defun notification-server-version ()
  "The version GetServerInformation reports."
  (or (ignore-errors
        (asdf:component-version (asdf:find-system :rhizome nil)))
      "0.1.0"))

(defparameter +notify-introspection+
  "<!DOCTYPE node PUBLIC \"-//freedesktop//DTD D-BUS Object Introspection 1.0//EN\"
 \"http://www.freedesktop.org/standards/dbus/1.0/introspect.dtd\">
<node>
 <interface name=\"org.freedesktop.Notifications\">
  <method name=\"Notify\">
   <arg type=\"s\" direction=\"in\"/><arg type=\"u\" direction=\"in\"/>
   <arg type=\"s\" direction=\"in\"/><arg type=\"s\" direction=\"in\"/>
   <arg type=\"s\" direction=\"in\"/><arg type=\"as\" direction=\"in\"/>
   <arg type=\"a{sv}\" direction=\"in\"/><arg type=\"i\" direction=\"in\"/>
   <arg type=\"u\" direction=\"out\"/>
  </method>
  <method name=\"CloseNotification\"><arg type=\"u\" direction=\"in\"/></method>
  <method name=\"GetCapabilities\"><arg type=\"as\" direction=\"out\"/></method>
  <method name=\"GetServerInformation\">
   <arg type=\"s\" direction=\"out\"/><arg type=\"s\" direction=\"out\"/>
   <arg type=\"s\" direction=\"out\"/><arg type=\"s\" direction=\"out\"/>
  </method>
  <signal name=\"NotificationClosed\"><arg type=\"u\"/><arg type=\"u\"/></signal>
 </interface>
</node>"
  "Introspection data for the server's object path.")

(defun notification-handle-notify (msg conn)
  "Notify (susssasa{sv}i) -> u. The \"urgency\" hint selects the level
(see NOTIFICATION-URGENCY-LEVEL)."
  (declare (ignore conn))
  (destructuring-bind (app-name replaces-id app-icon summary body
                       &optional actions hints (timeout -1))
      (dbus-message-body msg)
    (declare (ignore app-icon actions))
    (values "u" (list (notification-notify
                        app-name replaces-id summary body
                        (notification-signed-32 timeout)
                        (notification-now-ms)
                        (notification-urgency-level hints))))))

(defun notification-handle-close (msg conn)
  "CloseNotification (u): close with reason 3. An id that is not open
gets an empty reply."
  (declare (ignore conn))
  (notification-close (first (dbus-message-body msg))
                      +notification-closed-by-call+)
  (values "" nil))

(defun notification-handle-capabilities (msg conn)
  "GetCapabilities -> as."
  (declare (ignore msg conn))
  (values "as" (list (list "body"))))

(defun notification-handle-server-information (msg conn)
  "GetServerInformation -> ssss: name, vendor, version, spec version."
  (declare (ignore msg conn))
  (values "ssss" (list "rhizome" "rhizome"
                       (notification-server-version) "1.2")))

(defun notification-handle-introspect (msg conn)
  "Introspect -> s: the server's interface on its object path, an
empty node elsewhere."
  (declare (ignore conn))
  (values "s" (list (if (equal (message-field msg 1) +notify-path+)
                        +notify-introspection+
                        "<node/>"))))

(defparameter +notify-methods+
  '(("Notify" "susssasa{sv}i" notification-handle-notify)
    ("CloseNotification" "u" notification-handle-close)
    ("GetCapabilities" "" notification-handle-capabilities)
    ("GetServerInformation" "" notification-handle-server-information))
  "The server's methods as (MEMBER IN-SIGNATURE HANDLER). A HANDLER
takes (MESSAGE CONN) and returns (values signature values).")

(defun notification-dispatch (msg conn)
  "Answer the method call MSG on the server connection CONN with a
reply or a D-Bus error reply, and return NIL.
Introspect answers on any path. The server's methods answer only on
+NOTIFY-PATH+, and only to their own argument signature. A handler
that signals an error gets an org.freedesktop.DBus.Error.Failed reply.
The handlers stay out of *DBUS-HANDLERS*: the tray's connection
serves that table."
  (let ((path (message-field msg 1))
        (interface (message-field msg 2))
        (member (message-field msg 3))
        (signature (or (message-field msg 8) "")))
    (flet ((fail (name format-control &rest args)
             (dbus-error-reply conn msg
                               (concatenate 'string
                                            "org.freedesktop.DBus.Error."
                                            name)
                               (apply #'format nil format-control args))))
      (cond
        ((and (equal interface "org.freedesktop.DBus.Introspectable")
              (equal member "Introspect"))
         (multiple-value-bind (sig values)
             (notification-handle-introspect msg conn)
           (dbus-reply conn msg :signature sig :values values)))
        ((not (equal path +notify-path+))
         (fail "UnknownObject" "no object at ~A" path))
        ((not (member interface (list nil +notify-iface+) :test #'equal))
         (fail "UnknownInterface" "no interface ~A at ~A" interface path))
        (t
         (let ((method (assoc member +notify-methods+ :test #'equal)))
           (cond
             ((null method)
              (fail "UnknownMethod" "no method ~A in ~A"
                    member +notify-iface+))
             ((not (equal signature (second method)))
              (fail "InvalidArgs" "~A takes (~A), not (~A)"
                    member (second method) signature))
             (t
              (multiple-value-bind (sig values error)
                  (handler-case (funcall (third method) msg conn)
                    (error (e) (values nil nil e)))
                (if error
                    (fail "Failed" "~A: ~A" member error)
                    (dbus-reply conn msg :signature sig
                                :values values)))))))))
    nil))

;;; --- Lifecycle (bar process) ---

(defun notifications-start (&key (path (or *notification-bus-path*
                                            (dbus-bus-path))))
  "Serve org.freedesktop.Notifications from this process on the bus at
PATH and return the connection. Return NIL, with one log line, when
(:notifications :enabled) is NIL, no bus answers, or another process
owns the name: the request never replaces an owner and never queues
behind one."
  (when *notify-conn*
    (return-from notifications-start *notify-conn*))
  (unless (config-getf '(:notifications) :enabled :default t)
    (format t "~&; Rhizome: notifications: disabled in config~%")
    (return-from notifications-start nil))
  (let ((conn (dbus-connect
                :path path
                :max-message-bytes *notification-max-message-bytes*
                :queue-limit *notification-max-queued-messages*
                :queue-byte-limit *notification-max-queued-bytes*)))
    (unless conn
      (format t "~&; Rhizome: notifications: no session bus; ~
notification server off~%")
      (return-from notifications-start nil))
    (dbus-add-match conn (format nil "type='signal',interface='~A',~
member='Dismiss'" +notify-private-iface+))
    ;; flags 4: DO_NOT_QUEUE, without REPLACE_EXISTING
    (let ((result (ignore-errors (dbus-request-name conn +notify-name+ 4))))
      (cond
        ((eql result 1)
         (setf *notify-conn* conn)
         (format t "~&; Rhizome: notifications: server active as ~A~%"
                 +notify-name+)
         conn)
        (t
         (format t "~&; Rhizome: notifications: ~A already owned ~
(RequestName ~A); notification server off~%" +notify-name+ result)
         (dbus-disconnect conn)
         nil)))))

(defun notifications-stop ()
  "Stop serving: release the name by closing the connection, forget
every open notification without signals, and hide the one on screen.
Return NIL."
  (let ((conn *notify-conn*))
    (setf *notify-conn* nil
          *notifications* nil)
    (notifications-tick)
    (dbus-disconnect conn)))

(defun notification-signal (msg)
  "Handle one incoming signal: Dismiss (u) on the private interface
closes that notification with reason 2."
  (when (and (equal (message-field msg 2) +notify-private-iface+)
             (equal (message-field msg 3) "Dismiss"))
    (let ((id (first (dbus-message-body msg))))
      (when (integerp id)
        (notification-close id +notification-dismissed+)))))

(defun notifications-drain (&optional (now (notification-now-ms)))
  "One pass on the bar's tick: dispatch the method calls and signals
queued on the server connection, then run NOTIFICATIONS-TICK. A closed
connection turns the server off. Return NIL."
  (let ((conn *notify-conn*))
    (when conn
      (loop
        (let ((msg (bt:with-lock-held ((dbus-connection-queue-lock conn))
                     (pop (dbus-connection-queue conn)))))
          (unless msg (return))
          (when (eq msg :closed)
            (format t "~&; Rhizome: notifications: bus connection ~
closed; notification server off~%")
            (setf *notify-conn* nil
                  *notifications* nil)
            (return))
          (handler-case
              (cond
                ((eql (dbus-message-type msg) +dbus-msg-call+)
                 (notification-dispatch msg conn))
                ((eql (dbus-message-type msg) +dbus-msg-signal+)
                 (notification-signal msg)))
            (error (e)
              (format t "~&; Rhizome: notifications: ~A.~A: ~A~%"
                      (message-field msg 2) (message-field msg 3) e)))))
      (notifications-tick now)))
  nil)

;;; --- Display (window manager process) ---

(defvar *notification-on-screen* nil
  "(ID . MESSAGE-SERIAL) of the notification the message window was
last given, or NIL. MESSAGE-SERIAL is *MESSAGE-SERIAL* just after it
was shown: a later message replaced it on screen when they differ.")

(defvar *notification-wm-conn* nil
  "The window manager's bus connection for the Dismiss signal.")

(defparameter *notification-request-max-length* 16384
  "Characters a notification-show argument may hold. The bar's longest
request, every character escaped, stays under it.")

(defparameter +notification-request-keys+
  '(("ID" . :id) ("APP" . :app) ("SUMMARY" . :summary)
    ("LINES" . :lines) ("SECONDS" . :seconds) ("URGENCY" . :urgency))
  "Keyword names a notification-show plist may hold, with their keywords.")

(defun notification-request-value-p (key value)
  "True when VALUE is the type a notification-show request takes for
KEY:
  :ID       an integer from 1 to #xFFFFFFFF
  :APP      a string
  :SUMMARY  a string
  :LINES    a list of strings, NIL for none
  :SECONDS  an integer, or NIL for no expiry
  :URGENCY  an integer from 0 to 2, the freedesktop urgency byte"
  (case key
    (:id (typep value '(integer 1 #xFFFFFFFF)))
    ((:app :summary) (stringp value))
    (:lines (and (listp value) (every #'stringp value)))
    (:seconds (or (null value) (integerp value)))
    (:urgency (typep value '(integer 0 2)))))

(defun notification-read-request (text)
  "The plist a notification-show line carries, or NIL when TEXT is not
one.
TEXT is parsed without the Lisp reader, so nothing in it is interned or
evaluated. It is a list of keyword and value pairs. Each keyword is one
of :ID, :APP, :SUMMARY, :LINES, :SECONDS, and :URGENCY, and each value has the
type NOTIFICATION-REQUEST-VALUE-P gives for its keyword.
Return NIL for each of these:
  TEXT longer than *NOTIFICATION-REQUEST-MAX-LENGTH* characters
  a plist without :ID
  a value of the wrong type for its keyword"
  (let ((pos 0)
        (end (length text)))
    (when (> end *notification-request-max-length*)
      (return-from notification-read-request nil))
    (labels ((fail ()
               (return-from notification-read-request nil))
             (skip ()
               (loop while (and (< pos end)
                                (member (char text pos) '(#\Space #\Tab)))
                     do (incf pos)))
             (peek ()
               (skip)
               (if (< pos end) (char text pos) (fail)))
             (expect (char)
               (unless (eql (peek) char) (fail))
               (incf pos))
             (token ()
               (skip)
               (let ((start pos))
                 (loop while (and (< pos end)
                                  (not (find (char text pos)
                                             '(#\Space #\Tab #\( #\) #\"))))
                       do (incf pos))
                 (when (= start pos) (fail))
                 (subseq text start pos)))
             (read-string ()
               (expect #\")
               (with-output-to-string (out)
                 (loop
                   (when (>= pos end) (fail))
                   (let ((char (char text pos)))
                     (incf pos)
                     (case char
                       (#\" (return))
                       (#\\ (when (>= pos end) (fail))
                        (write-char (char text pos) out)
                        (incf pos))
                       (t (write-char char out)))))))
             (read-value ()
               (case (peek)
                 (#\" (read-string))
                 (#\( (incf pos)
                  (prog1 (loop until (eql (peek) #\))
                               collect (read-string))
                    (incf pos)))
                 (t (let ((token (token)))
                      (if (string-equal token "NIL")
                          nil
                          (handler-case (parse-integer token)
                            (error () (fail))))))))
             (read-key ()
               (let ((token (token)))
                 (or (and (> (length token) 1)
                          (char= (char token 0) #\:)
                          (cdr (assoc (subseq token 1)
                                      +notification-request-keys+
                                      :test #'string-equal)))
                     (fail)))))
      (expect #\()
      (let ((plist (loop until (eql (peek) #\))
                         append (let ((key (read-key)))
                                  (list key (read-value))))))
        (incf pos)
        (skip)
        (and (= pos end)
             (getf plist :id)
             (loop for (key value) on plist by #'cddr
                   always (notification-request-value-p key value))
             plist)))))

(defun notification-text-width (&optional level)
  "Pixels a line of text may take in the message window at urgency
LEVEL (NIL for an ordinary message): its width less the 8-pixel margin
on each side and the extra width of the level's border (see
MESSAGE-INSET)."
  (- *message-width* 16 (* 2 (message-inset level))))

(defun notification-display-text (request)
  "The message window text for REQUEST: \"APP: SUMMARY\" (just the
summary without an app name), then one line per body line, each
wrapped to NOTIFICATION-TEXT-WIDTH at the request's level."
  (font-ensure-initialized)
  (flet ((text (key)
           (let ((value (getf request key)))
             (if (stringp value) value ""))))
    (let* ((app (text :app))
           (summary (text :summary))
           (lines (cons (cond ((zerop (length app)) summary)
                              ((zerop (length summary)) app)
                              (t (format nil "~A: ~A" app summary)))
                        (remove-if-not #'stringp (getf request :lines))))
           (width (notification-text-width
                    (notification-level (getf request :urgency 1)))))
      (format nil "~{~A~^~%~}"
              (mapcan (lambda (line) (message-wrap-line line width))
                      lines)))))

(defun notification-wm-connection ()
  "The window manager's bus connection, connecting when there is none
or it has closed; NIL when no bus answers."
  (let ((conn *notification-wm-conn*))
    (unless (and conn (dbus-connection-running conn))
      (setf conn (dbus-connect :path (or *notification-bus-path*
                                         (dbus-bus-path)))
            *notification-wm-conn* conn))
    conn))

(defun notification-signal-dismiss (id)
  "Emit Dismiss (ID) for the bar's notification server. Return NIL."
  (let ((conn (notification-wm-connection)))
    (if conn
        (dbus-emit-signal conn +notify-path+ +notify-private-iface+
                          "Dismiss" :signature "u" :values (list id))
        (format t "~&; Rhizome: notifications: no session bus; ~
dismiss of ~D not sent~%" id)))
  nil)

(define-command :notification-show (output args)
  "Show a notification in the message window. The bar's notification
server sends this; the argument is a printed plist."
  (declare (ignore output))
  (let ((request (and (stringp (first args))
                      (notification-read-request (first args)))))
    (cond
      ((null request)
       "notification-show: expected (:id N :summary S :lines (...) :seconds N :urgency 0-2)")
      (t
       (let ((seconds (getf request :seconds)))
         (show-message (notification-display-text request)
                       (if (and (integerp seconds) (plusp seconds))
                           seconds
                           ;; no expiry: stays until hidden or dismissed
                           nil)
                       nil
                       (notification-level (getf request :urgency 1)))
         (setf *notification-on-screen*
               (cons (getf request :id) *message-serial*))
         nil)))))

(define-command :notification-hide (output args)
  "Hide notification ID from the message window when it still shows
there. The bar's notification server sends this."
  (declare (ignore output))
  (let ((id (command-integer-argument (first args)))
        (shown *notification-on-screen*))
    (cond
      ((null id) "notification-hide: expected a notification id")
      (t
       (when (and shown (eql (car shown) id))
         (when (eql (cdr shown) *message-serial*)
           (message-hide))
         (setf *notification-on-screen* nil))
       nil))))

(define-command :notification-dismiss (output args)
  "Close the notification last shown; the next open one shows."
  (declare (ignore output args))
  (let ((shown *notification-on-screen*))
    (cond
      ((null shown) "no notification to dismiss")
      (t
       (when (eql (cdr shown) *message-serial*)
         (message-hide))
       (setf *notification-on-screen* nil)
       (notification-signal-dismiss (car shown))
       nil))))

(pushnew :notification-show *rest-of-line-commands*)
