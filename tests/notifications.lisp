;;; Tests for the org.freedesktop.Notifications server: the bar side
;;; (ids, replacement, expiry, close reasons, the lines it sends the
;;; window manager), method dispatch on the server connection, the
;;; window manager's commands, and the server on a PRIVATE dbus-daemon
;;; started for this run (never the session bus). The private-bus
;;; section is skipped when dbus-daemon is not installed.
(ql:quickload :rhizome :silent t)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(defvar *test-wm-lines* nil
  "Lines the server sent the window manager, newest first.")
(defvar *test-wm-lock* (bt:make-lock "test-wm-lines"))

;; The window manager is not running: record its lines instead
(setf (symbol-function 'notification-send-to-wm)
      (lambda (line)
        (bt:with-lock-held (*test-wm-lock*) (push line *test-wm-lines*))
        nil))

(defvar *test-pass* 0)
(defvar *test-fail* 0)

(defun ok (name actual expected)
  "Count and print one assertion: ACTUAL is EQUAL to EXPECTED."
  (if (equal actual expected)
      (progn (incf *test-pass*) (format t "~&PASS: ~A~%" name))
      (progn (incf *test-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                     name actual expected))))

(defun test-wm-lines ()
  (bt:with-lock-held (*test-wm-lock*) (reverse *test-wm-lines*)))

(defun test-reset ()
  (bt:with-lock-held (*test-wm-lock*) (setf *test-wm-lines* nil))
  (setf *notifications* nil
        *notification-next-id* 1
        *notification-shown* nil
        *notification-on-screen* nil))

(defun test-show-request (line)
  "The plist a notification-show LINE carries."
  (notification-read-request
    (subseq line (length "notification-show "))))

(defun test-private-bus ()
  "Start a dbus-daemon with no activatable services on a socket in
/tmp. Return (values process socket-path config-path), or NIL when
dbus-daemon is not installed."
  (let ((daemon (ignore-errors
                  (string-trim '(#\Newline)
                               (uiop:run-program '("sh" "-c" "command -v dbus-daemon")
                                                 :output :string
                                                 :ignore-error-status t)))))
    (when (and daemon (plusp (length daemon)))
      (let* ((stem (format nil "/tmp/rhizome-notify-test-~D"
                           (sb-unix:unix-getpid)))
             (socket (concatenate 'string stem ".sock"))
             (config (concatenate 'string stem ".conf")))
        (with-open-file (s config :direction :output :if-exists :supersede)
          (format s "<!DOCTYPE busconfig PUBLIC \"-//freedesktop//DTD D-Bus Bus Configuration 1.0//EN\"
 \"http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd\">
<busconfig><type>session</type><listen>unix:path=~A</listen>
<auth>EXTERNAL</auth><policy context=\"default\">
<allow send_destination=\"*\" eavesdrop=\"true\"/><allow eavesdrop=\"true\"/>
<allow own=\"*\"/></policy></busconfig>~%" socket))
        (let ((process (uiop:launch-program
                         (list daemon (format nil "--config-file=~A" config)
                               "--nofork")
                         :output nil :error-output nil)))
          (loop repeat 100 until (probe-file socket) do (sleep 0.05))
          (values process socket config))))))

(defun test-await (predicate &optional (seconds 3))
  "Poll PREDICATE until it returns true or SECONDS pass."
  (loop with deadline = (+ (get-internal-real-time)
                           (* seconds internal-time-units-per-second))
        for value = (funcall predicate)
        until (or value (> (get-internal-real-time) deadline))
        do (sleep 0.02)
        finally (return value)))

(defun test-closed-signals (conn)
  "Pop every NotificationClosed body queued on CONN."
  (let ((found nil))
    (bt:with-lock-held ((dbus-connection-queue-lock conn))
      (setf (dbus-connection-queue conn)
            (remove-if (lambda (msg)
                         (when (and (dbus-message-p msg)
                                    (equal (message-field msg 3)
                                           "NotificationClosed"))
                           (push (dbus-message-body msg) found)
                           t))
                       (dbus-connection-queue conn))))
    found))

(defun test-call-error (reply)
  "The error name of REPLY when it is an error reply, else NIL."
  (and reply
       (eql (dbus-message-type reply) +dbus-msg-error+)
       (message-field reply 4)))

(defun test-socketpair ()
  "A connected pair of AF_UNIX stream sockets, as two descriptors."
  (cffi:with-foreign-object (fds :int 2)
    (assert (zerop (cffi:foreign-funcall "socketpair" :int 1 :int 1 :int 0
                                         :pointer fds :int)))
    (values (cffi:mem-aref fds :int 0) (cffi:mem-aref fds :int 1))))

(defun test-notify-bytes (summary &key (serial 1) (signature "susssasa{sv}i")
                                       (values (list "app" 0 "" summary ""
                                                     nil nil 0)))
  "The bytes of a Notify call to the server as the bus delivers it,
from sender :1.42. BUILD-OUTGOING writes no sender field, so the
destination field (code 6) is relabelled as the sender (code 7)."
  (let* ((bytes (coerce (build-outgoing
                          (make-outgoing-message
                            :type +dbus-msg-call+ :destination ":1.42"
                            :path +notify-path+ :interface +notify-iface+
                            :member "Notify" :signature signature
                            :values values)
                          serial)
                        '(simple-array (unsigned-byte 8) (*))))
         (field (search (vector 6 1 (char-code #\s) 0) bytes)))
    (setf (aref bytes field) 7)
    bytes))

(defun test-fake-connection (fd)
  "A DBUS-CONNECTION on descriptor FD with its reader thread running,
as DBUS-CONNECT leaves one after Hello."
  (let ((conn (make-dbus-connection
                :fd fd :lock (bt:make-lock "test-dbus")
                :pending (make-hash-table) :queue nil
                :queue-lock (bt:make-lock "test-dbus-queue")
                :queue-cond (bt:make-condition-variable)
                :running t :unique-name ":1.1")))
    (setf (dbus-connection-thread conn)
          (bt:make-thread (lambda () (dbus-reader-loop conn))
                          :name "test-dbus-reader"))
    conn))

(defun test-peer-eof-p (fd &optional (seconds 2))
  "T when a read on FD returns end of file within SECONDS. NIL when:
- FD has no input by then;
- the read yields data;
- the read fails after poll reports a hang-up or error."
  (cffi:with-foreign-object (pfd :char 8)
    (setf (cffi:mem-ref pfd :int 0) fd
          (cffi:mem-ref pfd :short 4) 1   ; POLLIN
          (cffi:mem-ref pfd :short 6) 0)
    (and (plusp (cffi:foreign-funcall "poll" :pointer pfd :unsigned-long 1
                                      :int (round (* seconds 1000)) :int))
         (cffi:with-foreign-pointer (buf 1)
           (zerop (%sock-read fd buf 1))))))

(defun test-readable-p (fd &optional (seconds 2))
  "T when FD has input, or end of file, within SECONDS."
  (cffi:with-foreign-object (pfd :char 8)
    (setf (cffi:mem-ref pfd :int 0) fd
          (cffi:mem-ref pfd :short 4) 1   ; POLLIN
          (cffi:mem-ref pfd :short 6) 0)
    (plusp (cffi:foreign-funcall "poll" :pointer pfd :unsigned-long 1
                                 :int (round (* seconds 1000)) :int))))

(defun test-ids-and-markup ()
  (test-reset)
  (ok "the first notification gets id 1"
      (notification-notify "app" 0 "One" "body" -1 0) 1)
  (ok "the next one gets id 2"
      (notification-notify "app" 0 "Two" "body" -1 0) 2)
  (ok "replaces_id returns the same id"
      (notification-notify "app" 1 "One again" "new body" -1 0) 1)
  (ok "replacing opens no new notification" (length *notifications*) 2)
  (ok "the replacement carries the new summary"
      (getf (notification-find 1) :summary) "One again")
  (ok "a new id after a replacement still increases"
      (notification-notify "app" 0 "Three" "" -1 0) 3)
  (ok "markup is stripped and entities decoded"
      (notification-plain-text "<b>Bold</b> &amp; &lt;tag&gt;")
      "Bold & <tag>"))

(defun test-timeouts ()
  (test-reset)
  (configure '(:notifications (:timeout-seconds 2)))
  (notification-notify "app" 0 "Default" "" -1 1000)
  (ok "-1 takes (:notifications :timeout-seconds)"
      (getf (notification-find 1) :expires) 3000)
  (notification-notify "app" 0 "Sticky" "" 0 1000)
  (ok "0 never expires" (getf (notification-find 2) :expires) nil)
  (notification-notify "app" 0 "Short" "" 500 1000)
  (ok "a positive timeout is in milliseconds"
      (getf (notification-find 3) :expires) 1500)
  (ok "an int32 -1 off the wire reads as -1"
      (notification-signed-32 #xFFFFFFFF) -1)
  (configure '(:notifications (:timeout-seconds 5))))

(defun test-expiry-and-lines ()
  (test-reset)
  (let ((emitted nil)
        (real-emit (symbol-function 'dbus-emit-signal)))
    (setf (symbol-function 'dbus-emit-signal)
          (lambda (conn path iface member &key signature values)
            (declare (ignore conn path signature))
            (push (list iface member values) emitted)))
    (setf *notify-conn* :fake)
    (unwind-protect
         (progn
           (notification-notify "Mail" 0 "Subject" "line one
line two" 1000 0)
           (notifications-tick 0)
           (let* ((lines (test-wm-lines))
                  (request (test-show-request (first lines))))
             (ok "one draw request goes to the window manager"
                 (length lines) 1)
             (ok "the draw request is one line"
                 (find #\Newline (first lines)) nil)
             (ok "the draw request carries the summary"
                 (getf request :summary) "Subject")
             (ok "the draw request carries the body lines"
                 (getf request :lines) '("line one" "line two"))
             (ok "the draw request carries the app name"
                 (getf request :app) "Mail")
             (ok "the window manager shows it past the bar's expiry"
                 (getf request :seconds) 2))
           (notifications-tick 500)
           (ok "an unchanged notification is not sent again"
               (length (test-wm-lines)) 1)
           (notifications-tick 1000)
           (ok "expiry emits NotificationClosed (id 1)"
               (first emitted)
               (list +notify-iface+ "NotificationClosed" '(1 1)))
           (ok "expiry hides it"
               (car (last (test-wm-lines))) "notification-hide 1")

           ;; the newest shows; when it closes, the next one returns
           (test-reset)
           (setf emitted nil)
           (notification-notify "a" 0 "Old" "" 0 0)
           (notification-notify "a" 0 "New" "" 0 0)
           (notifications-tick 0)
           (ok "the newest notification is the one shown"
               (getf (test-show-request (car (last (test-wm-lines))))
                     :summary)
               "New")
           (ok "a notification with no expiry is sent without seconds"
               (getf (test-show-request (car (last (test-wm-lines))))
                     :seconds)
               nil)
           (multiple-value-bind (signature values)
               (notification-handle-close
                 (make-dbus-message :type +dbus-msg-call+
                                    :fields '((7 . ":1.9"))
                                    :body '(2))
                 :fake)
             (ok "CloseNotification replies with no values"
                 (list signature values) '("" nil)))
           (ok "CloseNotification emits NotificationClosed (id 3)"
               (first emitted)
               (list +notify-iface+ "NotificationClosed" '(2 3)))
           (notifications-tick 0)
           (ok "the older notification shows again"
               (getf (test-show-request (car (last (test-wm-lines))))
                     :summary)
               "Old")
           (setf emitted nil)
           (notification-handle-close
             (make-dbus-message :type +dbus-msg-call+
                                :fields '((7 . ":1.9")) :body '(42))
             :fake)
           (ok "closing an id that is not open emits nothing" emitted nil)

           ;; Dismiss from the window manager: reason 2
           (notification-signal
             (make-dbus-message :type +dbus-msg-signal+
                                :fields `((2 . ,+notify-private-iface+)
                                          (3 . "Dismiss"))
                                :body '(1)))
           (ok "Dismiss emits NotificationClosed (id 2)"
               (first emitted)
               (list +notify-iface+ "NotificationClosed" '(1 2))))
      (setf *notify-conn* nil
            (symbol-function 'dbus-emit-signal) real-emit))))

(defun test-arrival-limits ()
  "An oversized app name is stored cut to *NOTIFICATION-MAX-APP-LENGTH*
characters and an oversized summary and body to the display limits
when they arrive, and a notification past the open cap closes the
oldest."
  (test-reset)
  (let ((emitted nil)
        (real-emit (symbol-function 'dbus-emit-signal)))
    (setf (symbol-function 'dbus-emit-signal)
          (lambda (conn path iface member &key signature values)
            (declare (ignore conn path iface signature))
            (push (list member values) emitted)))
    (setf *notify-conn* :fake)
    (unwind-protect
         (let ((*notification-max-app-length* 16)
               (*notification-max-open* 4))
           (notification-notify (make-string 5000 :initial-element #\a) 0
                                (make-string 100000 :initial-element #\s)
                                (format nil "~{~A~^~%~}"
                                        (loop repeat 50
                                              collect (make-string
                                                        1000
                                                        :initial-element #\b)))
                                0 0)
           (let ((stored (notification-find 1)))
             (ok "an oversized app name is stored cut"
                 (length (getf stored :app)) 16)
             (ok "an oversized summary is stored cut"
                 (length (getf stored :summary))
                 *notification-max-line-length*)
             (ok "an oversized body is stored as its first lines, each cut"
                 (mapcar #'length (uiop:split-string (getf stored :body)
                                                     :separator '(#\Newline)))
                 (make-list *notification-max-lines*
                            :initial-element *notification-max-line-length*)))
           (notification-notify "a" 1 "s"
                                (make-string 1000000
                                             :initial-element #\Newline)
                                0 0)
           (ok "a body of newlines only is stored empty"
               (getf (notification-find 1) :body) "")
           (test-reset)
           (setf emitted nil)
           (loop repeat 5 do (notification-notify "a" 0 "s" "" 0 0))
           (ok "opening one past the cap keeps the cap"
               (length *notifications*) 4)
           (ok "opening one past the cap closes the oldest as expired"
               emitted
               (list (list "NotificationClosed"
                           (list 1 +notification-expired+))))
           (ok "the newest notification stays open"
               (and (notification-find 5) t) t))
      (setf *notify-conn* nil
            (symbol-function 'dbus-emit-signal) real-emit)
      (test-reset))))

(defun test-replace-after-close ()
  "A notification that replaces one closed or dismissed since the last
tick is shown."
  (flet ((summaries-shown ()
           (mapcar (lambda (line) (getf (test-show-request line) :summary))
                   (test-wm-lines))))
    (test-reset)
    (notification-notify "app" 0 "First" "" 0 0)
    (notifications-tick 0)
    (notification-close 1 +notification-closed-by-call+)
    (notification-notify "app" 1 "Second" "" 0 0)
    (notifications-tick 0)
    (ok "close then replace in one tick shows the replacement"
        (summaries-shown) '("First" "Second"))
    (test-reset)
    (notification-notify "app" 0 "First" "" 0 0)
    (notifications-tick 0)
    (notification-signal
      (make-dbus-message :type +dbus-msg-signal+
                         :fields `((2 . ,+notify-private-iface+)
                                   (3 . "Dismiss"))
                         :body '(1)))
    (notification-notify "app" 1 "Second" "" 0 0)
    (notifications-tick 0)
    (ok "dismiss then replace in one tick shows the replacement"
        (summaries-shown) '("First" "Second"))
    (test-reset)))

(defun test-capabilities ()
  (ok "GetCapabilities lists body"
      (multiple-value-list (notification-handle-capabilities nil nil))
      '("as" (("body"))))
  (multiple-value-bind (signature values)
      (notification-handle-server-information nil nil)
    (ok "GetServerInformation replies ssss" signature "ssss")
    (ok "GetServerInformation names rhizome and spec 1.2"
        (list (first values) (fourth values)) '("rhizome" "1.2"))))

(defun test-dispatch ()
  "Method calls on the server connection, with the reply functions
recording instead of sending."
  (let ((replies nil)
        (real-reply (symbol-function 'dbus-reply))
        (real-error (symbol-function 'dbus-error-reply)))
    (setf (symbol-function 'dbus-reply)
          (lambda (conn msg &key signature values)
            (declare (ignore conn msg))
            (push (list :reply signature values) replies))
          (symbol-function 'dbus-error-reply)
          (lambda (conn msg name text)
            (declare (ignore conn msg text))
            (push (list :error name) replies)))
    (flet ((dispatch (path interface member signature body)
             (setf replies nil)
             (notification-dispatch
               (make-dbus-message :type +dbus-msg-call+
                                  :fields `((1 . ,path) (2 . ,interface)
                                            (3 . ,member) (7 . ":1.9")
                                            (8 . ,signature))
                                  :body body)
               :fake)
             (first replies)))
      (unwind-protect
           (progn
             (test-reset)
             (ok "Notify with the wrong signature gets InvalidArgs"
                 (dispatch +notify-path+ +notify-iface+ "Notify" "s" '("x"))
                 '(:error "org.freedesktop.DBus.Error.InvalidArgs"))
             (ok "Notify whose body fails its handler gets Failed"
                 (dispatch +notify-path+ +notify-iface+ "Notify"
                           "susssasa{sv}i" '("x"))
                 '(:error "org.freedesktop.DBus.Error.Failed"))
             (ok "CloseNotification with a string id gets InvalidArgs"
                 (dispatch +notify-path+ +notify-iface+ "CloseNotification"
                           "s" '("1"))
                 '(:error "org.freedesktop.DBus.Error.InvalidArgs"))
             (ok "Notify on another path gets UnknownObject"
                 (dispatch "/StatusNotifierWatcher" +notify-iface+ "Notify"
                           "susssasa{sv}i"
                           (list "a" 0 "" "s" "" nil nil 0))
                 '(:error "org.freedesktop.DBus.Error.UnknownObject"))
             (ok "an unknown method gets UnknownMethod"
                 (dispatch +notify-path+ +notify-iface+ "Frob" "" nil)
                 '(:error "org.freedesktop.DBus.Error.UnknownMethod"))
             (ok "Introspect elsewhere is an empty node"
                 (dispatch "/" "org.freedesktop.DBus.Introspectable"
                           "Introspect" "" nil)
                 '(:reply "s" ("<node/>")))
             (ok "a valid Notify replies with its id"
                 (dispatch +notify-path+ +notify-iface+ "Notify"
                           "susssasa{sv}i"
                           (list "a" 0 "" "s" "" nil nil 0))
                 '(:reply "u" (1))))
        (setf (symbol-function 'dbus-reply) real-reply
              (symbol-function 'dbus-error-reply) real-error)))))

(defun test-wm-commands ()
  (test-reset)
  (notification-notify "Mail" 0 "Subject" "Body text" 0 0)
  (notifications-tick 0)
  (let* ((line (first (test-wm-lines)))
         (shown (ipc-dispatch-line line)))
    (ok "notification-show over IPC replies with a string"
        (stringp shown) t)
    (ok "notification-show replies with nothing to show" shown "")
    (ok "the message window gets app, summary and body"
        *last-message* (format nil "Mail: Subject~%Body text"))
    (ok "the window manager records the notification on screen"
        (car *notification-on-screen*) 1))
  (ok "notification-show without a plist returns a string"
      (stringp (execute-command nil :notification-show '("junk"))) t)
  (ok "notification-show refuses #. reader evaluation"
      (stringp (execute-command nil :notification-show
                                '("#.(error \"evaluated\")")))
      t)
  (ok "notification-hide of another id returns NIL"
      (execute-command nil :notification-hide '(7)) nil)
  (ok "notification-hide of another id leaves it on screen"
      (car *notification-on-screen*) 1)
  (let ((dismissed nil)
        (real (symbol-function 'notification-signal-dismiss)))
    (setf (symbol-function 'notification-signal-dismiss)
          (lambda (id) (push id dismissed) nil))
    (unwind-protect
         (progn
           (ok "notification-dismiss returns NIL"
               (execute-command nil :notification-dismiss nil) nil)
           (ok "notification-dismiss reports the id to the bar"
               dismissed '(1))
           (ok "notification-dismiss with nothing shown returns a string"
               (execute-command nil :notification-dismiss nil)
               "no notification to dismiss"))
      (setf (symbol-function 'notification-signal-dismiss) real)))
  (ok "notification-hide returns NIL"
      (execute-command nil :notification-hide '(1)) nil))

(defun test-disabled ()
  (configure '(:notifications (:enabled nil)))
  (ok "(:notifications (:enabled nil)) starts no server"
      (notifications-start :path "/nonexistent/bus") nil)
  (configure '(:notifications (:enabled t))))

(defun test-bus ()
  "The server, and the tray watcher beside it, on a private bus."
  (multiple-value-bind (daemon socket config) (test-private-bus)
    (if (null daemon)
        (format t "~&SKIP: dbus-daemon not installed; private bus assertions skipped~%")
        (let ((rival nil) (client nil) (drainer nil) (running t))
          (unwind-protect
               (progn
                 (test-reset)
                 ;; the tray watcher, as the bar runs it
                 (ok "the tray watcher starts on the private bus"
                     (and (tray-start :path socket) t) t)
                 (setf drainer
                       (bt:make-thread
                         (lambda ()
                           (loop while running
                                 do (tray-drain)
                                    (notifications-drain)
                                    (sleep 0.01)))
                         :name "test-notify-drain"))
                 ;; another server already owns the name
                 (setf rival (dbus-connect :path socket))
                 (ok "a rival takes the name first"
                     (dbus-request-name rival +notify-name+ 4) 1)
                 (let* ((result nil)
                        (log (with-output-to-string (*standard-output*)
                               (setf result
                                     (notifications-start :path socket)))))
                   (ok "with the name owned, the server stays off"
                       (list result *notify-conn*) '(nil nil))
                   (ok "with the name owned, one line is logged"
                       (count #\Newline
                              (subseq log (search "notifications:" log)))
                       1)
                   (ok "the log line names the owned name"
                       (and (search "already owned" log) t) t))
                 (multiple-value-bind (reply body)
                     (dbus-call rival "org.freedesktop.DBus"
                                "/org/freedesktop/DBus"
                                "org.freedesktop.DBus" "GetNameOwner"
                                :signature "s"
                                :values (list +notify-name+))
                   (declare (ignore reply))
                   (ok "the rival keeps the name"
                       (first body)
                       (dbus-connection-unique-name rival)))
                 (flet ((tray-call (path interface member signature values)
                          (test-call-error
                            (dbus-call rival
                                       (dbus-connection-unique-name *tray-conn*)
                                       path interface member
                                       :signature signature :values values
                                       :timeout 2))))
                   (ok "with the server off, Notify on the tray's connection gets an error"
                       (tray-call +notify-path+ +notify-iface+ "Notify"
                                  "susssasa{sv}i"
                                  (list "a" 0 "" "s" "" nil nil 0))
                       "org.freedesktop.DBus.Error.UnknownMethod")
                   (ok "Introspect on the tray's path gets UnknownMethod"
                       (tray-call "/StatusNotifierWatcher"
                                  "org.freedesktop.DBus.Introspectable"
                                  "Introspect" "" nil)
                       "org.freedesktop.DBus.Error.UnknownMethod"))
                 (dbus-disconnect rival)
                 (setf rival nil)

                 ;; the name is free: the server takes it
                 (ok "with the name free, the server starts"
                     (and (notifications-start :path socket) t) t)
                 (setf client (dbus-connect :path socket))
                 (dbus-add-match client "type='signal',interface='org.freedesktop.Notifications',member='NotificationClosed'")
                 (ok "with the server on, Notify on the tray's connection gets an error"
                     (test-call-error
                       (dbus-call client
                                  (dbus-connection-unique-name *tray-conn*)
                                  +notify-path+ +notify-iface+ "Notify"
                                  :signature "susssasa{sv}i"
                                  :values (list "a" 0 "" "s" "" nil nil 0)
                                  :timeout 2))
                     "org.freedesktop.DBus.Error.UnknownMethod")
                 (ok "a malformed Notify gets an error reply at once"
                     (test-call-error
                       (dbus-call client +notify-name+ +notify-path+
                                  +notify-iface+ "Notify"
                                  :signature "s" :values (list "x")
                                  :timeout 2))
                     "org.freedesktop.DBus.Error.InvalidArgs")
                 (flet ((notify (replaces summary body timeout)
                          (multiple-value-bind (reply body)
                              (dbus-call client +notify-name+ +notify-path+
                                         +notify-iface+ "Notify"
                                         :signature "susssasa{sv}i"
                                         :values (list "test-app" replaces ""
                                                       summary body
                                                       '("default" "Open")
                                                       (list (list "urgency"
                                                                   (cons "y" 1)))
                                                       timeout))
                            (declare (ignore reply))
                            (first body))))
                   (ok "Notify over the bus returns id 1"
                       (notify 0 "Hello" "<i>World</i>" 0) 1)
                   (ok "Notify over the bus returns id 2"
                       (notify 0 "Second" "" 0) 2)
                   (ok "Notify with replaces_id 1 returns 1"
                       (notify 1 "Hello again" "" 0) 1)
                   (ok "the draw request reaches the window manager line"
                       (and (test-await
                              (lambda ()
                                (find-if (lambda (line)
                                           (search "Hello again" line))
                                         (test-wm-lines))))
                            t)
                       t)
                   (multiple-value-bind (reply body)
                       (dbus-call client +notify-name+ +notify-path+
                                  +notify-iface+ "GetCapabilities")
                     (declare (ignore reply))
                     (ok "GetCapabilities over the bus" body '(("body"))))
                   (multiple-value-bind (reply body)
                       (dbus-call client +notify-name+ +notify-path+
                                  +notify-iface+ "GetServerInformation")
                     (declare (ignore reply))
                     (ok "GetServerInformation over the bus"
                         (list (first body) (fourth body))
                         '("rhizome" "1.2")))
                   (multiple-value-bind (reply body)
                       (dbus-call client +notify-name+ +notify-path+
                                  "org.freedesktop.DBus.Introspectable"
                                  "Introspect")
                     (declare (ignore reply))
                     (ok "Introspect describes Notify"
                         (and (search "Notify" (first body)) t) t))
                   (dbus-call client +notify-name+ +notify-path+
                              +notify-iface+ "CloseNotification"
                              :signature "u" :values (list 2))
                   (ok "CloseNotification over the bus signals (2 3)"
                       (test-await (lambda () (test-closed-signals client)))
                       '((2 3)))
                   (dbus-emit-signal client +notify-path+
                                     +notify-private-iface+ "Dismiss"
                                     :signature "u" :values (list 1))
                   (ok "Dismiss over the bus signals (1 2)"
                       (test-await (lambda () (test-closed-signals client)))
                       '((1 2)))
                   (ok "a short timeout over the bus expires"
                       (notify 0 "Brief" "" 100) 3)
                   (ok "expiry over the bus signals (3 1)"
                       (test-await (lambda () (test-closed-signals client)))
                       '((3 1)))
                   (ok "after the last close the display is hidden"
                       (and (test-await
                              (lambda ()
                                (equal (car (last (test-wm-lines)))
                                       "notification-hide 3")))
                            t)
                       t)
                   (flet ((notify-image (summary side)
                            ;; Notify with a SIDE x SIDE RGBA image-data
                            ;; hint; return the reply
                            (dbus-call client +notify-name+ +notify-path+
                                       +notify-iface+ "Notify"
                                       :signature "susssasa{sv}i"
                                       :values (list "test-app" 0 "" summary ""
                                                     nil
                                                     (list
                                                       (list "image-data"
                                                             (cons "(iiibiiay)"
                                                                   (list side side
                                                                         (* 4 side)
                                                                         t 8 4
                                                                         (make-list
                                                                           (* 4 side side)
                                                                           :initial-element 0)))))
                                                     0)
                                       :timeout 5)))
                     ;; 1100x1100 RGBA is past the 4 MiB message limit
                     (ok "a Notify past the message limit gets LimitsExceeded"
                         (test-call-error (notify-image "Huge" 1100))
                         "org.freedesktop.DBus.Error.LimitsExceeded")
                     (ok "the server connection queues at most 64 messages of 8 MiB in all"
                         (and *notify-conn*
                              (list (dbus-connection-queue-limit *notify-conn*)
                                    (dbus-connection-queue-byte-limit
                                      *notify-conn*)))
                         (list 64 (* 8 1024 1024)))
                     (ok "the server connection survives an oversized Notify"
                         (and *notify-conn*
                              (dbus-connection-running *notify-conn*)
                              t)
                         t)
                     ;; an avatar or album art: 256x256 RGBA, 262144 bytes
                     (let ((reply (notify-image "Avatar" 256)))
                       (ok "a Notify with a 256x256 image-data hint gets the next id"
                           (and reply (dbus-message-body reply))
                           '(4)))
                     (ok "a Notify with a 256x256 image-data hint is shown"
                         (and (test-await
                                (lambda ()
                                  (find-if (lambda (line)
                                             (search "Avatar" line))
                                           (test-wm-lines))))
                              t)
                         t))))
            (setf running nil)
            (when drainer (bt:join-thread drainer))
            (notifications-stop)
            (when *tray-conn*
              (dbus-disconnect *tray-conn*)
              (setf *tray-conn* nil))
            (when client (dbus-disconnect client))
            (when rival (dbus-disconnect rival))
            (uiop:terminate-process daemon)
            (uiop:wait-process daemon)
            (ignore-errors (delete-file socket))
            (ignore-errors (delete-file config)))))))

(defun test-wire-framing ()
  "Malformed messages on a socket pair, read by a connection's reader
thread: each is dropped, the thread keeps reading, and a valid Notify
after them is answered."
  (multiple-value-bind (ours theirs) (test-socketpair)
    (let ((conn (test-fake-connection ours))
          (limit *dbus-max-message-bytes*))
      (unwind-protect
           (progn
             (test-reset)
             (setf *dbus-max-message-bytes* 4096)
             ;; a signature naming a type that does not exist
             (let* ((bytes (test-notify-bytes "bad" :signature "s"
                                                    :values '("bad")))
                    (sig (search (vector 8 1 (char-code #\g) 0 1
                                         (char-code #\s) 0)
                                 bytes)))
               (setf (aref bytes (+ sig 5)) (char-code #\z))
               (sock-write-all theirs bytes))
             ;; a body shorter than its signature needs
             (let* ((full (test-notify-bytes "truncated" :serial 2))
                    (body-len (+ (aref full 4) (ash (aref full 5) 8)))
                    (cut (subseq full 0 (- (length full) (- body-len 4)))))
               (setf (aref cut 4) 4 (aref cut 5) 0 (aref cut 6) 0
                     (aref cut 7) 0)
               (sock-write-all theirs cut))
             ;; longer than *DBUS-MAX-MESSAGE-BYTES*
             (sock-write-all theirs (test-notify-bytes
                                      (make-string 8000 :initial-element #\x)
                                      :serial 3))
             ;; big-endian, which the parser does not read
             (sock-write-all theirs
                             (coerce (list (char-code #\B) 1 0 1 0 0 0 0
                                           0 0 0 4 0 0 0 0)
                                     '(vector (unsigned-byte 8))))
             ;; then a valid Notify
             (sock-write-all theirs (test-notify-bytes "valid" :serial 7))
             (let ((queued (test-await
                             (lambda ()
                               (bt:with-lock-held
                                   ((dbus-connection-queue-lock conn))
                                 (copy-list (dbus-connection-queue conn))))
                             2)))
               (sleep 0.2)
               (setf queued (bt:with-lock-held
                                ((dbus-connection-queue-lock conn))
                              (copy-list (dbus-connection-queue conn))))
               (ok "malformed and oversized messages are dropped"
                   (mapcar #'dbus-message-serial queued) '(7))
               (ok "the reader thread keeps reading after them"
                   (bt:thread-alive-p (dbus-connection-thread conn)) t))
             (let ((refusal (and (test-readable-p theirs)
                                 (dbus-read-message theirs))))
               (ok "the oversized call gets a LimitsExceeded error reply"
                   (and refusal
                        (list (dbus-message-type refusal)
                              (message-field refusal 5)
                              (message-field refusal 4)))
                   (list +dbus-msg-error+ 3
                         "org.freedesktop.DBus.Error.LimitsExceeded")))
             (setf *notify-conn* conn)
             (notifications-drain)
             (setf *notify-conn* nil)
             (let ((reply (dbus-read-message theirs)))
               (ok "the valid Notify after them gets its id"
                   (list (dbus-message-type reply) (message-field reply 5)
                         (dbus-message-body reply))
                   (list +dbus-msg-return+ 7 '(1)))))
        (setf *dbus-max-message-bytes* limit
              *notify-conn* nil)
        (dbus-disconnect conn)
        (%sock-close theirs))))
  ;; a length past the protocol maximum cannot be framed
  (multiple-value-bind (ours theirs) (test-socketpair)
    (unwind-protect
         (let* ((huge (+ +dbus-max-message-length+ 8))
                (result :unread)
                (log nil))
           (sock-write-all theirs
                           (coerce (list (char-code #\l) 1 0 1
                                         (ldb (byte 8 0) huge)
                                         (ldb (byte 8 8) huge)
                                         (ldb (byte 8 16) huge)
                                         (ldb (byte 8 24) huge)
                                         1 0 0 0 0 0 0 0)
                                   '(vector (unsigned-byte 8))))
           (setf log (with-output-to-string (*standard-output*)
                       (setf result (dbus-read-message ours))))
           (ok "a length past the protocol maximum ends the read"
               (list result (and (search "protocol maximum" log) t))
               '(nil t)))
      (%sock-close ours)
      (%sock-close theirs)))
  ;; a fields array past the array limit, in a message under the
  ;; message limit: the log names the array limit and the array length
  (multiple-value-bind (ours theirs) (test-socketpair)
    (unwind-protect
         (let ((fields (+ +dbus-max-array-bytes+ 8))
               (result :unread)
               (log nil))
           (assert (<= (+ fields 24) +dbus-max-message-length+))
           (sock-write-all theirs
                           (coerce (list (char-code #\l) 1 0 1 0 0 0 0
                                         1 0 0 0
                                         (ldb (byte 8 0) fields)
                                         (ldb (byte 8 8) fields)
                                         (ldb (byte 8 16) fields)
                                         (ldb (byte 8 24) fields))
                                   '(vector (unsigned-byte 8))))
           (setf log (with-output-to-string (*standard-output*)
                       (setf result (dbus-read-message ours))))
           (ok "a fields array past the array limit logs the array limit"
               (list result
                     (and (search (format nil "header fields length ~D"
                                          fields)
                                  log)
                          t)
                     (and (search (format nil "array length ~D"
                                          +dbus-max-array-bytes+)
                                  log)
                          t))
               '(nil t t)))
      (%sock-close ours)
      (%sock-close theirs)))
  ;; the reader thread shuts the socket down on a header it cannot
  ;; frame, so the peer reads end of file while the descriptor is open
  (multiple-value-bind (ours theirs) (test-socketpair)
    (let ((conn (test-fake-connection ours))
          (huge (+ +dbus-max-message-length+ 8)))
      (unwind-protect
           (progn
             (sock-write-all theirs
                             (coerce (list (char-code #\l) 1 0 1
                                           (ldb (byte 8 0) huge)
                                           (ldb (byte 8 8) huge)
                                           (ldb (byte 8 16) huge)
                                           (ldb (byte 8 24) huge)
                                           1 0 0 0 0 0 0 0)
                                     '(vector (unsigned-byte 8))))
             (test-await (lambda ()
                           (not (bt:thread-alive-p
                                  (dbus-connection-thread conn))))
                         2)
             (ok "an unframeable header queues :closed"
                 (bt:with-lock-held ((dbus-connection-queue-lock conn))
                   (copy-list (dbus-connection-queue conn)))
                 '(:closed))
             (ok "an unframeable header shuts the socket down"
                 (test-peer-eof-p theirs)
                 t))
        (dbus-disconnect conn)
        (%sock-close theirs)))))

(defun test-request-parsing ()
  "Application text crosses to the window manager as escaped strings,
and the window manager's parser interns nothing."
  (test-reset)
  (let* ((summary "foo) (:zz-probe-key . #.(bar \\ \"q\"")
         (body "zz-probe-symbol")
         (id (notification-notify "app" 0 summary body 0 0)))
    (notifications-tick 0)
    (let* ((line (car (last (test-wm-lines))))
           (request (test-show-request line)))
      (ok "a hostile summary crosses as the same string"
          (list (getf request :id) (getf request :summary)
                (getf request :lines))
          (list id summary (list body)))
      (ok "the request holds only known keys, strings, and integers"
          (loop for (key value) on request by #'cddr
                always (and (member key '(:id :app :summary :lines :seconds
                                         :urgency))
                            (or (null value) (integerp value)
                                (stringp value)
                                (and (listp value)
                                     (every #'stringp value)))))
          t)))
  (ok "an unknown key is refused"
      (notification-read-request "(:ID 1 :ZZ-PROBE-KEY-2 2)") nil)
  (ok "a bare symbol value is refused"
      (notification-read-request "(:ID 1 :APP ZZ-PROBE-BARE)") nil)
  (ok "a refused request interns no symbol"
      (list (find-symbol "ZZ-PROBE-KEY-2" :keyword)
            (find-symbol "ZZ-PROBE-BARE" :rhizome)
            (find-symbol "ZZ-PROBE-BARE" :cl-user)
            (find-symbol "ZZ-PROBE-KEY" :keyword)
            (find-symbol "ZZ-PROBE-SYMBOL" :rhizome)
            (find-symbol "ZZ-PROBE-SYMBOL" :cl-user))
      '(nil nil nil nil nil nil))
  (ok "a request past the length bound is refused"
      (notification-read-request
        (format nil "(:ID 1 :APP ~S)"
                (make-string (1+ *notification-request-max-length*)
                             :initial-element #\a)))
      nil)
  (test-reset)
  (notification-notify (make-string 300 :initial-element #\")
                       0 (make-string 300 :initial-element #\\)
                       (format nil "~{~A~^~%~}"
                               (loop repeat 12
                                     collect (make-string 300 :initial-element #\")))
                       0 0)
  (notifications-tick 0)
  (let ((line (car (last (test-wm-lines)))))
    (ok "the longest request the bar sends fits the bound and parses"
        (and (<= (length line) *notification-request-max-length*)
             (integerp (getf (test-show-request line) :id)))
        t)))

(defun test-wrap ()
  "Long lines wrap to the message window's text width."
  (let* ((width (notification-text-width))
         (words (format nil "~{~A~^ ~}"
                        (loop for i from 0 below 40
                              collect (format nil "word~D" i))))
         (long-word (make-string 300 :initial-element #\x))
         (wrapped (message-wrap-line words width))
         (broken (message-wrap-line long-word width)))
    (ok "a 200-character line of words wraps onto several lines"
        (and (> (length words) 199) (> (length wrapped) 1)) t)
    (ok "every wrapped line fits the message window"
        (every (lambda (line) (<= (font-text-width line) width))
               (append wrapped broken))
        t)
    (ok "a line wraps between words, losing nothing"
        (format nil "~{~A~^ ~}" wrapped) words)
    (ok "a word wider than the window breaks inside it, losing nothing"
        (list (> (length broken) 1) (apply #'concatenate 'string broken))
        (list t long-word))
    (ok "a short line stays whole" (message-wrap-line "hi" width)
        '("hi"))
    (ok "an empty line stays one empty line"
        (message-wrap-line "" width) '(""))
    (ok "the message window text wraps every line"
        (every (lambda (line) (<= (font-text-width line) width))
               (cl-ppcre:split
                 "\\n"
                 (notification-display-text
                   (list :id 1 :app "app" :summary words
                         :lines (list words long-word)))))
        t)))

(defun test-no-expiry ()
  "A notification with no expiry stays in the message window with no
deadline."
  (let ((shown nil)
        (real (symbol-function 'show-message)))
    (setf (symbol-function 'show-message)
          (lambda (text &optional (seconds 3) color level)
            (declare (ignore text color level))
            (push seconds shown)))
    (unwind-protect
         (progn
           (execute-command nil :notification-show
                            '("(:ID 5 :APP \"a\" :SUMMARY \"s\" :LINES NIL :SECONDS NIL)"))
           (execute-command nil :notification-show
                            '("(:ID 6 :APP \"a\" :SUMMARY \"s\" :LINES NIL :SECONDS 4)"))
           (ok "a notification without seconds is shown with no deadline"
               (reverse shown) '(nil 4)))
      (setf (symbol-function 'show-message) real)))
  (let ((*message-state* (make-hash-table))
        (*message-expiry* nil))
    (message-drain)
    (ok "a message with no deadline survives the expiry check"
        (and *message-state* t) t)))

(defun test-arrival-order ()
  "Notify calls that arrive together are handled in arrival order."
  (multiple-value-bind (ours theirs) (test-socketpair)
    (let ((conn (test-fake-connection ours)))
      (flet ((queue-both (first second)
               (sock-write-all theirs first)
               (sock-write-all theirs second)
               (test-await (lambda ()
                             (bt:with-lock-held
                                 ((dbus-connection-queue-lock conn))
                               (= 2 (length (dbus-connection-queue conn)))))
                           2)
               (setf *notify-conn* conn)
               (notifications-drain 0)
               (setf *notify-conn* nil)
               (loop repeat 2
                     collect (let ((reply (dbus-read-message theirs)))
                               (list (message-field reply 5)
                                     (dbus-message-body reply)))))
             (shown-summary ()
               (getf (test-show-request (car (last (test-wm-lines))))
                     :summary))
             (notify (summary serial &optional (replaces 0))
               (test-notify-bytes summary :serial serial
                                          :values (list "app" replaces ""
                                                        summary "" nil nil
                                                        0))))
        (unwind-protect
             (progn
               (test-reset)
               (ok "two Notify calls in one tick get ids in arrival order"
                   (queue-both (notify "First" 1) (notify "Second" 2))
                   '((1 (1)) (2 (2))))
               (ok "the last to arrive is the newest notification"
                   (getf (first *notifications*) :summary) "Second")
               (ok "the last to arrive is the one shown" (shown-summary)
                   "Second")
               (test-reset)
               (queue-both (notify "50%" 3 7) (notify "100%" 4 7))
               (ok "two updates of one id in one tick end on the second"
                   (getf (notification-find 7) :summary) "100%")
               (ok "the window manager shows the second update"
                   (shown-summary) "100%"))
          (setf *notify-conn* nil)
          (dbus-disconnect conn)
          (%sock-close theirs))))))

(defun test-id-range ()
  "Ids stay within the uint32 range 1 to #xFFFFFFFF."
  (test-reset)
  (ok "replaces_id #xFFFFFFFF keeps that id"
      (notification-notify "app" #xFFFFFFFF "Top" "" -1 0) #xFFFFFFFF)
  (ok "the next new id after #xFFFFFFFF wraps to 1"
      (notification-notify "app" 0 "Wrapped" "" -1 0) 1)
  (test-reset)
  (setf *notification-next-id* #xFFFFFFFF)
  (ok "the last uint32 id is handed out"
      (notification-notify "app" 0 "Last" "" -1 0) #xFFFFFFFF)
  (ok "a new id never wraps to 0"
      (notification-notify "app" 0 "First again" "" -1 0) 1)
  (test-reset)
  (notification-notify "app" 1 "Still open" "" 0 0)
  (setf *notification-next-id* #xFFFFFFFF)
  (notification-notify "app" 0 "Last" "" 0 0)
  (ok "a wrapped id skips an id still open"
      (notification-notify "app" 0 "Next" "" 0 0) 2)
  (ok "the open notification under id 1 keeps its text"
      (getf (notification-find 1) :summary) "Still open"))

(defun test-request-value-types ()
  "Each notification-show key takes only its own value type."
  (dolist (case '(("(:ID \"1\")" "a string :id")
                  ("(:ID 0)" "an :id of 0")
                  ("(:ID 4294967296)" "an :id past #xFFFFFFFF")
                  ("(:ID 1 :APP 5)" "an integer :app")
                  ("(:ID 1 :APP (\"a\"))" "a list :app")
                  ("(:ID 1 :APP NIL)" "a NIL :app")
                  ("(:ID 1 :SUMMARY 5)" "an integer :summary")
                  ("(:ID 1 :SUMMARY (\"s\"))" "a list :summary")
                  ("(:ID 1 :LINES 5)" "an integer :lines")
                  ("(:ID 1 :LINES \"one\")" "a string :lines")
                  ("(:ID 1 :SECONDS \"4\")" "a string :seconds")
                  ("(:ID 1 :SECONDS (\"4\"))" "a list :seconds")))
    (destructuring-bind (text name) case
      (ok (format nil "~A is refused" name)
          (notification-read-request text) nil)))
  (ok "a request with every key well typed parses"
      (notification-read-request
        "(:ID 4294967295 :APP \"a\" :SUMMARY \"s\" :LINES (\"x\") :SECONDS 4)")
      '(:id 4294967295 :app "a" :summary "s" :lines ("x") :seconds 4))
  (ok "empty :lines and :seconds parse"
      (notification-read-request "(:ID 1 :LINES NIL :SECONDS NIL)")
      '(:id 1 :lines nil :seconds nil))
  (let ((shown nil)
        (real (symbol-function 'show-message)))
    (setf (symbol-function 'show-message)
          (lambda (text &optional seconds color level)
            (declare (ignore seconds color level))
            (push text shown)))
    (unwind-protect
         (ok "notification-show with an integer :lines answers usage"
             (list (let ((reply (execute-command nil :notification-show
                                                 '("(:ID 1 :LINES 5)"))))
                     (and (stringp reply)
                          (eql 0 (search "notification-show: expected"
                                         reply))))
                   shown)
             '(t nil))
      (setf (symbol-function 'show-message) real))))

(defmacro ok-guarded (name form expected)
  "OK on the values of FORM and EXPECTED. An error in FORM is reported
as (:ERROR TEXT) and one in EXPECTED as (:EXPECTED-ERROR TEXT), so
either counts as one failure and the assertions after it still run."
  (flet ((guard (form marker)
           `(handler-case ,form
              (error (e) (list ,marker (princ-to-string e))))))
    `(ok ,name ,(guard form :error) ,(guard expected :expected-error))))

(defun test-urgency-hint ()
  "The freedesktop urgency hint selects the level; an absent or
malformed hint is normal."
  (flet ((level (hints)
           (notification-urgency-level hints)))
    (ok-guarded "urgency 0 is low" (level '(("urgency" ("y" . 0)))) :low)
    (ok-guarded "urgency 1 is normal" (level '(("urgency" ("y" . 1)))) :normal)
    (ok-guarded "urgency 2 is critical" (level '(("urgency" ("y" . 2))))
                :critical)
    (ok-guarded "no hints is normal" (level nil) :normal)
    (ok-guarded "hints without urgency are normal"
                (level '(("category" ("s" . "email")))) :normal)
    (ok-guarded "an urgency past 2 is normal"
                (level '(("urgency" ("y" . 7)))) :normal)
    (ok-guarded "a string urgency is normal"
                (level '(("urgency" ("s" . "2")))) :normal)
    (ok-guarded "an urgency that is not a variant is normal"
                (level '(("urgency" 2))) :normal)
    (ok-guarded "hints that are not a list of entries are normal"
                (list (level '(:junk 5)) (level "junk")) '(:normal :normal))
    (ok-guarded "an urgency sent as another integer type is read"
                (level '(("urgency" ("i" . 2)))) :critical))
  (let* ((type (parse-dbus-signature "a{sv}"))
         (buffer (make-dbus-buffer)))
    (dbus-marshal buffer type '(("urgency" ("y" . 2)) ("category" ("s" . "im"))))
    (ok-guarded "a marshalled urgency hint reads back as critical"
                (notification-urgency-level
                  (dbus-unmarshal (coerce buffer
                                          '(simple-array (unsigned-byte 8) (*)))
                                  type 0))
                :critical))
  (test-reset)
  (flet ((notify-level (hints)
           (let ((id (first (nth-value
                              1 (notification-handle-notify
                                  (make-dbus-message
                                    :type +dbus-msg-call+
                                    :fields '((7 . ":1.9"))
                                    :body (list "app" 0 "" "s" "" nil hints -1))
                                  :fake)))))
             (getf (notification-find id) :level))))
    (ok-guarded "Notify keeps a critical hint"
                (notify-level '(("urgency" ("y" . 2)))) :critical)
    (ok-guarded "Notify keeps a low hint"
                (notify-level '(("urgency" ("y" . 0)))) :low)
    (ok-guarded "Notify with a malformed urgency is normal"
                (notify-level '(("urgency" ("s" . "high")))) :normal)
    (ok-guarded "Notify without hints is normal" (notify-level nil) :normal)))

(defun test-urgency-expiry ()
  "Each level's expiry, and the rule for a sender's expire_timeout."
  (let ((saved *config*))
    (unwind-protect
         (flet ((expires (level timeout)
                  (test-reset)
                  (let ((id (notification-notify "app" 0 "s" "" timeout 1000
                                                 level)))
                    (getf (notification-find id) :expires))))
           (setf *config* (default-config))
           (ok-guarded "a low notification asking for the default stays 3 seconds"
                       (expires :low -1) 4000)
           (ok-guarded "a normal notification asking for the default stays (:notifications :timeout-seconds)"
                       (expires :normal -1) 6000)
           (ok-guarded "a critical notification asking for the default never expires"
                       (expires :critical -1) nil)
           (ok-guarded "a low notification is shorter than a normal one"
                       (< (expires :low -1) (expires :normal -1)) t)
           (ok-guarded "a sender's expire_timeout sets a low notification's expiry"
                       (expires :low 500) 1500)
           (ok-guarded "a sender's expire_timeout sets a normal notification's expiry"
                       (expires :normal 500) 1500)
           (ok-guarded "a sender's expire_timeout never expires a critical notification"
                       (expires :critical 500) nil)
           (ok-guarded "expire_timeout 0 keeps a low notification"
                       (expires :low 0) nil)
           (ok-guarded "a notification opened without a level is normal"
                       (progn (test-reset)
                              (getf (notification-find
                                      (notification-notify "app" 0 "s" "" -1 0))
                                    :level))
                       :normal)
           (setf *config* (merge-plist *config*
                                       '(:notifications
                                         (:low (:timeout-seconds 1)
                                          :normal (:timeout-seconds 8)
                                          :critical (:timeout-seconds 30)))))
           (ok-guarded "(:notifications :low :timeout-seconds) sets the low default"
                       (expires :low -1) 2000)
           (ok-guarded "(:notifications :normal :timeout-seconds) overrides (:notifications :timeout-seconds)"
                       (expires :normal -1) 9000)
           (ok-guarded "(:notifications :critical :timeout-seconds) lets a critical notification expire"
                       (expires :critical -1) 31000)
           (ok-guarded "a sender's expire_timeout still never sets a critical expiry"
                       (expires :critical 500) 31000)
           (setf *config* (merge-plist *config*
                                       '(:notifications
                                         (:low (:timeout-seconds nil)))))
           (ok-guarded "a low :timeout-seconds of nil keeps it until dismissed"
                       (expires :low -1) nil))
      (setf *config* saved)
      (test-reset))))

(defun test-urgency-request ()
  "The level crosses to the window manager and reaches the message
window."
  (flet ((sent-urgency (level)
           (test-reset)
           (notification-notify "app" 0 "s" "" 0 0 level)
           (notifications-tick 0)
           (getf (test-show-request (car (last (test-wm-lines))))
                 :urgency :absent)))
    (ok-guarded "a low notification crosses as urgency 0" (sent-urgency :low) 0)
    (ok-guarded "a normal notification crosses as urgency 1"
                (sent-urgency :normal) 1)
    (ok-guarded "a critical notification crosses as urgency 2"
                (sent-urgency :critical) 2))
  (ok-guarded "a request with :urgency 2 parses"
              (notification-read-request "(:ID 1 :URGENCY 2)")
              '(:id 1 :urgency 2))
  (ok-guarded "an :urgency past 2 is refused"
              (notification-read-request "(:ID 1 :URGENCY 3)") nil)
  (ok-guarded "a string :urgency is refused"
              (notification-read-request "(:ID 1 :URGENCY \"2\")") nil)
  (let ((shown nil)
        (real (symbol-function 'show-message)))
    (setf (symbol-function 'show-message)
          (lambda (text &optional seconds color level)
            (declare (ignore text color))
            (push (list seconds level) shown)))
    (unwind-protect
         (progn
           (execute-command nil :notification-show
                            '("(:ID 1 :SUMMARY \"s\" :SECONDS NIL :URGENCY 2)"))
           (execute-command nil :notification-show
                            '("(:ID 2 :SUMMARY \"s\" :SECONDS 4 :URGENCY 0)"))
           (execute-command nil :notification-show
                            '("(:ID 3 :SUMMARY \"s\" :SECONDS 6)"))
           (ok "the message window shows each notification at its level"
               (reverse shown) '((nil :critical) (4 :low) (6 :normal))))
      (setf (symbol-function 'show-message) real)))
  (test-reset))

(defun test-urgency-style ()
  "Each level draws in its own elements, which fall back to the message
window's, with a border that widens as the level rises."
  (let ((saved *config*))
    (unwind-protect
         (progn
           (setf *config* (default-config))
           (clear-theme-cache)
           (ok-guarded "border widths widen from low to critical"
                       (mapcar #'notification-border-width
                               '(:low :normal :critical))
                       '(1 2 4))
           (ok-guarded "the cue table carries the level widths"
                       (mapcar (lambda (state) (state-cue state :width))
                               '(:notification-low :notification-normal
                                 :notification-critical))
                       '(1 2 4))
           (ok-guarded "the cue table stays consistent" (state-cue-conflicts) nil)
           (ok-guarded "no state pair is told apart by hue alone"
                       (hue-only-state-pairs) nil)
           (ok-guarded "an ordinary message draws in the message elements with a hairline"
                       (message-style nil)
                       '(:background :message-background :text :message-text
                         :border :message-border :border-width 1))
           (ok-guarded "a critical notification draws in its own elements"
                       (message-style :critical)
                       '(:background :notification-critical-background
                         :text :notification-critical-text
                         :border :notification-critical-border
                         :border-width 4))
           (dolist (level '(:low :normal :critical))
             (dolist (part '(:background :text :border))
               (ok-guarded (format nil "the ~(~A ~A~) follows the message window's by default"
                                   level part)
                           (theme-color (getf (message-style level) part))
                           (theme-color (getf (message-style nil) part)))))
           (setf *config* (merge-plist *config*
                                       '(:theme (:elements
                                                 (:message-border "#102030")))))
           (ok-guarded "each level's border follows a changed :message-border"
                       (mapcar #'theme-color
                               '(:notification-low-border
                                 :notification-normal-border
                                 :notification-critical-border))
                       '("#102030" "#102030" "#102030"))
           (setf *config* (merge-plist *config*
                                       '(:theme (:elements
                                                 (:notification-critical-border
                                                  "#ffffff")))))
           (ok-guarded "a level's own element overrides the fallback"
                       (mapcar #'theme-color
                               '(:notification-low-border
                                 :notification-normal-border
                                 :notification-critical-border))
                       '("#102030" "#102030" "#ffffff"))
           (setf *config* (merge-plist *config*
                                       '(:notifications
                                         (:low (:border-width 0)
                                          :normal (:border-width "x")
                                          :critical (:border-width 6)))))
           (ok-guarded "a configured border width replaces the default; one that is not a positive integer is ignored"
                       (mapcar #'notification-border-width
                               '(:low :normal :critical))
                       '(1 2 6))
           (setf *config* (merge-plist *config*
                                       '(:notifications
                                         (:critical (:border-width 100)))))
           (ok-guarded "a configured border width stops at 8 pixels"
                       (notification-border-width :critical) 8)
           (setf *config* (default-config))
           (ok-guarded "a wider border adds its extra width to the message height"
                       (- (message-height-for "a" 3) (message-height-for "a"))
                       6)
           (ok-guarded "a critical notification's text wraps inside its wider border"
                       (- (notification-text-width nil)
                          (notification-text-width :critical))
                       6))
      (setf *config* saved)
      (clear-theme-cache))))

(defun test-run-all ()
  (test-ids-and-markup)
  (test-id-range)
  (test-timeouts)
  (test-expiry-and-lines)
  (test-arrival-limits)
  (test-replace-after-close)
  (test-capabilities)
  (test-dispatch)
  (test-wire-framing)
  (test-arrival-order)
  (test-request-parsing)
  (test-request-value-types)
  (test-wrap)
  (test-no-expiry)
  (test-wm-commands)
  (test-urgency-hint)
  (test-urgency-expiry)
  (test-urgency-request)
  (test-urgency-style)
  (test-disabled)
  (test-bus))

(test-run-all)
(format t "~&=== ~A passed, ~A failed ===~%" *test-pass* *test-fail*)
(uiop:quit (if (zerop *test-fail*) 0 1))
