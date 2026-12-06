;;; Transient on-screen messages for Rhizome
;;;
;;; The StumpWM message-window equivalent: show text briefly on
;;; screen, auto-hide after a timeout. Expiry is drained by the WM's
;;; main poll loop — no threads, no timers.

(in-package #:rhizome)

(defparameter *message-state* nil
  "Surface state hash for the visible message.")
(defparameter *message-expiry* 0
  "Universal time when the current message hides, or NIL for a message
that stays until it is hidden or replaced.")
(defparameter *message-width* 700)
(defparameter *message-height* 22)
(defparameter *last-message* nil
  "The most recently shown message text (lastmsg, copy-last-message).")

(defun message-lines (text)
  "TEXT split into its display lines."
  (cl-ppcre:split "\\n" text))

(defun message-line-height ()
  "Row height for one message line: the font's line height plus a
4px gap (was a fixed 20 for the 8x16 bitmap font)."
  (+ 4 (font-line-height)))

(defun message-height-for (text &optional (inset 0))
  "Surface height needed to display TEXT (all of its lines), with INSET
extra pixels above and below for a border wider than the hairline."
  (+ (* 2 inset)
     (max 22 (+ 4 (* (length (message-lines text))
                     (message-line-height))))))

(defvar *message-serial* 0
  "Number of messages shown so far; show-message increments it.")

(defvar *message-color* nil
  "Text colour of the visible message as a \"#rrggbb\" string, or NIL
for the bar's :accent.")

(defvar *message-level* nil
  "Urgency level of the visible message: :low, :normal, or :critical
for a desktop notification, NIL for any other message.")

(defun message-style (level)
  "How the message window draws a message at LEVEL, as a plist:
:background, :text, and :border name theme elements, and :border-width
is in pixels. LEVEL :low, :normal, or :critical takes that level's
notification elements and NOTIFICATION-BORDER-WIDTH; NIL takes the
message elements and a 1-pixel border."
  (flet ((style (background text border width)
           (list :background background :text text :border border
                 :border-width width)))
    (ecase level
      ((nil) (style :message-background :message-text :message-border 1))
      (:low (style :notification-low-background :notification-low-text
                   :notification-low-border
                   (notification-border-width :low)))
      (:normal (style :notification-normal-background
                      :notification-normal-text :notification-normal-border
                      (notification-border-width :normal)))
      (:critical (style :notification-critical-background
                        :notification-critical-text
                        :notification-critical-border
                        (notification-border-width :critical))))))

(defun message-inset (level)
  "Pixels the border at LEVEL (see MESSAGE-STYLE) adds beyond the
1-pixel hairline on each side of the message window."
  (max 0 (1- (getf (message-style level) :border-width))))

(defun show-message (text &optional (seconds 3) color level)
  "Show TEXT on screen for SECONDS (default 3; NIL keeps it until it is
hidden or replaced), drawn in COLOR (a
\"#rrggbb\" string; NIL for the bar's :accent). LEVEL is a desktop
notification's urgency level, :low, :normal, or :critical, and selects
its colours and border width (see MESSAGE-STYLE); NIL draws an
ordinary message. If a message is already showing, replace it.
Newlines start new lines."
  (incf *message-serial*)
  (setf *last-message* text
        *message-color* color
        *message-level* level)
  (unless (and *compositor* *shm* *layer-shell*)
    (format t "~&; Rhizome: ~A~%" text)
    (return-from show-message))
  (setf *message-expiry* (and seconds (+ (get-universal-time) seconds)))
  (let ((height (message-height-for text (message-inset level))))
    (if *message-state*
        (if (and (gethash :shm-ptr *message-state*)
                 (= height *message-height*))
            (message-render text)
            ;; Not configured yet, or a different height: keep the one
            ;; surface, drop any buffer and resize; the configure that
            ;; follows creates the buffer at the new size and renders
            ;; :text
            (progn
              (setf *message-height* height
                    (gethash :text *message-state*) text)
              (bar-destroy-shm *message-state*)
              (rwm:zwlr-layer-surface-v1.set-size
                (gethash :layer-surface *message-state*)
                *message-width* height)
              (wl:wl-surface.commit (gethash :surface *message-state*))))
        (let ((state (make-hash-table)))
          (setf *message-state* state
                *message-height* height)
          ;; The render helpers expect the global wl_shm in the state hash
          (setf (gethash :shm state) *shm*)
          (let ((surface (wl:wl-compositor.create-surface *compositor*)))
            (setf (gethash :surface state) surface)
            (let ((layer-surface
                    (rwm:zwlr-layer-shell-v1.get-layer-surface
                      *layer-shell* surface nil :top "rhizome-message")))
              (setf (gethash :layer-surface state) layer-surface)
              (push (lambda (event-name &rest args)
                      (case event-name
                        (:configure
                         (destructuring-bind (serial width height) args
                           (message-configure-handler
                             state layer-surface serial width height)))
                        (:closed
                         (bar-destroy-shm state)
                         (when (eq *message-state* state)
                           (setf *message-state* nil)))))
                    (wl:wl-proxy-hooks layer-surface))
              (rwm:zwlr-layer-surface-v1.set-anchor layer-surface nil)
              (rwm:zwlr-layer-surface-v1.set-size layer-surface
                *message-width* height)
              (rwm:zwlr-layer-surface-v1.set-keyboard-interactivity
                layer-surface :none)
              (rwm:zwlr-layer-surface-v1.set-margin layer-surface 60 0 0 0)
              ;; Store the text for the first render (configure will
              ;; create the buffer)
              (setf (gethash :text state) text)
              (wl:wl-surface.commit surface)))))))

(defun message-render (text)
  "Render TEXT into the message surface, one line per newline, in the
style MESSAGE-STYLE gives *MESSAGE-LEVEL*."
  (let ((state *message-state*))
    (when state
      (let ((ptr (gethash :shm-ptr state)))
        (when (and ptr (not (cffi:null-pointer-p ptr)))
          (let* ((width (gethash :width state))
                 (height (gethash :height state))
                 (style (message-style *message-level*))
                 (inset (message-inset *message-level*)))
            (multiple-value-bind (br bg bb)
                (theme-rgb (getf style :background))
              (rhizome-rounded-clear ptr width height br bg bb
                                     :border (getf style :border)
                                     :border-width (getf style :border-width)))
            (multiple-value-bind (ar ag ab) (theme-rgb (getf style :text))
              (loop for line in (message-lines text)
                    for i from 0
                    do (bar-draw-text ptr width height line
                                      (+ 8 inset)
                                      (+ 2 inset (* i (message-line-height)))
                                      ar ag ab)))
            (wl:wl-surface.attach (gethash :surface state)
                                  (gethash :wl-buffer state) 0 0)
            (wl:wl-surface.damage (gethash :surface state) 0 0 width height)
            (wl:wl-surface.commit (gethash :surface state))))))))

(defun message-configure-handler (state layer-surface serial width height)
  "Acknowledge the layer surface configure and render the pending text."
  (declare (ignore width height))
  (setf (gethash :width state) *message-width*
        (gethash :height state) *message-height*)
  (rwm:zwlr-layer-surface-v1.ack-configure layer-surface serial)
  (bar-ensure-shm state)
  (message-render (gethash :text state "")))

(defun message-hide ()
  "Hide the on-screen message."
  (let ((state *message-state*))
    (setf *message-state* nil
          *message-expiry* 0)
    (when state
      (handler-case
          (progn
            (when (gethash :layer-surface state)
              (rwm:zwlr-layer-surface-v1.destroy
                (gethash :layer-surface state)))
            (when (gethash :surface state)
              (wl:wl-surface.destroy (gethash :surface state)))
            (bar-destroy-shm state))
        (error (e)
          (format t "~&; Rhizome: error hiding message: ~A~%" e))))))

(defun message-drain ()
  "Hide the message when its expiry passes. Called from the main loop."
  (when (and *message-state*
             *message-expiry*
             (>= (get-universal-time) *message-expiry*))
    (message-hide)))

(defun message (format-string &rest args)
  "Show a formatted message on screen (like StumpWM's message)."
  (show-message (apply #'format nil format-string args)))

(defun show-command-reply (reply serial &optional (seconds 3))
  "Show REPLY for SECONDS unless it is empty or a message has been shown
since *message-serial* was SERIAL; a command's own message stays on
screen. Return REPLY."
  (when (and (stringp reply)
             (plusp (length reply))
             (= serial *message-serial*))
    (show-message reply seconds))
  reply)

(defun lastmsg ()
  "Redisplay the most recent message (StumpWM's C-t m)."
  (if *last-message*
      (show-message *last-message*)
      (message "no previous message")))

(defun time-message ()
  "Show the current date and time (StumpWM's C-t a)."
  (multiple-value-bind (sec min hour day month year dow)
      (decode-universal-time (get-universal-time))
    (declare (ignore sec year))
    (let ((days #("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
          (months #("Jan" "Feb" "Mar" "Apr" "May" "Jun"
                    "Jul" "Aug" "Sep" "Oct" "Nov" "Dec")))
      (message "~A ~A ~2,'0D  ~2,'0D:~2,'0D"
               (aref days (mod dow 7))
               (aref months (1- month))
               day hour min))))

(defun rhizome-rounded-clear (ptr width height r g b
                              &key (border :prompt-border) (border-width 1))
  "The shared surface treatment for message window and prompts:
rounded corners with a BORDER-WIDTH pixel border in the colour of the
theme element BORDER, routed through paint-rounded-surface
(surface.lisp)."
  (multiple-value-bind (ar ag ab) (theme-rgb border)
    (paint-rounded-surface ptr width height r g b
                           :alpha (bar-surface-alpha)
                           :radius (config-getf '(:bar) :corner-radius
                                     :default 8)
                           :border-r ar :border-g ag :border-b ab
                           :border-width border-width)))
