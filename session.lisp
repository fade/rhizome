;;; Session management for Rhizome: lock, idle lock, logout
;;;
;;; The locker is a configurable external program (swaylock by
;;; default — `sudo pacman -S swaylock`; hyprlock, waylock or any
;;; ext-session-lock-v1 client work too), configured under (:lock ...):
;;;
;;;   (rhizome:configure
;;;     '(:lock (:command "swaylock"                  ; the locker
;;;              :args ("--daemonize" "--effect-blur" "10x3")
;;;              :idle-seconds 600)))                  ; swayidle auto-lock
;;;
;;; Logout ends the river session and returns to the display
;;; manager's greeter via river_window_manager_v1.exit_session
;;; (protocol >= 4) — the compositor's own session-exit path:
;;; river disconnects all clients, sends the WM its finished event,
;;; and shuts down cleanly. Rivers bound below v4 fall back to
;;; SIGTERM, which river treats as a clean shutdown request.

(in-package #:rhizome)

(defparameter *idle-locker-process* nil
  "The running swayidle process, if idle locking is configured.")

(defun lock-command ()
  "The configured locker command line (program + args)."
  (let ((program (config-getf '(:lock) :command :default "swaylock"))
        (args (config-getf '(:lock) :args :default nil)))
    (if (listp program) program (list* program args))))

(defvar *lock-argument-providers* '()
  "Functions that add arguments to the locker. Each is called with the
locker command line (program and arguments, as from LOCK-COMMAND) and
returns a list of argument strings to append to it, or NIL. A module
adds its function here when it loads.")

(defun swaylock-command-p (lock-command-line)
  "True when the program of LOCK-COMMAND-LINE is swaylock, named alone
or by path."
  (let* ((program (princ-to-string (first lock-command-line)))
         (name (subseq program
                       (1+ (or (position #\/ program :from-end t) -1)))))
    (string= name "swaylock")))

(defun lock-extra-arguments (lock-command-line)
  "The arguments the functions in *LOCK-ARGUMENT-PROVIDERS* add to
LOCK-COMMAND-LINE, in list order. A provider that signals an error, or
returns anything but a list of strings, adds nothing and is logged."
  (loop for provider in *lock-argument-providers*
        append (handler-case
                   (let ((args (funcall provider lock-command-line)))
                     (if (and (listp args) (every #'stringp args))
                         (copy-list args)
                         (progn
                           (format t "~&; Rhizome: lock argument provider ~A returned ~S; ignored~%"
                                   provider args)
                           nil)))
                 (error (e)
                   (format t "~&; Rhizome: lock argument provider ~A failed: ~A~%"
                           provider e)
                   nil))))

(defun shell-quote (string)
  "STRING as one sh word: unchanged when it is not empty and holds only
ASCII letters, digits, and the characters -_./:,=+@%; otherwise wrapped
in single quotes, each single quote inside written as '\\''."
  (flet ((plain-p (c)
           (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
               (find c "-_./:,=+@%"))))
    (if (and (plusp (length string)) (every #'plain-p string))
        string
        (with-output-to-string (s)
          (write-char #\' s)
          (loop for c across string
                do (if (char= c #\')
                       (write-string "'\\''" s)
                       (write-char c s)))
          (write-char #\' s)))))

(defun lock-shell-command (lock-command-line &key daemonize arguments-file)
  "Return the sh command string that runs LOCK-COMMAND-LINE (program
and arguments, as from LOCK-COMMAND). The configured words are joined
with spaces as given, so a configured word may carry shell syntax.
DAEMONIZE true appends -f to a swaylock command whose arguments carry
neither -f nor --daemonize. The arguments LOCK-EXTRA-ARGUMENTS gives
follow, each quoted with SHELL-QUOTE. With ARGUMENTS-FILE, a file
UPDATE-LOCK-ARGUMENTS writes, the command instead sources that file
when it runs and passes the arguments it sets, so the locker gets the
arguments current at lock time."
  (let* ((args (rest lock-command-line))
         (words (append lock-command-line
                        (when (and daemonize
                                   (swaylock-command-p lock-command-line)
                                   (not (member "-f" args :test #'equal))
                                   (not (member "--daemonize" args
                                                :test #'equal)))
                          (list "-f")))))
    (if arguments-file
        (let ((file (shell-quote arguments-file)))
          (format nil "if [ -r ~A ]; then . ~A; fi; ~{~A~^ ~} \"$@\""
                  file file words))
        (format nil "~{~A~^ ~}"
                (append words
                        (mapcar #'shell-quote
                                (lock-extra-arguments lock-command-line)))))))

(defparameter *lock-arguments-path* nil
  "Native namestring of the lock arguments file, or NIL for the default
under XDG_RUNTIME_DIR (see LOCK-ARGUMENTS-PATH).")

(defvar *lock-arguments-file* nil
  "Native namestring of the lock arguments file the idle lock command
reads, set by ARM-LOCK-ARGUMENTS-FILE. While NIL, UPDATE-LOCK-ARGUMENTS
writes nothing.")

(defun lock-arguments-path ()
  "Native namestring of the lock arguments file: *LOCK-ARGUMENTS-PATH*,
else $XDG_RUNTIME_DIR/rhizome-lock-arguments-DISPLAY, where DISPLAY is
the last component of $WAYLAND_DISPLAY, or wayland-0 when that is
unset. NIL when neither *LOCK-ARGUMENTS-PATH* nor XDG_RUNTIME_DIR is
set."
  (or *lock-arguments-path*
      (let ((runtime (uiop:getenv "XDG_RUNTIME_DIR"))
            (display (uiop:getenv "WAYLAND_DISPLAY")))
        (when (plusp (length runtime))
          (format nil "~A/rhizome-lock-arguments-~A"
                  (string-right-trim "/" runtime)
                  (if (plusp (length display))
                      (subseq display
                              (1+ (or (position #\/ display :from-end t) -1)))
                      "wayland-0"))))))

(defun update-lock-arguments ()
  "Rewrite the lock arguments file *LOCK-ARGUMENTS-FILE* names with one
sh command: set -- and the arguments LOCK-EXTRA-ARGUMENTS gives for
LOCK-COMMAND, each quoted with SHELL-QUOTE. The file is written mode
0600 through a temporary file renamed over it. Return the path, or NIL
when no file is armed or the write fails; a failure is logged. A lock
argument provider calls this when the arguments it gives change."
  (let ((path *lock-arguments-file*))
    (when path
      (handler-case
          (let ((tmp (concatenate 'string path ".tmp")))
            (with-open-file (s (uiop:parse-native-namestring tmp)
                               :direction :output
                               :if-exists :supersede
                               :external-format :utf-8)
              (cffi:foreign-funcall "chmod" :string tmp
                                            :unsigned-int #o600 :int)
              (format s "set --~{ ~A~}~%"
                      (mapcar #'shell-quote
                              (lock-extra-arguments (lock-command)))))
            (unless (zerop (cffi:foreign-funcall "rename" :string tmp
                                                          :string path :int))
              (error "cannot rename ~A to ~A" tmp path))
            path)
        (error (e)
          (format t "~&; Rhizome: lock arguments file not written: ~A~%" e)
          nil)))))

(defun arm-lock-arguments-file ()
  "Set *LOCK-ARGUMENTS-FILE* to LOCK-ARGUMENTS-PATH and write it with
UPDATE-LOCK-ARGUMENTS. Return the path, or NIL, with no file armed,
when there is no path or the write fails."
  (setf *lock-arguments-file* (lock-arguments-path))
  (or (update-lock-arguments)
      (setf *lock-arguments-file* nil)))

(defun idle-timeout-seconds (value)
  "Return VALUE when it is a positive real number of seconds, else NIL.
NIL or 0 in an :idle timeout disables that timeout."
  (and (realp value) (plusp value) value))

(defun swayidle-lock-command (lock-command-line &optional arguments-file)
  "Return LOCK-COMMAND-LINE (program and arguments) as the shell
command string swayidle runs for the lock timeout: LOCK-SHELL-COMMAND
with ARGUMENTS-FILE and with DAEMONIZE true.
swayidle -w waits for the command to exit, so the locker must return
once the session is locked. A swaylock program whose arguments carry
neither -f nor --daemonize gets -f appended. Any other locker runs as
configured, and one that stays in the foreground blocks swayidle."
  (lock-shell-command lock-command-line
                      :daemonize t
                      :arguments-file arguments-file))

(defun idle-manager-arguments (lock-after dpms-after lock-command-line
                               &optional arguments-file)
  "Return the swayidle argument list for the :idle timeouts, or NIL when
neither timeout is enabled.
LOCK-AFTER is the seconds before LOCK-COMMAND-LINE (a list of program
and arguments, as from LOCK-COMMAND) runs; see SWAYIDLE-LOCK-COMMAND,
which ARGUMENTS-FILE passes to.
DPMS-AFTER is the seconds before the outputs are turned off with wlopm.
NIL or 0 disables either timeout on its own."
  (let ((lock (idle-timeout-seconds lock-after))
        (dpms (idle-timeout-seconds dpms-after)))
    (when (or lock dpms)
      (append (list "swayidle" "-w")
              (when lock
                (list "timeout" (princ-to-string lock)
                      (swayidle-lock-command lock-command-line
                                             arguments-file)))
              (when dpms
                (list "timeout" (princ-to-string dpms)
                      "wlopm --off *" "resume" "wlopm --on *"))))))

(defun lock-screen ()
  "Lock the session with the configured locker and the arguments the
lock argument providers add (see LOCK-SHELL-COMMAND). Nothing happens
until a locker is installed (sudo pacman -S swaylock)."
  (message "locking")
  (ignore-errors
    (launch-user-program
      (list "bash" "-c"
            (lock-shell-command (lock-command)))))
  t)

(defun start-idle-locker ()
  "Spawn swayidle to lock the session after (:lock :idle-seconds)
of inactivity. Called at WM startup; config changes need a restart."
  (let ((secs (config-getf '(:lock) :idle-seconds :default 0)))
    (when (and (plusp secs)
               (null *idle-locker-process*))
      (setf *idle-locker-process*
            (ignore-errors
              (launch-user-program
                (list "swayidle" "-w"
                      "timeout" (format nil "~A" secs)
                      (lock-shell-command
                       (lock-command)
                       :arguments-file *lock-arguments-file*)))))
      (format t "~&; Rhizome: idle locker armed (~As)~%" secs))))

(defparameter *logout-armed-at* 0
  "Universal time logout was last armed (logout-confirm).")

(defun logout-method ()
  "The logout mechanism available on this compositor:
:exit-session (river_window_manager_v1 v4+) or :sigterm."
  (if (and *wm-proxy* (>= *wm-proxy-version* 4))
      :exit-session
      :sigterm))

(defun logout-session ()
  "End the river session: the display manager's greeter returns.
exit_session is the protocol's own way out (the XML: 'window
managers should only make this request if the user explicitly asks
to exit the Wayland session' — which is exactly what the
logout-confirm double-press guards). Pre-v4 rivers get SIGTERM,
river's clean shutdown signal; the WM exits on the finished event
either way."
  (message "logging out")
  (case (logout-method)
    (:exit-session
     (rwm:river-window-manager-v1.exit-session *wm-proxy*)
     t)
    (t
     (if (uiop:launch-program (list "pkill" "-TERM" "-x" "river"))
         t
         (progn (message "cannot find a way to log out") nil)))))

(defun logout-confirm ()
  "Log out only on a second press within 3 seconds."
  (let ((now (get-universal-time)))
    (if (> *logout-armed-at* (- now 3))
        (progn
          (setf *logout-armed-at* 0)
          (logout-session))
        (progn
          (setf *logout-armed-at* now)
          (message "Press again to log out")))))

;;; --- Detach (WM hot-swap) ---

(defvar *detach-pending* nil
  "A detach was requested; river's finished event completes it.")

(defvar *bar-handover-p* nil
  "A detach is leaving the bar process running for the successor WM
to adopt (see start-bar / #9). The shutdown path checks this instead
of *detach-pending*, which :finished clears before the loop exits.")

(defun detach-wm ()
  "Stop managing this river session WITHOUT ending it: send
river_window_manager_v1.stop, and when river answers finished,
destroy the manager and exit — river's WM hot-swap. Another
window manager (a fresh rhizome build, anything speaking
river-window-management-v1) can then bind the global and take
over live. The bar keeps running for the successor WM to adopt
(start-bar), WM-owned surfaces close, and every
identified window's placement is remembered first — no :closed
events ever arrive after a detach."
  (message "detaching: another WM may take over")
  ;; Serialize the whole session for the successor: placements,
  ;; frame trees, workspaces, focus — BEFORE windows stop existing
  (handler-case (write-takeover-state)
    (error (e)
      (format t "~&; Rhizome: takeover state write failed: ~A~%" e)))
  ;; Remember placements while the windows still exist
  (dolist (win (all-windows))
    (handler-case (remember-window-state win)
      (error () nil)))
  ;; Close in-process layer surfaces (message window, prompts,
  ;; launcher) — the compositor cleans up the rest on disconnect
  (handler-case (message-hide) (error () nil))
  (handler-case (prompt-close) (error () nil))
  (handler-case (hide-launcher) (error () nil))
  ;; Leave the bar RUNNING: the successor WM adopts it (start-bar)
  ;; — a fresh SBCL cold-start is the 40-second black strip (#9).
  ;; The supervisor dies with this process, so nothing restarts or
  ;; double-starts the bar in the gap either way.
  (setf *bar-handover-p* t)
  ;; Tell river we no longer want events; :finished completes this
  (when *wm-proxy*
    (setf *detach-pending* t)
    (rwm:river-window-manager-v1.stop *wm-proxy*)
    (format t "~&; Rhizome: detach requested; waiting for finished~%"))
  t)
