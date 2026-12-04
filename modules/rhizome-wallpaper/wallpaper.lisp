;;; rhizome-wallpaper: the wallpaper module.
;;;
;;; Paints a background image on every output with one swaybg process
;;; per output, and picks again on the wallpaper command (alias
;;; backgrounds). Loaded with (rhizome:load-module "rhizome-wallpaper");
;;; nothing is painted unless the module is loaded and
;;; (:wallpaper (:enabled t)) holds, which is the default. With
;;; :enabled nil, the next pick or output change stops the module's
;;; painters.
;;;
;;; Config:
;;;   (:wallpaper (:directories ("~/Pictures/Wallpapers/")
;;;                :selection :random      ; or :sequential
;;;                :per-output t           ; nil: one image everywhere
;;;                :mode :fill             ; :fit :stretch :center :tile
;;;                :enabled t))
;;;
;;; A directory may start with "~/", "$HOME/", or "${HOME}/"; a
;;; trailing "*" adds every subdirectory below it.
;;;
;;; Only painters this module started are ever stopped. A re-pick
;;; starts the new painter first and stops the old one
;;; *wallpaper-handover-delay* seconds later. Another painter, such as
;;; variety's swaybg, is left alone.
;;;
;;; The painter record, $XDG_RUNTIME_DIR/rhizome-wallpaper-painters-DISPLAY
;;; (DISPLAY is $WAYLAND_DISPLAY, default wayland-0), lists each painter
;;; by output, pid, image, and argv. A rhizome process started later in
;;; the same session (a handover successor or a restart) stops the
;;; painters the record lists once it paints, or once the output is
;;; gone. A recorded pid is signalled only while /proc/PID/cmdline still
;;; equals the recorded argv; any other entry is dropped unsignalled.
;;;
;;; With swaylock as the locker, the lock screen shows the image each
;;; output's painter shows: the module adds -i OUTPUT:FILE per painted
;;; output to the lock command (see wallpaper-lock-arguments). Other
;;; lockers get no extra arguments.

(in-package #:rhizome)

(defvar *wallpaper-painters* (make-hash-table :test #'equal)
  "Connector name -> plist (:process HANDLE :pid PID :file FILE :argv
ARGV) for the swaybg process this process started for that output.")

(defvar *wallpaper-cursor* 0
  "Index of the next image for :sequential selection.")

(defvar *wallpaper-random-state* (make-random-state t)
  "Random state for :random selection.")

(defparameter *wallpaper-program* "swaybg"
  "The painter program.")

(defparameter *wallpaper-image-types* '("jpg" "jpeg" "png" "webp" "bmp")
  "Image file types, matched without regard to case.")

(defparameter *wallpaper-modes*
  '((:fill . "fill") (:fit . "fit") (:stretch . "stretch")
    (:center . "center") (:centre . "center") (:tile . "tile"))
  "Mode keyword -> swaybg -m argument.")

(defparameter *wallpaper-handover-delay* 1
  "Seconds between starting a new painter and stopping the one it
replaces. 0 stops the old painter at once, on the calling thread.")

(defun wallpaper-launch-process (argv)
  "Start ARGV without waiting and return its process-info."
  (launch-user-program argv :output nil :error-output nil))

(defun wallpaper-kill-process (process)
  "Terminate PROCESS and reap it. Errors are ignored: the process may
already have exited."
  (ignore-errors (uiop:terminate-process process))
  (ignore-errors (uiop:wait-process process)))

(defvar *wallpaper-launcher* 'wallpaper-launch-process
  "Function of an argv list that starts a painter and returns a
process handle.")

(defvar *wallpaper-killer* 'wallpaper-kill-process
  "Function of a process handle from *wallpaper-launcher* that stops
it.")

(defun wallpaper-process-pid (process)
  "The pid of PROCESS, a process-info, or NIL."
  (ignore-errors (uiop:process-info-pid process)))

(defun wallpaper-read-cmdline (pid)
  "The argv of process PID, read from /proc/PID/cmdline, as a list of
strings. NIL when PID does not exist, has an empty cmdline (a zombie
or kernel thread), or cannot be read."
  (ignore-errors
   (let* ((nul (string (code-char 0)))
          (text (uiop:read-file-string
                 (format nil "/proc/~D/cmdline" pid)
                 :external-format '(:utf-8 :replacement #\?)))
          (parts (uiop:split-string text :separator nul)))
     (when (plusp (length text))
       (if (string= "" (car (last parts)))
           (butlast parts)
           parts)))))

(defun wallpaper-signal-term (pid)
  "Send SIGTERM to process PID."
  (sb-unix:unix-kill pid sb-unix:sigterm))

(defvar *wallpaper-pid-function* 'wallpaper-process-pid
  "Function of a process handle from *wallpaper-launcher* that returns
its pid, or NIL.")

(defvar *wallpaper-cmdline-reader* 'wallpaper-read-cmdline
  "Function of a pid that returns that process's argv as a list of
strings, or NIL when no such process runs.")

(defvar *wallpaper-terminator* 'wallpaper-signal-term
  "Function of a pid that stops a recorded painter this process did
not start.")

(defparameter *wallpaper-record-path* nil
  "Native namestring of the painter record, or NIL for the default
under XDG_RUNTIME_DIR (see wallpaper-record-path).")

(defvar *wallpaper-inherited* :unread
  "Record entries for painters an earlier rhizome process started that
still run and are not yet stopped, or :unread before the record is
read. Each entry is a plist (:output NAME :pid PID :file FILE :argv
ARGV).")

;;; --- Configuration ---

(defun wallpaper-setting (key default)
  "The (:wallpaper KEY) setting, or DEFAULT."
  (config-getf '(:wallpaper) key :default default))

(defun wallpaper-enabled-p ()
  "True when (:wallpaper :enabled) is true; the default is T."
  (and (wallpaper-setting :enabled t) t))

(defun wallpaper-home ()
  "The home directory, as a namestring with a trailing slash."
  (namestring
   (uiop:ensure-directory-pathname
    (or (uiop:getenv "HOME") (user-homedir-pathname)))))

;;; --- Finding images ---

(defun wallpaper-expand-spec (spec &key (home (wallpaper-home)))
  "Return the directory SPEC names, as a pathname, and a second value
true when SPEC ends in \"*\", which asks for every subdirectory too. A
leading \"~/\", \"$HOME/\", or \"${HOME}/\" stands for HOME."
  (let* ((text (string-trim " " spec))
         (recursive (and (plusp (length text))
                         (char= (char text (1- (length text))) #\*)))
         (text (if recursive (subseq text 0 (1- (length text))) text))
         (home (namestring (uiop:ensure-directory-pathname home))))
    (if (member text '("~" "$HOME" "${HOME}") :test #'string=)
        (setf text home)
        (loop for prefix in '("~/" "$HOME/" "${HOME}/")
              when (and (>= (length text) (length prefix))
                        (string= prefix text :end2 (length prefix)))
                do (setf text (concatenate 'string home
                                           (subseq text (length prefix))))
                   (return)))
    (values (uiop:ensure-directory-pathname
             (uiop:parse-native-namestring text))
            recursive)))

(defun wallpaper-spec-directories (spec &key (home (wallpaper-home)))
  "The existing directories SPEC names: its directory, and with a
trailing \"*\" every directory below it."
  (multiple-value-bind (dir recursive) (wallpaper-expand-spec spec :home home)
    (cond ((not (uiop:directory-exists-p dir)) '())
          (recursive
           (let ((found '()))
             (uiop:collect-sub*directories dir t t
                                           (lambda (d) (push d found)))
             (nreverse found)))
          (t (list dir)))))

(defun wallpaper-image-p (file)
  "True when FILE's type is one of *wallpaper-image-types*."
  (let ((type (pathname-type file)))
    (and (stringp type)
         (member type *wallpaper-image-types* :test #'string-equal)
         t)))

(defun wallpaper-find-images (specs &key (home (wallpaper-home)))
  "The image files in the directories SPECS name, as native
namestrings, sorted and without duplicates. Runs in O(n log n) time
in the number of files found."
  (let ((files '()))
    (dolist (spec specs)
      (dolist (dir (wallpaper-spec-directories spec :home home))
        (dolist (file (uiop:directory-files dir))
          (when (wallpaper-image-p file)
            (push (uiop:native-namestring file) files)))))
    (loop for (file . rest) on (sort files #'string<)
          unless (and rest (string= file (first rest)))
            collect file)))

;;; --- Choosing images ---

(defun wallpaper-shuffle (list)
  "A shuffled copy of LIST."
  (let ((vector (coerce list 'vector)))
    (loop for i from (1- (length vector)) downto 1
          do (rotatef (aref vector i)
                      (aref vector (random (1+ i) *wallpaper-random-state*))))
    (coerce vector 'list)))

(defun wallpaper-assign (names images &key (selection :random) (per-output t))
  "Return an alist (NAME . FILE) giving each output in NAMES an image
from IMAGES. PER-OUTPUT true gives each output its own image, distinct
while IMAGES has enough; NIL gives every output the same one.
SELECTION :random picks at random; :sequential takes IMAGES in order
from *wallpaper-cursor*, wrapping, and advances the cursor. NIL when
NAMES or IMAGES is empty."
  (when (and names images)
    (let* ((count (length images))
           (wanted (if per-output (length names) 1))
           (picks
             (if (eq selection :sequential)
                 (prog1 (loop for i below wanted
                              collect (nth (mod (+ *wallpaper-cursor* i) count)
                                           images))
                   (setf *wallpaper-cursor*
                         (mod (+ *wallpaper-cursor* wanted) count)))
                 (let ((shuffled (wallpaper-shuffle images)))
                   (loop for i below wanted
                         collect (nth (mod i count) shuffled))))))
      (if per-output
          (mapcar #'cons names picks)
          (mapcar (lambda (name) (cons name (first picks))) names)))))

;;; --- Painting ---

(defun wallpaper-output-names ()
  "Connector names of the enabled heads, sorted."
  (mapcar (lambda (state) (getf state :name))
          (remove-if-not (lambda (state) (getf state :enabled))
                         (display-heads))))

(defun wallpaper-mode-argument (mode)
  "The swaybg -m argument for MODE; \"fill\" for an unknown MODE."
  (or (cdr (assoc mode *wallpaper-modes*)) "fill"))

(defun wallpaper-command-line (name file mode)
  "The painter argv that paints FILE on the output NAME in MODE."
  (list *wallpaper-program* "-o" name "-i" file
        "-m" (wallpaper-mode-argument mode)))

(defun wallpaper-after-delay (stop)
  "Call STOP, a function of no arguments, after
*wallpaper-handover-delay* seconds on a separate thread, or at once
when the delay is 0. An error STOP signals is logged."
  (let ((delay *wallpaper-handover-delay*))
    (flet ((run ()
             (handler-case (funcall stop)
               (error (e)
                 (format t "~&; Rhizome: wallpaper: stopping a painter failed: ~A~%"
                         e)))))
      (if (and (realp delay) (plusp delay))
          (bt:make-thread (lambda () (sleep delay) (run))
                          :name "rhizome wallpaper handover")
          (run)))))

(defun wallpaper-retire (process)
  "Stop PROCESS, a painter this process started, after
*wallpaper-handover-delay* seconds on a separate thread, or at once
when the delay is 0."
  (let ((killer *wallpaper-killer*))
    (wallpaper-after-delay (lambda () (funcall killer process)))
    process))

(defun wallpaper-record-path ()
  "Native namestring of the painter record: *wallpaper-record-path*,
else $XDG_RUNTIME_DIR/rhizome-wallpaper-painters-DISPLAY, where
DISPLAY is the last component of $WAYLAND_DISPLAY, or wayland-0 when
that is unset. NIL when neither *wallpaper-record-path* nor
XDG_RUNTIME_DIR is set: no record is read or written."
  (or *wallpaper-record-path*
      (let ((runtime (uiop:getenv "XDG_RUNTIME_DIR"))
            (display (uiop:getenv "WAYLAND_DISPLAY")))
        (when (plusp (length runtime))
          (format nil "~A/rhizome-wallpaper-painters-~A"
                  (string-right-trim "/" runtime)
                  (if (plusp (length display))
                      (subseq display
                              (1+ (or (position #\/ display :from-end t) -1)))
                      "wayland-0"))))))

(defun wallpaper-record-entry-p (entry)
  "True when ENTRY is a plist with a string :output, a positive integer
:pid, and a non-empty list of strings as :argv."
  (ignore-errors
   (let ((argv (getf entry :argv)))
     (and (stringp (getf entry :output))
          (typep (getf entry :pid) '(integer 1))
          (consp argv)
          (every #'stringp argv)
          t))))

(defun wallpaper-read-record ()
  "The well-formed entries of the painter record, a file holding
(:painters (ENTRY ...)). NIL when there is no record path or no
record; an unreadable record is logged and reads as NIL."
  (let ((path (wallpaper-record-path)))
    (when path
      (handler-case
          (with-open-file (s (uiop:parse-native-namestring path)
                             :if-does-not-exist nil
                             :external-format :utf-8)
            (when s
              (let ((form (with-standard-io-syntax
                            (let ((*read-eval* nil))
                              (read s nil nil)))))
                (and (listp form)
                     (remove-if-not #'wallpaper-record-entry-p
                                    (getf form :painters))))))
        (error (e)
          (format t "~&; Rhizome: wallpaper: painter record unreadable: ~A~%"
                  e)
          nil)))))

(defun wallpaper-painter-running-p (entry
                                    &optional (reader *wallpaper-cmdline-reader*))
  "True when the process with ENTRY's pid runs exactly ENTRY's argv, as
READER reports it. False for a dead pid and for a pid the kernel has
reused for another program."
  (equal (ignore-errors (funcall reader (getf entry :pid)))
         (getf entry :argv)))

(defun wallpaper-inherited ()
  "The painters an earlier rhizome process recorded that still run and
are not yet stopped. The first call reads the record; an entry whose
pid no longer runs its recorded argv is dropped and never signalled."
  (when (eq *wallpaper-inherited* :unread)
    (let ((own (loop for painter being the hash-values of *wallpaper-painters*
                     collect (getf painter :pid))))
      (setf *wallpaper-inherited*
            (remove-duplicates
             (remove-if (lambda (entry)
                          (or (member (getf entry :pid) own)
                              (not (wallpaper-painter-running-p entry))))
                        (wallpaper-read-record))
             :key (lambda (entry) (getf entry :pid))))))
  *wallpaper-inherited*)

(defun wallpaper-record-entries ()
  "Record entries for the painters this process started that have a
pid, and for the inherited painters not yet stopped, sorted by output."
  (sort (append (loop for name being the hash-keys of *wallpaper-painters*
                        using (hash-value painter)
                      when (getf painter :pid)
                        collect (list :output name
                                      :pid (getf painter :pid)
                                      :file (getf painter :file)
                                      :argv (getf painter :argv)))
                (copy-list (wallpaper-inherited)))
        #'string< :key (lambda (entry) (getf entry :output))))

(defun wallpaper-write-record ()
  "Replace the painter record with (:painters ENTRIES), ENTRIES from
wallpaper-record-entries, through a mode 0600 temporary file renamed
over it. Does nothing without a record path; a failure is logged."
  (let ((path (wallpaper-record-path)))
    (when path
      (handler-case
          (let ((entries (wallpaper-record-entries))
                (tmp (concatenate 'string path ".tmp")))
            (with-open-file (s (uiop:parse-native-namestring tmp)
                               :direction :output
                               :if-exists :supersede
                               :external-format :utf-8)
              (cffi:foreign-funcall "chmod" :string tmp
                                            :unsigned-int #o600 :int)
              (with-standard-io-syntax
                (write (list :painters entries) :stream s :readably t))
              (terpri s))
            (unless (zerop (cffi:foreign-funcall "rename" :string tmp
                                                          :string path :int))
              (error "cannot rename ~A to ~A" tmp path)))
        (error (e)
          (format t "~&; Rhizome: wallpaper: painter record not written: ~A~%"
                  e))))))

(defun wallpaper-retire-inherited (entry)
  "Stop ENTRY, a painter an earlier rhizome process recorded, after
*wallpaper-handover-delay* seconds: SIGTERM to its pid, sent only
while its cmdline still equals the recorded argv. ENTRY leaves the
inherited painters at once."
  (setf *wallpaper-inherited* (remove entry (wallpaper-inherited)))
  (format t "~&; Rhizome: wallpaper ~A: stopping painter ~D left by an earlier rhizome~%"
          (getf entry :output) (getf entry :pid))
  (let ((reader *wallpaper-cmdline-reader*)
        (terminator *wallpaper-terminator*))
    (wallpaper-after-delay
     (lambda ()
       (when (wallpaper-painter-running-p entry reader)
         (funcall terminator (getf entry :pid)))))
    entry))

(defun wallpaper-retire-inherited-if (predicate)
  "Stop each inherited painter whose output name satisfies PREDICATE.
Return true when any was stopped."
  (let ((doomed (remove-if-not (lambda (entry)
                                 (funcall predicate (getf entry :output)))
                               (wallpaper-inherited))))
    (dolist (entry doomed)
      (wallpaper-retire-inherited entry))
    (and doomed t)))

(defun wallpaper-lock-arguments (lock-command-line)
  "The swaylock arguments that show each output's current wallpaper:
-i OUTPUT:FILE for every output with a painter this process started,
sorted by output. NIL unless LOCK-COMMAND-LINE runs swaylock. A lock
argument provider (see *LOCK-ARGUMENT-PROVIDERS*)."
  (when (swaylock-command-p lock-command-line)
    (loop for (name . file)
            in (sort (loop for name being the hash-keys of *wallpaper-painters*
                             using (hash-value painter)
                           when (stringp (getf painter :file))
                             collect (cons name (getf painter :file)))
                     #'string< :key #'car)
          collect "-i"
          collect (format nil "~A:~A" name file))))

(defun wallpaper-paint-output (name file mode)
  "Start a painter for FILE on the output NAME, then retire the painter
this process started there before and any painter an earlier rhizome
process recorded there, and rewrite the painter record and the lock
arguments (see UPDATE-LOCK-ARGUMENTS). Return FILE,
or NIL when the painter fails to start, which leaves the old painters
running."
  (wallpaper-inherited)
  (handler-case
      (let* ((argv (wallpaper-command-line name file mode))
             (process (funcall *wallpaper-launcher* argv))
             (old (gethash name *wallpaper-painters*)))
        (setf (gethash name *wallpaper-painters*)
              (list :process process
                    :pid (ignore-errors
                          (funcall *wallpaper-pid-function* process))
                    :file file
                    :argv argv))
        (format t "~&; Rhizome: wallpaper ~A: ~A~%" name file)
        (when old
          (wallpaper-retire (getf old :process)))
        (wallpaper-retire-inherited-if
         (lambda (output) (string= output name)))
        (wallpaper-write-record)
        (update-lock-arguments)
        file)
    (error (e)
      (format t "~&; Rhizome: wallpaper ~A: painter failed to start: ~A~%"
              name e)
      nil)))

(defun wallpaper-forget-output (name)
  "Retire the painters for the output NAME, the one this process
started and any an earlier rhizome process recorded, and rewrite the
painter record and the lock arguments."
  (let ((old (gethash name *wallpaper-painters*)))
    (remhash name *wallpaper-painters*)
    (when old
      (wallpaper-retire (getf old :process)))
    (wallpaper-retire-inherited-if (lambda (output) (string= output name)))
    (wallpaper-write-record)
    (update-lock-arguments)))

(defun wallpaper-stop ()
  "Retire every painter this process started and every painter an
earlier rhizome process recorded."
  (dolist (name (remove-duplicates
                 (append (loop for name being the hash-keys of *wallpaper-painters*
                               collect name)
                         (mapcar (lambda (entry) (getf entry :output))
                                 (wallpaper-inherited)))
                 :test #'string=))
    (wallpaper-forget-output name)))

(defun wallpaper-repaint (&optional (names (wallpaper-output-names)))
  "Pick images for the outputs NAMES and paint them. Return the
alist (NAME . FILE) painted, or :disabled, :no-outputs, or :no-images.
When disabled, retire every painter this module started and return
:disabled."
  (cond ((not (wallpaper-enabled-p)) (wallpaper-stop) :disabled)
        ((null names) :no-outputs)
        (t
         (let* ((specs (wallpaper-setting :directories
                                          '("~/Pictures/Wallpapers/")))
                (images (wallpaper-find-images specs)))
           (if (null images)
               (progn
                 (format t "~&; Rhizome: wallpaper: no images in ~{~A~^, ~}~%"
                         specs)
                 :no-images)
               (let ((mode (wallpaper-setting :mode :fill)))
                 (loop for (name . file)
                         in (wallpaper-assign
                             names images
                             :selection (wallpaper-setting :selection :random)
                             :per-output (wallpaper-setting :per-output t))
                       when (wallpaper-paint-output name file mode)
                         collect (cons name file))))))))

(defun wallpaper-sync ()
  "Match the painters to the enabled outputs: retire the painter of an
output that is gone and paint each output that has none. Once any
output is known, a painter an earlier rhizome process recorded for an
output that is gone is retired too. With per-output NIL, a new output
gets the image the others show. When disabled, retire every painter
this process started or inherited. Runs on the :outputs-changed hook."
  (if (not (wallpaper-enabled-p))
      (progn (wallpaper-stop) nil)
      (let ((current (wallpaper-output-names)))
        (dolist (name (loop for name being the hash-keys of *wallpaper-painters*
                            collect name))
          (unless (member name current :test #'string=)
            (wallpaper-forget-output name)))
        (when (and current
                   (wallpaper-retire-inherited-if
                    (lambda (output)
                      (not (member output current :test #'string=)))))
          (wallpaper-write-record))
        (let ((new (remove-if (lambda (name) (gethash name *wallpaper-painters*))
                              current))
              (shared (and (not (wallpaper-setting :per-output t))
                           (loop for painter being the hash-values
                                   of *wallpaper-painters*
                                 return (getf painter :file)))))
          (cond ((null new) nil)
                (shared
                 (let ((mode (wallpaper-setting :mode :fill)))
                   (loop for name in new
                         when (wallpaper-paint-output name shared mode)
                           collect (cons name shared))))
                (t (wallpaper-repaint new)))))))

(define-command :wallpaper (output args)
  "Pick and paint a new wallpaper on every output. When disabled, stop
the painters this module started."
  (declare (ignore output args))
  (let ((result (wallpaper-repaint)))
    (case result
      (:disabled "wallpaper: disabled")
      (:no-outputs "wallpaper: no outputs")
      (:no-images "wallpaper: no images found")
      (t (format nil "wallpaper: ~D output~:P painted" (length result))))))

;; The lock screen shows each output's current wallpaper.
(pushnew 'wallpaper-lock-arguments *lock-argument-providers*)

(add-hook :outputs-changed 'wallpaper-sync)

;; Paint now when outputs are already known (a live load); at startup
;; the hook paints once the output manager names the heads.
(wallpaper-sync)
