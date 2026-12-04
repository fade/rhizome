;;; Tests for the wallpaper on the lock screen: with the wallpaper
;;; module loaded and swaylock as the locker, the lock command carries
;;; one -i OUTPUT:FILE per output the module paints, on the key-bound
;;; path and the idle path alike. Covers the module absent, an output
;;; with no painter, a locker that is not swaylock, a provider that
;;; fails, a file name holding a space and a single quote, and the idle
;;; lock reading the images current when it runs rather than when the
;;; idle manager started. A stand-in swaylock on PATH prints the
;;; arguments it receives; no real locker, swayidle, or swaybg runs.
(ql:quickload :rhizome)
(require :sb-posix)

(in-package #:rhizome)

;; Bar off: no call made while this suite runs may spawn a bar process.
(configure '(:bar (:enabled nil)))

(defvar *lock-test-pass* 0)
(defvar *lock-test-fail* 0)

(defvar *lock-test-directory*
  (format nil "/tmp/rhizome-test-lock-wallpaper-~A-~A/"
          (get-universal-time) (random 100000))
  "Scratch directory: the stand-in swaylock and the arguments file.")

(defvar *lock-test-spawned* '()
  "Command lists passed to LAUNCH-USER-PROGRAM, newest first.")

(defun lock-test-ok (name actual expected)
  "Count and print one check: ACTUAL EQUAL to EXPECTED."
  (if (equal actual expected)
      (progn (incf *lock-test-pass*)
             (format t "~&PASS: ~A~%" name))
      (progn (incf *lock-test-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                     name actual expected))))

(defmacro lock-check (name actual expected)
  "LOCK-TEST-OK, counting an error in ACTUAL as a failure."
  `(handler-case (lock-test-ok ,name ,actual ,expected)
     (error (e)
       (incf *lock-test-fail*)
       (format t "~&FAIL: ~A (error ~A)~%" ,name e))))

(defun lock-test-bin ()
  "The directory holding the stand-in swaylock."
  (concatenate 'string *lock-test-directory* "bin/"))

(defun lock-test-install-swaylock ()
  "Write a stand-in swaylock that prints each argument followed by a
NUL byte."
  (let ((path (concatenate 'string (lock-test-bin) "swaylock")))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output :if-exists :supersede)
      (format s "#!/bin/sh~%for a in \"$@\"; do printf '%s\\0' \"$a\"; done~%"))
    (uiop:run-program (list "chmod" "755" path))
    path))

(defun lock-test-run (shell command)
  "Run COMMAND with SHELL -c, the stand-in swaylock first on PATH, and
return the argument list the stand-in received."
  (let* ((out (uiop:run-program
               (list "env"
                     (format nil "PATH=~A:~A" (lock-test-bin)
                             (or (uiop:getenv "PATH") "/usr/bin:/bin"))
                     shell "-c" command)
               :output :string))
         (parts (uiop:split-string out :separator (string (code-char 0)))))
    (if (and parts (string= "" (car (last parts))))
        (butlast parts)
        parts)))

(defun lock-test-images (argv)
  "The values following each -i in ARGV."
  (loop for (arg value) on argv
        when (string= arg "-i") collect value))

(defun lock-test-key-command ()
  "The shell command LOCK-SCREEN hands to bash, with spawning stubbed."
  (setf *lock-test-spawned* '())
  (lock-screen)
  (let ((spawned (first *lock-test-spawned*)))
    (and (equal (subseq spawned 0 2) '("bash" "-c"))
         (third spawned))))

(defun lock-test-idle-command (&optional arguments-file)
  "The lock command string swayidle runs for a 300 second lock timeout."
  (fifth (idle-manager-arguments 300 nil (lock-command) arguments-file)))

;; Stub spawning and messages for the whole run.
(setf (symbol-function 'message)
      (lambda (&rest args) (declare (ignore args)) nil))
(setf (symbol-function 'launch-user-program)
      (lambda (command &rest keys)
        (declare (ignore keys))
        (push command *lock-test-spawned*)
        :spawned))

(lock-test-install-swaylock)

;;; --- Without the wallpaper module ---

(let ((*config* '(:lock (:command "swaylock"))))
  (lock-check "no lock argument provider without the module"
              *lock-argument-providers* nil)
  (lock-check "key path without the module: no -i"
              (lock-test-key-command) "swaylock")
  (lock-check "idle path without the module: no -i"
              (lock-test-idle-command) "swaylock -f"))

;;; --- With the wallpaper module ---

(let ((*module-directory*
        (make-pathname
          :directory (append (pathname-directory
                               (asdf:system-source-directory :rhizome))
                              '("modules")))))
  (load-module "rhizome-wallpaper"))

;; Loading the module can reload rhizome, which drops the stubs.
(progn
  (setf (symbol-function 'message)
        (lambda (&rest args) (declare (ignore args)) nil))
  (setf (symbol-function 'launch-user-program)
        (lambda (command &rest keys)
          (declare (ignore keys))
          (push command *lock-test-spawned*)
          :spawned)))

(defun lock-test-paint (&rest pairs)
  "Make the module's painters show PAIRS, alternating output and file."
  (clrhash *wallpaper-painters*)
  (loop for (output file) on pairs by #'cddr
        do (setf (gethash output *wallpaper-painters*)
                 (list :process nil :pid 4000 :file file
                       :argv (wallpaper-command-line output file :fill)))))

(lock-check "the module registers its lock argument provider"
            (and (member 'wallpaper-lock-arguments *lock-argument-providers*)
                 t)
            t)

(let ((*config* '(:lock (:command "swaylock"))))
  (lock-test-paint "HDMI-A-1" "/pics/b.png" "DP-1" "/pics/a.png")
  (lock-check "two painted outputs: one -i each, sorted by output"
              (lock-extra-arguments (lock-command))
              '("-i" "DP-1:/pics/a.png" "-i" "HDMI-A-1:/pics/b.png"))
  (lock-check "key path: swaylock gets each output's image"
              (lock-test-key-command)
              "swaylock -i DP-1:/pics/a.png -i HDMI-A-1:/pics/b.png")
  (lock-check "idle path: swaylock gets -f and each output's image"
              (lock-test-idle-command)
              "swaylock -f -i DP-1:/pics/a.png -i HDMI-A-1:/pics/b.png")
  (lock-check "key path and idle path pass the same images"
              (lock-test-images (lock-test-run "bash" (lock-test-key-command)))
              (lock-test-images (lock-test-run "sh" (lock-test-idle-command))))

  (lock-test-paint "DP-1" "/pics/a.png")
  (lock-check "an output with no painter gets no -i"
              (lock-extra-arguments (lock-command))
              '("-i" "DP-1:/pics/a.png"))

  (lock-test-paint)
  (lock-check "no painters: no -i"
              (lock-test-key-command) "swaylock"))

(let ((*config* '(:lock (:command "/usr/bin/swaylock"
                         :args ("-c" "000000")))))
  (lock-test-paint "DP-1" "/pics/a.png")
  (lock-check "swaylock by path keeps its arguments and gets the image"
              (lock-test-key-command)
              "/usr/bin/swaylock -c 000000 -i DP-1:/pics/a.png"))

;;; --- Lockers that are not swaylock ---

(lock-test-paint "DP-1" "/pics/a.png")
(let ((*config* '(:lock (:command ("hyprlock" "--grace" "5")))))
  (lock-check "hyprlock: key path untouched"
              (lock-test-key-command) "hyprlock --grace 5")
  (lock-check "hyprlock: idle path untouched"
              (lock-test-idle-command) "hyprlock --grace 5"))
(let ((*config* '(:lock (:command "gtklock" :args ("-d")))))
  (lock-check "gtklock: no lock arguments"
              (lock-extra-arguments (lock-command)) nil))
(let ((*config* '(:lock (:command "swaylock-effects"))))
  (lock-check "a program merely named like swaylock gets no -i"
              (lock-test-key-command) "swaylock-effects"))

;;; --- Quoting ---

(let ((*config* '(:lock (:command "swaylock")))
      (file "/pics/my wall's $HOME.png"))
  (lock-test-paint "DP-1" file)
  (lock-check "a file name with a space and quotes is one shell word"
              (lock-test-key-command)
              "swaylock -i 'DP-1:/pics/my wall'\\''s $HOME.png'")
  (lock-check "bash hands swaylock the file name unchanged"
              (lock-test-images (lock-test-run "bash" (lock-test-key-command)))
              (list (concatenate 'string "DP-1:" file)))
  (lock-check "sh on the idle path hands swaylock the file name unchanged"
              (lock-test-images (lock-test-run "sh" (lock-test-idle-command)))
              (list (concatenate 'string "DP-1:" file))))

(lock-check "shell-quote leaves a plain word alone"
            (shell-quote "DP-1:/pics/a_b-c.png") "DP-1:/pics/a_b-c.png")
(lock-check "shell-quote quotes an empty string"
            (shell-quote "") "''")

;;; --- A failing provider ---

(let ((*config* '(:lock (:command "swaylock")))
      (*lock-argument-providers*
        (list (lambda (line) (declare (ignore line)) (error "broken provider"))
              (lambda (line) (declare (ignore line)) :not-a-list)
              'wallpaper-lock-arguments))
      (command nil))
  (lock-test-paint "DP-1" "/pics/a.png")
  (with-output-to-string (*standard-output*)
    (setf command (lock-test-key-command)))
  (lock-check "a provider that fails or returns junk adds nothing"
              command "swaylock -i DP-1:/pics/a.png"))

;;; --- The idle lock reads the images current when it runs ---

(let* ((*config* '(:lock (:command "swaylock")))
       (path (concatenate 'string *lock-test-directory* "lock-arguments"))
       (*lock-arguments-path* path)
       (*lock-arguments-file* nil))
  (lock-test-paint "DP-1" "/pics/a.png")
  (lock-check "nothing is written before an idle manager arms the file"
              (progn (update-lock-arguments) (probe-file path))
              nil)
  (lock-check "arming writes the arguments file and returns its path"
              (arm-lock-arguments-file) path)
  (lock-check "the arguments file is mode 0600"
              (logand #o777 (sb-posix:stat-mode (sb-posix:stat path)))
              #o600)
  (let ((idle (lock-test-idle-command path)))
    (lock-check "with the file armed the idle command names no image"
                (search "/pics/" idle) nil)
    (lock-check "idle path reads the current image from the file"
                (lock-test-images (lock-test-run "sh" idle))
                '("DP-1:/pics/a.png"))
    (lock-check "idle path still daemonizes swaylock"
                (first (lock-test-run "sh" idle)) "-f")
    ;; A repaint through the module, after the idle command was built.
    (let ((*wallpaper-launcher* (lambda (argv) (declare (ignore argv)) :proc))
          (*wallpaper-pid-function* (lambda (process) (declare (ignore process)) 4100))
          (*wallpaper-killer* (lambda (process) (declare (ignore process)) nil))
          (*wallpaper-handover-delay* 0)
          (*wallpaper-inherited* '())
          (*wallpaper-record-path*
            (concatenate 'string *lock-test-directory* "painter-record")))
      (with-output-to-string (*standard-output*)
        (wallpaper-paint-output "HDMI-A-1" "/pics/new one.png" :fill)
        (wallpaper-paint-output "DP-1" "/pics/c.png" :fill))
      (lock-check "after a repaint the same idle command shows the new images"
                  (lock-test-images (lock-test-run "sh" idle))
                  '("DP-1:/pics/c.png" "HDMI-A-1:/pics/new one.png"))
      (lock-check "after a repaint key path and idle path agree"
                  (lock-test-images (lock-test-run "bash" (lock-test-key-command)))
                  (lock-test-images (lock-test-run "sh" idle)))
      (with-output-to-string (*standard-output*)
        (wallpaper-forget-output "HDMI-A-1"))
      (lock-check "an output whose painter stops drops out of the idle lock"
                  (lock-test-images (lock-test-run "sh" idle))
                  '("DP-1:/pics/c.png"))))
  (let ((*config* '(:lock (:command ("hyprlock" "--grace" "5")))))
    (update-lock-arguments)
    (lock-check "hyprlock through the armed file gets no image"
                (uiop:read-file-string path)
                (format nil "set --~%"))))

(uiop:delete-directory-tree (uiop:ensure-directory-pathname *lock-test-directory*)
                            :validate t :if-does-not-exist :ignore)

(format t "~&=== ~A passed, ~A failed ===~%" *lock-test-pass* *lock-test-fail*)
(uiop:quit (if (zerop *lock-test-fail*) 0 1))
