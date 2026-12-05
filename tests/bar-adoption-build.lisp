;;; bar-adoption-build.lisp - a WM adopts a surviving bar only when the
;;; bar loaded the same rhizome build. Each bar records its own build
;;; in a per-pid file under XDG_RUNTIME_DIR. When no surviving bar of
;;; this display has the WM's build, each one is stopped by pid, with
;;; one log line naming it, and a fresh bar is launched. A bar of
;;; another display is never touched, and no bar is stopped by name.
;;; The build identity covers every source component and changes with
;;; file contents.
;;;
;;; Stubbed here, so no real bar process is started or stopped:
;;;   - pgrep, kill, and pkill (uiop:run-program);
;;;   - launch, liveness, terminate, and wait (uiop process calls);
;;;   - the environment reader and the build reader.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(defparameter *stub-pgrep-output* ""
  "What the stubbed pgrep prints: one pid per line.")

(defparameter *stub-environs* '()
  "Alist of pid to the environment list the stubbed reader returns.")

(defparameter *stub-builds* '()
  "Alist of pid to the build the stubbed build reader returns.")

(defparameter *stub-killed* '()
  "PIDs sent a kill, newest first.")

(defparameter *stub-pkills* 0
  "Count of pkill runs.")

(defparameter *stub-launches* '()
  "Keyword arguments of each launch-program call, newest first.")

(defun stub-run-program (command &rest keys)
  (declare (ignore keys))
  (cond ((equal (first command) "pgrep")
         *stub-pgrep-output*)
        ((equal (first command) "kill")
         (push (parse-integer (second command)) *stub-killed*)
         "")
        ((equal (first command) "pkill")
         (incf *stub-pkills*)
         "")
        (t "")))

(defun stub-launch-program (command &rest keys)
  (declare (ignore command))
  (push keys *stub-launches*)
  :stub-bar-process)

(let* ((pass 0) (fail 0)
       (own-pid (sb-posix:getpid))
       (scratch (format nil "/tmp/rhizome-test-bar-build-~A" own-pid))
       (log-path (format nil "~A/bar.log" scratch))
       (saved-runtime (uiop:getenv "XDG_RUNTIME_DIR"))
       (saved-display (uiop:getenv "WAYLAND_DISPLAY"))
       (saved (mapcar (lambda (name)
                        (cons name (and (fboundp name)
                                        (symbol-function name))))
                      '(uiop:run-program uiop:launch-program
                        uiop:process-alive-p uiop:terminate-process
                        uiop:wait-process bar-log-path
                        bar-process-environ bar-process-build))))
  (ensure-directories-exist (format nil "~A/" scratch))
  (labels ((ok (name actual expected)
             (if (equal actual expected)
                 (progn (incf pass)
                        (format t "~&PASS: ~A~%" name))
                 (progn (incf fail)
                        (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                name actual expected))))
           (try (thunk)
             ;; An error is a failed check, not a crashed suite
             (handler-case (funcall thunk)
               (error (e) (list :error (princ-to-string e)))))
           (set-env (name value)
             ;; A NIL VALUE unsets NAME
             (if value
                 (sb-posix:setenv name value 1)
                 (sb-posix:unsetenv name)))
           (scratch-file (name text)
             ;; Write TEXT to NAME in the scratch directory; return its path
             (let ((path (format nil "~A/~A" scratch name)))
               (with-open-file (s path :direction :output
                                       :if-exists :supersede)
                 (write-string text s))
               path))
           (identity-over (paths)
             ;; rhizome-build-identity over PATHS in place of the
             ;; system's source files
             (let ((real (symbol-function 'rhizome-source-files)))
               (setf (symbol-function 'rhizome-source-files)
                     (lambda () paths))
               (unwind-protect (try #'rhizome-build-identity)
                 (setf (symbol-function 'rhizome-source-files) real))))
           (run-start-bar (pids builds &optional environs)
             ;; Run start-bar against PIDS, BUILDS, and ENVIRONS from a
             ;; clean state; return its log output
             (setf *stub-pgrep-output* (format nil "~{~A~%~}" pids)
                   *stub-builds* builds
                   *stub-environs* environs
                   *stub-killed* '()
                   *stub-pkills* 0
                   *stub-launches* '()
                   *bar-process* nil
                   *adopted-bar-pid* nil
                   *bar-starting* nil)
             (with-output-to-string (*standard-output*)
               (let ((result (try #'start-bar)))
                 (when (and (consp result) (eq (first result) :error))
                   (format t "start-bar signalled: ~A~%" (second result))))))
           (mentions-p (log text)
             (and (search text log) t))
           (count-mentions (log text)
             (loop for start = (search text log)
                     then (search text log :start2 (1+ start))
                   while start
                   count t)))
    (unwind-protect
         (progn
           ;; --- the environment reader ---
           (ok "the environment reader returns this process's environment"
               (try (lambda ()
                      (let ((entry (first (sb-ext:posix-environ))))
                        (or (null entry)
                            (and (member entry (bar-process-environ own-pid)
                                         :test #'string=)
                                 t)))))
               t)
           (ok "the environment reader returns NIL for a process that is gone"
               (try (lambda () (bar-process-environ 999999999)))
               nil)

           ;; --- the build identity ---
           (ok "the build identity is a 16-digit hexadecimal string"
               (try (lambda ()
                      (and (= (length *rhizome-build*) 16)
                           (every (lambda (c) (digit-char-p c 16))
                                  *rhizome-build*)
                           t)))
               t)
           (ok "the build identity is the same on every computation"
               (try (lambda () (equal (rhizome-build-identity) *rhizome-build*)))
               t)
           (ok "the build identity covers the system definition and every Lisp component"
               (try (lambda ()
                      (let* ((system (asdf:find-system "rhizome"))
                             (components
                               (remove-if-not
                                (lambda (c) (typep c 'asdf:cl-source-file))
                                (asdf:required-components
                                 system :other-systems nil)))
                             (expected
                               (sort (mapcar (lambda (c)
                                               (namestring
                                                (asdf:component-pathname c)))
                                             components)
                                     #'string<))
                             (files (mapcar #'namestring
                                            (rhizome-source-files))))
                        (and (> (length expected) 1)
                             (equal (first files)
                                    (namestring
                                     (asdf:system-source-file system)))
                             (equal (sort (copy-list (rest files)) #'string<)
                                    expected)
                             t))))
               t)
           (let* ((a (scratch-file "a.lisp" "alpha"))
                  (b (scratch-file "b.lisp" "beta"))
                  (before (identity-over (list a b))))
             (scratch-file "a.lisp" "alphb")
             (ok "a change to one file's contents changes the build identity"
                 (let ((after (identity-over (list a b))))
                   (and (stringp before) (stringp after)
                        (string/= before after)
                        t))
                 t)
             (scratch-file "a.lisp" "ab")
             (scratch-file "b.lisp" "c")
             (let ((split-late (identity-over (list a b))))
               (scratch-file "a.lisp" "a")
               (scratch-file "b.lisp" "bc")
               (ok "moving bytes from one file to the next changes the build identity"
                   (let ((split-early (identity-over (list a b))))
                     (and (stringp split-late) (stringp split-early)
                          (string/= split-late split-early)
                          t))
                   t)))
           (ok "with no readable source file the build identity is unknown"
               (identity-over (list (format nil "~A/missing.lisp" scratch)))
               "unknown")

           ;; --- the build file a bar records ---
           (set-env "XDG_RUNTIME_DIR" scratch)
           (ok "a bar's build file is named for its pid under XDG_RUNTIME_DIR"
               (try (lambda () (bar-build-path 4242)))
               (format nil "~A/rhizome-bar-4242.build" scratch))
           (ok "a bar records its build in its own pid's file"
               (try (lambda ()
                      (record-bar-build)
                      (bar-process-build own-pid)))
               *rhizome-build*)
           (ok "the build file is readable by its owner only"
               (try (lambda ()
                      (logand (sb-posix:stat-mode
                               (sb-posix:stat (bar-build-path own-pid)))
                              #o777)))
               #o600)
           (ok "no temporary file is left beside the build file"
               (try (lambda ()
                      (probe-file (concatenate 'string
                                               (bar-build-path own-pid)
                                               ".tmp"))))
               nil)
           (ok "forgetting a bar's build removes its file"
               (try (lambda ()
                      (forget-bar-build)
                      (list (probe-file (bar-build-path own-pid))
                            (bar-process-build own-pid))))
               '(nil nil))
           (ok "a pid with no build file has no build"
               (try (lambda () (bar-process-build 999999999)))
               nil)
           (set-env "XDG_RUNTIME_DIR" nil)
           (ok "with no XDG_RUNTIME_DIR there is no build file"
               (try (lambda ()
                      (list (bar-build-path own-pid)
                            (bar-process-build own-pid))))
               '(nil nil))
           (set-env "XDG_RUNTIME_DIR" saved-runtime)

           (setf (symbol-function 'uiop:run-program) #'stub-run-program
                 (symbol-function 'uiop:launch-program) #'stub-launch-program
                 (symbol-function 'uiop:process-alive-p)
                 (lambda (process) (declare (ignore process)) nil)
                 (symbol-function 'uiop:terminate-process)
                 (lambda (&rest args) (declare (ignore args)) nil)
                 (symbol-function 'uiop:wait-process)
                 (lambda (&rest args) (declare (ignore args)) nil)
                 (symbol-function 'bar-log-path)
                 (lambda () (pathname log-path))
                 (symbol-function 'bar-process-environ)
                 (lambda (pid) (cdr (assoc pid *stub-environs*)))
                 (symbol-function 'bar-process-build)
                 (lambda (pid) (cdr (assoc pid *stub-builds*))))
           (set-env "WAYLAND_DISPLAY" nil)

           (progv '(*rhizome-build*) '("build-new")
             (let ((*wm-process-mode* t)
                   (*bar-process-mode* nil)
                   (*bar-process* nil)
                   (*adopted-bar-pid* nil)
                   (*bar-starting* nil))

               ;; --- same build: adopted ---
               (let ((log (run-start-bar '(501) '((501 . "build-new")))))
                 (ok "a bar of the same build is adopted"
                     *adopted-bar-pid* 501)
                 (ok "adopting a bar of the same build stops nothing"
                     (list *stub-killed* *stub-pkills*) '(() 0))
                 (ok "adopting a bar of the same build launches nothing"
                     (length *stub-launches*) 0)
                 (ok "adopting a bar of the same build logs the adoption"
                     (mentions-p log "bar adopted (pid 501)") t))

               ;; --- another build: stopped by pid, fresh bar launched ---
               (let ((log (run-start-bar '(502) '((502 . "build-old")))))
                 (ok "a bar of another build is not adopted"
                     *adopted-bar-pid* nil)
                 (ok "a bar of another build is stopped by its pid"
                     *stub-killed* '(502))
                 (ok "replacing a bar stops nothing by name"
                     *stub-pkills* 0)
                 (ok "a fresh bar replaces a bar of another build"
                     (length *stub-launches*) 1)
                 (ok "replacing a bar of another build logs its pid"
                     (mentions-p
                      log "bar 502 has another build or none, replacing it")
                     t))

               ;; --- no build file: treated as another build ---
               (let ((log (run-start-bar '(503) '())))
                 (ok "a bar with no build is not adopted"
                     *adopted-bar-pid* nil)
                 (ok "a bar with no build is stopped by its pid"
                     *stub-killed* '(503))
                 (ok "a fresh bar replaces a bar with no build"
                     (length *stub-launches*) 1)
                 (ok "replacing a bar with no build logs its pid"
                     (mentions-p
                      log "bar 503 has another build or none, replacing it")
                     t))

               ;; --- unknown matches nothing, not even unknown ---
               (progv '(*rhizome-build*) '("unknown")
                 (run-start-bar '(504) '((504 . "unknown")))
                 (ok "an unknown build never matches an unknown build"
                     (list *adopted-bar-pid* *stub-killed*
                           (length *stub-launches*))
                     '(nil (504) 1)))

               ;; --- no surviving bar: cold start ---
               (let ((log (run-start-bar '() '())))
                 (ok "with no surviving bar a fresh bar is launched"
                     (length *stub-launches*) 1)
                 (ok "with no surviving bar nothing is stopped"
                     (list *stub-killed* *stub-pkills*) '(() 0))
                 (ok "with no surviving bar nothing is adopted"
                     *adopted-bar-pid* nil)
                 (ok "with no surviving bar no replacement is logged"
                     (mentions-p log "has another build") nil))

               ;; --- a matching bar among stale ones is the one adopted ---
               (run-start-bar '(505 506)
                              '((505 . "build-old") (506 . "build-new")))
               (ok "the bar of the same build is adopted among others"
                   *adopted-bar-pid* 506)
               (ok "the other bars are stopped and nothing is launched"
                   (list *stub-killed* (length *stub-launches*))
                   '((505) 0))

               ;; --- two stale bars: one log line each, one launch ---
               (let ((log (run-start-bar
                           '(507 508)
                           '((507 . "build-old") (508 . "build-old")))))
                 (ok "every stale bar is stopped by its pid"
                     (sort (copy-list *stub-killed*) #'<) '(507 508))
                 (ok "each replaced bar has its own log line"
                     (count-mentions log "has another build or none") 2)
                 (ok "two stale bars are replaced by one fresh bar"
                     (length *stub-launches*) 1))

               ;; --- another display's bars are never touched ---
               (set-env "WAYLAND_DISPLAY" "wayland-test")
               (let ((environs '((601 "WAYLAND_DISPLAY=wayland-test")
                                 (602 "WAYLAND_DISPLAY=wayland-other"))))
                 (run-start-bar '(601 602)
                                '((601 . "build-old") (602 . "build-new"))
                                environs)
                 (ok "a same-build bar of another display is not adopted"
                     *adopted-bar-pid* nil)
                 (ok "only this display's stale bar is stopped"
                     (list *stub-killed* *stub-pkills*) '((601) 0))
                 (ok "a fresh bar replaces this display's stale bar"
                     (length *stub-launches*) 1)

                 (setf *stub-killed* '()
                       *stub-pkills* 0
                       *bar-process* nil
                       *adopted-bar-pid* 601)
                 (try #'stop-bar)
                 (ok "stop-bar stops this display's bar by pid only"
                     (list *stub-killed* *stub-pkills*) '((601) 0))
                 (ok "stop-bar clears the adoption"
                     *adopted-bar-pid* nil)))))

      (loop for (name . function) in saved
            do (if function
                   (setf (symbol-function name) function)
                   (fmakunbound name)))
      (set-env "XDG_RUNTIME_DIR" saved-runtime)
      (set-env "WAYLAND_DISPLAY" saved-display)
      (setf *bar-process* nil
            *adopted-bar-pid* nil)
      (ignore-errors
        (uiop:delete-directory-tree (pathname (format nil "~A/" scratch))
                                    :validate t))))

  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (when (plusp fail)
    (uiop:quit 1)))
