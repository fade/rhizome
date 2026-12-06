;;; config-reload-safety.lisp: a config load that fails, by an error or
;;; by a non-local exit, keeps the previous working state and says so
;;; on screen; a config load never rebuilds rhizome or a system rhizome
;;; depends on, while every other system reloads as usual. Uses a
;;; throwaway config file and throwaway ASDF systems in a temporary
;;; directory; the user's own config, rhizome's sources, and their
;;; fasls are never touched.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(defun rcf-safety-command ()
  "Binding target for the keys the test configs bind."
  nil)

(defparameter cl-user::*rcf-frozen-compiles* 0
  "Times the frozen test system's source was compiled.")
(defparameter cl-user::*rcf-frozen-loads* 0
  "Times the frozen test system's code was loaded.")

(defparameter cl-user::*rcf-other-compiles* 0
  "Times the unfrozen test system's source was compiled.")

(defparameter cl-user::*rcf-other-loads* 0
  "Times the unfrozen test system's code was loaded.")

(defparameter cl-user::*rcf-fresh-loads* 0
  "Times the fresh test system's code was loaded.")

(defparameter cl-user::*rcf-pair-asd-loads* 0
  "Times the test's primary and secondary system definition file was
loaded.")

(defvar *rcf-notices* nil
  "Recorded show-message calls: (TEXT SECONDS), newest first.")

(defun rcf-binding-of (map spec)
  "The effective binding of SPEC in MAP: SPEC is a key spec as
note-source-binding records it."
  (let ((keys (if (and (consp spec) (integerp (first spec)))
                  (list (make-key (first spec) (second spec)))
                  (ensure-key-sequence spec))))
    (loop with binding = map
          for key in keys
          do (setf binding (keymap-lookup (binding-keymap binding) key))
          finally (return binding))))

(defun rcf-config-bindings ()
  "The :config source's recorded bindings with their effective
bindings: a list of (MAP SPEC BINDING)."
  (mapcar (lambda (entry)
            (list (car entry) (cdr entry)
                  (rcf-binding-of (car entry) (cdr entry))))
          (gethash :config *source-key-bindings*)))

(defun rcf-notices-with (text)
  "Recorded notices whose text contains TEXT, oldest first."
  (reverse (remove-if-not (lambda (note) (search text (first note)))
                          *rcf-notices*)))

(defun rcf-git-head (directory)
  "The commit id git reports for HEAD in DIRECTORY."
  (string-trim '(#\Newline #\Space)
               (uiop:run-program (list "git" "-C" (namestring directory)
                                       "rev-parse" "HEAD")
                                 :output :string)))

(let ((pass 0) (fail 0)
      (tmp (format nil "/tmp/rhizome-test-reload-safety-~A-~A/"
                   (get-universal-time) (random 100000)))
      (real-config-pathname (symbol-function 'config-pathname))
      (real-show-message (symbol-function 'show-message))
      (registry asdf:*central-registry*))
  (labels ((ok (name thunk expected)
             (let ((actual (handler-case (funcall thunk)
                             (error (e) (list :error (princ-to-string e))))))
               (if (equal actual expected)
                   (progn (incf pass)
                          (format t "~&PASS: ~A~%" name))
                   (progn (incf fail)
                          (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                  name actual expected)))))
           (path (name)
             (format nil "~A~A" tmp name))
           (write-file (name text)
             (ensure-directories-exist (path name))
             (with-open-file (s (path name) :direction :output
                                            :if-exists :supersede)
               (write-string text s)))
           (write-config (text)
             (write-file "config.lisp" text))
           (quiet (thunk)
             (let ((*standard-output* (make-broadcast-stream))
                   (*error-output* (make-broadcast-stream)))
               (funcall thunk)))
           (fresh-sources (thunk)
             (let ((*window-rule-sources* (make-hash-table))
                   (*window-rule-source-order* nil)
                   (*source-key-bindings* (make-hash-table))
                   (*rcf-notices* nil))
               (setf (getf *config* :window-rules) nil)
               (funcall thunk)))
           (write-system (name text &key depends-on)
             (write-file (format nil "sys/~A/~A.asd" name name)
                         (format nil "(asdf:defsystem ~S
                                        :depends-on ~S
                                        :components ((:file ~S)))"
                                 name depends-on name))
             (write-file (format nil "sys/~A/~A.lisp" name name) text)
             (push (pathname (path (format nil "sys/~A/" name)))
                   asdf:*central-registry*))
           (touch-later (name &optional (ahead 120))
             ;; strictly newer than any fasl written during the run
             (let ((unix (+ (- (get-universal-time) 2208988800) ahead)))
               (uiop:run-program (list "touch" "-d" (format nil "@~D" unix)
                                       (path name))))))
    (unwind-protect
         (progn
           (setf (symbol-function 'config-pathname)
                 (lambda () (pathname (path "config.lisp"))))
           (setf (symbol-function 'show-message)
                 (lambda (text &optional (seconds 3) color)
                   (declare (ignore color))
                   (push (list text seconds) *rcf-notices*)
                   nil))

           ;; --- a failed reload keeps the previous working state ---
           (fresh-sources
             (lambda ()
               (write-config
                 "(rhizome::define-key rhizome::*top-map* \"s-F11\"
                     'rhizome::rcf-safety-command :doc \"rcf direct\")
                  (rhizome::define-key rhizome::*top-map* \"C-F12 F5\"
                     'rhizome::rcf-safety-command)
                  (rhizome::configure '(:window-rules ((:match \"rcf-safety\" :workspace 3))
                                        :gaps (:inner 11)))")
               (quiet #'reload-config)
               (let ((bindings (rcf-config-bindings))
                     (rules (copy-tree (gethash :config *window-rule-sources*)))
                     (config (copy-tree *config*)))
                 (ok "the working config binds its keys"
                     (lambda () (length bindings)) 2)

                 ;; an error after the config made a binding
                 (setf *rcf-notices* nil
                       (gethash :rcf-safety-output *workspace-count-overrides*) 7)
                 (write-config
                   "(rhizome::define-key rhizome::*top-map* \"s-F10\"
                       'rhizome::rcf-safety-command)
                    (error \"rcf-safety-boom\")")
                 (quiet #'reload-config)
                 (ok "a failed reload keeps the :config keybindings"
                     #'rcf-config-bindings bindings)
                 (ok "a failed reload undoes a binding the failed load made"
                     (lambda () (rcf-binding-of *top-map* "s-F10"))
                     nil)
                 (ok "a failed reload keeps the :config window rules"
                     (lambda () (gethash :config *window-rule-sources*))
                     rules)
                 (ok "a failed reload keeps *config*"
                     (lambda () (equal *config* config))
                     t)
                 (ok "a failed reload keeps a workspace count set at runtime"
                     (lambda ()
                       (gethash :rcf-safety-output *workspace-count-overrides*))
                     7)
                 (ok "a failed reload posts one notice naming the condition"
                     (lambda ()
                       (let ((notes (rcf-notices-with "config load failed")))
                         (list (length notes)
                               (and (search "rcf-safety-boom"
                                            (first (first notes)))
                                    t)
                               (second (first notes)))))
                     '(1 t nil))

                 ;; a non-local exit after the config made a binding
                 (setf *rcf-notices* nil)
                 (write-config
                   "(rhizome::define-key rhizome::*top-map* \"s-F9\"
                       'rhizome::rcf-safety-command)
                    (throw 'rcf-safety-out :thrown)")
                 (ok "the config's non-local exit leaves reload-config"
                     (lambda ()
                       (quiet (lambda ()
                                (catch 'rcf-safety-out
                                  (reload-config)
                                  :returned))))
                     :thrown)
                 (ok "a reload left by a non-local exit keeps the :config keybindings"
                     #'rcf-config-bindings bindings)
                 (ok "a reload left by a non-local exit undoes its binding"
                     (lambda () (rcf-binding-of *top-map* "s-F9"))
                     nil)
                 (ok "a reload left by a non-local exit keeps *config*"
                     (lambda () (equal *config* config))
                     t)
                 (ok "a reload left by a non-local exit posts one notice"
                     (lambda ()
                       (length (rcf-notices-with "previous bindings kept")))
                     1)
                 (remhash :rcf-safety-output *workspace-count-overrides*))))

           ;; --- a config load never rebuilds a frozen system ---
           (fresh-sources
             (lambda ()
               (write-system "rcf-frozen"
                             "(eval-when (:compile-toplevel)
                                (incf cl-user::*rcf-frozen-compiles*))
                              (incf cl-user::*rcf-frozen-loads*)")
               (write-system "rcf-other"
                             "(eval-when (:compile-toplevel)
                                (incf cl-user::*rcf-other-compiles*))
                              (incf cl-user::*rcf-other-loads*)")
               (write-system "rcf-fresh"
                             "(incf cl-user::*rcf-fresh-loads*)"
                             :depends-on '("rcf-frozen" "rcf-other"))
               (quiet (lambda ()
                        (asdf:load-system "rcf-frozen")
                        (asdf:load-system "rcf-other")))
               (ok "both changed systems compile and load once before the config"
                   (lambda () (list cl-user::*rcf-frozen-compiles*
                                    cl-user::*rcf-frozen-loads*
                                    cl-user::*rcf-other-compiles*
                                    cl-user::*rcf-other-loads*))
                   '(1 1 1 1))
               (ok "the default freeze covers rhizome and its dependencies only"
                   (lambda ()
                     (let ((set (frozen-systems-set)))
                       (list (and (gethash "rhizome" set) t)
                             (and (gethash "wayflan-client" set) t)
                             (and (gethash "rcf-other" set) t))))
                   '(t t nil))
               (touch-later "sys/rcf-frozen/rcf-frozen.lisp")
               (touch-later "sys/rcf-other/rcf-other.lisp")
               (write-config "(asdf:load-system \"rcf-fresh\")
                              (asdf:load-system \"rcf-frozen\")
                              (asdf:load-system \"rcf-other\")")
               (let ((*config-load-frozen-roots* '("rcf-frozen")))
                 (quiet #'load-user-config))
               (ok "a config load neither recompiles nor reloads a frozen system"
                   (lambda () (list cl-user::*rcf-frozen-compiles*
                                    cl-user::*rcf-frozen-loads*))
                   '(1 1))
               ;; a source dated ahead of every fasl rebuilds at each load
               (ok "a config load rebuilds a changed system outside the freeze"
                   (lambda () (list (> cl-user::*rcf-other-compiles* 1)
                                    (> cl-user::*rcf-other-loads* 1)))
                   '(t t))
               (ok "a config load still loads a system that is not loaded"
                   (lambda () cl-user::*rcf-fresh-loads*)
                   1)
               (ok "one notice names the frozen system and the restart, not the others"
                   (lambda ()
                     (let ((notes (rcf-notices-with "restart")))
                       (list (length notes)
                             (and (search "rcf-frozen" (first (first notes))) t)
                             (and (search "rcf-other" (first (first notes))) t)
                             (and (search "rcf-fresh" (first (first notes))) t))))
                   '(1 t nil nil))
               (quiet (lambda () (asdf:load-system "rcf-frozen")))
               (ok "outside a config load the changed frozen system rebuilds"
                   (lambda () (list cl-user::*rcf-frozen-compiles*
                                    cl-user::*rcf-frozen-loads*))
                   '(2 2))))

           ;; --- a failed startup load says it was applied partway ---
           (fresh-sources
             (lambda ()
               (write-config
                 "(rhizome::define-key rhizome::*top-map* \"s-F8\"
                     'rhizome::rcf-safety-command)
                  (error \"rcf-safety-startup\")")
               (quiet #'load-user-config)
               (ok "a failed startup load keeps what it bound and says so"
                   (lambda ()
                     (let ((notes (rcf-notices-with "rcf-safety-startup")))
                       (list (length notes)
                             (and (search "earlier bindings active"
                                          (first (first notes)))
                                  t)
                             (rcf-binding-of *top-map* "s-F8"))))
                   '(1 t rcf-safety-command))))

           ;; --- the freeze walk reads no system definition ---
           ;; rcf-pair.asd defines a primary system that is never
           ;; loaded and a secondary one that is; its file is dated
           ;; ahead, so any lookup through ASDF's search re-reads it
           (write-file "sys/rcf-pair/rcf-pair.asd"
                       "(incf cl-user::*rcf-pair-asd-loads*)
                        (asdf:defsystem \"rcf-pair\")
                        (asdf:defsystem \"rcf-pair/sub\"
                          :components ((:file \"sub\")))")
           (write-file "sys/rcf-pair/sub.lisp" "(in-package #:cl-user)")
           (write-system "rcf-root" "(in-package #:cl-user)"
                         :depends-on '("rcf-pair/sub"))
           (push (pathname (path "sys/rcf-pair/")) asdf:*central-registry*)
           (quiet (lambda () (asdf:load-system "rcf-root")))
           (touch-later "sys/rcf-pair/rcf-pair.asd")
           (let* ((before cl-user::*rcf-pair-asd-loads*)
                  (keys (lambda ()
                          (sort (loop for name being the hash-keys of
                                      (loaded-dependency-closure '("rcf-root"))
                                      collect name)
                                #'string<)))
                  (first-walk (funcall keys))
                  (second-walk (funcall keys)))
             (ok "two freeze walks give the same set, secondary systems included"
                 (lambda ()
                   (list (equal first-walk second-walk)
                         (and (member "rcf-pair/sub" second-walk
                                      :test #'string=)
                              t)))
                 '(t t))
             (ok "a freeze walk loads no system definition"
                 (lambda () (- cl-user::*rcf-pair-asd-loads* before))
                 0))

           ;; --- the notice for rhizome names both revisions ---
           (let* ((directory (asdf:system-source-directory "rhizome"))
                  (checkout (rcf-git-head directory)))
             (ok "the checkout's revision is read from its git files"
                 (lambda () (git-head-revision directory))
                 checkout)
             (ok "the running revision was recorded when rhizome loaded"
                 (lambda () (length *rhizome-revision*))
                 40)
             (ok "the notice for rhizome names the running and checkout revisions"
                 (lambda ()
                   (let ((line (changed-systems-notice '("rhizome"))))
                     (list (and (search (format nil "running ~A"
                                                (subseq *rhizome-revision* 0 12))
                                        line)
                                t)
                           (and (search (format nil "checkout ~A"
                                                (subseq checkout 0 12))
                                        line)
                                t))))
                 '(t t))))

           ;; --- every line of the notice fits the message window ---
           ;; Measured by font-text-width against the window's text
           ;; width, in the resolved font and in the 8x16 bitmap
           ;; fallback, whose 8-pixel advance is the widest at the
           ;; default size.
           (let ((*rhizome-revision* (make-string 40 :initial-element #\a))
                 (several '("wayflan-client" "rhizome" "bordeaux-threads"
                            "cl-ppcre" "cffi" "pngload" "alexandria"
                            "trivial-features" "split-sequence")))
             (font-ensure-initialized)
             (flet ((fits-p (text)
                      (every (lambda (line)
                               (and (<= (font-text-width line)
                                        (notification-text-width))
                                    (let ((*ft-face* nil))
                                      (<= (font-text-width line)
                                          (notification-text-width)))))
                             (message-lines text)))
                    (line (text n)
                      (or (nth n (message-lines text)) "")))
               (ok "the checkout revision is read in full"
                   (lambda () (length (rhizome-checkout-revision)))
                   40)
               (ok "every line of the notice for rhizome fits the message window"
                   (lambda () (fits-p (changed-systems-notice '("rhizome"))))
                   t)
               (ok "the notice for rhizome gives the remedy on line 1 and the revisions on line 2"
                   (lambda ()
                     (let ((notice (changed-systems-notice '("rhizome"))))
                       (list (and (search "restart" (line notice 0)) t)
                             (and (search "running" (line notice 1)) t)
                             (and (search "checkout" (line notice 1)) t))))
                   '(t t t))
               (ok "every line of the notice for several systems fits the message window"
                   (lambda () (fits-p (changed-systems-notice several)))
                   t)
               (ok "the notice for several systems names rhizome and the remedy on line 1 and counts the rest"
                   (lambda ()
                     (let ((first-line (line (changed-systems-notice several) 0)))
                       (list (and (search "rhizome" first-line) t)
                             (and (search "restart" first-line) t)
                             (and (search "more" first-line) t))))
                   '(t t t))
               (ok "the notice for systems other than rhizome is one line naming each"
                   (lambda ()
                     (let ((notice (changed-systems-notice '("rcf-frozen" "rcf-other"))))
                       (list (length (message-lines notice))
                             (and (search "rcf-frozen, rcf-other" notice) t))))
                   '(1 t))

               ;; --- a failure notice: the status alone on line 1, the
               ;; condition cut to fit on line 2, the changed systems after
               (let ((long (format nil "rcf-safety-long ~A"
                                   (make-string 200 :initial-element #\x))))
                 (flet ((condition-line-p (text)
                          (list (and (uiop:string-prefix-p "rcf-safety-long xxx" text) t)
                                (and (uiop:string-suffix-p text "...") t))))
                   (fresh-sources
                     (lambda ()
                       ;; ahead of the stamp of the rebuild above, which
                       ;; carries the source date set by the first touch
                       (touch-later "sys/rcf-frozen/rcf-frozen.lisp" 240)
                       (write-config
                         (format nil "(asdf:load-system \"rcf-frozen\")
                                      (error ~S)" long))
                       (let ((*config-load-frozen-roots* '("rcf-frozen")))
                         (quiet #'load-user-config))
                       (let ((notice (first (first (rcf-notices-with "rcf-safety-long")))))
                         (ok "every line of a startup failure notice with a long condition fits the message window"
                             (lambda () (fits-p notice))
                             t)
                         (ok "a startup failure notice gives the status, the cut condition, then the changed systems"
                             (lambda ()
                               (list (line notice 0)
                                     (condition-line-p (line notice 1))
                                     (and (uiop:string-prefix-p "changed since start"
                                                                (line notice 2))
                                          t)))
                             '("config load failed partway, earlier bindings active"
                               (t t) t)))
                       (setf *rcf-notices* nil)
                       (write-config (format nil "(error ~S)" long))
                       (quiet #'reload-config)
                       (let ((notice (first (first (rcf-notices-with "rcf-safety-long")))))
                         (ok "every line of a reload failure notice with a long condition fits the message window"
                             (lambda () (fits-p notice))
                             t)
                         (ok "a reload failure notice gives the status on line 1 and the cut condition on line 2"
                             (lambda ()
                               (list (line notice 0)
                                     (condition-line-p (line notice 1))))
                             '("config load failed, previous bindings kept" (t t))))))))))

      ;; --- cleanup ---
      (setf (symbol-function 'config-pathname) real-config-pathname
            (symbol-function 'show-message) real-show-message
            asdf:*central-registry* registry)
      (dolist (name '("rcf-root" "rcf-pair/sub" "rcf-pair"
                      "rcf-fresh" "rcf-other" "rcf-frozen"))
        (asdf:clear-system name))
      (uiop:delete-directory-tree (pathname tmp) :validate t
                                                 :if-does-not-exist :ignore)))

  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (when (plusp fail)
    (uiop:quit 1)))
