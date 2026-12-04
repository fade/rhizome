;;; Tests the log line for a key the prefix capture receives: written
;;; only with debug event logging on, (:debug (:events t)), and naming
;;; the key. River requests and surfaces are stubbed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Never start the bar from a test run
(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass)
                      (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected)))))

    ;; Surfaces stay closed: message and exit-prefix-mode only clear state
    (setf (symbol-function 'message)
          (lambda (fmt &rest args) (declare (ignore fmt args)) nil)
          (symbol-function 'exit-prefix-mode)
          (lambda ()
            (setf *prefix-mode-active* nil
                  *prefix-current-map* nil
                  *prefix-expiry* 0)))

    (let* ((root (make-keymap))
           (*prefix-map* root))
      (define-keymap-key root 97 (lambda () nil)) ; a
      (flet ((key-log (events keysym)
               ;; Output of one key dispatched inside an open capture
               (let ((*config* (merge-plist *config*
                                            (list :debug (list :events events)))))
                 (setf *prefix-mode-active* t
                       *prefix-current-map* root
                       *prefix-expiry* 0)
                 (with-output-to-string (*standard-output*)
                   (prefix-handle-key keysym)))))
        (let ((off (key-log nil 65307))
              (on (key-log t 65307))
              (bound (key-log t 97)))
          (ok "debug events off: a key reaching the capture is not logged"
              (and (search "prefix key" off) t) nil)
          (ok "debug events on: a key reaching the capture is logged"
              (and (search "prefix key Esc" on) t) t)
          (ok "debug events on: a bound key is logged by its name"
              (and (search "prefix key a" bound) t) t)
          (ok "the line uses the debug log prefix"
              (and (search "; Rhizome [debug]: prefix key" on) t) t))))

    (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
    (unless (zerop fail) (uiop:quit 1))))
