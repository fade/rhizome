;;; Bar through a window manager handover: river closes every new layer
;;; surface between one window manager stopping and the next one
;;; starting, so a bar that opens its surfaces in that gap has each one
;;; closed. The bar keeps running, re-opens its surfaces with a
;;; growing delay, clears the retry once a surface is configured, and
;;; stops only when no surface has stayed open by the deadline.
;;;
;;; Wayland is stubbed: the layer-surface handler is driven directly,
;;; bar-open-surface registers a bare per-output state, and the bar's
;;; clock is a variable the suite steps by hand.
(ql:quickload :rhizome)

(in-package #:rhizome)

(defvar *bhg-pass* 0)
(defvar *bhg-fail* 0)

(defun bhg-ok (name actual expected)
  (if (equal actual expected)
      (progn (incf *bhg-pass*) (format t "~&PASS: ~A~%" name))
      (progn (incf *bhg-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%" name actual expected))))

(defmacro bhg-case (name &body body)
  "Run BODY; an error in it is recorded as a failure of NAME."
  `(handler-case (progn ,@body)
     (error (e)
       (incf *bhg-fail*)
       (format t "~&FAIL: ~A (error: ~A)~%" ,name e))))

;;; --- Stubs ---

(defvar *bhg-now* 0
  "The stubbed clock, in seconds.")
(defvar *bhg-opened* nil
  "Outputs bar-open-surface was called for, most recent first.")

(defun bhg-register (output)
  "Register a bare per-output state for OUTPUT, as bar-open-surface does."
  (let ((ostate (make-hash-table)))
    (setf (gethash :output ostate) output
          (gethash output *bar-output-states*) ostate)
    ostate))

(setf (symbol-function 'bar-open-surface)
      (lambda (state output)
        (declare (ignore state))
        (push output *bhg-opened*)
        (bhg-register output))
      (symbol-function 'bar-snapshot)
      (lambda () (list :bar-hidden nil))
      (symbol-function 'rwm:zwlr-layer-surface-v1.ack-configure)
      (lambda (&rest args) (declare (ignore args)) nil))

(defun bhg-deadline ()
  (if (boundp '*bar-surface-retry-deadline*)
      (symbol-value '*bar-surface-retry-deadline*)
      120))

(defun bhg-reset (now)
  "Fresh bar process state at time NOW: two outputs, no surfaces, no
retry under way."
  (clrhash *bar-output-states*)
  (clrhash *bar-surface-states*)
  (setf *bar-running* t
        *config* nil
        *bhg-now* now
        *bhg-opened* nil
        (symbol-value '*bar-clock*) (lambda () *bhg-now*)
        (symbol-value '*bar-surfaceless-since*) nil)
  (let ((state (make-hash-table)))
    (setf (gethash :outputs state) (list :out-a :out-b))
    state))

(defun bhg-close (output)
  "Deliver river's closed event to OUTPUT's layer surface."
  (bar-layer-surface-handler (gethash output *bar-output-states*)
                             :fake-layer-surface :closed nil))

(defun bhg-close-all ()
  (dolist (output (loop for o being the hash-keys of *bar-output-states*
                        collect o))
    (bhg-close output)))

(defun bhg-tick-at (state now)
  "Run one bar tick's surface sync at time NOW; return the outputs it opened."
  (setf *bhg-now* now *bhg-opened* nil)
  (bar-sync-visibility state)
  (reverse *bhg-opened*))

;;; --- One output of several closes: unchanged ---

(bhg-case "one output closes while another remains"
  (bhg-reset 1000)
  (bhg-register :out-a)
  (bhg-register :out-b)
  (bhg-close :out-a)
  (bhg-ok "one of two closed: bar keeps running" *bar-running* t)
  (bhg-ok "one of two closed: only that output's state dropped"
          (loop for o being the hash-keys of *bar-output-states* collect o)
          '(:out-b)))

;;; --- The last surface closes ---

(bhg-case "last surface closes"
  (bhg-close :out-b)
  (bhg-ok "last surface closed: bar keeps running" *bar-running* t))

;;; --- Retries back off ---

(bhg-case "retry after the backoff"
  (let ((state (bhg-reset 1000)))
    (bhg-register :out-a)
    (bhg-register :out-b)
    (bhg-close-all)
    (bhg-ok "0.5 s after the last close: no retry yet"
            (bhg-tick-at state 1000.5) nil)
    (bhg-ok "1 s after the last close: both surfaces re-opened"
            (bhg-tick-at state 1001) '(:out-a :out-b))
    (bhg-close-all)
    (bhg-ok "retry refused, 1.5 s later: no retry yet"
            (bhg-tick-at state 1002.5) nil)
    (bhg-ok "retry refused, 2 s later: re-opened"
            (bhg-tick-at state 1003) '(:out-a :out-b))
    (bhg-close-all)
    (bhg-ok "second refusal, 3.5 s later: no retry yet"
            (bhg-tick-at state 1006.5) nil)
    (bhg-ok "second refusal, 4 s later: re-opened"
            (bhg-tick-at state 1007) '(:out-a :out-b))
    (bhg-close-all)
    (bhg-ok "third refusal, 8 s later: re-opened"
            (bhg-tick-at state 1015) '(:out-a :out-b))
    (bhg-close-all)
    (bhg-ok "delay capped: 7.5 s later no retry yet"
            (bhg-tick-at state 1022.5) nil)
    (bhg-ok "delay capped: 8 s later re-opened"
            (bhg-tick-at state 1023) '(:out-a :out-b))
    (bhg-ok "retrying: bar still running" *bar-running* t)))

;;; --- A surface that stays clears the deadline ---

(bhg-case "surface survives"
  (let ((state (bhg-reset 1000)))
    (bhg-register :out-a)
    (bhg-register :out-b)
    (bhg-close-all)
    (bhg-tick-at state 1001)
    (bar-layer-surface-handler (gethash :out-a *bar-output-states*)
                               :fake-layer-surface :configure '(1 0 0))
    (bhg-ok "configured: retry cleared"
            (symbol-value '*bar-surfaceless-since*) nil)
    (bhg-tick-at state (+ 1000 (bhg-deadline) 10))
    (bhg-ok "configured: bar runs past the deadline" *bar-running* t)))

;;; --- No surface by the deadline: the bar stops ---

(bhg-case "deadline passes"
  (let ((state (bhg-reset 2000)))
    (bhg-register :out-a)
    (bhg-register :out-b)
    (bhg-close-all)
    (bhg-tick-at state (+ 2000 (bhg-deadline) -1))
    (bhg-close-all)
    (bhg-ok "just before the deadline: bar keeps running" *bar-running* t)
    (bhg-tick-at state (+ 2000 (bhg-deadline) 1))
    (bhg-ok "past the deadline with no surface: bar stops"
            *bar-running* nil)))

(format t "~&=== ~A passed, ~A failed ===~%" *bhg-pass* *bhg-fail*)
(uiop:quit (if (zerop *bhg-fail*) 0 1))
