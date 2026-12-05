;;; Render timing: milliseconds per full static bar render (the static
;;; layers repainted, as after a size, theme, or focus change) and per
;;; tick redraw (a module change over cached static layers), for an
;;; unpadded bar with no glow and for a focused bar padded for the
;;; active-screen glow, at 1920x34 and 5120x34; and per shadow redraw
;;; for an 800x600 float. Prints the median of 25 runs each. Not a
;;; test: it asserts nothing. It runs against any revision of rhizome,
;;; so the same script times the code before and after a change; a
;;; revision without the glow prints its glow rows as n/a:
;;;
;;;   CL_SOURCE_REGISTRY=<checkout>//: sbcl --non-interactive \
;;;     --load tests/bench/render-timing.lisp
;;;
;;; River and the snapshot are stubbed; pixels go to private buffers.
(ql:quickload :rhizome :silent t)

(in-package #:rhizome)

(configure '(:bar (:enabled nil)))

(defparameter *timing-runs* 25)

(defun timing-now-ms ()
  "A monotonic clock reading in ms, at nanosecond resolution on SBCL."
  #+sbcl (multiple-value-bind (s ns)
             (sb-unix:clock-gettime sb-unix:clock-monotonic)
           (+ (* s 1000d0) (/ ns 1d6)))
  #-sbcl (/ (get-internal-real-time)
            (/ internal-time-units-per-second 1000d0)))

(defun timing-median (thunk)
  "The median wall time in ms of *timing-runs* calls of THUNK, after
one call to warm up."
  (funcall thunk)
  (let ((samples (sort (loop repeat *timing-runs*
                             collect (let ((t0 (timing-now-ms)))
                                       (funcall thunk)
                                       (- (timing-now-ms) t0)))
                       #'<)))
    (nth (floor (length samples) 2) samples)))

(dolist (name '(wl:wl-surface.attach wl:wl-surface.damage wl:wl-surface.commit))
  (setf (symbol-function name) (lambda (&rest args) (declare (ignore args)) nil)))
;; Two outputs; registry name 10 holds keyboard focus.
(setf (symbol-function 'bar-snapshot)
      (lambda () '(:workspace 1 :workspace-count 9 :occupied (1 2 3)
                   :focused-output 10 :output-workspaces ((10 . 1) (11 . 1)))))
(setf *config*
      (merge-plist (default-config)
                   '(:bar (:enabled nil :height 34 :corner-radius 10
                           :active-screen t :active-glow t
                           :modules (:left (:workspaces) :center ()
                                     :right (:clock))))))
(font-ensure-initialized)

(defun timing-bar (width height pad registry-name)
  "(FULL TICK) median ms for the bar of output REGISTRY-NAME, a WIDTH x
HEIGHT body on a surface padded by PAD."
  (let* ((state (make-hash-table))
         (sw (+ width (* 2 pad)))
         (sh (+ height (* 2 pad)))
         (ptr (cffi:foreign-alloc :uint32 :count (* sw sh)
                                          :initial-element 0)))
    (setf (gethash :shm-ptr state) ptr
          (gethash :width state) sw
          (gethash :height state) sh
          (gethash :pad state) pad
          (gethash :registry-name state) registry-name)
    (unwind-protect
         (flet ((render ()
                  (let ((*bar-render-registry-name* registry-name))
                    (%bar-render state))))
           (list (timing-median (lambda ()
                                  ;; drop the cached static layers when
                                  ;; the revision keeps any
                                  (remhash :static-spec state)
                                  (render)))
                 (timing-median #'render)))
      (when (fboundp 'bar-free-static)
        (funcall 'bar-free-static state))
      (cffi:foreign-free ptr))))

(defun timing-glow-bar (width height)
  "(FULL TICK) for the focused bar padded for the glow, or NIL on a
revision without it."
  (when (fboundp 'bar-glow-pad)
    (timing-bar width height (funcall 'bar-glow-pad) 10)))

(defun timing-shadow ()
  "(MS WIDTH HEIGHT) for one shadow redraw of an 800x600 float with a
16 px band."
  (let* ((band 16) (w (+ 800 (* 2 band))) (h (+ 600 (* 2 band)))
         (ptr (cffi:foreign-alloc :uint32 :count (* w h))))
    (unwind-protect
         (list (timing-median
                (lambda ()
                  (decoration-paint ptr w h band band (- band 4)
                                    800 600 (* 255 0.4) 30 30 36)))
               w h)
      (cffi:foreign-free ptr))))

(defun timing-row (label ms)
  "Print one result row: LABEL and MS, or n/a when MS is NIL."
  (if ms
      (format t "~&~32A ~8,2F~%" label ms)
      (format t "~&~32A      n/a~%" label)))

(let ((narrow (timing-bar 1920 34 0 11))
      (wide (timing-bar 5120 34 0 11))
      (narrow-glow (timing-glow-bar 1920 34))
      (wide-glow (timing-glow-bar 5120 34))
      (shadow (timing-shadow)))
  (format t "~&rhizome at ~A~%" (asdf:system-source-directory :rhizome))
  (format t "median of ~D runs, ms~%" *timing-runs*)
  (timing-row "full static bar 1920x34" (first narrow))
  (timing-row "full static bar 5120x34" (first wide))
  (timing-row "full static glow bar 1920x34" (first narrow-glow))
  (timing-row "full static glow bar 5120x34" (first wide-glow))
  (timing-row "tick redraw 1920x34" (second narrow))
  (timing-row "tick redraw 5120x34" (second wide))
  (timing-row "tick redraw glow bar 1920x34" (second narrow-glow))
  (timing-row "tick redraw glow bar 5120x34" (second wide-glow))
  (timing-row (format nil "shadow 800x600 (~Dx~D)" (second shadow)
                      (third shadow))
              (first shadow)))
