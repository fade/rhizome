;;; Tests for the active-screen bar (bar.lisp): under (:bar
;;; :active-screen t) with more than one output, the bar of the output
;;; holding keyboard focus takes the :bar-background-active body, a
;;; :bar-outline-active outline as wide as *state-cues* gives
;;; :bar-active, and, on a padded surface, a glow outside the body.
;;; Every other bar, every bar with the setting off, and the bar of a
;;; single output take the inactive background and the :bar-border
;;; hairline, with no glow. Also covers the cache of the static layers
;;; and the surface padding that holds the glow. Each property has a
;;; control that fails without the change. Text drawing, surface
;;; requests, and the snapshot are stubbed; pixels are drawn into
;;; private buffers. No compositor and no bar process.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Bar off first: the configure calls below must never spawn a bar process.
(configure '(:bar (:enabled nil)))

(defvar *as-pass* 0)
(defvar *as-fail* 0)

(defun as-ok (name actual expected)
  (if (equal actual expected)
      (progn (incf *as-pass*) (format t "~&PASS: ~A~%" name))
      (progn (incf *as-fail*)
             (format t "~&FAIL: ~A (got ~S, wanted ~S)~%" name actual expected))))

(defmacro as-case (name &body body)
  "Run BODY; an error in it is recorded as a failure of NAME."
  `(handler-case (progn ,@body)
     (error (e)
       (incf *as-fail*)
       (format t "~&FAIL: ~A (error: ~A)~%" ,name e))))

(defparameter *as-bar*
  '(:enabled nil :height 34 :margin 8 :corner-radius 10 :opacity 1.0
    :modules (:left (:workspaces) :center () :right ()))
  "The :bar group every case starts from: opaque, so a pixel's colour
is the element's colour unscaled.")

(defun as-config (&optional bar-overrides other-groups)
  "Set *config* to the defaults with *as-bar* and BAR-OVERRIDES merged
into :bar and the plist OTHER-GROUPS over the rest."
  (setf *config* (merge-plist (default-config)
                              (merge-plist
                               (list :bar (merge-plist *as-bar* bar-overrides))
                               other-groups)))
  (clear-theme-cache))

(defun as-rgb-list (element)
  "ELEMENT's colour as the list (R G B)."
  (multiple-value-list (theme-rgb element)))

(defun as-pixel (ptr width x y)
  "The ARGB pixel (X Y) of a WIDTH-wide buffer."
  (cffi:mem-aref ptr :uint32 (+ x (* y width))))

(defun as-alpha (ptr width x y)
  "The alpha byte of pixel (X Y) in a WIDTH-wide buffer."
  (ldb (byte 8 24) (as-pixel ptr width x y)))

(defun as-rgb (ptr width x y)
  "The premultiplied (R G B) of pixel (X Y) in a WIDTH-wide buffer."
  (let ((p (as-pixel ptr width x y)))
    (list (ldb (byte 8 16) p) (ldb (byte 8 8) p) (ldb (byte 8 0) p))))

;;; --- Stubs ---

(defparameter *as-two-heads*
  '(:workspace 1 :workspace-count 3 :occupied (1)
    :focused-output 10 :output-workspaces ((10 . 1) (11 . 1)))
  "Two outputs, registry names 10 and 11; 10 holds keyboard focus.")

(defparameter *as-one-head*
  '(:workspace 1 :workspace-count 3 :occupied (1)
    :focused-output 10 :output-workspaces ((10 . 1)))
  "One output, registry name 10, holding keyboard focus.")

(defvar *as-snapshot* *as-two-heads*
  "What the stubbed bar-snapshot returns.")

(setf (symbol-function 'bar-snapshot) (lambda () *as-snapshot*)
      (symbol-function 'bar-draw-text)
      (lambda (&rest args) (declare (ignore args)) nil)
      (symbol-function 'bar-text-width)
      (lambda (text &key bold) (declare (ignore bold)) (* 8 (length text)))
      (symbol-function 'font-line-height) (lambda () 16))
(dolist (name '(wl:wl-surface.attach wl:wl-surface.damage
                wl:wl-surface.commit))
  (setf (symbol-function name)
        (lambda (&rest args) (declare (ignore args)) nil)))

;;; --- Bars, as bar-open-surface sets them up ---

(defconstant +as-width+ 400)
(defconstant +as-height+ 34)

(defun as-ostate (registry-name pad)
  "A mapped bar state for the output with REGISTRY-NAME: a +as-width+
wide surface padded by PAD around a +as-height+ px body, with a zeroed
pixel buffer."
  (let ((ostate (make-hash-table))
        (width (+ +as-width+ (* 2 pad)))
        (height (+ +as-height+ (* 2 pad))))
    (setf (gethash :registry-name ostate) registry-name
          (gethash :surface ostate) registry-name
          (gethash :pad ostate) pad
          (gethash :width ostate) width
          (gethash :height ostate) height
          (gethash :shm-ptr ostate)
          (cffi:foreign-alloc :uint32 :count (* width height)
                                      :initial-element 0)
          (gethash :mapped ostate) t)
    ostate))

(defun as-free (ostate)
  "Release OSTATE's buffers."
  (when (fboundp 'bar-free-static)
    (funcall 'bar-free-static ostate))
  (cffi:foreign-free (gethash :shm-ptr ostate)))

(defun as-spec (ostate key)
  "KEY of the static spec OSTATE's bar was last painted from."
  (getf (gethash :static-spec ostate) key '%none))

(defun as-pad-lit-p (ostate)
  "True when any pixel outside OSTATE's body, in its pad, is not
transparent."
  (let* ((pad (gethash :pad ostate))
         (w (gethash :width ostate))
         (h (gethash :height ostate))
         (ptr (gethash :shm-ptr ostate)))
    (loop for y below h
          thereis (loop for x below w
                        thereis (and (or (< x pad) (>= x (- w pad))
                                         (< y pad) (>= y (- h pad)))
                                     (plusp (as-alpha ptr w x y)))))))

(defun as-body-rgb (ostate)
  "The colour of OSTATE's body midway down, near its right end, where
no module draws."
  (let ((pad (gethash :pad ostate)))
    (as-rgb (gethash :shm-ptr ostate) (gethash :width ostate)
            (+ pad +as-width+ -40) (+ pad (floor +as-height+ 2)))))

;;; --- Theme elements ---

(as-case "elements"
  (as-config)
  (as-ok "the active bar background is tokyo-night's #392e7a"
         (theme-color :bar-background-active) "#392e7a")
  (as-ok "the inactive bar background follows :bar-background"
         (theme-color :bar-background-inactive) (theme-color :bar-background))
  (as-ok ":screen-active-edge follows :border-focused"
         (theme-color :screen-active-edge) (theme-color :border-focused))
  (as-ok ":bar-outline-active follows :screen-active-edge"
         (theme-color :bar-outline-active) (theme-color :screen-active-edge))
  (as-config '(:background-active "#444444" :background-inactive "#111111"))
  (as-ok "(:bar :background-active) sets the active background"
         (theme-color :bar-background-active) "#444444")
  (as-ok "(:bar :background-inactive) sets the inactive background"
         (theme-color :bar-background-inactive) "#111111")
  (as-config '(:background "#222222"))
  (as-ok "unset, the inactive background takes (:bar :background)"
         (theme-color :bar-background-inactive) "#222222")
  (as-config nil '(:theme (:elements (:bar-outline-active "#ffcc00"))))
  (as-ok "a theme element sets :bar-outline-active"
         (theme-color :bar-outline-active) "#ffcc00"))

;;; --- Non-hue cue ---

(as-case "cue table"
  (as-ok "the cue table gives the active bar 2 px and the inactive 1 px"
         (list (state-cue :bar-active :width) (state-cue :bar-inactive :width))
         '(2 1))
  (as-ok "no hue-only bar pair"
         (find :bar-active (hue-only-state-pairs) :key #'first)
         nil)
  (as-ok "the cue table stays consistent" (state-cue-conflicts) nil)
  (as-ok "control: the pair with equal widths is reported as hue-only"
         (find :bar-active
               (hue-only-state-pairs
                :table (substitute '(:bar-active
                                     :against :bar-inactive
                                     :elements (:bar-outline-active :bar-border)
                                     :cues ((:width 1 1)))
                                   :bar-active *state-cues* :key #'first))
               :key #'first)
         '(:bar-active :bar-inactive)))

;;; --- Which bar is active ---

(as-case "predicate"
  (flet ((active-on (registry-name)
           (let ((*bar-render-registry-name* registry-name))
             (bar-ostate-active-p))))
    (as-config '(:active-screen t))
    (setf *as-snapshot* *as-two-heads*)
    (as-ok "two outputs: the focused output's bar is active"
           (active-on 10) t)
    (as-ok "two outputs: the other bar is inactive" (active-on 11) nil)
    (setf *as-snapshot* *as-one-head*)
    (as-ok "one output: its bar is inactive" (active-on 10) nil)
    (setf *as-snapshot* *as-two-heads*)
    (as-config)
    (as-ok "unset: the focused output's bar is inactive" (active-on 10) nil)
    (as-config '(:active-screen nil))
    (as-ok "NIL: the focused output's bar is inactive" (active-on 10) nil)))

;;; --- Surface padding ---

(as-case "padding"
  (as-config)
  (as-ok "unset: no padding" (bar-glow-pad) 0)
  (as-config '(:active-screen t))
  (as-ok "on: the surface is padded one px past the 8 px glow"
         (bar-glow-pad) 9)
  (as-config '(:active-screen t :active-glow-radius 30))
  (as-ok "the radius is clamped to 12" (bar-glow-radius) 12)
  (as-config '(:active-screen t :active-glow-radius 1))
  (as-ok "and to 4" (bar-glow-radius) 4)
  (as-config '(:active-screen t :active-glow nil))
  (as-ok "(:bar :active-glow nil) turns the glow and its padding off"
         (bar-glow-pad) 0)
  (as-config '(:active-screen t))
  (as-ok "the padding is part of the bar geometry"
         (third (bar-geometry)) 9)
  (multiple-value-bind (side surface-height zone)
      (bar-surface-geometry 34 8 9)
    (as-ok "the surface grows by the pad on every side" surface-height 52)
    (as-ok "the body keeps its place: side margin + pad = margin"
           (+ side 9) 8)
    (as-ok "the reserved area is unchanged: top margin + zone = 3 margins + height"
           (+ side zone) (+ (* 3 8) 34)))
  (multiple-value-bind (side surface-height zone)
      (bar-surface-geometry 34 8 0)
    (as-ok "unpadded, the requests are the ones the bar always sent"
           (list side surface-height zone) (list 8 34 (+ 16 34))))
  (let ((ostate (make-hash-table)))
    (setf (gethash :pad ostate) 9)
    (as-ok "a pointer at surface x 20 is body x 11" (bar-body-x ostate 20) 11))
  (let ((ostate (make-hash-table)))
    (setf (gethash :pad ostate) 9)
    (let ((real-ack (symbol-function 'rwm:zwlr-layer-surface-v1.ack-configure))
          (real-shm (symbol-function 'bar-ensure-shm))
          (real-render (symbol-function 'bar-render)))
      (unwind-protect
           (progn
             (setf (symbol-function 'rwm:zwlr-layer-surface-v1.ack-configure)
                   (lambda (&rest args) (declare (ignore args)) nil)
                   (symbol-function 'bar-ensure-shm)
                   (lambda (&rest args) (declare (ignore args)) t)
                   (symbol-function 'bar-render)
                   (lambda (&rest args) (declare (ignore args)) nil))
             (bar-layer-surface-handler ostate :layer :configure
                                        (list 1 1920 0))
             (as-ok "a configure sizes the surface as the body plus its pad"
                    (gethash :height ostate) 52))
        (setf (symbol-function 'rwm:zwlr-layer-surface-v1.ack-configure)
              real-ack
              (symbol-function 'bar-ensure-shm) real-shm
              (symbol-function 'bar-render) real-render)))))

;;; --- Rendered bars ---

(defun as-render-pair (bar-overrides snapshot)
  "Render the bars of outputs 10 and 11 under BAR-OVERRIDES and
SNAPSHOT, each padded as bar-open-surface pads it; return them as
(FOCUSED OTHER). The caller frees them."
  (as-config bar-overrides)
  (setf *as-snapshot* snapshot)
  (let ((pad (bar-glow-pad)))
    (let ((focused (as-ostate 10 pad))
          (other (as-ostate 11 pad)))
      (bar-render focused)
      (bar-render other)
      (list focused other))))

(as-case "two outputs, active screen on"
  (destructuring-bind (focused other)
      (as-render-pair '(:active-screen t) *as-two-heads*)
    (unwind-protect
         (progn
           (as-ok "the focused bar's body takes :bar-background-active"
                  (as-spec focused :background)
                  (as-rgb-list :bar-background-active))
           (as-ok "and its pixels show it"
                  (as-body-rgb focused) (as-rgb-list :bar-background-active))
           (as-ok "the focused bar's outline takes :bar-outline-active"
                  (as-spec focused :outline) (as-rgb-list :bar-outline-active))
           (as-ok "the focused bar's outline is the :bar-active width"
                  (as-spec focused :outline-width)
                  (state-cue :bar-active :width))
           (as-ok "the focused bar has a glow"
                  (and (as-spec focused :glow) t) t)
           (as-ok "and it lights the pad" (as-pad-lit-p focused) t)
           (as-ok "the other bar's body takes :bar-background-inactive"
                  (as-spec other :background)
                  (as-rgb-list :bar-background-inactive))
           (as-ok "and its pixels show it"
                  (as-body-rgb other) (as-rgb-list :bar-background-inactive))
           (as-ok "the other bar's outline is the :bar-border hairline"
                  (list (as-spec other :outline) (as-spec other :outline-width))
                  (list (as-rgb-list :bar-border)
                        (state-cue :bar-inactive :width)))
           (as-ok "the other bar has no glow" (as-spec other :glow) nil)
           (as-ok "and its pad stays clear" (as-pad-lit-p other) nil)
           (as-ok "control: the two bodies differ"
                  (equal (as-body-rgb focused) (as-body-rgb other)) nil)
           (let* ((pad (gethash :pad focused))
                  (w (gethash :width focused))
                  (y (+ pad +as-height+ -1)))
             (as-ok "the active underline still runs along the focused body's bottom row"
                    (as-pixel (gethash :shm-ptr focused) w
                              (+ pad +as-width+ -40) y)
                    (multiple-value-bind (r g b)
                        (theme-rgb :bar-active-underline)
                      (make-argb r g b)))
             (as-ok "hitboxes are in body coordinates"
                    (every (lambda (hb) (< (third hb) +as-width+))
                           (gethash :hitboxes focused))
                    t)))
      (as-free focused)
      (as-free other))))

(as-case "two outputs, active screen off"
  (destructuring-bind (focused other)
      (as-render-pair nil *as-two-heads*)
    (unwind-protect
         (progn
           (as-ok "unset: the surfaces carry no pad"
                  (gethash :pad focused) 0)
           (as-ok "unset: both bodies take :bar-background-inactive"
                  (list (as-spec focused :background)
                        (as-spec other :background))
                  (list (as-rgb-list :bar-background-inactive)
                        (as-rgb-list :bar-background-inactive)))
           (as-ok "unset: both outlines are the :bar-border hairline"
                  (list (as-spec focused :outline-width)
                        (as-spec other :outline-width))
                  '(1 1))
           (as-ok "unset: no glow" (list (as-spec focused :glow)
                                         (as-spec other :glow))
                  '(nil nil)))
      (as-free focused)
      (as-free other))))

(as-case "one output"
  (destructuring-bind (focused other)
      (as-render-pair '(:active-screen t) *as-one-head*)
    (unwind-protect
         (progn
           (as-ok "one output: its bar takes :bar-background-inactive"
                  (as-spec focused :background)
                  (as-rgb-list :bar-background-inactive))
           (as-ok "one output: the hairline outline"
                  (as-spec focused :outline-width) 1)
           (as-ok "one output: no glow, and the pad stays clear"
                  (list (as-spec focused :glow) (as-pad-lit-p focused))
                  '(nil nil)))
      (as-free focused)
      (as-free other))))

;;; --- Glow shape ---

(as-case "glow shape"
  (as-config '(:active-screen t))
  (let* ((pad (bar-glow-pad))
         (w (+ 200 (* 2 pad))) (h (+ 34 (* 2 pad)))
         (ptr (cffi:foreign-alloc :uint32 :count (* w h) :initial-element 0)))
    (unwind-protect
         (let ((*bar-render-registry-name* 10))
           (setf *as-snapshot* *as-two-heads*)
           (bar-paint-static ptr (bar-static-spec w h pad t))
           (let* ((x (floor w 2))
                  (ramp (loop for y from (1- pad) downto 0
                              collect (as-alpha ptr w x y)))
                  (steps (loop for (a b) on ramp while b collect (- a b))))
             (as-ok "the glow lights the pad" (> (first ramp) 30) t)
             (as-ok "the glow falls off monotonically"
                    (every (lambda (s) (>= s 0)) steps) t)
             (as-ok (format nil "no step between adjacent pixels exceeds 26 (~S)"
                            ramp)
                    (every (lambda (s) (<= s 26)) steps) t)
             (as-ok "nothing is clipped at the padded edge: the outer ring is empty"
                    (+ (loop for i below w
                             sum (+ (as-alpha ptr w i 0)
                                    (as-alpha ptr w i (1- h))))
                       (loop for j below h
                             sum (+ (as-alpha ptr w 0 j)
                                    (as-alpha ptr w (1- w) j))))
                    0)
             (as-ok "the glow reaches round the corner"
                    (plusp (as-alpha ptr w (- pad 2) (- pad 2))) t)))
      (cffi:foreign-free ptr))))

;;; --- The static cache ---

(as-case "static cache"
  (as-config '(:active-screen t))
  (setf *as-snapshot* *as-two-heads*)
  (let* ((pad (bar-glow-pad))
         (bar (as-ostate 10 pad)))
    (unwind-protect
         (progn
           (bar-render bar)
           (let ((layers (gethash :static-ptr bar))
                 (spec (gethash :static-spec bar))
                 (before *rounded-rect-distance-calls*))
             (bar-render bar)
             (as-ok "the same spec gives the same layers"
                    (list (eq layers (gethash :static-ptr bar))
                          (equal spec (gethash :static-spec bar)))
                    '(t t))
             (as-ok "a redraw with the cache leaves the distance field alone"
                    (- *rounded-rect-distance-calls* before) 0)
             (as-ok "bar-static-layer returns the cached layers for an equal spec"
                    (eq (bar-static-layer bar (copy-tree spec)) layers) t))
           ;; focus moves to the other output
           (setf *as-snapshot* (list* :focused-output 11 *as-two-heads*))
           (let ((before *rounded-rect-distance-calls*))
             (bar-render bar)
             (as-ok "a focus change repaints the static layers"
                    (> (- *rounded-rect-distance-calls* before) 0) t)
             (as-ok "and the bar now takes the inactive body, without a glow"
                    (list (as-spec bar :background) (as-spec bar :glow)
                          (as-body-rgb bar) (as-pad-lit-p bar))
                    (list (as-rgb-list :bar-background-inactive) nil
                          (as-rgb-list :bar-background-inactive) nil)))
           (let ((*bar-static-cache-enabled* nil)
                 (before *rounded-rect-distance-calls*))
             (bar-render bar)
             (as-ok "control: without the cache a redraw computes the field"
                    (>= (- *rounded-rect-distance-calls* before)
                        (* (gethash :width bar) (gethash :height bar)))
                    t)))
      (setf *as-snapshot* *as-two-heads*)
      (as-free bar))))

(format t "~&=== ~D passed, ~D failed ===~%" *as-pass* *as-fail*)
(uiop:quit (if (zerop *as-fail*) 0 1))
