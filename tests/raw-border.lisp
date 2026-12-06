;;; Tests for the raw-mode indicator's width and colours:
;;;   - the raw border's default width;
;;;   - the configured (:theme :border-raw-width) and its upper bound;
;;;   - the floor that keeps the raw border wider than the focused border;
;;;   - the :raw-marker element, which colours the bar's RAW marker
;;;     apart from the :border-raw outline.
;;; The window is a fake and the bar snapshot is stubbed.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; Bar off first: the configure calls below must never spawn a bar process.
(configure '(:bar (:enabled nil)))

(defvar *rb-pass* 0)
(defvar *rb-fail* 0)

(defmacro rb-ok (name actual expected)
  "Record NAME as passed when ACTUAL is EQUAL to EXPECTED. An error in
either form is a failure of NAME, not a crash of the suite."
  `(let ((got (handler-case ,actual
                (error (e) (list :error (princ-to-string e)))))
         (want (handler-case ,expected
                 (error (e) (list :expected-error (princ-to-string e))))))
     (if (equal got want)
         (progn (incf *rb-pass*) (format t "~&PASS: ~A~%" ,name))
         (progn (incf *rb-fail*)
                (format t "~&FAIL: ~A (got ~S, wanted ~S)~%" ,name got want)))))

(defun rb-fresh-config (&rest groups)
  "Reset *config* to the defaults with the bar off, then configure
GROUPS."
  (setf *config* (default-config))
  (configure '(:bar (:enabled nil)))
  (when groups
    (configure groups))
  (clear-theme-cache))

(defun rb-raw-width (&rest theme)
  "The border width of a raw window under the defaults plus the :theme
keys THEME."
  (if theme
      (rb-fresh-config :theme theme)
      (rb-fresh-config))
  (window-border-width
   (make-instance 'rhizome-window :proxy :rb-raw :raw :raw)))

(defun rb-cue-table (focused-width raw-width)
  "A window cue table with a FOCUSED-WIDTH px focused border and a
RAW-WIDTH px :window-raw cue."
  `((:window-focused
     :against :window-unfocused
     :elements (:border-focused :border-unfocused)
     :cues ((:width ,focused-width 1)))
    (:window-raw
     :against :window-focused
     :elements (:border-raw :border-focused)
     :cues ((:width ,raw-width ,focused-width)))))

(defun rb-marker-colour ()
  "The colour of the bar's RAW marker while the focused window is raw."
  (let ((real-snapshot (symbol-function 'bar-snapshot)))
    (setf (symbol-function 'bar-snapshot) (lambda () '(:raw t)))
    (unwind-protect (second (first (bar-module-raw)))
      (setf (symbol-function 'bar-snapshot) real-snapshot))))

(handler-bind ((warning #'muffle-warning))
  ;; --- width: the default ---
  (rb-ok "the cue table's raw width is 3 px" (state-cue :window-raw :width) 3)
  (rb-ok "a raw window's border is 3 px by default" (rb-raw-width) 3)
  (rb-ok "the default raw border is wider than the focused border"
         (> (rb-raw-width) (border-width t)) t)

  ;; --- width: the configured key ---
  (rb-ok "(:theme :border-raw-width) 5 gives a 5 px raw border"
         (rb-raw-width :border-raw-width 5) 5)
  (rb-ok "(:theme :border-raw-width) 6 gives a 6 px raw border"
         (rb-raw-width :border-raw-width 6) 6)

  ;; --- width: never as narrow as the focused border ---
  (rb-ok "a width equal to the focused border is raised to focused + 1"
         (rb-raw-width :border-raw-width (border-width t))
         (1+ (border-width t)))
  (rb-ok "a width under the focused border is raised to focused + 1"
         (rb-raw-width :border-raw-width 1) (1+ (border-width t)))
  (rb-ok "a width of 0 is raised to focused + 1"
         (rb-raw-width :border-raw-width 0) (1+ (border-width t)))
  (rb-ok "a width that is not an integer gives the default"
         (rb-raw-width :border-raw-width :thick) 3)
  (rb-ok "a negative width gives the default"
         (rb-raw-width :border-raw-width -4) 3)
  (rb-ok "a width of nil gives the default"
         (rb-raw-width :border-raw-width nil) 3)
  (rb-fresh-config)
  (rb-ok "every drawn state still carries a non-hue cue"
         (hue-only-state-pairs) nil)

  ;; --- the RAW marker's own element ---
  (rb-fresh-config)
  (rb-ok ":raw-marker is a theme element"
         (and (member :raw-marker (theme-element-names)) t) t)
  (rb-ok ":raw-marker resolves to the :warning colour by default"
         (theme-color :raw-marker) (theme-color :warning))
  (rb-fresh-config :theme '(:elements (:border-raw "#8a7800")))
  (rb-ok ":raw-marker keeps the :warning colour when :border-raw is set"
         (theme-color :raw-marker) (theme-color :warning))
  (rb-ok ":raw-marker is not the configured :border-raw colour"
         (equal (theme-color :raw-marker) "#8a7800") nil)
  (rb-ok "the bar's RAW marker takes the :raw-marker colour"
         (rb-marker-colour) (theme-color :raw-marker))
  (rb-ok "the bar's RAW marker is not dimmed with the raw border"
         (equal (rb-marker-colour) "#8a7800") nil)
  (rb-fresh-config :theme '(:elements (:raw-marker "#123456")))
  (rb-ok "a configured :raw-marker colours the bar's RAW marker"
         (rb-marker-colour) "#123456")
  (rb-ok "a configured :raw-marker leaves the raw border colour alone"
         (theme-color :border-raw) (theme-color :warning))
  (rb-fresh-config))

(handler-bind ((warning #'muffle-warning))
  ;; --- width: the upper bound ---
  (rb-ok "the raw border cap is 16 px" *raw-border-max-width* 16)
  (rb-ok "a width over the cap draws at the cap"
         (rb-raw-width :border-raw-width 100) 16)

  ;; --- width: a cue table with other focused widths ---
  (rb-ok "a 4 px focused border raises the default raw border to 5 px"
         (let ((*state-cues* (rb-cue-table 4 3)))
           (rb-raw-width))
         5)
  (rb-ok "under a 1 px focused border, a width of 0 gives the cue width"
         (let ((*state-cues* (rb-cue-table 1 3)))
           (rb-raw-width :border-raw-width 0))
         3)
  (rb-ok "under a 1 px focused border, a negative width gives the cue width"
         (let ((*state-cues* (rb-cue-table 1 3)))
           (rb-raw-width :border-raw-width -4))
         3)
  (rb-fresh-config))

(format t "~&=== ~A passed, ~A failed ===~%" *rb-pass* *rb-fail*)
(uiop:quit (if (zerop *rb-fail*) 0 1))
