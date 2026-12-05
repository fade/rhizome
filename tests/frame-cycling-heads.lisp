;;; Tests for fnext and fprev across outputs:
;;;
;;; - two tiled outputs: the order of the stops, the start taken from
;;;   the focused output, wrapping in both directions, and fprev as the
;;;   exact reverse;
;;; - a scroll ribbon between two tiled outputs gives no stop in either
;;;   direction, its ribbon state is unchanged, and no ribbon window
;;;   takes focus;
;;; - starting on a ribbon output moves to the next output's first stop
;;;   (fprev: the previous output's last stop);
;;; - a lone ribbon output whose dormant frame tree is split: fnext and
;;;   fprev return NIL and leave keyboard focus where it was;
;;; - an output showing a fullscreen window: that window is its only
;;;   stop and landing there focuses it, tiled or floating;
;;; - (:frames (:cycle-skips-empty t)) across outputs;
;;; - a floating workspace gives no stop;
;;; - o in the prefix map runs fnext, under the default escape and
;;;   after set-prefix-key moves the escape.
;;;
;;; River requests are stubbed and recorded.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; The tests stub all-seats with :seat, which is no seat object; give
;; current-output a focused window and a pointer output it can read
(setf (symbol-function 'focused-window)
      (lambda () (find-if #'window-focused-p (all-windows)))
      (symbol-function 'pointer-output)
      (lambda () nil))

(configure '(:bar (:enabled nil)))

(let ((pass 0) (fail 0) (focused '()) (cleared 0))
  (labels ((ok (name actual expected)
             (if (equal actual expected)
                 (progn (incf pass)
                        (format t "~&PASS: ~A~%" name))
                 (let ((*print-circle* t) (*print-level* 3)
                       (*print-length* 8))
                   (incf fail)
                   (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                           name actual expected))))
           (stub-protocol ()
             (dolist (fn '(message show-message message-hide
                           request-manage-dirty reassert-seat-focus
                           propose-window-dimensions set-window-tiled-state
                           mark-key-grabs-dirty))
               (setf (symbol-function fn)
                     (lambda (&rest args) (declare (ignore args)) nil)))
             (setf (symbol-function 'all-seats) (lambda () '(:seat)))
             (setf (symbol-function 'focus-window)
                   (lambda (win seat &rest more)
                     (declare (ignore seat more))
                     (dolist (w (all-windows))
                       (setf (window-focused-p w) (eq w win)))
                     (push win focused)))
             (setf (symbol-function 'clear-focus)
                   (lambda (seat)
                     (declare (ignore seat))
                     (incf cleared))))
           (fresh-world ()
             (setf *windows* (make-hash-table)
                   *outputs* (make-hash-table)
                   *output-workspace* (make-hash-table)
                   *window-workspace* (make-hash-table)
                   *minimized-windows* (make-hash-table)
                   *frame-trees* (make-hash-table :test 'equal)
                   *current-frames* (make-hash-table :test 'equal)
                   *scroll-states* (make-hash-table :test 'equal)
                   *workspace-types* (make-hash-table :test 'equal)
                   *selected-output* nil
                   *key-sequence-output* nil
                   *expose-active* nil)
             (configure '(:frames (:cycle-skips-empty nil)))
             (setf focused '() cleared 0))
           (new-output (proxy x)
             (let ((out (make-instance 'rhizome-output :proxy proxy
                                                       :x x :y 0
                                                       :width 1280
                                                       :height 800)))
               (setf (gethash proxy *outputs*) out)
               out))
           (new-window (proxy output)
             (let ((w (make-instance 'rhizome-window :proxy proxy)))
               (setf (gethash proxy *windows*) w
                     (window-output w) output)
               (assign-window-workspace w 1)
               w))
           (two-frames (output left right)
             ;; Two side-by-side leaves holding LEFT and RIGHT (either
             ;; may be NIL for an empty leaf)
             (set-workspace-tree output 1 '((0 0 640 800) (640 0 640 800))
                                 (remove nil (list left right)))
             (let ((leaves (frame-leaves (frame-tree-for output 1))))
               (when (and right (not left))
                 (frame-remove-window right)
                 (frame-push-window right (second leaves)))
               (setf (frame-user-split (frame-tree-for output 1)) t)
               leaves))
           (one-frame (output win)
             (set-workspace-tree output 1 '((0 0 1280 800)) (list win))
             (frame-leaves (frame-tree-for output 1)))
           (make-ribbon (output wins)
             ;; A ribbon over a split dormant tree whose leaves are
             ;; empty: the windows sit in the columns, frameless
             (set-workspace-tree output 1 '((0 0 640 800) (640 0 640 800))
                                 '())
             (dolist (w wins) (frame-remove-window w))
             (setf (gethash (frame-key output 1) *scroll-states*)
                   (list :columns wins :scroll-x 0 :column-width 640
                         :prev-layout nil)))
           (focus-only (win)
             (dolist (w (all-windows))
               (setf (window-focused-p w) (eq w win))))
           (fnext () (focus-next-frame (current-output)))
           (fprev () (focus-previous-frame (current-output)))
           (focus-name ()
             (let ((w (find-if #'window-focused-p (all-windows))))
               (and w (window-proxy w)))))
    (macrolet ((check (name actual expected)
                 `(handler-case (ok ,name ,actual ,expected)
                    (error (e)
                      (incf fail)
                      (format t "~&FAIL: ~A (error ~A)~%" ,name e)))))

      (stub-protocol)

      ;; --- two tiled outputs: [a | b] on the left, [c | d] on the
      ;; right, the right one registered first ---
      (fresh-world)
      (let* ((right (new-output :right 1280))
             (left (new-output :left 0))
             (a (new-window :a left)) (b (new-window :b left))
             (c (new-window :c right)) (d (new-window :d right)))
        (declare (ignorable right))
        (two-frames left a b)
        (two-frames right c d)
        (focus-only a)
        (check "two outputs: fnext walks the left output, then the right"
               (loop repeat 3 do (fnext) collect (focus-name))
               '(:b :c :d))
        (check "two outputs: fnext wraps from the last output to the first"
               (progn (fnext) (focus-name)) :a)
        (check "two outputs: the keyboard output follows the stop"
               (progn (fnext) (fnext) (eq (current-output) right)) t)
        (check "two outputs: fprev walks the same stops in reverse"
               (progn (focus-only a)
                      (loop repeat 4 do (fprev) collect (focus-name)))
               '(:d :c :b :a))
        ;; The left output's stored frame is b's; focus sits on c
        (setf (gethash (frame-key left 1) *current-frames*)
              (window-frame b))
        (focus-only c)
        (check "two outputs: the cycle starts from the focused output"
               (progn (fnext) (focus-name)) :d)
        (focus-only c)
        (check "two outputs: fprev from the focused output's first stop"
               (progn (fprev) (focus-name)) :b)
        (check "two outputs: fnext returns the frame it focused"
               (progn (focus-only a) (eq (fnext) (window-frame b))) t))

      ;; --- a ribbon between two tiled outputs ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (mid (new-output :mid 1280))
             (right (new-output :right 2560))
             (a (new-window :a left)) (b (new-window :b left))
             (r1 (new-window :r1 mid)) (r2 (new-window :r2 mid))
             (c (new-window :c right)))
        (two-frames left a b)
        (make-ribbon mid (list r1 r2))
        (one-frame right c)
        (let* ((state (gethash (frame-key mid 1) *scroll-states*))
               (before (copy-tree state)))
          (focus-only b)
          (check "ribbon between: fnext passes over the ribbon output"
                 (progn (fnext) (focus-name)) :c)
          (check "ribbon between: fnext wraps to the first output"
                 (progn (fnext) (focus-name)) :a)
          (focus-only c)
          (check "ribbon between: fprev passes over the ribbon output"
                 (progn (fprev) (focus-name)) :b)
          (check "ribbon between: the ribbon state is unchanged"
                 (list (eq (gethash (frame-key mid 1) *scroll-states*) state)
                       (equal state before))
                 '(t t))
          (check "ribbon between: no ribbon window took focus"
                 (intersection focused (list r1 r2)) nil)

          ;; --- starting on the ribbon output ---
          (setf focused '())
          (focus-only r1)
          (check "start on a ribbon: fnext goes to the next output's first stop"
                 (progn (fnext) (focus-name)) :c)
          (focus-only r1)
          (check "start on a ribbon: fprev goes to the previous output's last stop"
                 (progn (fprev) (focus-name)) :b)
          (check "start on a ribbon: the ribbon state is unchanged"
                 (equal (gethash (frame-key mid 1) *scroll-states*) before)
                 t)
          (check "start on a ribbon: no ribbon window took focus"
                 (intersection focused (list r1 r2)) nil)))

      ;; --- a lone ribbon output over a split dormant tree ---
      (fresh-world)
      (let* ((only (new-output :only 0))
             (r1 (new-window :r1 only)) (r2 (new-window :r2 only)))
        (make-ribbon only (list r1 r2))
        (let ((before (copy-tree (gethash (frame-key only 1)
                                          *scroll-states*))))
          (focus-only r1)
          (check "lone ribbon: fnext returns NIL" (fnext) nil)
          (check "lone ribbon: fprev returns NIL" (fprev) nil)
          (check "lone ribbon: keyboard focus stays on the ribbon window"
                 (list (focus-name) cleared focused) '(:r1 0 nil))
          (check "lone ribbon: the ribbon state is unchanged"
                 (equal (gethash (frame-key only 1) *scroll-states*) before)
                 t)))

      ;; --- an output showing a fullscreen window ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (a (new-window :a left)) (b (new-window :b left))
             (c (new-window :c right)) (d (new-window :d right)))
        (two-frames left a b)
        (let ((right-leaves (two-frames right c d)))
          (setf (window-fullscreen-p d) t)
          (focus-only b)
          (check "fullscreen: the fullscreen window is the output's only stop"
                 (progn (fnext) (focus-name)) :d)
          (check "fullscreen: landing makes its frame current"
                 (eq (current-frame-for right 1) (second right-leaves)) t)
          (check "fullscreen: the keyboard output follows"
                 (eq *selected-output* right) t)
          (check "fullscreen: fnext leaves the fullscreen output"
                 (progn (fnext) (focus-name)) :a)
          (check "fullscreen: fprev lands on the fullscreen window"
                 (progn (fprev) (focus-name)) :d)
          (check "fullscreen: no frame behind it took focus"
                 (member c focused) nil)
          ;; A minimized fullscreen window hides nothing
          (setf (window-minimized-p d) t)
          (focus-only b)
          (check "fullscreen: a minimized fullscreen window gives no stop"
                 (progn (fnext) (focus-name)) :c)
          (setf (window-minimized-p d) nil
                (window-fullscreen-p d) nil)
          ;; A fullscreen float holds no frame
          (let ((f (new-window :f right)))
            (setf (window-floating-p f) t
                  (window-fullscreen-p f) t
                  *selected-output* nil)
            (focus-only b)
            (check "fullscreen float: fnext lands on the float"
                   (progn (fnext) (focus-name)) :f)
            (check "fullscreen float: the keyboard output follows"
                   (eq *selected-output* right) t)
            (check "fullscreen float: fnext then leaves the output"
                   (progn (fnext) (focus-name)) :a))))

      ;; --- (:frames (:cycle-skips-empty t)) across outputs:
      ;; [a | empty] on the left, [empty | c] on the right ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (a (new-window :a left))
             (c (new-window :c right)))
        (let ((left-leaves (two-frames left a nil))
              (right-leaves (two-frames right nil c)))
          (focus-only a)
          (check "empty frames are stops by default, across outputs"
                 (list (eq (fnext) (second left-leaves))
                       (eq (fnext) (first right-leaves))
                       (progn (fnext) (focus-name)))
                 '(t t :c))
          (configure '(:frames (:cycle-skips-empty t)))
          (focus-only a)
          (check "cycle-skips-empty: fnext passes empty frames on both outputs"
                 (progn (fnext) (focus-name)) :c)
          (check "cycle-skips-empty: fnext wraps to the first output"
                 (progn (fnext) (focus-name)) :a)
          (check "cycle-skips-empty: fprev passes empty frames too"
                 (progn (fprev) (focus-name)) :c)
          (configure '(:frames (:cycle-skips-empty nil)))))

      ;; --- a floating workspace between two tiled outputs ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (mid (new-output :mid 1280))
             (right (new-output :right 2560))
             (a (new-window :a left)) (b (new-window :b left))
             (fl (new-window :fl mid))
             (c (new-window :c right)))
        (two-frames left a b)
        (set-workspace-tree mid 1 '((0 0 640 800) (640 0 640 800)) '())
        (setf (gethash (frame-key mid 1) *workspace-types*) :floating
              (window-floating-p fl) t)
        (one-frame right c)
        (focus-only b)
        (check "floating workspace: fnext passes over it"
               (progn (fnext) (focus-name)) :c)
        (check "floating workspace: fprev passes over it"
               (progn (fprev) (focus-name)) :b)
        (check "floating workspace: no stop focused its window"
               (member fl focused) nil))

      ;; --- o in the prefix map ---
      (fresh-world)
      (setup-default-prefix-bindings)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (a (new-window :a left))
             (c (new-window :c right))
             (o (make-key 111)))
        (one-frame left a)
        (one-frame right c)
        (flet ((press-o ()
                 (multiple-value-bind (binding where)
                     (keymap-lookup *prefix-map* o)
                   (and where
                        (call-binding binding (make-key-event o))))
                 (focus-name)))
          (check "o is documented in the default prefix map"
                 (keymap-binding-doc *default-prefix-map* o) "next frame")
          (check "o resolves through the prefix map to the default layer"
                 (eq (nth-value 1 (keymap-lookup *prefix-map* o))
                     *default-prefix-map*)
                 t)
          (focus-only a)
          (check "o under the default escape runs fnext across outputs"
                 (press-o) :c)
          (set-prefix-key "C-'")
          (check "set-prefix-key moves the escape to the prefix map"
                 (key-binding 39 '(:ctrl)) '*prefix-map*)
          (check "o still resolves after the escape moves"
                 (keymap-binding-doc *prefix-map* o) "next frame")
          (check "o after the escape moves runs fnext"
                 (press-o) :a)
          (set-prefix-key "C-t"))))

    (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
    (unless (zerop fail)
      (uiop:quit 1))))
