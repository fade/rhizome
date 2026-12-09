;;; Tests for fnext and fprev across outputs:
;;;
;;; - two tiled outputs: the order of the stops, the start taken from
;;;   the focused output, wrapping in both directions, and fprev as the
;;;   exact reverse;
;;; - a scroll ribbon between two tiled outputs has no stop in either
;;;   direction, its ribbon state is unchanged, and no ribbon window
;;;   takes focus;
;;; - starting on a ribbon output moves to the first stop after it
;;;   (fprev: the last stop before it);
;;; - a fullscreen ribbon column in view is its output's stop; one
;;;   scrolled out of view is not;
;;; - a lone ribbon output whose dormant frame tree is split: fnext and
;;;   fprev return NIL and leave keyboard focus where it was;
;;; - an output showing a fullscreen window: fnext and fprev enter the
;;;   output on it, tiled or floating, then stop on the output's other
;;;   frames, and landing on one of those takes the window out of
;;;   fullscreen; a fullscreen window its frame does not show is no
;;;   stop;
;;; - a fullscreen window on each output, one behind a minimized front
;;;   window, and one on a lone output: o, O and the arrows reach the
;;;   other frames and take the window out of fullscreen;
;;; - a fullscreen float is a stop on a ribbon or floating workspace;
;;; - expose hides only the output it is open on;
;;; - focus on a window that is no stop: fnext lands on the output's
;;;   first stop, fprev on its last;
;;; - (:frames (:cycle-skips-empty t)) across outputs;
;;; - a floating workspace has no stop;
;;; - a frame whose only window is minimized shows no window, the
;;;   arrows into it never focus that window, and fnext and fprev
;;;   leave it; a minimized window in front of another is not shown;
;;; - the :fnext and :fprev commands given no output start from the
;;;   focused output;
;;; - o in the prefix map runs fnext, under the default prefix key and
;;;   after set-prefix-key moves it.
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
                     (incf cleared)))
             ;; Expose takes the keyboard through prefix mode: open it
             ;; without a capture surface
             (setf (symbol-function 'enter-prefix-mode)
                   (lambda (&rest args)
                     (declare (ignore args))
                     (setf *prefix-mode-active* t)))
             (configure '(:animations (:enabled nil))))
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
                   *expose-active* nil
                   *expose-saved* nil
                   *expose-order* nil
                   *prefix-mode-active* nil
                   *pending-fullscreen-requests* nil)
             (configure '(:frames (:cycle-skips-empty nil)))
             (setf focused '() cleared 0))
           (expose-output-now ()
             (let ((sym (find-symbol "*EXPOSE-OUTPUT*" '#:rhizome)))
               (and sym (boundp sym) (symbol-value sym))))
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
           (new-float (proxy output &key fullscreen)
             (let ((w (new-window proxy output)))
               (setf (window-floating-p w) t
                     (window-fullscreen-p w) fullscreen)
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
        (two-frames left a b)
        (two-frames right c d)
        (focus-only a)
        (check "two outputs: fnext walks the left output, then the right"
               (loop repeat 3 do (fnext) collect (focus-name))
               '(:b :c :d))
        (check "two outputs: fnext wraps from the last output to the first"
               (progn (fnext) (focus-name)) :a)
        (check "two outputs: the keyboard output follows the stop"
               (progn (fnext) (fnext) (eq *selected-output* right)) t)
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
        (check "two outputs: fprev crosses to the previous output's last stop"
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
          (check "start on a ribbon: fnext goes to the first stop after it"
                 (progn (fnext) (focus-name)) :c)
          (focus-only r1)
          (check "start on a ribbon: fprev goes to the last stop before it"
                 (progn (fprev) (focus-name)) :b)
          (check "start on a ribbon: the ribbon state is unchanged"
                 (equal (gethash (frame-key mid 1) *scroll-states*) before)
                 t)
          (check "start on a ribbon: no ribbon window took focus"
                 (intersection focused (list r1 r2)) nil)

          ;; --- a fullscreen float on the ribbon output is a stop ---
          (let ((fs (new-float :fs mid :fullscreen t)))
            (setf focused '())
            (focus-only b)
            (check "ribbon with a fullscreen float: fnext lands on the float"
                   (progn (fnext) (focus-name)) :fs)
            (check "ribbon with a fullscreen float: fnext then leaves the output"
                   (progn (fnext) (focus-name)) :c)
            (check "ribbon with a fullscreen float: fprev lands on the float"
                   (progn (fprev) (focus-name)) :fs)
            (check "ribbon with a fullscreen float: the ribbon state is unchanged"
                   (equal (gethash (frame-key mid 1) *scroll-states*) before)
                   t)
            (check "ribbon with a fullscreen float: no ribbon column took focus"
                   (intersection focused (list r1 r2)) nil)
            (remhash (window-proxy fs) *windows*))))

      ;; --- a ribbon whose on-screen column window is fullscreen:
      ;; [a | b] tiled on the left; on the right, columns r1 and r2 in
      ;; view and r3 scrolled out of it ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (a (new-window :a left)) (b (new-window :b left))
             (r1 (new-window :r1 right)) (r2 (new-window :r2 right))
             (r3 (new-window :r3 right)))
        (two-frames left a b)
        (make-ribbon right (list r1 r2 r3))
        (setf (window-fullscreen-p r1) t)
        (focus-only b)
        (check "ribbon fullscreen column: fnext from the last frame lands on it"
               (progn (fnext) (focus-name)) :r1)
        (check "ribbon fullscreen column: the keyboard output follows"
               (eq *selected-output* right) t)
        (check "ribbon fullscreen column: fnext then leaves the output"
               (progn (fnext) (focus-name)) :a)
        (check "ribbon fullscreen column: fprev lands on it"
               (progn (fprev) (focus-name)) :r1)
        (check "ribbon fullscreen column: no other column took focus"
               (intersection focused (list r2 r3)) nil)
        ;; A fullscreen column scrolled out of view is no stop
        (setf (window-fullscreen-p r1) nil
              (window-fullscreen-p r3) t
              focused '())
        (focus-only b)
        (check "ribbon fullscreen column out of view: fnext passes over the ribbon"
               (progn (fnext) (focus-name)) :a)
        (check "ribbon fullscreen column out of view: it never took focus"
               (member r3 focused) nil))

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
          (check "fullscreen: fnext enters the output on the fullscreen window"
                 (progn (fnext) (focus-name)) :d)
          (check "fullscreen: landing makes its frame current"
                 (eq (gethash (frame-key right 1) *current-frames*)
                     (second right-leaves))
                 t)
          (check "fullscreen: the keyboard output follows"
                 (eq *selected-output* right) t)
          (check "fullscreen: no window behind it took focus"
                 (member c focused) nil)
          (check "fullscreen: landing on it keeps it fullscreen"
                 (window-fullscreen-p d) t)
          (focus-only a)
          (check "fullscreen: fprev enters the output on the fullscreen window"
                 (progn (fprev) (focus-name)) :d)
          (check "fullscreen: fnext then reaches the output's other frame"
                 (progn (fnext) (focus-name)) :c)
          (check "fullscreen: landing there takes the window out of fullscreen"
                 (list (window-fullscreen-p d)
                       (and (member d *pending-fullscreen-requests*) t))
                 '(nil t))
          ;; A minimized fullscreen window hides nothing
          (setf (window-fullscreen-p d) t
                (window-minimized-p d) t)
          (focus-only b)
          (check "fullscreen: a minimized fullscreen window gives no stop"
                 (progn (fnext) (focus-name)) :c)
          (setf (window-minimized-p d) nil
                (window-fullscreen-p d) nil)
          ;; A fullscreen float holds no frame
          (let ((f (new-float :f right :fullscreen t)))
            (setf *selected-output* nil)
            (focus-only b)
            (check "fullscreen float: fnext lands on the float"
                   (progn (fnext) (focus-name)) :f)
            (check "fullscreen float: the keyboard output follows"
                   (eq *selected-output* right) t)
            (check "fullscreen float: fnext then reaches the output's first frame"
                   (progn (fnext) (focus-name)) :c)
            (check "fullscreen float: landing there takes it out of fullscreen"
                   (window-fullscreen-p f) nil)
            (remhash (window-proxy f) *windows*))))

      ;; --- a fullscreen window on each output: [em | k4] on the left
      ;; with em fullscreen, ko fullscreen alone on the right ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (em (new-window :em left)) (k4 (new-window :k4 left))
             (ko (new-window :ko right)))
        (let ((leaves (two-frames left em k4)))
          (one-frame right ko)
          (flet ((reset ()
                   (setf (window-fullscreen-p em) t
                         (window-fullscreen-p ko) t
                         (gethash (frame-key left 1) *current-frames*)
                         (first leaves)
                         *pending-fullscreen-requests* nil)
                   (focus-only em)))
            (reset)
            (check "both fullscreen: o from the fullscreen window reaches the other frame"
                   (progn (fnext) (focus-name)) :k4)
            (check "both fullscreen: o there takes the window out of fullscreen"
                   (window-fullscreen-p em) nil)
            (check "both fullscreen: the other output stays fullscreen"
                   (window-fullscreen-p ko) t)
            (check "both fullscreen: o then moves on to the next output"
                   (progn (fnext) (focus-name)) :ko)
            (reset)
            (check "both fullscreen: O from the fullscreen window reaches the other frame"
                   (progn (fprev) (focus-name)) :k4)
            (check "both fullscreen: O there takes the window out of fullscreen"
                   (window-fullscreen-p em) nil)
            (reset)
            (focus-only ko)
            (check "both fullscreen: o from the other output enters on the fullscreen window, then the frame"
                   (loop repeat 2 do (fnext) collect (focus-name))
                   '(:em :k4))
            (reset)
            (focus-frame-direction left 1 :right)
            (check "both fullscreen: Right from the fullscreen window focuses the other frame"
                   (list (focus-name)
                         (eq (current-frame-for left 1) (second leaves)))
                   '(:k4 t))
            (check "both fullscreen: Right takes the window out of fullscreen"
                   (list (window-fullscreen-p em) (window-fullscreen-p ko))
                   '(nil t))
            (reset)
            (setf (gethash (frame-key left 1) *current-frames*)
                  (second leaves))
            (focus-only k4)
            (focus-frame-direction left 1 :left)
            (check "both fullscreen: Left into the fullscreen window's frame keeps it fullscreen"
                   (list (focus-name) (window-fullscreen-p em))
                   '(:em t)))))

      ;; --- a fullscreen window behind a minimized front window: the
      ;; left frame holds mw (minimized) in front of em (fullscreen),
      ;; k4 is in the right frame; ko on the other output ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (em (new-window :em left)) (k4 (new-window :k4 left))
             (mw (new-window :mw left))
             (ko (new-window :ko right)))
        (let ((leaves (two-frames left em k4)))
          (one-frame right ko)
          (frame-remove-window mw)
          (frame-push-window mw (first leaves))
          (setf (window-minimized-p mw) t
                (window-fullscreen-p em) t)
          (focus-only em)
          (check "behind a minimized window: setup, the frame shows em"
                 (eq (frame-current-window (first leaves)) em) t)
          (check "behind a minimized window: o reaches the other frame"
                 (progn (fnext) (focus-name)) :k4)
          (check "behind a minimized window: fullscreen is cleared"
                 (window-fullscreen-p em) nil)
          (check "behind a minimized window: the minimized window never took focus"
                 (member mw focused) nil)))

      ;; --- one output, [a | b] with a fullscreen ---
      (fresh-world)
      (let* ((only (new-output :only 0))
             (a (new-window :a only)) (b (new-window :b only)))
        (two-frames only a b)
        (setf (window-fullscreen-p a) t)
        (focus-only a)
        (check "one output fullscreen: o reaches the other frame"
               (progn (fnext) (focus-name)) :b)
        (check "one output fullscreen: fullscreen is cleared"
               (window-fullscreen-p a) nil)
        (check "one output fullscreen: o then cycles back"
               (progn (fnext) (focus-name)) :a))

      ;; --- a fullscreen window its frame does not show: the right
      ;; output's first frame holds n, then w (flagged fullscreen),
      ;; and shows n ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (a (new-window :a left)) (b (new-window :b left))
             (n (new-window :n right)) (w (new-window :w right))
             (c (new-window :c right)))
        (two-frames left a b)
        (let ((shared (first (two-frames right n c))))
          (setf (frame-windows shared) (list n w)
                (window-frame w) shared
                (window-fullscreen-p w) t)
          (focus-only b)
          (check "hidden fullscreen: setup, the frame shows n"
                 (eq (frame-current-window shared) n) t)
          (check "hidden fullscreen: its output keeps its frame stops"
                 (loop repeat 3 do (fnext) collect (focus-name))
                 '(:n :c :a))
          (check "hidden fullscreen: the hidden window never took focus"
                 (member w focused) nil)))

      ;; --- a fullscreen float on a floating workspace is a stop ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (mid (new-output :mid 1280))
             (right (new-output :right 2560))
             (a (new-window :a left)) (b (new-window :b left))
             (fl (new-float :fl mid))
             (c (new-window :c right)))
        (new-float :fs mid :fullscreen t)
        (two-frames left a b)
        (set-workspace-tree mid 1 '((0 0 640 800) (640 0 640 800)) '())
        (setf (gethash (frame-key mid 1) *workspace-types*) :floating)
        (one-frame right c)
        (focus-only b)
        (check "floating with a fullscreen float: fnext lands on the float"
               (progn (fnext) (focus-name)) :fs)
        (check "floating with a fullscreen float: fnext then leaves the output"
               (progn (fnext) (focus-name)) :c)
        (check "floating with a fullscreen float: fprev lands on the float"
               (progn (fprev) (focus-name)) :fs)
        (check "floating with a fullscreen float: the other float never took focus"
               (member fl focused) nil))

      ;; --- expose open on the middle output ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (mid (new-output :mid 1280))
             (right (new-output :right 2560))
             (a (new-window :a left)) (b (new-window :b left))
             (m1 (new-window :m1 mid)) (m2 (new-window :m2 mid))
             (c (new-window :c right)))
        (two-frames left a b)
        (two-frames mid m1 m2)
        (one-frame right c)
        (focus-only m1)
        (enter-expose)
        (check "expose: setup, expose is open"
               (and *expose-active* t) t)
        (check "expose: it records the output it is open on"
               (eq (expose-output-now) mid) t)
        (focus-only b)
        (check "expose: fnext passes over the exposed output only"
               (progn (fnext) (focus-name)) :c)
        (check "expose: fprev passes over the exposed output only"
               (progn (fprev) (focus-name)) :b)
        (check "expose: no exposed window took focus"
               (intersection focused (list m1 m2)) nil)
        (expose-restore)
        (setf *prefix-mode-active* nil)
        (check "expose: closing it clears the recorded output"
               (expose-output-now) nil)
        (focus-only b)
        (check "expose: after it closes, its output has stops again"
               (progn (fnext) (focus-name)) :m1))

      ;; --- focus on a window that is no stop ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (a (new-window :a left)) (b (new-window :b left))
             (c (new-window :c right)) (d (new-window :d right))
             (dialog (new-float :dialog right)))
        (two-frames left a b)
        (two-frames right c d)
        (setf (gethash (frame-key right 1) *current-frames*)
              (window-frame c))
        (focus-only dialog)
        (check "focus on a float: fnext lands on its output's first stop"
               (progn (fnext) (focus-name)) :c)
        (focus-only dialog)
        (check "focus on a float: fprev lands on its output's last stop"
               (progn (fprev) (focus-name)) :d)
        ;; The float above a fullscreen window
        (setf (window-fullscreen-p d) t)
        (focus-only dialog)
        (check "float above a fullscreen window: fnext lands on it"
               (progn (fnext) (focus-name)) :d)
        (focus-only dialog)
        (check "float above a fullscreen window: fprev lands on it"
               (progn (fprev) (focus-name)) :d))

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
          (setf cleared 0)
          (check "cycle-skips-empty: fnext from a reaches c's frame directly"
                 (eq (fnext) (second right-leaves)) t)
          (check "cycle-skips-empty: fnext from c reaches a's frame directly"
                 (eq (fnext) (first left-leaves)) t)
          (check "cycle-skips-empty: fprev from a reaches c's frame directly"
                 (eq (fprev) (second right-leaves)) t)
          (check "cycle-skips-empty: keyboard focus never cleared"
                 cleared 0)
          (configure '(:frames (:cycle-skips-empty nil)))))

      ;; --- a floating workspace between two tiled outputs ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (mid (new-output :mid 1280))
             (right (new-output :right 2560))
             (a (new-window :a left)) (b (new-window :b left))
             (fl (new-float :fl mid))
             (c (new-window :c right)))
        (two-frames left a b)
        (set-workspace-tree mid 1 '((0 0 640 800) (640 0 640 800)) '())
        (setf (gethash (frame-key mid 1) *workspace-types*) :floating)
        (one-frame right c)
        (focus-only b)
        (check "floating workspace: fnext passes over it"
               (progn (fnext) (focus-name)) :c)
        (check "floating workspace: fprev passes over it"
               (progn (fprev) (focus-name)) :b)
        (check "floating workspace: its window never took focus"
               (member fl focused) nil))

      ;; --- a frame whose only window is minimized: [k1 | em] on the
      ;; left with em minimized, ko on the right ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (k1 (new-window :k1 left))
             (em (new-window :em left))
             (ko (new-window :ko right)))
        (let ((leaves (two-frames left k1 em)))
          (one-frame right ko)
          (setf (window-minimized-p em) t)
          (check "minimized only: the frame has no current window"
                 (frame-current-window (second leaves)) nil)
          (focus-only k1)
          (setf focused '())
          (focus-frame-direction left 1 :right)
          (check "minimized only: Right does not focus the minimized window"
                 (list (focus-name) (and (member em focused) t))
                 '(:k1 nil))
          (configure '(:frames (:cycle-skips-empty nil :focus-empty t)))
          (focus-only k1)
          (setf cleared 0)
          (focus-frame-direction left 1 :right)
          (check "minimized only, focus-empty: Right enters with focus cleared"
                 (list (eq (current-frame-for left 1) (second leaves))
                       (focus-name) (plusp cleared))
                 '(t nil t))
          (check "minimized only, focus-empty: o leaves for the next stop"
                 (progn (fnext) (focus-name)) :ko)
          (focus-only k1)
          (focus-frame-direction left 1 :right)
          (check "minimized only, focus-empty: O leaves for the previous stop"
                 (progn (fprev) (focus-name)) :k1)
          (configure '(:frames (:cycle-skips-empty nil :focus-empty nil)))))

      ;; --- a minimized window in front of a shown one: [k1 | em k3]
      ;; on the left, em minimized at the front of the right frame ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (k1 (new-window :k1 left))
             (k3 (new-window :k3 left))
             (em (new-window :em left)))
        (let ((leaves (two-frames left k1 k3)))
          (frame-remove-window em)
          (frame-push-window em (second leaves))
          (setf (window-minimized-p em) t)
          (check "minimized in front: the frame shows the window behind it"
                 (eq (frame-current-window (second leaves)) k3) t)
          (focus-only k1)
          (setf focused '())
          (focus-frame-direction left 1 :right)
          (check "minimized in front: Right focuses the window behind it"
                 (list (focus-name) (and (member em focused) t))
                 '(:k3 nil))))

      ;; --- :fnext and :fprev with no output, as a binding through
      ;; (execute-command nil :fprev nil) runs them: [a | b] on the
      ;; left, [c | d] on the right ---
      (fresh-world)
      (let* ((left (new-output :left 0))
             (right (new-output :right 1280))
             (a (new-window :a left)) (b (new-window :b left))
             (c (new-window :c right)) (d (new-window :d right)))
        (two-frames left a b)
        (two-frames right c d)
        (focus-only c)
        (check "no output: :fprev steps back from the focused output"
               (progn (execute-command nil :fprev nil) (focus-name)) :b)
        (focus-only b)
        (check "no output: :fnext steps on from the focused output"
               (progn (execute-command nil :fnext nil) (focus-name)) :c)
        (focus-only d)
        (check "no output: :fprev from the last stop reaches the one before"
               (progn (execute-command nil :fprev nil) (focus-name)) :c))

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
          (check "o under the default prefix key runs fnext across outputs"
                 (press-o) :c)
          (set-prefix-key "C-'")
          (check "set-prefix-key binds the new prefix key to the prefix map"
                 (key-binding 39 '(:ctrl)) '*prefix-map*)
          (check "o still resolves after the prefix key moves"
                 (keymap-binding-doc *prefix-map* o) "next frame")
          (focus-only c)
          (check "o after the prefix key moves runs fnext"
                 (press-o) :a)
          (set-prefix-key "C-t"))))

    (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
    (unless (zerop fail)
      (uiop:quit 1))))
