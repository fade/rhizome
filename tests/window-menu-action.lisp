;;; window-menu-action.lisp: a window-menu action chosen with Enter or
;;; with a left click receives the window the menu was opened for. The
;;; menu's Restore entry restores a minimized window on both paths.
;;; Each Move to workspace entry moves the window to the workspace it
;;; names; a tiled, focused window it moves leaves the frame tree and
;;; the focus of the workspace shown, and takes both on its new one.
;;; No action runs for a window closed while its menu is open.
;;;
;;; Stubbed: the Wayland surface, layer-surface, pointer, and commit
;;; requests, the menu redraw (no shm buffer is made), the manage and
;;; focus requests, and the river requests of the manage and render
;;; passes. The compositor, wl_shm, and layer shell globals hold
;;; placeholder values.
(ql:quickload :rhizome)

(in-package #:rhizome)

(configure '(:bar (:enabled nil)))

;; Keep switches immediate and the pointer still for the move checks
(configure '(:animations (:enabled nil) :pointer (:warp-on-switch nil)))

(defvar *menu-layer-proxy* nil
  "The layer surface the newest menu asked for.")

(setf *compositor* :fake-compositor
      *shm* :fake-shm
      *layer-shell* :fake-layer-shell)
(setf (symbol-function 'wl:wl-compositor.create-surface)
      (lambda (&rest a) (declare (ignore a)) :fake-surface)
      (symbol-function 'rwm:zwlr-layer-shell-v1.get-layer-surface)
      (lambda (&rest a)
        (declare (ignore a))
        (setf *menu-layer-proxy* (make-instance 'wl:wl-proxy)))
      (symbol-function 'wl:wl-seat.get-pointer)
      (lambda (&rest a)
        (declare (ignore a))
        (make-instance 'wl:wl-proxy)))
(dolist (fn '(rwm:zwlr-layer-surface-v1.set-size
              rwm:zwlr-layer-surface-v1.set-anchor
              rwm:zwlr-layer-surface-v1.set-keyboard-interactivity
              rwm:zwlr-layer-surface-v1.set-margin
              rwm:zwlr-layer-surface-v1.ack-configure
              rwm:zwlr-layer-surface-v1.destroy
              wl:wl-surface.commit
              wl:wl-surface.destroy
              wl:wl-pointer.release
              menu-redraw
              request-manage-dirty
              reassert-seat-focus))
  (setf (symbol-function fn)
        (lambda (&rest a) (declare (ignore a)) nil)))

;; The manage and render passes run for the move checks: river's
;; requests are no-ops, and show and hide keep the hidden flag
(dolist (fn '(set-window-tiled-state make-window-node set-window-borders
              show-window hide-window message show-message
              recommend-dimension-bounds set-window-clip-box
              set-window-position propose-window-dimensions))
  (let ((fn-sym fn))
    (setf (symbol-function fn)
          (lambda (&rest args)
            (when (and args (typep (first args) 'rhizome-window))
              (case fn-sym
                (show-window (setf (window-hidden-p (first args)) nil))
                (hide-window (setf (window-hidden-p (first args)) t))))
            nil))))

(defun deliver (proxy &rest event)
  "Deliver EVENT to each of PROXY's hooks."
  (dolist (hook (wl:wl-proxy-hooks proxy))
    (apply hook event)))

(defun open-menu-for (win)
  "Open the window menu for WIN with a pointer and configure it.
Return the menu's wl_pointer proxy."
  (let ((seat (make-instance 'rhizome-seat :proxy :wma-seat
                                           :wl-seat-proxy :wma-wl-seat)))
    (menu-open win seat)
    (deliver *menu-layer-proxy* :configure 1 240 200)
    *menu-pointer*))

(defun make-minimized-window (proxy)
  "Register a minimized window called PROXY on a 1920x1080 output."
  (let ((out (make-instance 'rhizome-output :proxy :wma-out
                                            :width 1920 :height 1080)))
    (setf *windows* (make-hash-table)
          *outputs* (make-hash-table)
          (gethash :wma-out *outputs*) out)
    (let ((win (make-instance 'rhizome-window :proxy proxy :output out)))
      (setf (window-minimized-p win) t
            (gethash proxy *windows*) win)
      win)))

(defun recording-action (sink)
  "An action that pushes the window it receives onto the cons SINK."
  (lambda (w) (push w (car sink))))

(defun make-workspace-window (proxy workspace)
  "Register a window called PROXY, not minimized, on WORKSPACE."
  (let ((win (make-minimized-window proxy)))
    (setf (window-minimized-p win) nil)
    (assign-window-workspace win workspace)
    win))

(defun move-label (win n)
  "The label of the open menu's entry that moves WIN to workspace N."
  (format nil "Move to workspace ~A" (workspace-label (window-output win) n)))

(defun choose-entry (label)
  "Hover the open menu's entry named LABEL. Return its index, or NIL."
  (let ((idx (position label *menu-items* :key #'first :test #'equal)))
    (setf *menu-hover* (or idx -1))
    idx))

(defun forget-window (win)
  "Drop WIN from *WINDOWS*, *WINDOW-WORKSPACE*, and *MINIMIZED-WINDOWS*.
A subset of the :closed handler's cleanup, enough to fail the menu's
liveness check."
  (remhash (window-proxy win) *windows*)
  (remhash win *window-workspace*)
  (remhash win *minimized-windows*))

(defun manage-and-render (output)
  "Run OUTPUT's manage pass, then its render pass."
  (apply-layout-for-output output)
  (setf *pending-focus-requests* nil)
  (render-layout-for-output output))

(defun make-tiled-pair ()
  "Tile two windows on workspace 1 of a fresh 1920x1080 output that
shows workspace 1, the second focused on a fresh seat. Return the
focused window, the other window, the output, and the seat."
  (setf *windows* (make-hash-table)
        *outputs* (make-hash-table)
        *seats* (make-hash-table)
        *output-workspace* (make-hash-table)
        *window-workspace* (make-hash-table)
        *minimized-windows* (make-hash-table)
        *frame-trees* (make-hash-table :test 'equal)
        *current-frames* (make-hash-table :test 'equal)
        *workspace-last-focus* (make-hash-table :test 'equal)
        *pending-focus-requests* nil
        *pending-autofocus* nil
        *pending-pointer-warps* nil
        *last-registered-window* nil)
  (let ((out (make-instance 'rhizome-output :proxy :wma-tile-out
                                            :width 1920 :height 1080))
        (seat (make-instance 'rhizome-seat :proxy :wma-tile-seat)))
    (setf (gethash :wma-tile-out *outputs*) out
          (gethash :wma-tile-seat *seats*) seat
          (gethash out *output-workspace*) 1)
    (flet ((tiled (proxy)
             (let ((win (make-instance 'rhizome-window :proxy proxy
                                                       :output out)))
               (setf (gethash proxy *windows*) win)
               (assign-window-number win)
               (assign-window-workspace win 1)
               win)))
      (let ((other (tiled :wma-tile-other))
            (win (tiled :wma-tile-moved)))
        (manage-and-render out)
        (focus-window win seat)
        (values win other out seat)))))

(defun in-workspace-frames-p (win output workspace)
  "T when a leaf of WORKSPACE's frame tree on OUTPUT lists WIN."
  (and (some (lambda (leaf) (member win (frame-windows leaf) :test #'eq))
             (frame-leaves (frame-tree-for output workspace)))
       t))

(defmacro check (form)
  "FORM's value, or :ERROR when evaluating it signals an error."
  `(handler-case ,form
     (error (e)
       (format t "~&;   (error: ~A)~%" e)
       :error)))

(let ((pass 0) (fail 0))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass) (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected)))))

    ;; --- Enter ---

    (let* ((win (make-minimized-window :wma-enter))
           (sink (list nil)))
      (open-menu-for win)
      (ok "Enter: the menu's first entry is Restore"
          (first (first *menu-items*)) "Restore")
      (setf (rest (first *menu-items*)) (recording-action sink)
            *menu-hover* 0)
      (check (menu-handle-key 65293))
      (ok "Enter: the chosen action receives the menu's window"
          (and (eq (first (car sink)) win) t) t)
      (ok "Enter: closing the menu clears its window"
          *menu-window* nil))

    (let ((win (make-minimized-window :wma-enter-restore)))
      (open-menu-for win)
      (setf *menu-hover* 0)
      (check (menu-handle-key 65293))
      (ok "Enter: Restore restores the minimized window"
          (window-minimized-p win) nil))

    ;; --- Left click ---

    (let* ((win (make-minimized-window :wma-click))
           (sink (list nil))
           (pointer (open-menu-for win)))
      (ok "click: the menu has a pointer with a hook"
          (and pointer (wl:wl-proxy-hooks pointer) t) t)
      (setf (rest (first *menu-items*)) (recording-action sink)
            *menu-hover* 0)
      (check (deliver pointer :button 1 0 272 :pressed))
      (ok "click: the chosen action receives the menu's window"
          (and (eq (first (car sink)) win) t) t)
      (ok "click: closing the menu clears its window"
          *menu-window* nil))

    (let* ((win (make-minimized-window :wma-click-restore))
           (pointer (open-menu-for win)))
      (setf *menu-hover* 0)
      (check (deliver pointer :button 1 0 272 :pressed))
      (ok "click: Restore restores the minimized window"
          (window-minimized-p win) nil))

    ;; --- Move to workspace ---

    (let ((win (make-workspace-window :wma-move-enter 1)))
      (open-menu-for win)
      (ok "Enter: the menu offers Move to workspace 2"
          (and (choose-entry (move-label win 2)) t) t)
      (check (menu-handle-key 65293))
      (ok "Enter: Move to workspace 2 puts the window on workspace 2"
          (window-workspace win) 2))

    (let* ((win (make-workspace-window :wma-move-click 1))
           (pointer (open-menu-for win)))
      (ok "click: the menu offers Move to workspace 3"
          (and (choose-entry (move-label win 3)) t) t)
      (check (deliver pointer :button 1 0 272 :pressed))
      (ok "click: Move to workspace 3 puts the window on workspace 3"
          (window-workspace win) 3))

    ;; --- A window closed while its menu is open ---

    (let* ((win (make-workspace-window :wma-closed-enter 1))
           (sink (list nil)))
      (open-menu-for win)
      (forget-window win)
      (setf (rest (first *menu-items*)) (recording-action sink)
            *menu-hover* 0)
      (check (menu-handle-key 65293))
      (ok "Enter: no action runs for a window closed while its menu is open"
          (car sink) nil))

    (let* ((win (make-workspace-window :wma-closed-click 1))
           (sink (list nil))
           (pointer (open-menu-for win)))
      (forget-window win)
      (setf (rest (first *menu-items*)) (recording-action sink)
            *menu-hover* 0)
      (check (deliver pointer :button 1 0 272 :pressed))
      (ok "click: no action runs for a window closed while its menu is open"
          (car sink) nil))

    (let ((win (make-workspace-window :wma-closed-move 1)))
      (open-menu-for win)
      (choose-entry (move-label win 2))
      (forget-window win)
      (check (menu-handle-key 65293))
      (ok "Enter: Move leaves a closed window out of the workspace table"
          (nth-value 1 (gethash win *window-workspace*)) nil))

    ;; --- Move takes a tiled, focused window off the workspace shown ---

    (dolist (n '(2 3))
      (multiple-value-bind (win other out seat) (make-tiled-pair)
        (flet ((name (text)
                 (format nil "Move to workspace ~D: ~A" n text)))
          (ok (name "the window starts in a frame on workspace 1")
              (in-workspace-frames-p win out 1) t)
          (open-menu-for win)
          (choose-entry (move-label win n))
          (check (menu-handle-key 65293))
          (ok (name "the window leaves workspace 1's frame tree")
              (in-workspace-frames-p win out 1) nil)
          (ok (name "the view stays on workspace 1")
              (current-workspace out) 1)
          (ok (name "the seat's focus passes to the window left behind")
              (list (eq (seat-focused-window seat) other)
                    (window-focused-p win))
              '(t nil))
          (ok (name "the window becomes the workspace's last focus")
              (eq (gethash (cons out n) *workspace-last-focus*) win) t)
          (check (manage-and-render out))
          (ok (name "workspace 1's next render hides the window")
              (list (window-hidden-p win) (window-hidden-p other))
              '(t nil))
          (check (switch-workspace n out))
          (check (manage-and-render out))
          (ok (name "after the switch the window is in a frame there")
              (in-workspace-frames-p win out n) t)
          (ok (name "after the switch the window has the seat's focus")
              (list (eq (seat-focused-window seat) win)
                    (window-focused-p win))
              '(t t))))))

  (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
  (uiop:quit (if (zerop fail) 0 1)))
