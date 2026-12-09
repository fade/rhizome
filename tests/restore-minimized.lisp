;;; restore-minimized.lisp: minimized windows come back from the
;;; prefix map and over IPC. The minimized stack lists windows newest
;;; first, by both the minimize path and a client's minimize request;
;;; it leaves out a closed window and a hidden scratchpad, and a
;;; handover keeps its order. <escape> z restores the top of the stack
;;; and walks down it; restoring puts the window in a frame, focused,
;;; with its workspace shown on its output, on a workspace not shown
;;; and on another output, and adopts it again when its frame has
;;; gone. <escape> Z opens a menu of the stack, newest first, and
;;; Enter, C-n, or a click restores the chosen window; C-g and Escape
;;; close it. With nothing minimized both keys show "no minimized
;;; windows" and no menu opens. list-minimized and restore-window
;;; answer over IPC.
;;;
;;; Stubbed: the Wayland surface, layer-surface, pointer, and commit
;;; requests, the menu redraw (no shm buffer is made), the focus
;;; reassertion, and the river requests of the manage and render
;;; passes. message records its text. The compositor, wl_shm, and
;;; layer shell globals hold placeholder values.
(ql:quickload :rhizome)

(in-package #:rhizome)

;; The scratchpad module loads from the repo's modules/ directory, the
;; way a user loads it
(let ((*module-directory*
        (make-pathname
          :directory (append (pathname-directory
                               (asdf:system-source-directory :rhizome))
                             '("modules")))))
  (load-module "rhizome-scratchpads"))

(configure '(:bar (:enabled nil) :theme (:titlebar nil)))

;; Keep switches immediate and the pointer still
(configure '(:animations (:enabled nil) :pointer (:warp-on-switch nil)))

(defvar *rm-menu-layer-proxy* nil
  "The layer surface the newest menu asked for, or NIL.")

(defvar *rm-messages* nil
  "Text passed to message, most recent first.")

(setf *compositor* :fake-compositor
      *shm* :fake-shm
      *layer-shell* :fake-layer-shell)
(setf (symbol-function 'wl:wl-compositor.create-surface)
      (lambda (&rest a) (declare (ignore a)) :fake-surface)
      (symbol-function 'rwm:zwlr-layer-shell-v1.get-layer-surface)
      (lambda (&rest a)
        (declare (ignore a))
        (setf *rm-menu-layer-proxy* (make-instance 'wl:wl-proxy)))
      (symbol-function 'wl:wl-seat.get-pointer)
      (lambda (&rest a)
        (declare (ignore a))
        (make-instance 'wl:wl-proxy))
      (symbol-function 'message)
      (lambda (format-string &rest args)
        (push (apply #'format nil format-string args) *rm-messages*)
        nil))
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
              reassert-seat-focus
              show-message))
  (setf (symbol-function fn)
        (lambda (&rest a) (declare (ignore a)) nil)))

;; The manage and render passes run: river's requests are no-ops, and
;; show and hide keep the hidden flag
(dolist (fn '(set-window-tiled-state make-window-node set-window-borders
              show-window hide-window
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

(defun fresh-wm ()
  "Clear every window, output, seat, frame, menu, and minimize table."
  (when *menu-active*
    (menu-close))
  (setf *windows* (make-hash-table)
        *outputs* (make-hash-table)
        *seats* (make-hash-table)
        *output-workspace* (make-hash-table)
        *window-workspace* (make-hash-table)
        *minimized-windows* (make-hash-table)
        *minimize-order* (make-hash-table)
        *minimize-counter* 0
        *window-number-map* (make-hash-table)
        *frame-trees* (make-hash-table :test 'equal)
        *current-frames* (make-hash-table :test 'equal)
        *workspace-last-focus* (make-hash-table :test 'equal)
        *pending-focus-requests* nil
        *pending-autofocus* nil
        *pending-pointer-warps* nil
        *last-registered-window* nil
        *selected-output* nil
        *rm-menu-layer-proxy* nil
        *rm-messages* nil)
  (clrhash *scratchpads*))

(defun add-output (proxy x &optional (wl-name 40))
  "Register a 1920x1080 output called PROXY at X, showing workspace 1."
  (let ((out (make-instance 'rhizome-output :proxy proxy :x x
                                            :width 1920 :height 1080
                                            :wl-output-name wl-name)))
    (setf (gethash proxy *outputs*) out
          (gethash out *output-workspace*) 1)
    out))

(defun add-seat ()
  "Register one seat and return it."
  (let ((seat (make-instance 'rhizome-seat :proxy :rm-seat
                                           :wl-seat-proxy :rm-wl-seat)))
    (setf (gethash :rm-seat *seats*) seat)
    seat))

(defun add-window (proxy out workspace &key title app-id)
  "Register a tiled window called PROXY on OUTPUT's WORKSPACE."
  (let ((win (make-instance 'rhizome-window :proxy proxy :output out
                                            :title title :app-id app-id)))
    (setf (gethash proxy *windows*) win)
    (assign-window-number win)
    (assign-window-workspace win workspace)
    win))

(defun manage-and-render (output)
  "Run OUTPUT's manage pass, then its render pass."
  (apply-layout-for-output output)
  (setf *pending-focus-requests* nil)
  (render-layout-for-output output))

(defun in-workspace-frames-p (win output workspace)
  "T when a leaf of WORKSPACE's frame tree on OUTPUT lists WIN."
  (and (some (lambda (leaf) (member win (frame-windows leaf) :test #'eq))
             (frame-leaves (frame-tree-for output workspace)))
       t))

(defun framed-on (output workspace &rest specs)
  "Show WORKSPACE on OUTPUT, register a window for each (PROXY TITLE
APP-ID) in SPECS there, and run a manage and render pass so each sits
in a frame. Return the windows."
  (switch-workspace workspace output)
  (let ((wins (loop for (proxy title app-id) in specs
                    collect (add-window proxy output workspace
                                        :title title :app-id app-id))))
    (manage-and-render output)
    wins))

(defun focus-state (win seat)
  "Whether SEAT is focused on WIN and WIN knows it."
  (list (eq (seat-focused-window seat) win) (window-focused-p win)))

(defun open-chooser ()
  "Open the minimized-window menu and configure it. Return its value."
  (let ((opened (choose-minimized-window)))
    (when *rm-menu-layer-proxy*
      (deliver *rm-menu-layer-proxy* :configure 1 600 200))
    opened))

(defun stack-proxies ()
  "The minimized stack as window proxies, newest first."
  (mapcar #'window-proxy (minimized-windows-newest-first)))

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

    ;; --- The stack ---

    (fresh-wm)
    (let* ((out (add-output :rm-out 0))
           (seat (add-seat))
           (wins (framed-on out 1 '(:rm-a "A" "a") '(:rm-b "B" "b")
                            '(:rm-c "C" "c"))))
      (destructuring-bind (a b c) wins
        (focus-window a seat)
        (check (minimize-window a))
        (check (handle-window-event c :minimize-requested))
        (check (minimize-window b))
        (ok "stack: newest first, by either minimize path"
            (check (stack-proxies)) '(:rm-b :rm-c :rm-a))
        (check (minimize-window b))
        (ok "stack: minimizing a minimized window keeps its place"
            (check (stack-proxies)) '(:rm-b :rm-c :rm-a))
        (ok "z: restores the top of the stack"
            (check (window-proxy (restore-latest-minimized-window)))
            :rm-b)
        (ok "z: the restored window leaves the stack"
            (list (window-minimized-p b) (check (stack-proxies)))
            '(nil (:rm-c :rm-a)))
        (ok "z again: walks down the stack"
            (check (window-proxy (restore-latest-minimized-window)))
            :rm-c)
        (ok "z a third time: the last window"
            (check (window-proxy (restore-latest-minimized-window)))
            :rm-a)
        (setf *rm-messages* nil)
        (ok "z on an empty stack: restores nothing"
            (check (restore-latest-minimized-window)) nil)
        (ok "z on an empty stack: shows the message"
            (first *rm-messages*) "no minimized windows")
        (ok "z: every window is back and unminimized"
            (mapcar #'window-minimized-p wins) '(nil nil nil))))

    ;; --- Closing a minimized window drops it ---

    (fresh-wm)
    (let* ((out (add-output :rm-close-out 0))
           (seat (add-seat))
           (wins (framed-on out 1 '(:rm-keep "Keep" "keep")
                            '(:rm-gone "Gone" "gone"))))
      (destructuring-bind (keep gone) wins
        (focus-window keep seat)
        (minimize-window keep)
        (minimize-window gone)
        (let ((*standard-output* (make-broadcast-stream)))
          (check (handle-window-event gone :closed)))
        (ok "close: a closed minimized window leaves the stack"
            (check (stack-proxies)) '(:rm-keep))
        (ok "close: its place on the stack is forgotten"
            (window-minimize-order gone) nil)))

    ;; --- A hidden scratchpad stays off the stack ---

    (fresh-wm)
    (let* ((out (add-output :rm-sp-out 0))
           (seat (add-seat))
           (wins (framed-on out 1 '(:rm-sp-term "term" "foot")
                            '(:rm-sp-other "Other" "other"))))
      (destructuring-bind (term other) wins
        (focus-window other seat)
        (setf (gethash "term" *scratchpads*)
              (list :window term :command "foot" :visible t))
        (check (scratchpad-hide "term" (gethash "term" *scratchpads*)))
        (minimize-window other)
        (ok "scratchpad: hiding it minimizes its window"
            (and (window-minimized-p term) t) t)
        (ok "scratchpad: a hidden scratchpad is not on the stack"
            (check (stack-proxies)) '(:rm-sp-other))))

    ;; --- A handover keeps the order ---

    (fresh-wm)
    (let* ((out (add-output :rm-ho-out 0 41))
           (seat (add-seat))
           (wins (framed-on out 1 '(:rm-ho-1 "One" "one") '(:rm-ho-2 "Two" "two"))))
      (destructuring-bind (one two) wins
        (setf (window-identifier one) "one-id"
              (window-identifier two) "two-id")
        (focus-window one seat)
        (minimize-window two)
        (minimize-window one)
        (let ((entries (list (takeover-window-entry one)
                             (takeover-window-entry two))))
          (ok "handover: each entry records its place on the stack"
              (mapcar (lambda (entry) (integerp (getf (cdr entry) :minimized)))
                      entries)
              '(t t))
          ;; The successor sees the windows map in the other order
          (fresh-wm)
          (let* ((out2 (add-output :rm-ho-out2 0 41))
                 (new-two (add-window :rm-ho-new-2 out2 1))
                 (new-one (add-window :rm-ho-new-1 out2 1))
                 (*takeover-state* (list :windows entries)))
            (declare (ignorable new-two new-one))
            (setf (window-identifier new-two) "two-id"
                  (window-identifier new-one) "one-id")
            (let ((*standard-output* (make-broadcast-stream)))
              (check (restore-takeover-placement new-two))
              (check (restore-takeover-placement new-one)))
            (ok "handover: the successor keeps the stack's order"
                (check (stack-proxies)) '(:rm-ho-new-1 :rm-ho-new-2))
            (let ((late (add-window :rm-ho-late out2 1)))
              (minimize-window late)
              (ok "handover: a later minimize goes on top"
                  (check (first (stack-proxies))) :rm-ho-late))))))

    ;; --- Restore on a workspace not shown ---

    (fresh-wm)
    (let* ((out (add-output :rm-hidden-out 0))
           (seat (add-seat))
           (away (first (framed-on out 2 '(:rm-away "Away" "away"))))
           (here (first (framed-on out 1 '(:rm-here "Here" "here")))))
      (focus-window here seat)
      (minimize-window away)
      (ok "hidden workspace: the window's workspace starts hidden"
          (current-workspace out) 1)
      (check (restore-latest-minimized-window))
      (check (manage-and-render out))
      (ok "hidden workspace: the window is restored"
          (window-minimized-p away) nil)
      (ok "hidden workspace: its workspace is shown"
          (current-workspace out) 2)
      (ok "hidden workspace: the window is in a frame there"
          (in-workspace-frames-p away out 2) t)
      (ok "hidden workspace: the window has the focus"
          (focus-state away seat) '(t t))
      (ok "hidden workspace: the window is shown"
          (window-hidden-p away) nil))

    ;; --- Restore when the window's frame has gone ---

    (fresh-wm)
    (let* ((out (add-output :rm-gone-out 0))
           (seat (add-seat))
           (lost (first (framed-on out 2 '(:rm-lost "Lost" "lost"))))
           (here (first (framed-on out 1 '(:rm-here2 "Here" "here")))))
      (focus-window here seat)
      (minimize-window lost)
      ;; Collapse workspace 2's tree so no leaf lists the window
      (setf (gethash (frame-key out 2) *frame-trees*) nil)
      (ok "frame gone: the window's frame left the tree"
          (in-workspace-frames-p lost out 2) nil)
      (check (restore-latest-minimized-window))
      (ok "frame gone: the window is adopted into a frame at once"
          (in-workspace-frames-p lost out 2) t)
      (ok "frame gone: that frame is the workspace's current frame"
          (eq (gethash (frame-key out 2) *current-frames*)
              (window-frame lost))
          t)
      (ok "frame gone: the window has the focus"
          (focus-state lost seat) '(t t)))

    ;; --- Restore on another output ---

    (fresh-wm)
    (let* ((left (add-output :rm-left 0 41))
           (right (add-output :rm-right 1920 42))
           (seat (add-seat))
           (there (first (framed-on right 3 '(:rm-there "There" "there"))))
           (other (first (framed-on right 1 '(:rm-right-1 "R1" "r1"))))
           (here (first (framed-on left 1 '(:rm-left-1 "L1" "l1")))))
      (declare (ignore other))
      (focus-window here seat)
      (minimize-window there)
      (ok "other output: the left output is current"
          (eq (current-output) left) t)
      (check (restore-latest-minimized-window))
      (check (manage-and-render right))
      (ok "other output: the window's workspace shows on its output"
          (list (current-workspace right) (current-workspace left))
          '(3 1))
      (ok "other output: the window is in a frame there"
          (in-workspace-frames-p there right 3) t)
      (ok "other output: the window has the focus"
          (focus-state there seat) '(t t))
      (ok "other output: its output becomes current"
          (eq (current-output) right) t))

    ;; --- The chooser ---

    (fresh-wm)
    (let* ((out (add-output :rm-ch-out 0 43))
           (seat (add-seat))
           (wins (framed-on out 2 '(:rm-ch-1 "First" "one")
                            '(:rm-ch-2 "Second" "two")
                            '(:rm-ch-3 "Third" "three"))))
      (destructuring-bind (w1 w2 w3) wins
        (focus-window w1 seat)
        (minimize-window w1)
        (minimize-window w2)
        (minimize-window w3)
        (switch-workspace 1 out)
        (ok "chooser: it opens"
            (check (open-chooser)) t)
        (ok "chooser: rows are newest first, as title - app-id (workspace, output)"
            (mapcar #'first *menu-items*)
            '("Third - three (workspace 2, 43)"
              "Second - two (workspace 2, 43)"
              "First - one (workspace 2, 43)"))
        (ok "chooser: the newest row is highlighted"
            *menu-hover* 0)
        (check (menu-handle-key 110 '(:control)))
        (ok "chooser: C-n moves down a row" *menu-hover* 1)
        (check (menu-handle-key 112 '(:control)))
        (ok "chooser: C-p moves up a row" *menu-hover* 0)
        (check (menu-handle-key 65364))
        (check (menu-handle-key 65293))
        (ok "chooser: Enter restores the chosen window"
            (list (window-minimized-p w2) (window-minimized-p w3)
                  (window-minimized-p w1))
            '(nil t t))
        (ok "chooser: Enter closes the menu" *menu-active* nil)
        (ok "chooser: the chosen window is shown and focused"
            (list (current-workspace out) (focus-state w2 seat))
            '(2 (t t)))
        (switch-workspace 1 out)
        (open-chooser)
        (let ((pointer *menu-pointer*))
          (ok "chooser: rows follow the stack after a restore"
              (mapcar #'first *menu-items*)
              '("Third - three (workspace 2, 43)"
                "First - one (workspace 2, 43)"))
          (setf *menu-hover* 1)
          (check (deliver pointer :button 1 0 272 :pressed))
          (ok "chooser: a click restores the window under the pointer"
              (list (window-minimized-p w1) (window-minimized-p w3))
              '(nil t)))
        (open-chooser)
        (check (menu-handle-key 103 '(:control)))
        (ok "chooser: C-g closes it, restoring nothing"
            (list *menu-active* (window-minimized-p w3)) '(nil t))
        (open-chooser)
        (check (menu-handle-key 65307))
        (ok "chooser: Escape closes it, restoring nothing"
            (list *menu-active* (window-minimized-p w3)) '(nil t))))

    ;; --- Nothing minimized ---

    (fresh-wm)
    (let* ((out (add-output :rm-none-out 0))
           (seat (add-seat))
           (win (first (framed-on out 1 '(:rm-none "None" "none")))))
      (focus-window win seat)
      (setf *rm-messages* nil)
      (ok "nothing minimized: Z opens no menu"
          (check (open-chooser)) nil)
      (ok "nothing minimized: Z asks for no surface"
          (list *rm-menu-layer-proxy* *menu-active*) '(nil nil))
      (ok "nothing minimized: Z shows the message"
          (first *rm-messages*) "no minimized windows"))

    ;; --- IPC ---

    (fresh-wm)
    (let* ((out (add-output :rm-ipc-out 0))
           (seat (add-seat))
           (wins (framed-on out 3 '(:rm-ipc-1 "Editor" "emacs")
                            '(:rm-ipc-2 "Shell" "foot"))))
      (destructuring-bind (w1 w2) wins
        ;; A tab in a title must not split its line's fields
        (setf (window-title w1) (format nil "Editor~Cone" #\Tab))
        (focus-window w1 seat)
        (minimize-window w1)
        (minimize-window w2)
        (switch-workspace 1 out)
        (let ((n1 (window-number w1)) (n2 (window-number w2)))
          (ok "list-minimized: one line per window, newest first"
              (check (ipc-dispatch-line "list-minimized"))
              (format nil "~D~Cfoot~CShell~C3~%~D~Cemacs~CEditor one~C3"
                      n2 #\Tab #\Tab #\Tab n1 #\Tab #\Tab #\Tab))
          (ok "restore-window ID: restores that window"
              (check (ipc-dispatch-line (format nil "restore-window ~D" n1)))
              (format nil "restored ~D" n1))
          (ok "restore-window ID: the window is back, shown, and focused"
              (list (window-minimized-p w1) (current-workspace out)
                    (focus-state w1 seat))
              '(nil 3 (t t)))
          (ok "restore-window ID: an id not minimized is an error"
              (check (ipc-dispatch-line (format nil "restore-window ~D" n1)))
              (format nil "no minimized window ~D" n1))
          (ok "restore-window: restores the most recent window"
              (check (ipc-dispatch-line "restore-window"))
              (format nil "restored ~D" n2))
          (ok "restore-window: with none minimized it is an error"
              (check (ipc-dispatch-line "restore-window"))
              "no minimized windows")
          (ok "list-minimized: empty with none minimized"
              (check (ipc-dispatch-line "list-minimized")) ""))))

    ;; --- The prefix map ---

    (setup-default-prefix-bindings)
    (flet ((bound (keysym)
             (let ((entry (keymap-lookup *prefix-map* (make-key keysym))))
               (and entry (not (undefined-binding-p entry))
                    (keymap-binding-doc *prefix-map* (make-key keysym))))))
      (ok "prefix map: z restores the last minimized window"
          (bound 122) "restore last minimized window")
      (ok "prefix map: Z chooses a minimized window"
          (bound 90) "choose a minimized window"))
    (fresh-wm)
    (let* ((out (add-output :rm-key-out 0))
           (seat (add-seat))
           (wins (framed-on out 1 '(:rm-key-1 "K1" "k1") '(:rm-key-2 "K2" "k2"))))
      (destructuring-bind (k1 k2) wins
        (focus-window k1 seat)
        (minimize-window k2)
        (check (call-binding (keymap-lookup *prefix-map* (make-key 122))
                             (make-key-event (make-key 122) :seat seat)))
        (ok "prefix map: z brings the window back"
            (list (window-minimized-p k2) (focus-state k2 seat))
            '(nil (t t)))
        (minimize-window k2)
        (check (call-binding (keymap-lookup *prefix-map* (make-key 90))
                             (make-key-event (make-key 90) :seat seat)))
        (ok "prefix map: Z opens the chooser"
            (and *rm-menu-layer-proxy* (mapcar #'first *menu-items*))
            '("K2 - k2 (workspace 1, 40)")))))

  (format t "~&=== ~D passed, ~D failed ===~%" pass fail)
  (uiop:quit (if (zerop fail) 0 1)))
