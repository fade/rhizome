;;; Rhizome configuration
;;;
;;; Configuration is a nested plist stored in *config*. Defaults are
;;; defined by DEFAULT-CONFIG; user overrides live in config.lisp in
;;; the config directory ($XDG_CONFIG_HOME/rhizome/, by default
;;; ~/.config/rhizome/), which typically contains calls to
;;; (rhizome:configure '(...)). Configuration can be changed live from
;;; the REPL - the bar and other consumers pick changes up immediately.

(in-package #:rhizome)

;;; --- Config data structure helpers ---

(defun config-plist-p (list)
  "True when LIST is a non-empty property list: even length, with a
keyword at every key position. Values may be anything, keywords
included."
  (and (listp list)
       (plusp (length list))
       (evenp (length list))
       (every #'keywordp (loop for x on list by #'cddr collect (first x)))))

(defparameter *config-value-paths*
  '((:bar :modules :left)
    (:bar :modules :center)
    (:bar :modules :right)
    (:tiling :placement :new-window))
  "Key paths in *CONFIG* whose list value replaces wholesale on override,
whatever it holds: the bar module lists and the :new-window preference
list.")

(defun merge-plist (base override &optional path)
  "Merge OVERRIDE into BASE key by key and return a new plist. BASE is
not modified. PATH is BASE's key path from the root of *CONFIG*, NIL
for *CONFIG* itself. A caller merging a plist that is not part of
*CONFIG*, such as the theme roles, passes NIL and gets no value-path
replacement.

A key present on both sides merges recursively when both values are
config plists (CONFIG-PLIST-P) and its path is not in
*CONFIG-VALUE-PATHS*. Otherwise the OVERRIDE value replaces the BASE
value. A list of plists, such as :window-rules, is never a config
plist and also replaces."
  (loop with merged = (copy-list base)
        for (key value) on override by #'cddr
        do (let ((existing (getf merged key))
                 (here (append path (list key))))
             (setf (getf merged key)
                   (if (and (config-plist-p existing)
                            (config-plist-p value)
                            (not (member here *config-value-paths*
                                         :test #'equal)))
                       (merge-plist existing value here)
                       value)))
        finally (return merged)))

(defun config-get (path &key (config *config*))
  "Look up a config value by a list of keys, e.g. (:bar :height).
Returns (values value found-p)."
  (labels ((walk (keys plist)
             (let ((value (getf plist (first keys) '%missing)))
               (cond
                 ((eq value '%missing) (values nil nil))
                 ((rest keys)
                  (if (listp value)
                      (walk (rest keys) value)
                      (values nil nil)))
                 (t (values value t))))))
    (walk path config)))

(defun config-getf (path key &key (config *config*) (default nil default-p))
  "Convenience: get KEY inside the config group at PATH."
  (multiple-value-bind (group foundp)
      (config-get path :config config)
    (if foundp
        (multiple-value-bind (value vfoundp)
            (getf group key '%missing)
          (if (eq value '%missing)
              (if default-p default nil)
              (values value vfoundp)))
        (if default-p default nil))))

(defun parse-hex-color (string)
  "Parse \"#1a1b26\" into (values r g b)."
  (let ((clean (string-trim '(#\#) string)))
    (values
      (parse-integer clean :start 0 :end 2 :radix 16)
      (parse-integer clean :start 2 :end 4 :radix 16)
      (parse-integer clean :start 4 :end 6 :radix 16))))

;;; --- Defaults ---

(defun default-config ()
  "Return the default configuration plist."
  '(:bar (:enabled t
          :height 20
          :interval 0.15
          :padding 6
          :opacity 0.9
          :modules (:left (:workspaces :layout :windows)
                    :center (:clock)
                    :right (:tray :network :volume :battery)))
    :modules (:clock (:format "%a %d %b %H:%M")
              :battery (:interval 5)
              :volume (:interval 5
                       :on-click "pavucontrol"
                       :on-scroll-up "wpctl set-volume -l 1.0 @DEFAULT_AUDIO_SINK@ 5%+"
                       :on-scroll-down "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-")
              :network (:interval 10
                        :on-click "nm-connection-editor"))
    :window-rules ()
    :dialogs (:float t
              ;; A window whose client names a parent floats on map;
              ;; a window rule with :float nil keeps one app's dialogs
              ;; tiled. A dialog that opens on a hidden workspace
              ;; shows a notice for :notify-seconds in :notify-color;
              ;; C-t d (goto-last-dialog) goes to it.
              :notify-seconds 10
              :notify-color "#ff5fd7")
    :windows (:decorations :server
              ;; :server asks every client that supports it for
              ;; server-side decorations (no client titlebar; rhizome
              ;; draws only borders). :client leaves clients to draw
              ;; their own titlebars.
              )
    :workspaces (:types nil
                 ;; (2 :floating): per-workspace group types,
                 ;; :tile (frame trees, the default) or :floating
                 ;; (StumpWM's floating group). The scroll ribbon
                 ;; is set live, through C-t l, or set-group-type
                 ;; from the rhizome-display module.
                 :output-focus nil
                 ;; (7 :niri): per-workspace overrides of
                 ;; (:pointer :output-focus), read for the
                 ;; workspace shown on the output under the pointer
                 :default-layout :master-stack
                 ;; the layout untouched workspaces use;
                 ;; switch-layout stores per-workspace
                 :index-base 1
                 ;; the number the first workspace shows as (0 or
                 ;; 1) wherever a workspace number is shown or typed.
                 ;; Also :count N (workspaces on a screen without
                 ;; its own entry) and :screens (("HDMI-A-1" :count
                 ;; 6 :names ("mail" "web"))), keyed by connector
                 ;; name; see workspace-numbers.lisp
                 )
    :pointer (:warp-on-switch t
              ;; :output-focus selects how an output with an empty
              ;; desktop becomes current: :stumpwm (MOD+Left on
              ;; empty desktop) or :niri (that, and pointer motion
              ;; onto empty desktop).
              :output-focus :stumpwm
              ;; :focus-policy :click focuses a window when it is
              ;; clicked; :sloppy also focuses the window the pointer
              ;; moves into, without raising it (StumpWM's
              ;; *mouse-focus-policy*).
              :focus-policy :click)
    ;; :name selects themes/NAME.theme; :roles and :elements adjust
    ;; it (see theme.lisp)
    :theme (:name "tokyo-night"
            :font-family "monospace"
            :font-size 14
            :frame-outline-empty "#ff9e64"
            ;; Outline colour of a focused frame that shows no
            ;; window; nil uses the :frame-outline colour
            :frame-outline-empty-width 1
            ;; Outline width in px of a focused frame that shows no
            ;; window; nil uses the :frame-outline-width
            )
    :launcher (:opacity 0.9
               :icon-size 20)
    :gaps (:inner 6
           ;; Pixels of breathing room around each tiled window.
           ;; Adjacent windows show twice this between them, screen
           ;; edges once. 0 restores the classic flush tiling.
           )
    :frames (:prune-empty :auto
             ;; Which empty frames close. :auto keeps the frames a
             ;; user split makes and prunes a frame a new window split
             ;; open once it is empty; :never keeps every empty frame,
             ;; as StumpWM does; :always prunes every empty frame.
             :focus-empty nil
             ;; T lets frame focus (C-t arrows, C-t f) move into an
             ;; empty frame: keyboard focus clears and the next new
             ;; window opens there. NIL skips empty frames in C-t f
             ;; and leaves keyboard focus where it is.
             :cycle-skips-empty nil
             ;; T makes fnext and fprev pass over empty frames and
             ;; stop only on frames holding a window. NIL stops on
             ;; every frame, as StumpWM does.
             )
    :fselect (:timeout 20
              ;; Seconds C-t f waits for a frame label before the
              ;; labels close; nil waits until a key arrives
              )
    :animations (:enabled t
                 ;; length of a glide: every glide but the workspace slide
                 :duration-ms 200
                 ;; length of the slide-in on a workspace switch
                 :workspace-duration-ms 160
                 ;; :easing :ease-out-cubic (default) | :linear |
                 ;; :ease-in-out — window glide: workspace slide-ins,
                 ;; expose gliding into the grid, float/maximize
                 :easing :ease-out-cubic)
    :window-state (:enabled t
                   ;; Remember identifier-based window placements
                   ;; across WM restarts (river v4 identifiers)
                   )
    :output (:presentation-mode :vsync
             ;; :async for tearing/lowest latency on high-refresh
             ;; panels; a render-sequence request (river v4)
             )
    ;; :warp-on-switch t warps the pointer to the output center on
    ;; workspace switch (river_seat_v1.pointer_warp); set it nil if
    ;; pointer jumps bother you. xcursor theme/size default to the
    ;; XCURSOR_THEME/XCURSOR_SIZE the session exports.

    :notifications (:enabled t
                    ;; The bar serves org.freedesktop.Notifications
                    ;; unless another process owns the name.
                    :timeout-seconds 5
                    ;; Seconds a normal notification that asks for
                    ;; the server's default stays; nil keeps it until
                    ;; it is dismissed
                    :low (:timeout-seconds 3)
                    :critical (:timeout-seconds nil)
                    ;; Per urgency level (:low, :normal, :critical):
                    ;; :timeout-seconds replaces the default above
                    ;; for that level (nil stays until dismissed), and
                    ;; :border-width sets the message window border
                    ;; in pixels, up to 8 (unset: 1, 2, and 4). A
                    ;; critical notification ignores the sender's
                    ;; expire_timeout.
                    )
    :displays (:layout ()
               ;; Output positions, applied at startup, on hotplug,
               ;; and on configure. Each spec's KEY matches a connector
               ;; name or a description substring; :primary only anchors
               ;; relative placement (river has no primary output):
               ;; (("HDMI-A-1" :left-of "DVI-D-1") ("DVI-D-1" :primary t))
               ;; (("HDMI-A-1" :position (0 0)) ("DVI-D-1" :position (1920 0)))
               ;; Per head, also :mode "1920x1200@60" and :scale 1.5.
               )
    :ipc (:enabled t
          ;; :client-idle-seconds sets how many seconds a client may
          ;; neither send nor read before it is dropped; unset uses
          ;; *ipc-client-idle-seconds* (5)
          )
    ;; Slynk REPL server on 127.0.0.1 (M-x sly-connect). A :swank
    ;; group in user config is still read when :slynk is left at
    ;; these defaults; see REPL-SERVER-SETTINGS.
    :slynk (:enabled t
            :port 4005)))

(defun repl-server-settings (&key (config *config*))
  "Return (values enabled-p port) for the REPL server in CONFIG.
Read the :slynk group. When CONFIG holds a :swank group and the
:slynk group still equals its default, read :swank instead, so a
configuration written for the earlier swank server keeps its port and
its :enabled switch. Missing keys default to enabled and port 4005."
  (let ((group (if (and (nth-value 1 (config-get '(:swank) :config config))
                        (equal (getf config :slynk)
                               (getf (default-config) :slynk)))
                   '(:swank)
                   '(:slynk))))
    (let ((env-port (let ((p (uiop:getenv "RHIZOME_SLYNK_PORT")))
                      (and p (plusp (length p))
                           (parse-integer p :junk-allowed t)))))
      (cond ((null env-port)
             (values (config-getf group :enabled :config config :default t)
                     (config-getf group :port :config config :default 4005)))
            ((zerop env-port)
             ;; RHIZOME_SLYNK_PORT=0: no REPL (the nested instance)
             (values nil 0))
            (t
             ;; the env var wins: a second rhizome cannot share the
             ;; config's port
             (values t env-port))))))

(defun border-rgba32 (r g b &optional (a #xff))
  "Return 8-bit channels R G B A (0-255, straight alpha) as four 32-bit
values for river_window_v1.set_borders: 0 is 0%, #xffffffff is 100%,
colour channels pre-multiplied by alpha."
  (flet ((scale (channel)
           (floor (* channel a #x01010101) #xff)))
    (values (scale r) (scale g) (scale b) (* a #x01010101))))

(defvar *config* (default-config)
  "The current rhizome configuration.")

;;; --- Public config API ---

(defun normalize-theme-selection (plist)
  "PLIST with a (:theme \"NAME\") entry rewritten as
(:theme (:name \"NAME\")), so a theme chosen by name merges into the
:theme group instead of replacing it."
  (let ((theme (getf plist :theme)))
    (if (stringp theme)
        (let ((copy (copy-list plist)))
          (setf (getf copy :theme) (list :name theme))
          copy)
        plist)))

(defun configure (plist)
  "Merge PLIST into *config* and apply it. For example:

  (rhizome:configure '(:bar (:modules (:left (:layout :windows)
                                          :center (:clock)
                                          :right (:battery))
                           :height 24)))
  (rhizome:configure '(:bar (:enabled nil)))   ; disable the bar
  (rhizome:configure '(:frames (:prune-empty :never)))  ; keep every empty frame
  ;; new windows fill an empty frame first (see placement.lisp)
  (rhizome:configure '(:tiling (:placement (:new-window (:empty :focused)))))
  (rhizome:configure '(:theme \"tokyo-night\"))  ; a theme by name

A theme name given as (:theme \"NAME\") sets (:theme :name) and keeps
the rest of the :theme group. Each deprecated colour key in PLIST
warns once (see theme.lisp).

Running components take the change without a restart: the WM redraws,
and the bar process receives its settings and the theme through the
WM snapshot."
  (let ((plist (normalize-theme-selection plist)))
    (when (fboundp 'warn-deprecated-colour-keys)
      (funcall (symbol-function 'warn-deprecated-colour-keys) plist))
    ;; window rules belong to SOURCES now: the current one owns them
    (when (getf plist :window-rules)
      (set-window-rules (getf plist :window-rules))
      (remf plist :window-rules))
    (setf *config* (merge-plist *config* plist)))
  (apply-config)
  *config*)

(defun apply-config ()
  "Apply the current configuration to running components. Never
runs component restarts inside the bar process (the bar loading the
user config would otherwise spawn bars — see *bar-process-mode*)."
  (unless (and (boundp '*bar-process-mode*) *bar-process-mode*)
    (when (fboundp 'bar-apply-config)
      (funcall (symbol-function 'bar-apply-config)))
    (when (fboundp 'font-apply-config)
      (funcall (symbol-function 'font-apply-config)))
    (when (fboundp 'output-apply-config)
      (funcall (symbol-function 'output-apply-config)))
    (when (fboundp 'display-apply-layout)
      (handler-case (funcall (symbol-function 'display-apply-layout))
        (error (e)
          (format t "~&; Rhizome: display layout failed: ~A~%" e))))
    (when (fboundp 'reconcile-workspace-counts)
      (funcall (symbol-function 'reconcile-workspace-counts)))
    (when (fboundp 'theme-apply-config)
      (funcall (symbol-function 'theme-apply-config)))))

(defun rhizome-home ()
  "The base directory for rhizome's per-instance state (snapshot,
takeover, window-state, bar log): $RHIZOME_STATE_HOME when set - a
second rhizome against a NESTED river keeps its own state instead
of clobbering the live session's - else the user's home."
  (or (let ((dir (uiop:getenv "RHIZOME_STATE_HOME")))
        (and dir (plusp (length dir))
             ;; ensure-directory-pathname: RHIZOME_STATE_HOME=/tmp/x
             ;; parses as a FILE named x in /tmp without it, and
             ;; merge-pathnames then drops it from every state path
             (uiop:ensure-directory-pathname dir)))
      (user-homedir-pathname)))

;;; *current-source* is defined (with its documentation) in
;;; sources.lisp, which loads after this file. Declared special
;;; here so reload-config's (let ((*current-source* :config)) ...)
;;; binds the dynamic variable, not a lexical one - a config
;;; file's rules landed under :repl for exactly that reason.
(defvar *current-source*)

(defun config-pathname ()
  "Pathname of the user config file, config.lisp in the config
directory."
  (merge-pathnames #P"config.lisp" (config-directory)))

;;; --- Modifier keys (define once, use many) ---
;;;
;;; River's xkb bindings take modifier lists; these variables name the
;;; common ones so bindings read as intent, not bitmasks. *mod* is THE
;;; user modifier — every direct binding (MOD+Return terminal,
;;; MOD+1..9 workspaces, MOD+drag window moves, ...) routes through
;;; it. Default Super (:mod4); change at runtime with
;;; (rhizome:set-user-mod :alt) or :super.

(defparameter *mod-none*  '(:none)
  "No modifier.")
(defparameter *mod-shift* '(:shift)
  "Shift.")
(defparameter *mod-ctrl*  '(:ctrl)
  "Control (the C-t prefix chord).")
(defparameter *mod-alt*   '(:mod1)
  "Alt.")
(defparameter *mod-super* '(:mod4)
  "Super / Logo / Windows key.")

(defparameter *mod* *mod-super*
  "The user modifier: what direct keybindings and pointer grabs
(MOD+drag moves a window) are bound to. Defaults to Super; set to
*mod-alt* for the classic StumpWM-on-X11 Alt feel.")

(defun resolve-mod (mod)
  "Map a friendly modifier name (:alt, :super, :ctrl) to its modifier
list, or NIL if unknown."
  (case mod
    ((:alt :mod1) *mod-alt*)
    ((:super :logo :windows :mod4) *mod-super*)
    ((:ctrl :control) *mod-ctrl*)
    (t nil)))

;;; --- Fuzzy matching (prompt + launcher filtering) ---

(defun fuzzy-match-p (query candidate)
  "Whether QUERY's characters appear in CANDIDATE in order,
case-insensitively — a subsequence match that subsumes substring
matching (\"ff\" matches \"Firefox\", \"xf\" does not)."
  (loop with i = 0
        for ch across query
        for pos = (position ch candidate :start i :test #'char-equal)
        unless pos
          return nil
        do (setf i (1+ pos))
        finally (return t)))

(defun fuzzy-filter (query candidates)
  "Candidates matching QUERY, substring matches first, fuzzy-only
matches after; original order preserved within each group. An empty
query returns the candidates unchanged."
  (if (zerop (length query))
      candidates
      (let ((direct '()) (fuzzy '()))
        (dolist (c candidates)
          (cond ((null c))
                ((search query c :test #'char-equal) (push c direct))
                ((fuzzy-match-p query c) (push c fuzzy))))
        (nconc (nreverse direct) (nreverse fuzzy)))))

;;; --- Config loads leave rhizome's code alone ---
;;;
;;; A config file may call asdf:load-system on a system that depends
;;; on rhizome. Recompiling rhizome inside the running window manager
;;; can fail halfway and leaves a mix of old and new code, so for the
;;; length of a config load rhizome and every system it depends on are
;;; immutable to ASDF: their definitions are not re-read and their
;;; files are neither compiled nor loaded. Every other system, the
;;; user's own included, loads and reloads as usual.

(defvar *config-load-frozen-roots* '("rhizome")
  "Names of the systems a config load never rebuilds. Every loaded
system they depend on, directly or not, is frozen with them.")

(defvar *config-load-frozen-systems* nil
  "EQUAL hash set of the system names frozen for the config load in
progress; NIL outside a config load.")

(defvar *config-load-reached-systems* nil
  "Names of the frozen systems ASDF looked up during the config load in
progress, newest first.")

(defun add-registered-primaries (set)
  "Add to the EQUAL hash set SET the primary system of each secondary
system named in it, when ASDF has that primary registered. Return SET.
ASDF looks a secondary system's primary up first, and an unfrozen
primary whose definition file changed is read again from disk."
  (loop for name in (loop for key being the hash-keys of set collect key)
        for primary = (asdf:primary-system-name name)
        when (and (string/= primary name) (asdf:registered-system primary))
          do (setf (gethash primary set) t))
  set)

(defun loaded-dependency-closure (roots)
  "Return an EQUAL hash set of the names of the loaded systems among
ROOTS and every loaded system they depend on, directly or not. Only
systems registered with ASDF are walked; no system definition is read
from disk."
  (let ((set (make-hash-table :test 'equal))
        (loaded (make-hash-table :test 'equal))
        (immutable (make-hash-table :test 'equal)))
    (dolist (name (asdf:already-loaded-systems))
      (setf (gethash name loaded) t
            (gethash name immutable) t))
    ;; immutable while walking, the primaries of loaded secondary
    ;; systems included: dependency lookups answer from the registry
    ;; instead of re-reading changed .asd files
    (let ((asdf::*immutable-systems* (add-registered-primaries immutable)))
      (labels ((walk (name)
                 (let ((system (and (gethash name loaded)
                                    (not (gethash name set))
                                    (asdf:registered-system name))))
                   (when system
                     (setf (gethash name set) t)
                     (dolist (spec (asdf:system-depends-on system))
                       (let ((dependency
                               (handler-case
                                   (asdf::resolve-dependency-spec system spec)
                                 (error () nil))))
                         (when dependency
                           (walk (asdf:component-name
                                  (asdf:component-system dependency))))))))))
        (dolist (root roots)
          (walk (asdf:coerce-name root)))))
    set))

(defun frozen-systems-set ()
  "Return an EQUAL hash set of the systems a config load freezes: the
loaded dependency closure of *config-load-frozen-roots*, the
registered primary system of each secondary system in it, and every
system ASDF already holds as immutable."
  (let ((set (add-registered-primaries
              (loaded-dependency-closure *config-load-frozen-roots*)))
        (immutable asdf::*immutable-systems*))
    (when (hash-table-p immutable)
      (maphash (lambda (name value)
                 (setf (gethash name set) value))
               immutable))
    set))

(defmethod asdf:find-system :around ((name string) &optional (error-p t))
  "Record a lookup of a system frozen for the config load in progress."
  (declare (ignore error-p))
  (let ((frozen *config-load-frozen-systems*))
    (when (and frozen (gethash name frozen))
      (pushnew name *config-load-reached-systems* :test #'string=)))
  (call-next-method))

(defun system-changed-since-load-p (name)
  "True when a source file of the loaded system NAME was written after
the image loaded it."
  (let ((system (asdf:registered-system name))
        (load-op (asdf:make-operation 'asdf:load-op)))
    (labels ((changed-p (component)
               (typecase component
                 (asdf:parent-component
                  (some #'changed-p (asdf:component-children component)))
                 (asdf:cl-source-file
                  (let ((stamp (asdf::component-operation-time load-op component))
                        (path (asdf:component-pathname component)))
                    (and (realp stamp)
                         path
                         (probe-file path)
                         (> (or (file-write-date path) 0) stamp)))))))
      (and system (changed-p system)))))

(defun call-with-rhizome-frozen (thunk)
  "Call THUNK with the systems of frozen-systems-set frozen: ASDF does
not re-read their definitions and neither compiles nor loads their
files. Other systems load and reload as usual. Return THUNK's primary
value and the sorted names of the frozen systems THUNK reached whose
source changed after the image loaded them."
  (let* ((frozen (frozen-systems-set))
         (*config-load-frozen-systems* frozen)
         (*config-load-reached-systems* nil)
         (asdf::*immutable-systems* frozen)
         (result (funcall thunk)))
    (values result
            (sort (remove-if-not #'system-changed-since-load-p
                                 *config-load-reached-systems*)
                  #'string<))))

;;; --- Revisions, read from git's files ---

(defun file-first-line (path)
  "Return the first line of the file at PATH with surrounding
whitespace trimmed, or NIL when it cannot be read."
  (handler-case
      (with-open-file (stream path :if-does-not-exist nil)
        (when stream
          (let ((line (read-line stream nil)))
            (and line (string-trim '(#\Space #\Tab #\Return) line)))))
    (error () nil)))

(defun git-object-id-p (string)
  "True when STRING is a full git object id: 40 or 64 hexadecimal
digits."
  (and (stringp string)
       (member (length string) '(40 64))
       (every (lambda (char) (digit-char-p char 16)) string)
       t))

(defun git-directories (directory)
  "Return the git directory of the work tree at DIRECTORY and its
common directory, which holds the shared refs of a linked worktree.
Both are the .git directory in an ordinary checkout. Return NIL when
DIRECTORY has no .git directory or .git file."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (dot-git (uiop:merge-pathnames* ".git/" directory))
         (git-dir
           (if (uiop:directory-exists-p dot-git)
               dot-git
               (let ((line (file-first-line
                            (uiop:merge-pathnames* ".git" directory))))
                 (when (and line (uiop:string-prefix-p "gitdir:" line))
                   (uiop:ensure-directory-pathname
                    (uiop:merge-pathnames*
                     (uiop:parse-native-namestring
                      (string-trim " " (subseq line 7)))
                     directory)))))))
    (when git-dir
      (let ((common (file-first-line
                     (uiop:merge-pathnames* "commondir" git-dir))))
        (values git-dir
                (if common
                    (uiop:ensure-directory-pathname
                     (uiop:merge-pathnames*
                      (uiop:parse-native-namestring common) git-dir))
                    git-dir))))))

(defun git-packed-ref (common-dir ref)
  "Return the object id packed-refs in COMMON-DIR holds for REF, or
NIL."
  (handler-case
      (with-open-file (stream (uiop:merge-pathnames* "packed-refs" common-dir)
                              :if-does-not-exist nil)
        (when stream
          (loop for line = (read-line stream nil)
                while line
                do (let ((space (position #\Space line)))
                     (when (and space
                                (string= ref (string-trim
                                              '(#\Return)
                                              (subseq line (1+ space)))))
                       (return (subseq line 0 space)))))))
    (error () nil)))

(defun git-head-revision (directory)
  "Return the object id HEAD names in the git work tree at DIRECTORY,
read from git's files, or NIL when it cannot be read."
  (multiple-value-bind (git-dir common-dir) (git-directories directory)
    (let ((head (and git-dir
                     (file-first-line (uiop:merge-pathnames* "HEAD" git-dir)))))
      (cond ((null head) nil)
            ((uiop:string-prefix-p "ref:" head)
             (let* ((ref (string-trim " " (subseq head 4)))
                    (relative (uiop:parse-unix-namestring ref))
                    (id (or (file-first-line
                             (uiop:merge-pathnames* relative git-dir))
                            (file-first-line
                             (uiop:merge-pathnames* relative common-dir))
                            (git-packed-ref common-dir ref))))
               (and (git-object-id-p id) (string-downcase id))))
            ((git-object-id-p head) (string-downcase head))))))

(defun rhizome-checkout-revision ()
  "Return the object id of HEAD in the git work tree rhizome's system
definition lives in, or NIL when it cannot be read."
  (let ((system (asdf:registered-system "rhizome")))
    (and system
         (handler-case
             (git-head-revision (asdf:system-source-directory system))
           (error () nil)))))

(defvar *rhizome-revision* (rhizome-checkout-revision)
  "Object id of the rhizome checkout's HEAD when this image first loaded
rhizome, or NIL when it could not be read. Reloading this file keeps
the value.")

(defparameter *notice-line-limit* 80
  "Most characters a config notice line takes. The message window does
not wrap: 80 characters at the 8-pixel bitmap advance take 640 of its
684 text pixels.")

(defun fit-notice-line (text)
  "Return TEXT when it has at most *notice-line-limit* characters,
otherwise its start cut to that length, ending in \"...\"."
  (if (<= (length text) *notice-line-limit*)
      text
      (concatenate 'string (subseq text 0 (- *notice-line-limit* 3)) "...")))

(defun changed-systems-notice (names)
  "Return the notice for the frozen systems NAMES whose source changed
since the image loaded them. Line 1 names the systems and the remedy.
When rhizome is among NAMES, it is named first, and line 2 gives the
revision running and the revision checked out, each \"unknown\" when
it cannot be read. Names that would take line 1 past
*notice-line-limit* characters are counted instead of listed, the
first name always listed."
  (flet ((short (revision)
           (if revision (subseq revision 0 (min 12 (length revision))) "unknown"))
         (first-line (shown hidden)
           (format nil "changed since start, not reloaded: ~{~A~^, ~}~@[ and ~D more~]; restart to load"
                   shown (and (plusp hidden) hidden))))
    (let* ((rhizome-p (member "rhizome" names :test #'string=))
           (ordered (if rhizome-p
                        (cons "rhizome" (remove "rhizome" names :test #'string=))
                        names))
           (total (length ordered))
           (line (loop for count from total downto 1
                       for line = (first-line (subseq ordered 0 count)
                                              (- total count))
                       when (or (= count 1)
                                (<= (length line) *notice-line-limit*))
                         return line)))
      (if rhizome-p
          (format nil "~A~%rhizome running ~A, checkout ~A"
                  line (short *rhizome-revision*)
                  (short (rhizome-checkout-revision)))
          line))))

;;; --- Config load notices ---

(defvar *pending-config-notice* nil
  "Text of a config notice posted before the window manager connected,
for show-pending-config-notice; NIL when there is none.")

(defvar *config-load-failure-notice*
  "config load failed partway, earlier bindings active"
  "Status line of the notice for a config load that signals an error.
The next line of the notice is the first line of the condition, cut to
*notice-line-limit* characters. The startup load undoes nothing, so
this default states that bindings made before the error stay active.
reload-config binds it for the reload's load.")

(defun message-window-ready-p ()
  "True when show-message can draw: the compositor, shared memory, and
layer shell globals are all bound. Otherwise show-message only logs."
  (flet ((bound-value (symbol)
           (and (boundp symbol) (symbol-value symbol))))
    (and (bound-value '*compositor*)
         (bound-value '*shm*)
         (bound-value '*layer-shell*)
         t)))

(defun post-config-notice (text)
  "Show TEXT in the message window until it is dismissed or replaced,
and log it once. While the message window cannot draw, as before the
window manager connects, also hold TEXT for
show-pending-config-notice. In the bar process, only log it."
  (cond ((and (boundp '*bar-process-mode*)
              (symbol-value '*bar-process-mode*))
         (format t "~&; Rhizome: ~A~%" text))
        (t
         (if (message-window-ready-p)
             (format t "~&; Rhizome: ~A~%" text)
             (setf *pending-config-notice* text))
         (when (fboundp 'show-message)
           (funcall 'show-message text nil))))
  text)

(defun show-pending-config-notice ()
  "Show the config notice held from before the message window could
draw, until it is dismissed or replaced. Keep holding it while the
window still cannot draw; post-config-notice has already logged it."
  (let ((text *pending-config-notice*))
    (when (and text (message-window-ready-p))
      (setf *pending-config-notice* nil)
      (when (fboundp 'show-message)
        (funcall 'show-message text nil)))))

(defun condition-first-line (condition)
  "Return the first line of CONDITION's report, printed without the
pretty printer; the condition's type name when the report signals."
  (let* ((text (or (ignore-errors
                     (let ((*print-pretty* nil))
                       (princ-to-string condition)))
                   (string (type-of condition))))
         (end (position #\Newline text)))
    (string-trim " " (subseq text 0 end))))

;; Redefinable: callers in this file must not rely on the return type
;; the compiler derives from the definition below.
(declaim (notinline load-user-config))

(defun load-user-config ()
  "Load the user's config file if it exists. The default keymaps are
built first, so a user binding inside a default sub-keymap, or through
the prefix key, extends the default instead of replacing it. The load
IS the :config source - whatever registers inside (rules, keybindings)
files under :config, whether from the startup load, a
reload-config, or a direct call.

rhizome and the systems it depends on stay frozen for the length of
the load (see call-with-rhizome-frozen). One notice reports a load that
signals an error (see *config-load-failure-notice*), and names each
frozen system the load reached whose source changed since the image
loaded it.

Return :LOADED after a clean load, NIL without a config file, or
:FAILED and the condition when the load signals an error."
  (when (fboundp 'ensure-default-keybindings)
    (funcall 'ensure-default-keybindings))
  (let ((*current-source* :config)
        (path (config-pathname)))
    (when (probe-file path)
      (format t "~&; Rhizome: loading config from ~A~%" path)
      (multiple-value-bind (condition changed)
          (call-with-rhizome-frozen
           (lambda ()
             (handler-case (progn (load path) nil)
               (error (e)
                 (format t "~&; Rhizome: error loading config: ~A~%" e)
                 e))))
        (let ((lines
                (append
                 (when condition
                   (list *config-load-failure-notice*
                         (fit-notice-line (condition-first-line condition))))
                 (when changed
                   (list (changed-systems-notice changed))))))
          (when lines
            (post-config-notice (format nil "~{~A~^~%~}" lines))))
        (if condition
            (values :failed condition)
            :loaded)))))

(defun reload-config ()
  "Re-read the config file as the :config source, starting from the
defaults, and apply the result. Return *config*.

When the load signals an error or is left by a non-local exit, a
notice says the previous bindings were kept, and these return to their
state before the reload:
  the :config keybindings
  the :config window rules
  *config*
  the workspace counts set at runtime

A partially loaded file can also set global variables, add hooks, and
define commands. None of these is undone."
  (let ((previous-config (copy-tree *config*))
        (previous-source (snapshot-config-source))
        (previous-counts (when (fboundp 'workspace-count-overrides-snapshot)
                           (funcall 'workspace-count-overrides-snapshot)))
        (status :unfinished))
    (unwind-protect
         (progn
           (setf *config* (default-config))
           ;; Counts set by add-workspace and remove-workspace end here
           (when (fboundp 'clear-workspace-count-overrides)
             (funcall 'clear-workspace-count-overrides))
           (reset-config-source)
           (when (fboundp 'clear-theme-cache)
             (funcall 'clear-theme-cache))
           (setf status (let ((*current-source* :config)
                              (*config-load-failure-notice*
                                "config load failed, previous bindings kept"))
                          (load-user-config))))
      ;; every way out: a failed load, or one left by a non-local exit
      (unwind-protect
           (when (member status '(:failed :unfinished))
             (setf *config* previous-config)
             (restore-config-source previous-source)
             (when previous-counts
               (funcall 'restore-workspace-count-overrides previous-counts)))
        (apply-config)
        (when (eq status :unfinished)
          (post-config-notice
           (format nil "config load failed, previous bindings kept~%the load did not finish")))))
    *config*))
