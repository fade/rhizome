;;; Tests for the wallpaper painter record: a later rhizome process in
;;; the same session (a handover successor or a restart) stops the
;;; painters an earlier one recorded, and nothing else. Covers a
;;; handover through the module's own record, a fresh start with a
;;; stale record, a painter nobody recorded (variety's), a recorded pid
;;; now running another program or another image, a malformed record,
;;; no record at all, and the record's mode. Process start, pid lookup,
;;; /proc reads, and signals are stubbed: no swaybg runs and no real
;;; process is signalled.
(ql:quickload :rhizome)
(require :sb-posix)

(in-package #:rhizome)

(let ((*module-directory*
        (make-pathname
          :directory (append (pathname-directory
                               (asdf:system-source-directory :rhizome))
                              '("modules")))))
  (load-module "rhizome-wallpaper"))

;; Bar off: no call made while this suite runs may spawn a bar process.
(configure '(:bar (:enabled nil)))

(defun run-wallpaper-handover-tests ()
  "Run the checks; return the pass and fail counts."
  (let* ((pass 0) (fail 0)
         (home (format nil "/tmp/rhizome-test-wallpaper-handover-~A-~A/"
                       (get-universal-time) (random 100000)))
         (record (concatenate 'string home "painter-record"))
         (procs (make-hash-table))
         (events '())
         (next-pid 5000)
         (outputs '())
         (variety-pid 900)
         (variety-argv '("swaybg" "-o" "DP-1" "-i"
                         "/home/u/.config/variety/wallpaper/x.jpg"
                         "-m" "fill")))
    (labels ((ok (name actual expected)
               (if (equal actual expected)
                   (progn (incf pass)
                          (format t "~&PASS: ~A~%" name))
                   (progn (incf fail)
                          (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                                  name actual expected))))
             (sym (name) (find-symbol name '#:rhizome))
             (call (name &rest args)
               (apply (symbol-function (sym name)) args))
             (setvar (name value) (setf (symbol-value (sym name)) value))
             (image (name) (concatenate 'string home "pics/" name))
             (argv (output file)
               (list "swaybg" "-o" output "-i" file "-m" "fill"))
             (reset () (setf events '()))
             (chronological () (reverse events))
             (of-kind (kind) (remove kind (chronological)
                                     :key #'first :test-not #'eq))
             (launched-pids () (mapcar #'third (of-kind :launch)))
             (signalled () (sort (mapcar #'second (of-kind :signal)) #'<))
             (fresh-process ()
               ;; A new rhizome process: none of this module's state
               ;; survives, the processes and the record file do
               (clrhash (symbol-value (sym "*WALLPAPER-PAINTERS*")))
               (setvar "*WALLPAPER-INHERITED*" :unread))
             (spawn (pid argv) (setf (gethash pid procs) argv))
             (write-record (entries)
               (with-open-file (s record :direction :output
                                         :if-exists :supersede)
                 (with-standard-io-syntax
                   (write (list :painters entries) :stream s))))
             (entry (output pid file)
               (list :output output :pid pid :file file
                     :argv (argv output file)))
             (recorded () (call "WALLPAPER-READ-RECORD"))
             (recorded-pids ()
               (sort (mapcar (lambda (e) (getf e :pid)) (recorded)) #'<))
             (sync ()
               (with-output-to-string (*standard-output*)
                 (run-hook :outputs-changed))))
      (macrolet ((check (name actual expected)
                   `(handler-case (ok ,name ,actual ,expected)
                      (error (e)
                        (incf fail)
                        (format t "~&FAIL: ~A (error ~A)~%" ,name e)))))
        (unwind-protect
             (progn
               (dolist (name '("a.jpg" "b.jpg" "c.jpg"))
                 (let ((file (image name)))
                   (ensure-directories-exist file)
                   (with-open-file (s file :direction :output
                                           :if-exists :supersede)
                     (write-string "x" s))))
               (setvar "*WALLPAPER-RECORD-PATH*" record)
               (setvar "*WALLPAPER-HANDOVER-DELAY*" 0)
               (setvar "*WALLPAPER-LAUNCHER*"
                       (lambda (argv)
                         (let ((pid (incf next-pid)))
                           (spawn pid argv)
                           (push (list :launch argv pid) events)
                           (list :handle pid))))
               (setvar "*WALLPAPER-PID-FUNCTION*"
                       (lambda (handle) (getf handle :handle)))
               (setvar "*WALLPAPER-KILLER*"
                       (lambda (handle)
                         (remhash (getf handle :handle) procs)
                         (push (list :kill (getf handle :handle)) events)))
               (setvar "*WALLPAPER-CMDLINE-READER*"
                       (lambda (pid) (values (gethash pid procs))))
               (setvar "*WALLPAPER-TERMINATOR*"
                       (lambda (pid)
                         (remhash pid procs)
                         (push (list :signal pid) events)))
               (setf (symbol-function (sym "WALLPAPER-OUTPUT-NAMES"))
                     (lambda () outputs))
               (setvar "*WALLPAPER-CURSOR*" 0)
               (configure (list :wallpaper
                                (list :directories (list (image ""))
                                      :selection :sequential
                                      :per-output t
                                      :mode :fill
                                      :enabled t)))
               (spawn variety-pid variety-argv)

               ;; --- the record path ---
               (let ((runtime (uiop:getenv "XDG_RUNTIME_DIR"))
                     (display (uiop:getenv "WAYLAND_DISPLAY")))
                 (when (plusp (length runtime))
                   (setvar "*WALLPAPER-RECORD-PATH*" nil)
                   (check "the record lives in XDG_RUNTIME_DIR, named for the display"
                          (call "WALLPAPER-RECORD-PATH")
                          (format nil "~A/rhizome-wallpaper-painters-~A"
                                  (string-right-trim "/" runtime)
                                  (if (plusp (length display))
                                      (subseq display
                                              (1+ (or (position #\/ display
                                                                :from-end t)
                                                      -1)))
                                      "wayland-0")))
                   (setvar "*WALLPAPER-RECORD-PATH*" record)))

               ;; --- reading /proc ---
               (check "the cmdline reader returns this process's argv"
                      (let ((argv (call "WALLPAPER-READ-CMDLINE"
                                        (sb-posix:getpid))))
                        (and (consp argv) (every #'stringp argv)
                             (search "sbcl" (first argv)) t))
                      t)
               (check "the cmdline reader returns NIL for a pid that cannot exist"
                      (call "WALLPAPER-READ-CMDLINE" 99999999)
                      nil)

               ;; --- no record at all: the first rhizome of the session ---
               (setf outputs '("DP-1" "HDMI-A-1"))
               (fresh-process)
               (reset)
               (sync)
               (check "no record: one painter per output, nothing stopped"
                      (list (length (of-kind :launch)) (of-kind :kill)
                            (of-kind :signal))
                      '(2 nil nil))
               (check "the record is written, mode 0600"
                      (and (probe-file record)
                           (logand #o777 (sb-posix:stat-mode
                                          (sb-posix:stat record))))
                      #o600)
               (check "the record lists each painter: output, pid, image, argv"
                      (recorded)
                      (mapcar (lambda (e)
                                (let ((argv (second e)))
                                  (list :output (third argv) :pid (third e)
                                        :file (fifth argv) :argv argv)))
                              (of-kind :launch)))

               ;; --- handover: the successor stops what the record lists ---
               (let* ((predecessor (recorded))
                      (old-pids (sort (mapcar (lambda (e) (getf e :pid))
                                              predecessor)
                                      #'<)))
                 (fresh-process)
                 (reset)
                 (let ((log (sync)))
                   (check "handover: the predecessor's painters are signalled"
                          (signalled) old-pids)
                   (check "handover: the predecessor's painters no longer run"
                          (loop for pid in old-pids
                                never (gethash pid procs))
                          t)
                   (check "handover: one new painter per output"
                          (mapcar (lambda (e) (third (second e)))
                                  (of-kind :launch))
                          '("DP-1" "HDMI-A-1"))
                   (check "handover: each output's new painter starts before its old one stops"
                          (let ((events (chronological)))
                            (loop for e in predecessor
                                  always (< (position-if
                                             (lambda (ev)
                                               (and (eq (first ev) :launch)
                                                    (equal (third (second ev))
                                                           (getf e :output))))
                                             events)
                                            (position (list :signal
                                                            (getf e :pid))
                                                      events
                                                      :test #'equal))))
                          t)
                   (check "handover: the record holds only the new painters"
                          (recorded-pids)
                          (sort (launched-pids) #'<))
                   (check "handover: the log names each painter stopped"
                          (loop for pid in old-pids
                                always (search (format nil "painter ~D left by an earlier rhizome"
                                                       pid)
                                               log))
                          t)))

               ;; --- a re-pick in the successor stops only its own ---
               (let ((own (sort (launched-pids) #'<)))
                 (reset)
                 (with-output-to-string (*standard-output*)
                   (execute-command nil :wallpaper nil))
                 (check "re-pick: the successor's own painters stop, nothing signalled"
                        (list (sort (mapcar #'second (of-kind :kill)) #'<)
                              (of-kind :signal))
                        (list own nil))
                 (check "re-pick: the record follows the new painters"
                        (recorded-pids)
                        (sort (launched-pids) #'<)))

               ;; --- fresh start with a stale record in the same session ---
               (let ((unrecorded (loop for pid being the hash-keys of procs
                                       collect pid)))
                 (spawn 201 (argv "DP-1" (image "a.jpg")))
                 (spawn 203 (argv "DP-9" (image "b.jpg")))
                 (write-record (list (entry "DP-1" 201 (image "a.jpg"))
                                     (entry "HDMI-A-1" 202 (image "b.jpg"))
                                     (entry "DP-9" 203 (image "b.jpg"))))
                 (setf outputs '("DP-1"))
                 (fresh-process)
                 (reset)
                 (sync)
                 (check "fresh start: live recorded painters stop, on a present output and a gone one"
                        (signalled) '(201 203))
                 (check "fresh start: a recorded pid that no longer exists is not signalled"
                        (find 202 (signalled)) nil)
                 (check "fresh start: painters nobody recorded are untouched"
                        (loop for pid in unrecorded
                              always (gethash pid procs))
                        t)
                 (check "fresh start: the record holds only the new painter"
                        (mapcar (lambda (e) (list (getf e :output)
                                                  (getf e :pid)))
                                (recorded))
                        (list (list "DP-1" (first (launched-pids))))))

               ;; --- a recorded pid reused by another program ---
               (spawn 301 '("firefox" "--new-window"))
               (spawn 302 (argv "HDMI-A-1" "/other/z.jpg"))
               (write-record (list (entry "DP-1" 301 (image "a.jpg"))
                                   (entry "HDMI-A-1" 302 "/old/a.jpg")))
               (setf outputs '("DP-1" "HDMI-A-1"))
               (fresh-process)
               (check "pid reuse: entries whose cmdline differs are dropped on read"
                      (call "WALLPAPER-INHERITED") nil)
               (reset)
               (sync)
               (check "pid reuse: nothing is signalled"
                      (of-kind :signal) nil)
               (check "pid reuse: both processes still run"
                      (list (gethash 301 procs) (and (gethash 302 procs) t))
                      (list '("firefox" "--new-window") t))
               (check "pid reuse: neither pid stays in the record"
                      (intersection '(301 302) (recorded-pids))
                      nil)

               ;; --- a pid reused between reading the record and the stop ---
               (spawn 401 (argv "DP-1" (image "c.jpg")))
               (let ((late (entry "DP-1" 401 (image "c.jpg"))))
                 (setvar "*WALLPAPER-INHERITED*" (list late))
                 (spawn 401 '("bash"))
                 (reset)
                 (with-output-to-string (*standard-output*)
                   (call "WALLPAPER-RETIRE-INHERITED" late))
                 (check "a pid reused before the stop is not signalled"
                        (list (of-kind :signal) (gethash 401 procs))
                        (list nil '("bash"))))

               ;; --- variety's painter, never recorded ---
               (check "a painter nobody recorded is never signalled"
                      (list (gethash variety-pid procs)
                            (find variety-pid (signalled)))
                      (list variety-argv nil))

               ;; --- a malformed record reads as none ---
               (with-open-file (s record :direction :output
                                         :if-exists :supersede)
                 (write-string "(:painters ((:output \"DP-1\" :pid #.(error \"x\")" s))
               (fresh-process)
               (reset)
               (let ((log (sync)))
                 (check "malformed record: painting goes on, nothing signalled"
                        (list (length (of-kind :launch)) (of-kind :signal))
                        '(2 nil))
                 (check "malformed record: logged as unreadable"
                        (and (search "painter record unreadable" log) t)
                        t)
                 (check "malformed record: replaced by a readable one"
                        (recorded-pids)
                        (sort (launched-pids) #'<)))

               ;; --- no record file at all, painters already running ---
               (delete-file record)
               (fresh-process)
               (reset)
               (sync)
               (check "no record file: nothing signalled, every output painted"
                      (list (of-kind :signal) (length (of-kind :launch)))
                      '(nil 2))

               ;; --- disabled: an inherited painter stops too ---
               (spawn 601 (argv "DP-1" (image "a.jpg")))
               (write-record (list (entry "DP-1" 601 (image "a.jpg"))))
               (configure '(:wallpaper (:enabled nil)))
               (fresh-process)
               (reset)
               (sync)
               (check "disabled: the inherited painter is signalled, nothing launched"
                      (list (signalled) (of-kind :launch))
                      '((601) nil))
               (check "disabled: the record is empty"
                      (recorded) nil))
          (ignore-errors (uiop:delete-directory-tree
                          (pathname home) :validate t)))))
    (values pass fail)))

(multiple-value-bind (pass fail) (run-wallpaper-handover-tests)
  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (when (plusp fail)
    (uiop:quit 1)))
