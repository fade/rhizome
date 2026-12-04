;;; Tests for the swayidle argument list built from (:idle ...) and the
;;; configured locker: each timeout is enabled on its own, and swaylock
;;; is made to daemonize so swayidle -w returns once the session locks.
;;; Nothing is spawned.
(ql:quickload :rhizome)

(in-package #:rhizome)

(configure '(:bar (:enabled nil)))

(defparameter *idle-manager-dpms-args*
  '("timeout" "600" "wlopm --off *" "resume" "wlopm --on *")
  "The DPMS timeout arguments for a 600 second timeout.")

(let ((pass 0) (fail 0))
  (flet ((ok (name actual expected)
           (if (equal actual expected)
               (progn (incf pass)
                      (format t "~&PASS: ~A~%" name))
               (progn (incf fail)
                      (format t "~&FAIL: ~A (got ~S, wanted ~S)~%"
                              name actual expected)))))

    ;; --- Which timeouts run ---

    (ok "lock only"
        (idle-manager-arguments 300 nil '("swaylock"))
        '("swayidle" "-w" "timeout" "300" "swaylock -f"))
    (ok "lock only, dpms 0"
        (idle-manager-arguments 300 0 '("swaylock"))
        '("swayidle" "-w" "timeout" "300" "swaylock -f"))
    (ok "dpms only, lock nil"
        (idle-manager-arguments nil 600 '("swaylock"))
        (list* "swayidle" "-w" *idle-manager-dpms-args*))
    (ok "dpms only, lock 0"
        (idle-manager-arguments 0 600 '("swaylock"))
        (list* "swayidle" "-w" *idle-manager-dpms-args*))
    (ok "lock and dpms"
        (idle-manager-arguments 300 600 '("swaylock"))
        (list* "swayidle" "-w" "timeout" "300" "swaylock -f"
               *idle-manager-dpms-args*))
    (ok "neither, both nil"
        (idle-manager-arguments nil nil '("swaylock"))
        nil)
    (ok "neither, both 0"
        (idle-manager-arguments 0 0 '("swaylock"))
        nil)
    (ok "neither, nil and 0"
        (idle-manager-arguments nil 0 '("swaylock"))
        nil)

    ;; --- The lock command ---

    (ok "swaylock with arguments gets -f appended"
        (idle-manager-arguments 300 nil '("swaylock" "-c" "000000"))
        '("swayidle" "-w" "timeout" "300" "swaylock -c 000000 -f"))
    (ok "swaylock by path gets -f appended"
        (idle-manager-arguments 300 nil '("/usr/bin/swaylock"))
        '("swayidle" "-w" "timeout" "300" "/usr/bin/swaylock -f"))
    (ok "swaylock already carrying -f is left alone"
        (idle-manager-arguments 300 nil '("swaylock" "-f" "-c" "000000"))
        '("swayidle" "-w" "timeout" "300" "swaylock -f -c 000000"))
    (ok "swaylock with --daemonize is left alone"
        (idle-manager-arguments 300 nil '("swaylock" "--daemonize"))
        '("swayidle" "-w" "timeout" "300" "swaylock --daemonize"))
    (ok "another locker runs as configured"
        (idle-manager-arguments 300 nil '("gtklock" "-d"))
        '("swayidle" "-w" "timeout" "300" "gtklock -d"))
    (ok "a program merely named like swaylock is not swaylock"
        (idle-manager-arguments 300 nil '("swaylock-effects"))
        '("swayidle" "-w" "timeout" "300" "swaylock-effects"))

    ;; --- From the (:idle ...) configuration ---

    (let ((*config* *config*))
      (configure '(:idle (:lock-after nil :dpms-after 1800)))
      (ok "configured lock-after nil is read as nil, not the default"
          (config-getf '(:idle) :lock-after :default 300)
          nil)
      (ok "configured lock-after nil keeps the dpms timeout"
          (idle-manager-arguments
           (config-getf '(:idle) :lock-after :default 300)
           (config-getf '(:idle) :dpms-after :default 600)
           '("swaylock"))
          '("swayidle" "-w" "timeout" "1800"
            "wlopm --off *" "resume" "wlopm --on *")))

    ;; --- From the (:lock ...) configuration ---

    (let ((*config* nil))
      (ok "default locker is swaylock with -f"
          (idle-manager-arguments 300 nil (lock-command))
          '("swayidle" "-w" "timeout" "300" "swaylock -f")))
    (let ((*config* '(:lock (:command "swaylock"
                            :args ("--daemonize" "--screensaver")))))
      (ok "configured swaylock arguments are kept"
          (idle-manager-arguments 300 nil (lock-command))
          '("swayidle" "-w" "timeout" "300"
            "swaylock --daemonize --screensaver")))
    (let ((*config* '(:lock (:command ("hyprlock" "--grace" "5")))))
      (ok "configured command list passes through"
          (idle-manager-arguments 300 600 (lock-command))
          (list* "swayidle" "-w" "timeout" "300" "hyprlock --grace 5"
                 *idle-manager-dpms-args*))))

  (format t "~&=== ~A passed, ~A failed ===~%" pass fail)
  (unless (zerop fail) (uiop:quit 1)))

(uiop:quit 0)
