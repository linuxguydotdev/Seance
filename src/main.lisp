;;;; main.lisp — opening the window and running the frame loop.

(in-package :seance)

(defvar *frames-per-second* 60)
(defvar *idle-frames-per-second* 30 "Used after two seconds without keys or output.")

(defun start ()
  "Open the terminal. Returns when the window closes or the shell exits."
  (setf *quit* nil)
  (find-shell)
  (find-fonts)
  (find-init-file)
  ;; Before the window opens, so that it can set anything, *SLYNK-PORT* included.
  (with-lock (reporting-errors ("init.lisp") (load-quietly *init-file*)))
  (start-editor-server)
  ;; C graphics code expects floating-point traps to be off.
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
    (rl-set-trace-log-level 5)
    (rl-set-config-flags (logior #x4 #x40 #x2000)) ; resizable, vsync, high DPI
    (rl-init-window 900 600 "Seance")
    (rl-set-exit-key 0)                 ; Escape belongs to the shell
    (unwind-protect
         (progn
           (with-lock
             (update-font)
             (rl-set-window-size (ceiling (+ (* 2 *padding*) (* *columns* *cell-width*)))
                                 (ceiling (+ (* 2 *padding*) (* *lines* *cell-height*)
                                             *cell-height* 4)))
             (open-terminal)
             (run-hook *startup-hook*))
           (loop until (or *quit* (rl-window-should-close))
                 do (frame)))
      (mapc #'close-terminal *terminals*)
      (rl-close-window))))

(defun frame ()
  "One turn of the loop: take input, update, draw."
  (rl-begin-drawing)
  (unwind-protect
       (with-lock
         (reporting-errors ("Input") (read-keyboard) (read-mouse))
         (reporting-errors ("Font") (update-font))
         (reporting-errors ("Resize") (fit-to-window))
         (serve-shells)
         (when *terminal*
           (reporting-errors ("Screen") (update-screen))
           (reporting-errors ("Drawing") (draw-frame))
           (run-hook *frame-hook*)
           (update-window-title))
         (rl-set-target-fps (if (< (- (now) *last-activity*) 2)
                                *frames-per-second*
                                *idle-frames-per-second*))
         (when *screenshot-wanted*
           (setf *screenshot-wanted* nil)
           (reporting-errors ("Screenshot") (save-screenshot
                                             (user-file "seance-screenshot.png")))))
    (rl-end-drawing)))                  ; waits for the next frame, without the lock

(defun serve-shells ()
  "Exchange bytes with every shell, shown or not. Quit when the last one exits."
  (dolist (terminal *terminals*)
    (when (eq :eof (let ((*terminal* terminal))
                     (flush-shell (terminal-shell terminal))
                     (read-shell-output)))
      (close-terminal terminal)))
  (unless *terminals* (setf *quit* t)))

(defun save-screenshot (file)
  (rl-draw-now)
  (rl-take-screenshot file)
  ;; On a Retina screen raylib 6 saves a picture that's twice too big, with the
  ;; window in the bottom left corner, so cut that out.
  (when (> *scale* 1)
    (let ((width (round (* (window-width) *scale*)))
          (height (round (* (window-height) *scale*))))
      ;; sips ignores an offset of 0, so start one pixel in.
      (sb-ext:run-program "/usr/bin/sips"
                          (list "-c" (princ-to-string height) (princ-to-string (1- width))
                                "--cropOffset" (princ-to-string (round (* height (1- *scale*))))
                                "1" file))))
  (message "Saved ~A" file))

(defun fit-to-window ()
  "Keep every terminal as many cells wide and tall as the window has room for."
  (let ((columns (max 2 (floor (- (window-width) (* 2 *padding*)) *cell-width*)))
        (lines (max 2 (floor (- (bar-y) (* 2 *padding*)) *cell-height*)))
        (width (round (* *cell-width* *scale*)))
        (height (round (* *cell-height* *scale*))))
    (dolist (*terminal* *terminals*)
      (unless (and (= columns (terminal-columns *terminal*))
                   (= lines (terminal-lines *terminal*)))
        (resize-terminal columns lines width height)))))

(defvar *shown-title* nil)

(defun update-window-title ()
  (let ((title (terminal-title *terminal*)))
    (unless (equal title *shown-title*)
      (setf *shown-title* title)
      (rl-set-window-title (if (string= title "") "Seance" title)))))
