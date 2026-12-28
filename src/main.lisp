;;;; main.lisp — starting up, and the frame loop: input, the shells, and drawing every
;;;; window.

(in-package :seance)

(defvar *frames-per-second* 60 "How often to draw while something is happening.")
(defvar *idle-frames-per-second* 30 "Used after two seconds without keys or output.")

(defun start ()
  "Open the first window. Returns when Seance quits."
  (setf *quit* nil)
  (find-shell)
  (find-fonts)
  (find-init-file)
  ;; Before the window opens, so that it can set anything, *SLYNK-PORT* included.
  (with-lock (reporting-errors ("init.lisp") (load-quietly *init-file*)))
  (start-editor-server)
  ;; C graphics code expects floating-point traps to be off.
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
    (start-sdl)
    (unwind-protect
         (progn
           (with-lock
             (open-window)
             #+darwin (reporting-errors ("Menu") (find-menu-keys) (open-window-from-dock))
             (run-hook *startup-hook*))
           (loop until *quit*
                 do (frame)))
      (mapc #'close-terminal *terminals*)
      (mapc #'destroy-window *windows*))))

;;; ---------------------------------------------------------------------------
;;; The frame loop

(defvar *frame-start* 0 "When the last frame began.")

(defun frame ()
  "One turn of the loop: take input, update, draw, and wait for the next one."
  (setf *frame-start* (now))
  (with-lock
    (reporting-errors ("Input") (follow-option-setting) (read-events))
    (do-frame-loop-work)
    #+darwin (reporting-errors ("Menu") (follow-key-bindings))
    (draw-windows))
  (wait-for-next-frame))                ; without the lock, so others get a turn

(defun wait-for-next-frame ()
  "Wait as long as *FRAMES-PER-SECOND* says. After that, an event ends the wait, so that a
key shows up at once even when little is happening."
  (flet ((left (frames-per-second)
           (- (+ *frame-start* (/ 1d0 frames-per-second)) (now))))
    (sleep (max 0 (left *frames-per-second*)))
    (when (> (- (now) *last-activity*) 2)
      (wait-for-event (left *idle-frames-per-second*)))))

(defun draw-windows ()
  "Bring everything up to date with the shells and the sizes of the windows, and draw them."
  (dolist (*terminal* *terminals*) (update-colors) (update-scrollback))
  (reporting-errors ("Shells") (serve-shells))
  (when *windows*
    (in-every-window
      (reporting-errors ("Window") (measure-window))
      (reporting-errors ("Panes") (show-current-terminal))
      (reporting-errors ("Font") (update-font)))
    (reporting-errors ("Resize") (fit-to-window))
    (let ((using *window*))
      (in-every-window
        (let ((picture (and *screenshot-wanted* (eq *window* using))))
          (when (or picture (window-visible-p)) (draw-window picture)))))))

(defun draw-window (&optional picture)
  "Draw the current window, and save a PICTURE of it if that's true."
  (when *terminal*
    (reporting-errors ("Screen")
      (dolist (pane (tab-panes))
        (let ((*terminal* (pane-terminal pane))) (update-screen))))
    (reporting-errors ("Drawing") (draw-frame))
    (run-hook *frame-hook*)
    (reporting-errors ("Title") (set-window-title (terminal-label))))
  (when picture
    (setf *screenshot-wanted* nil)
    (reporting-errors ("Screenshot")
      (message "Saved ~A" (save-picture (user-file "seance-screenshot.png")))))
  (reporting-errors ("Drawing") (show-drawing)))

(defun redraw-while-resizing ()
  "Called while you drag an edge of a window, when macOS doesn't let FRAME go on."
  (with-lock (draw-windows)))

(defun serve-shells ()
  "Exchange bytes with every shell, shown or not. When the last one exits, quit or close
the windows."
  (dolist (terminal *terminals*)
    (when (and (terminal-shell terminal)
               (eq :eof (let ((*terminal* terminal))
                          (flush-shell (terminal-shell terminal))
                          (read-shell-output))))
      (close-terminal terminal)))
  (when (every #'terminal-ended *terminals*) ; or there are none
    (if *quit-with-last-window*
        (setf *quit* t)
        (mapc #'discard-window (open-windows)))))

(defun fit-to-window ()
  "Divide each window among the panes of its tab, and make every terminal in them as many
cells wide and tall as its pane has room for. The others wait until they're shown."
  (let ((places '()))                   ; (terminal columns lines cell-width cell-height)
    (in-every-window
      (arrange-panes)
      (dolist (pane (tab-panes))
        (push (list (pane-terminal pane) (pane-columns pane) (pane-lines pane)
                    (round (* *cell-width* *scale*)) (round (* *cell-height* *scale*)))
              places)))
    (dolist (*terminal* (remove-duplicates (mapcar #'first places)))
      ;; One that's in two panes, or two windows, has to fit in both.
      (let* ((places (remove *terminal* places :key #'first :test-not #'eq))
             (columns (reduce #'min (mapcar #'second places)))
             (lines (reduce #'min (mapcar #'third places))))
        (unless (and (= columns (terminal-columns *terminal*))
                     (= lines (terminal-lines *terminal*)))
          (resize-terminal columns lines (fourth (first places)) (fifth (first places))))))))
