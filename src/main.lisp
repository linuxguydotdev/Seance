;;;; main.lisp — starting up, and the frame loop: input, the shells, and drawing every
;;;; window.

(in-package :seance)

(defvar *frames-per-second* 60 "How often to draw, at most, while something is happening.")
(defvar *idle-frames-per-second* 1
  "How often to draw when nothing asks for it. That's for what Seance can't know about, such
as a clock in the bottom bar, or a function you redefined. 0 waits for something to happen.")

(defun start ()
  "Open the first window. Returns when Seance quits."
  (setf *quit* nil *frame-thread* sb-thread:*current-thread*)
  (find-shell)
  (find-fonts)
  (find-init-file)
  ;; Before the window opens, so that it can set anything, *SLYNK-PORT* included.
  (with-lock (reporting-errors ("init.lisp") (load-quietly *init-file*)))
  (start-editor-server)
  (quit-on-signal)
  ;; C graphics code expects floating-point traps to be off.
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
    (start-sdl)
    (unwind-protect
         (progn
           (with-lock
             (open-window)
             #+darwin (reporting-errors ("Menu") (find-menu-keys) (open-window-from-dock))
             #+linux (when *in-app* (reporting-errors ("Socket") (listen-for-windows)))
             (run-hook *startup-hook*))
           (loop until *quit*
                 do (frame)))
      (mapc #'close-terminal *terminals*)
      (mapc #'destroy-window *windows*))))

(defun quit-on-signal ()
  "Quit properly when the system ends Seance with SIGTERM. Lisp by itself would leave the frame
loop in the middle of what it's doing, and on Wayland that can hang."
  (sb-sys:enable-interrupt
   sb-unix:sigterm
   (lambda (signal information context)
     (declare (ignore signal information context))
     (setf *quit* t)
     ;; The loop may be waiting. Not from here, which can be in the middle of SDL's own work.
     (sb-thread:make-thread 'wake-frame-loop))))

;;; ---------------------------------------------------------------------------
;;; The frame loop

(defvar *frame-start* 0 "When the last frame that was drawn began.")

(defun frame ()
  "One turn of the loop: take input, update, draw if there's a reason to, and wait."
  (let ((start (now)))
    (with-lock
      (reporting-errors ("Input")
        (follow-option-setting)
        (when (read-events) (redraw)))
      (do-frame-loop-work)
      #+darwin (reporting-errors ("Menu") (follow-key-bindings))
      (update-terminals)
      (when (<= (time-to-draw) (now))
        (setf *frame-start* start *redraw-at* nil) ; what's drawn can ask for another frame
        (draw-windows))))
  (wait-for-next-frame))                ; without the lock, so others get a turn

(defun time-to-draw ()
  "When the next frame is due, as NOW says it."
  (let ((idle (if (plusp *idle-frames-per-second*)
                  (+ *frame-start* (/ 1d0 *idle-frames-per-second*))
                  (+ (now) 3600))))
    (if *redraw-at* (min idle *redraw-at*) idle)))

(defun wait-for-next-frame ()
  "Wait as long as *FRAMES-PER-SECOND* says, and then until the next frame is due, an event
comes in, or a shell has printed something."
  (sleep (max 0 (- (+ *frame-start* (/ 1d0 *frames-per-second*)) (now))))
  (unless (or *quit* *frame-loop-work*) ; such as closing a window whose last shell exited
    (let ((shells (remove nil (mapcar #'terminal-shell *terminals*))))
      (watch-shells shells)
      (wait-for-event (min (- (time-to-draw) (now))
                           ;; One that's too busy to read what we have for it gets it later.
                           (if (some #'shell-unsent shells) 0.01 3600))))))

(defun update-terminals ()
  "Bring every terminal up to date with your settings and its shell."
  (dolist (*terminal* *terminals*) (update-colors) (update-scrollback))
  (reporting-errors ("Shells") (serve-shells)))

(defun draw-windows ()
  "Fit everything to the sizes of the windows, and draw them."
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
    ;; Something may be about to show which keys can follow, as the which-key plugin does.
    (when *pending-keymap* (redraw 0.05))
    (reporting-errors ("Title") (set-window-title (terminal-label))))
  (when picture
    (setf *screenshot-wanted* nil)
    (reporting-errors ("Screenshot")
      (message "Saved ~A" (save-picture (user-file "seance-screenshot.png")))))
  (reporting-errors ("Drawing") (show-drawing)))

(defun redraw-while-resizing ()
  "Called while you drag an edge of a window, when macOS doesn't let FRAME go on."
  (with-lock (update-terminals) (draw-windows)))

(defun serve-shells ()
  "Exchange bytes with every shell, shown or not. When the last one exits, quit or close
the windows."
  (dolist (terminal *terminals*)
    (when (terminal-shell terminal)
      (let ((news (let ((*terminal* terminal))
                    (flush-shell (terminal-shell terminal))
                    (read-shell-output))))
        (when news (redraw))
        (when (eq news :eof) (close-terminal terminal)))))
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
