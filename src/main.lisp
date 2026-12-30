;;;; main.lisp — starting up, and the frame loop: input, the shells, and drawing every
;;;; window.

(in-package :seance)

(defvar *frames-per-second* 60
  "How many times a second Seance draws, at most, while something is happening.

A lower number uses less power, and a higher one looks smoother on a screen that can show
it.")

(defvar *idle-frames-per-second* 1
  "How many times a second Seance draws when nothing asks for it.

That's for what it can't know about, such as a clock in the bottom bar, or a function that
you defined again. It can be a fraction. 0 waits for something to happen, and uses the least
power.")

(defun start ()
  "Open the first window and run Seance. It returns when Seance quits.

It chooses a shell and fonts, loads init.lisp, starts the server for Emacs, opens a window,
calls *STARTUP-HOOK*, and then calls FRAME until *QUIT* is true. At the end all shells are
hung up and all windows closed. It has to be called on the main thread."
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
  "Quit properly when the system ends Seance with SIGTERM, as when you log out.

Lisp by itself would leave the frame loop in the middle of what it's doing, and on Wayland
that can hang. START calls this once."
  (sb-sys:enable-interrupt
   sb-unix:sigterm
   (lambda (signal information context)
     (declare (ignore signal information context))
     (setf *quit* t)
     ;; The loop may be waiting. Not from here, which can be in the middle of SDL's own work.
     (sb-thread:make-thread 'wake-frame-loop))))

;;; ---------------------------------------------------------------------------
;;; The frame loop

(defvar *frame-start* 0
  "When the last frame that was drawn began, as NOW says it.

WAIT-FOR-NEXT-FRAME and TIME-TO-DRAW work out from this when the next one may be.")

(defun frame ()
  "One turn of the frame loop: take input, update, draw if there's a reason to, and wait.

It holds the lock except while it waits, so that's when other threads get a turn. An error
in any part is reported in the bottom bar, and the loop goes on. START calls this until
*QUIT* is true."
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
  "When the next frame is due, as NOW says it.

That's when REDRAW asked for one, or when *IDLE-FRAMES-PER-SECOND* says so, whichever is
first."
  (let ((idle (if (plusp *idle-frames-per-second*)
                  (+ *frame-start* (/ 1d0 *idle-frames-per-second*))
                  (+ (now) 3600))))
    (if *redraw-at* (min idle *redraw-at*) idle)))

(defun wait-for-next-frame ()
  "Wait until there's something to do.

First it waits as long as *FRAMES-PER-SECOND* says. Then it waits until the next frame is
due, an event comes in, or a shell has printed something. It doesn't hold the lock. FRAME
calls this last."
  (sleep (max 0 (- (+ *frame-start* (/ 1d0 *frames-per-second*)) (now))))
  (unless (or *quit* *frame-loop-work*) ; such as closing a window whose last shell exited
    (let ((shells (remove nil (mapcar #'terminal-shell *terminals*))))
      (watch-shells shells)
      (wait-for-event (min (- (time-to-draw) (now))
                           ;; One that's too busy to read what we have for it gets it later.
                           (if (some #'shell-unsent shells) 0.01 3600))))))

(defun update-terminals ()
  "Bring every terminal up to date with your settings and with its shell.

That's the colors of the theme, *SCROLLBACK-LINES*, and what the shells have printed. FRAME
calls this each time, whether or not it draws."
  (dolist (*terminal* *terminals*) (update-colors) (update-scrollback))
  (reporting-errors ("Shells") (serve-shells)))

(defun draw-windows ()
  "Fit everything to the sizes of the windows, and draw each one that can be seen.

This is where changes to the font, the window's size and *TERMINAL* are noticed. A window
that a picture is wanted of is drawn even if it's covered."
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
  "Draw the current window and put it on the screen.

It copies what changed in the terminals that are shown, calls DRAW-FRAME and *FRAME-HOOK*,
and sets the title of the window. If PICTURE is true, it also saves a picture in the home
folder, for the command SCREENSHOT. An error in one of these is reported, and the rest still
happens."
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
  "Draw every window while you drag the edge of one.

macOS keeps the main thread to itself then, so FRAME doesn't go on, and SDL calls this
instead."
  (with-lock (update-terminals) (draw-windows)))

(defun serve-shells ()
  "Exchange bytes with every shell, whether it's shown or not.

What's waiting for a shell is sent, and what it printed is shown. A terminal whose shell
exited is closed. If no shell is left, Seance quits, or closes the windows if
*QUIT-WITH-LAST-WINDOW* is NIL."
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
  "Divide each window among its panes, and give every terminal in them the size of its pane.

One that's in two panes, or two windows, gets the size that fits in both. Terminals that
aren't shown wait until they are. DRAW-WINDOWS calls this on every frame, and a terminal is
only told if its size changed."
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
