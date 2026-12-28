;;;; main.lisp — opening the window and running the frame loop. For now each window is a
;;;; Seance of its own, and NEW-WINDOW starts another.

(in-package :seance)

(defvar *frames-per-second* 60 "How often to draw while something is happening.")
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
    (start-sdl)
    (open-window "Seance" 900 600)
    #+darwin (reporting-errors ("Menu") (free-menu-keys))
    (unwind-protect
         (progn
           (with-lock
             (update-font)
             (resize-window (ceiling (+ (* 2 *padding*) (* *columns* *cell-width*)))
                            (ceiling (+ (* 2 *padding*) (* *lines* *cell-height*)
                                        *cell-height* 4)))
             (reporting-errors ("Window") (place-window))
             (open-terminal)
             (show-current-terminal)
             (fit-to-window)
             (run-hook *startup-hook*))
           (loop until *quit*
                 do (frame)))
      (mapc #'close-terminal *terminals*)
      (close-window))))

;;; ---------------------------------------------------------------------------
;;; More windows

(defvar *window-offset* 28 "Points right and down from this window that a new one opens.")

(defun integers-in (text)
  "The numbers in TEXT, which has spaces between them, without their decimals."
  (mapcar (lambda (word) (parse-integer word :junk-allowed t)) (split-words text)))

(defun next-window-place ()
  "Where a new window's top left corner goes, as \"X Y\"."
  (multiple-value-bind (x y) (window-position)
    (format nil "~D ~D" (+ x *window-offset*) (+ y *window-offset*))))

(defun place-window ()
  "Move this window to where the one that opened it said, if one did."
  (let ((place (integers-in (or (sb-posix:getenv "SEANCE_WINDOW_PLACE") ""))))
    (sb-posix:unsetenv "SEANCE_WINDOW_PLACE") ; so programs in the shell don't get it
    (when (= 2 (length place))
      (move-window (first place) (second place)))))

(defun new-window-command (place)
  "The program and arguments that start another Seance, with its window at PLACE."
  (let ((settings (list (format nil "SEANCE_WINDOW_PLACE=~A" place)))
        (config (sb-posix:getenv "XDG_CONFIG_HOME")))
    (if *in-app*
        (progn
          ;; An app that macOS opens doesn't get our environment.
          (when config (push (format nil "XDG_CONFIG_HOME=~A" config) settings))
          `("/usr/bin/open" "-n" ,@(loop for setting in settings
                                         append (list "--env" setting))
                            ,(namestring (merge-pathnames "../../" *seance-directory*))))
        `("/usr/bin/env" ,@settings
                         ,(namestring (merge-pathnames "seance" *seance-directory*))))))

(defcommand new-window ()
  "Open another window. It's a Seance of its own, with its own buffers."
  (destructuring-bind (program . arguments) (new-window-command (next-window-place))
    (sb-ext:run-program program arguments
                        :wait nil
                        :status-hook
                        (lambda (process)
                          (when (and (eq (sb-ext:process-status process) :exited)
                                     (plusp (sb-ext:process-exit-code process)))
                            (message "A window opened from here ended with an error"))))))

;;; ---------------------------------------------------------------------------
;;; The frame loop

(defvar *frame-start* 0 "When the last frame began.")

(defun frame ()
  "One turn of the loop: take input, update, draw, and wait for the next one."
  (setf *frame-start* (now))
  (with-lock
    (reporting-errors ("Input") (follow-option-setting) (read-events))
    (draw-window))
  (wait-for-next-frame))                ; without the lock, so others get a turn

(defun wait-for-next-frame ()
  "Wait as long as *FRAMES-PER-SECOND* says. After that, an event ends the wait, so that a
key shows up at once even when little is happening."
  (flet ((left (frames-per-second)
           (- (+ *frame-start* (/ 1d0 frames-per-second)) (now))))
    (sleep (max 0 (left *frames-per-second*)))
    (when (> (- (now) *last-activity*) 2)
      (wait-for-event (left *idle-frames-per-second*)))))

(defun draw-window ()
  "Bring everything up to date with the shells and the window's size, and draw it."
  (measure-window)
  (dolist (*terminal* *terminals*) (update-colors))
  (serve-shells)
  (reporting-errors ("Panes") (show-current-terminal))
  (reporting-errors ("Font") (update-font))
  (reporting-errors ("Resize") (fit-to-window))
  (when *terminal*
    (reporting-errors ("Screen")
      (dolist (pane (tab-panes))
        (let ((*terminal* (pane-terminal pane))) (update-screen))))
    (reporting-errors ("Drawing") (draw-frame))
    (run-hook *frame-hook*)
    (reporting-errors ("Title") (set-window-title (terminal-label))))
  (when *screenshot-wanted*
    (setf *screenshot-wanted* nil)
    (reporting-errors ("Screenshot")
      (message "Saved ~A" (save-picture (user-file "seance-screenshot.png")))))
  (reporting-errors ("Drawing") (show-drawing)))

(defun redraw-while-resizing ()
  "Called while you drag an edge of the window, when macOS doesn't let FRAME go on."
  (with-lock (draw-window)))

(defun serve-shells ()
  "Exchange bytes with every shell, shown or not. Quit when the last one exits."
  (dolist (terminal *terminals*)
    (when (and (terminal-shell terminal)
               (eq :eof (let ((*terminal* terminal))
                          (flush-shell (terminal-shell terminal))
                          (read-shell-output))))
      (close-terminal terminal)))
  (unless *terminals* (setf *quit* t)))

(defun fit-to-window ()
  "Divide the window among the current tab's panes, and make every terminal in it as
many cells wide and tall as its pane has room for. The others wait until they're shown."
  (arrange-panes)
  (dolist (*terminal* (remove-duplicates (mapcar #'pane-terminal (tab-panes))))
    ;; One that's in two panes has to fit in both.
    (let* ((panes (remove *terminal* (tab-panes) :key #'pane-terminal :test-not #'eq))
           (columns (reduce #'min (mapcar #'pane-columns panes)))
           (lines (reduce #'min (mapcar #'pane-lines panes)))
           (width (round (* *cell-width* *scale*)))
           (height (round (* *cell-height* *scale*))))
      (unless (and (= columns (terminal-columns *terminal*))
                   (= lines (terminal-lines *terminal*)))
        (resize-terminal columns lines width height)))))
