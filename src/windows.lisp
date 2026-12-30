;;;; windows.lisp — opening, closing and going between windows. They all belong to one
;;;; Seance, so they share its buffers, settings and keys, and any of them can show any
;;;; buffer. How a window works underneath is in window.lisp.

(in-package :seance)

(defvar *close-window-ends-shells* t
  "T ends the shells in a window when you close it, except those that another window also
shows. You can still read their text: they're in SWITCH-BUFFER. NIL keeps them running.")

(defvar *quit-with-last-window* t
  "T quits when you close the last window. NIL keeps Seance running without one. Then the
icon in the Dock opens a window, or starting Seance again on Linux, and so does (new-window)
from Emacs.")

(defvar *window-offset* 28
  "Points right and down from the current window that a new one opens.")

(defun open-window (&key terminal x y)
  "Open a window that shows TERMINAL, or a new shell, and make it the current one. X and Y
are its top left corner on the desktop. Only the frame loop may, so from elsewhere use
NEW-WINDOW."
  (let ((window (make-window "Seance" 900 600)) (done nil))
    (unwind-protect
         (progn
           (update-font)
           (resize-window (ceiling (+ (* 2 *padding*) (* *columns* *cell-width*)))
                          (ceiling (+ (* 2 *padding*) (* *lines* *cell-height*)
                                      *cell-height* 4)))
           (when (and x y) (move-window x y))
           (if terminal
               (setf *terminal* terminal)
               (open-terminal))
           (show-current-terminal)
           (fit-to-window)
           (show-window)
           (setf done t))
      (unless done (destroy-window window)))
    window))

(defcommand new-window (&optional terminal)
  (:label "New window")
  "Open another window, with a new shell.

It belongs to the same Seance, so it shares buffers, settings and keys with the others. It
opens a little to the lower right of this one, by *WINDOW-OFFSET* points.

TERMINAL is a buffer to show instead of starting a shell:
  (new-window (buffer-named \"logs\"))

This only asks for the window, and the frame loop opens it before the next frame. So it can be
called from Emacs, and *WINDOW* is still the old one when it returns."
  (run-in-frame-loop
   (lambda ()
     (if *window*
         (multiple-value-bind (x y) (window-position)
           (open-window :terminal terminal :x (+ x *window-offset*) :y (+ y *window-offset*)))
         (open-window :terminal terminal)))))

(defun running-terminals ()
  "The terminals that have a shell."
  (remove-if-not #'terminal-shell *terminals*))

(defun shells-to-end ()
  "The terminals whose shells end when the current window closes."
  (let ((elsewhere (loop for window in (other-windows)
                         append (loop for tab in (window-value window '*tabs*)
                                      append (mapcar #'pane-terminal (tab-panes tab)))))
        (here (mapcar #'pane-terminal (all-panes))))
    (cond ((and *quit-with-last-window* (null (other-windows))) (running-terminals))
          (*close-window-ends-shells*
           (remove-if-not (lambda (terminal)
                            (and (member terminal here) (not (member terminal elsewhere))))
                          (running-terminals))))))

(defun finish-closing-window ()
  "Close the current window without asking."
  (cond ((and *quit-with-last-window* (null (other-windows))) (setf *quit* t))
        (t (mapc #'end-terminal (shells-to-end))
           (discard-window *window*))))

(defcommand close-window ()
  (:label "Close window")
  "Close this window and end the shells in it.

If a program is still running in one of them, it asks first, and only \"y\" or \"yes\" goes
ahead. A shell that another window also shows keeps running. You can still read the text of the
ones that ended, with SWITCH-BUFFER, until there are more than *ENDED-BUFFERS* of them.

If this is the last window, Seance quits, which ends the shells in every buffer. Two settings
change this: *CLOSE-WINDOW-ENDS-SHELLS* and *QUIT-WITH-LAST-WINDOW*. FINISH-CLOSING-WINDOW is
the part that doesn't ask."
  (let ((busy (count-if (lambda (terminal) (shell-busy-p (terminal-shell terminal)))
                        (shells-to-end))))
    (if (zerop busy)
        (finish-closing-window)
        (ask (format nil "~D shell~:P here ~:[are~;is~] still running something. ~
                          Close the window? (y or n) " busy (= busy 1))
             (lambda (answer)
               (when (member answer '("y" "yes") :test #'string-equal)
                 (finish-closing-window)))))))

(defcommand next-window ()
  (:label "Next window")
  "Go to the next window, and bring it to the front.

It goes through all of Seance's windows, and starts again after the last one. If this is the
only one, it says so. FOCUS-WINDOW goes to a given window, and *WINDOWS* has them all."
  (if (other-windows)
      (let ((window (step-through *window* (open-windows) 1)))
        (run-in-frame-loop (lambda () (focus-window window))))
      (message "This is the only window")))
