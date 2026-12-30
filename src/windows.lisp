;;;; windows.lisp — opening, closing and going between windows. They all belong to one
;;;; Seance, so they share its buffers, settings and keys, and any of them can show any
;;;; buffer. How a window works underneath is in window.lisp.

(in-package :seance)

(defvar *close-window-ends-shells* t
  "Whether closing a window ends the shells in it.

T does, except for those that another window also shows. You can still read their text,
because SWITCH-BUFFER keeps listing them: *ENDED-BUFFERS* says how many. NIL keeps the
shells running, and SWITCH-BUFFER gets them back.")

(defvar *quit-with-last-window* t
  "Whether closing the last window quits Seance.

NIL keeps it running without a window. Then clicking its icon in the Dock opens one, or on
Linux starting Seance again, and so does (new-window) from Emacs.")

(defvar *window-offset* 28
  "How many points to the right of and below the current window a new one opens.

NEW-WINDOW uses it, so that you can see both. With 0 it opens right on top.")

(defun open-window (&key terminal x y)
  "Open a window, make it the current one, and return it.

It shows TERMINAL, or a new shell if you leave that out, and it's *COLUMNS* by *LINES*. X
and Y are where its top left corner goes on the desktop, in points. Without them, the system
chooses.

Only the frame loop may call this. Everything else uses NEW-WINDOW."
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
  "Every terminal that has a shell, as a list.

It leaves out those that only hold text, such as the ones whose shell was ended when a
window closed."
  (remove-if-not #'terminal-shell *terminals*))

(defun shells-to-end ()
  "The terminals whose shells end when the current window closes, as a list.

That's those in its tabs which no other window shows. It's all of them if closing it quits
Seance, and none if *CLOSE-WINDOW-ENDS-SHELLS* is NIL. CLOSE-WINDOW uses it to see whether
it should ask."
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
  "Close the current window without asking, and end the SHELLS-TO-END.

If it's the last one and *QUIT-WITH-LAST-WINDOW* is true, Seance quits. CLOSE-WINDOW calls
this, after asking if a program is still running."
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
