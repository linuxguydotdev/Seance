;;;; bar.lisp — the bar at the bottom. It shows the prompt if you're answering one,
;;;; then a recent message, and otherwise the mode line, or the keys for open help.

(in-package :seance)

(defun mode-line ()
  "The text of the bottom bar. Redefine this to show whatever you like."
  (let ((title (terminal-title *terminal*))
        (back (scrolled-back)))
    (format nil "~A  ~Dx~D~@[  ~D lines back~]   Cmd-X commands  Cmd-E Lisp  Cmd-H help"
            (if (string= title "") *shell* title)
            (terminal-columns *terminal*) (terminal-lines *terminal*)
            (when (plusp back) back))))

(defun draw-bar ()
  (draw-rectangle 0 (bar-y) (window-width) (- (window-height) (bar-y)) *bar-background*)
  (if *minibuffer*
      (draw-minibuffer)
      (draw-text (or (current-message) (if *help* (help-mode-line) (mode-line)))
                 *padding* (+ (bar-y) 2) *bar-foreground*)))
