;;;; bar.lisp — the bar at the bottom. It shows the prompt if you're answering one,
;;;; then a recent message, and otherwise the mode line, or the keys for open help.

(in-package :seance)

(defun mode-line ()
  "The text of the bottom bar when there's no message or prompt, as a string.

It has what the terminal is called, its size, and how far you've scrolled back. DRAW-BAR
calls this on every frame, with *TERMINAL* the one you're in. Define it again in init.lisp
to show whatever you like:
  (defun mode-line ()
    (format nil \"~A   ~D buffers\" (terminal-label) (length *terminals*)))

Something that changes by itself, such as a clock, shows within a second: see
*IDLE-FRAMES-PER-SECOND*."
  (let ((back (scrolled-back)))
    (format nil "~A  ~Dx~D~@[  ~D lines back~]"
            (terminal-label)
            (terminal-columns *terminal*) (terminal-lines *terminal*)
            (when (plusp back) back))))

(defun draw-bar ()
  "Draw the bar at the bottom of the current window.

It shows the prompt if there's one open, then a recent message, and otherwise the MODE-LINE,
or the keys for help while that's open. DRAW-FRAME calls this last."
  (when (current-message)               ; and draw again when it's time for it to go
    (redraw (- (+ *message-time* *message-seconds*) (now))))
  (draw-rectangle 0 (bar-y) (window-width) (- (window-height) (bar-y)) *bar-background*)
  (if *minibuffer*
      (draw-minibuffer)
      (draw-text (or (current-message) (if *help* (help-mode-line) (mode-line)))
                 *padding* (+ (bar-y) 2) *bar-foreground*)))
