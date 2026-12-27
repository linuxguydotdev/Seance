;;;; mouse.lisp — drag to select, wheel to scroll. A program that asks for the mouse
;;;; gets it instead, unless Shift is held.

(in-package :seance)

(defvar *scroll-speed* 3 "Lines per notch of the wheel.")
(defvar *wheel-remainder* 0.0)
(defvar *buttons* '() "Mouse buttons that were down on the last frame.")
(defvar *mouse-cell* nil "(row column) of the mouse on the last frame.")
(defvar *drag-start* nil "Where the left button went down.")
(defvar *mouse-encoder* nil)
(defvar *mouse-event* nil)

(defun mouse-cell ()
  (list (max 0 (min (1- (terminal-lines *terminal*))
                   (floor (- (rl-mouse-y) *padding*) *cell-height*)))
        (max 0 (min (1- (terminal-columns *terminal*))
                   (floor (- (rl-mouse-x) *padding*) *cell-width*)))))

(defun read-mouse ()
  (let* ((cell (mouse-cell))
         (moved (not (equal cell *mouse-cell*)))
         (buttons (loop for (code name) in '((0 :left) (1 :right) (2 :middle))
                        when (rl-mouse-down-p code) collect name))
         (pressed (set-difference buttons *buttons*))
         (released (set-difference *buttons* buttons))
         (program-wants-it (and (plusp (vt:mouse-tracking-mode (terminal-handle *terminal*)))
                                (not (member :shift (modifiers-down))))))
    (setf *mouse-cell* cell *buttons* buttons)
    (cond (*help*)                      ; it covers the terminal
          (program-wants-it
           (dolist (button pressed) (send-mouse :press button))
           (dolist (button released) (send-mouse :release button))
           (when (and moved (null pressed)) (send-mouse :motion (first buttons))))
          ((member :left pressed)
           (setf (terminal-selection *terminal*) nil)
           (when (< (rl-mouse-y) (bar-y)) (setf *drag-start* cell)))
          ((and *drag-start* moved (member :left buttons))
           (setf (terminal-selection *terminal*) (list *drag-start* cell))))
    (unless (member :left buttons) (setf *drag-start* nil))
    (incf *wheel-remainder* (* *scroll-speed* (rl-mouse-wheel)))
    (multiple-value-bind (rows remainder) (truncate *wheel-remainder*)
      (setf *wheel-remainder* remainder)
      (unless (zerop rows) (handle-wheel rows program-wants-it)))))

(defun handle-wheel (rows program-wants-it)
  "ROWS is positive when scrolling up."
  (cond (*help* (scroll-help (- rows)))
        (program-wants-it
         (loop repeat (abs rows) do (send-mouse :press (if (plusp rows) :four :five))))
        ((full-screen-program-p)        ; less and man scroll with the arrow keys
         (loop repeat (abs rows)
               do (if (plusp rows)
                      (send-key "<up>" :code 265)
                      (send-key "<down>" :code 264))))
        (t (setf (terminal-selection *terminal*) nil)
           (scroll-view (- rows)))))

(defun send-mouse (action button)
  (unless *mouse-encoder*
    (setf *mouse-encoder* (vt:mouse-encoder-new) *mouse-event* (vt:mouse-event-new)))
  (vt:mouse-encoder-set-from-terminal *mouse-encoder* (terminal-handle *terminal*))
  (vt:mouse-encoder-set-size *mouse-encoder*
                             (terminal-columns *terminal*) (terminal-lines *terminal*)
                             (round *cell-width*) (round *cell-height*))
  (vt:mouse-encoder-set-any-button-pressed *mouse-encoder* (and *buttons* t))
  (vt:mouse-event-set-action *mouse-event* action)
  (vt:mouse-event-set-button *mouse-event* button)
  (vt:mouse-event-set-mods *mouse-event* (modifier-bits (modifiers-down)))
  ;; The middle of the cell, so rounding the cell size can't move it.
  (destructuring-bind (row column) *mouse-cell*
    (vt:mouse-event-set-position *mouse-event*
                                 (* (+ column 0.5) (round *cell-width*))
                                 (* (+ row 0.5) (round *cell-height*))))
  (send-bytes (vt:encode-mouse *mouse-encoder* *mouse-event*)))
