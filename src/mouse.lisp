;;;; mouse.lisp — click a pane or tab to go there, drag to select or to move the line
;;;; between panes, wheel to scroll. A program that asks for the mouse gets it instead,
;;;; unless Shift is held.

(in-package :seance)

(defvar *scroll-speed* 3 "Lines per notch of the wheel.")
(defvar *middle-button-pastes* #+linux t #-linux nil
  "T pastes what was last selected, in any program, with the middle mouse button.")
(define-window-variable *wheel-remainder* 0.0 "Part of a line that the wheel has turned.")
(define-window-variable *buttons* '() "Mouse buttons that were down the last time the mouse did something.")
(define-window-variable *mouse-cell* nil "(row column) of the mouse the last time it did something.")
(define-window-variable *drag-start* nil "Where the left button went down.")
(defvar *mouse-encoder* nil)
(defvar *mouse-event* nil)

(define-window-variable *mouse-pane* nil "The pane the mouse is in, or was in when a button went down.")
(define-window-variable *dragged-divider* nil "(split index) while a line between panes is being dragged.")

(defun mouse-cell (x y)
  "The (row column) of the current pane at the point X, Y, or the nearest one."
  (list (max 0 (min (1- (terminal-lines *terminal*))
                    (floor (- y (row-y 0)) *cell-height*)))
        (max 0 (min (1- (terminal-columns *terminal*))
                    (floor (- x (column-x 0)) *cell-width*)))))

(defun handle-mouse (x y buttons wheel)
  "Everything the mouse does goes through here. BUTTONS are the ones that are down."
  (let ((pressed (set-difference buttons *buttons*))
        (released (set-difference *buttons* buttons))
        (divider (unless *help* (divider-at x y))))
    (setf *buttons* buttons)
    ;; While a button is down, the mouse belongs to the pane where it went down.
    (when (or pressed (not (or buttons released)))
      (setf *mouse-pane* (unless (or divider *help*) (pane-at x y))))
    (when (and (member :left pressed) (not *help*))
      (setf *dragged-divider* divider)
      (when (< y (tab-bar-height)) (click-tab-bar x)))
    (unless (member :left buttons) (setf *dragged-divider* nil))
    (show-mouse-cursor (or *dragged-divider* divider))
    (cond (*help* (turn-wheel wheel nil)) ; it covers the panes
          (*dragged-divider*
           (destructuring-bind (split index &rest place) *dragged-divider*
             (declare (ignore place))
             (drag-divider split index x y)))
          ((member *mouse-pane* (tab-panes))
           (when pressed (select-pane *mouse-pane*))
           (let* ((*pane* *mouse-pane*) (*terminal* (pane-terminal *pane*)))
             (handle-pane-mouse (mouse-cell x y) pressed released wheel))))))

(defun show-mouse-cursor (divider)
  "Show arrows while the mouse is on a DIVIDER, and the usual pointer otherwise."
  (set-mouse-cursor (cond ((null divider) :arrow)
                          ((eq :right (split-direction (first divider))) :left-right)
                          (t :up-down))))

(defun handle-pane-mouse (cell pressed released wheel)
  "Give the mouse to the current pane. *BUTTONS* are the ones that are down."
  (let ((moved (not (equal cell *mouse-cell*)))
        (program-wants-it (and (plusp (vt:mouse-tracking-mode (terminal-handle *terminal*)))
                               (not (member :shift (modifiers-down))))))
    (setf *mouse-cell* cell)
    (cond (program-wants-it
           (dolist (button pressed) (send-mouse :press button))
           (dolist (button released) (send-mouse :release button))
           (when (and moved (null pressed)) (send-mouse :motion (first *buttons*))))
          ((member :left pressed)
           (setf (terminal-selection *terminal*) nil
                 *drag-start* cell))
          ((and *drag-start* moved (member :left *buttons*))
           (setf (terminal-selection *terminal*) (list *drag-start* cell))))
    (when (and *middle-button-pastes* (not program-wants-it))
      (when (and (member :left released) (terminal-selection *terminal*))
        (setf (primary-selection) (selected-text)))
      (when (member :middle pressed) (paste-text (primary-selection))))
    (unless (member :left *buttons*) (setf *drag-start* nil))
    (turn-wheel wheel program-wants-it)))

(defun turn-wheel (wheel program-wants-it)
  "Add up the movement of the WHEEL, and scroll when it comes to whole rows."
  (incf *wheel-remainder* (* *scroll-speed* wheel))
  (multiple-value-bind (rows remainder) (truncate *wheel-remainder*)
    (setf *wheel-remainder* remainder)
    (unless (zerop rows) (handle-wheel rows program-wants-it))))

(defun handle-wheel (rows program-wants-it)
  "ROWS is positive when scrolling up."
  (cond (*help* (scroll-help (- rows)))
        (program-wants-it
         (loop repeat (abs rows) do (send-mouse :press (if (plusp rows) :four :five))))
        ((full-screen-program-p)        ; less and man scroll with the arrow keys
         (loop repeat (abs rows)
               do (if (plusp rows)
                      (send-key "<up>" :code 82)
                      (send-key "<down>" :code 81))))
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
