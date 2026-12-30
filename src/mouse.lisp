;;;; mouse.lisp — click a pane or tab to go there, drag to select or to move the line
;;;; between panes, wheel to scroll. A program that asks for the mouse gets it instead,
;;;; unless Shift is held.

(in-package :seance)

(defvar *scroll-speed* 3
  "How many lines the view moves for each notch of the wheel.

It can be a fraction. A trackpad gives many small parts of a notch, which TURN-WHEEL adds
up. A negative number turns the direction around.")

(defvar *middle-button-pastes* #+linux t #-linux nil
  "Whether the middle mouse button pastes what was last selected, in any program.

That's usual on Linux, so it's T there, and NIL on a Mac. While it's T, selecting text here
also makes it the PRIMARY-SELECTION.")

(define-window-variable *wheel-remainder* 0.0
  "The part of a line that the wheel has turned but that hasn't been scrolled yet.

TURN-WHEEL keeps it, so that small movements of a trackpad add up to a whole line.")

(define-window-variable *buttons* '()
  "The mouse buttons that are down, as a list with :LEFT, :MIDDLE and :RIGHT.

HANDLE-MOUSE compares it with the buttons that are down now to see what was pressed or
released.")

(define-window-variable *mouse-cell* nil
  "The cell that the mouse was in last, as (row column), or NIL.

It's in the pane *MOUSE-PANE*. HANDLE-PANE-MOUSE uses it to see whether the mouse went to
another cell.")

(define-window-variable *drag-start* nil
  "Where the left button went down, as (row column), or NIL while it's up.

Moving the mouse then selects from here.")

(defvar *mouse-encoder* nil
  "libghostty-vt's object that turns what the mouse does into bytes, or NIL at first.

SEND-MOUSE makes it and uses it for every terminal.")

(defvar *mouse-event* nil
  "libghostty-vt's object for what the mouse is doing, or NIL before the first time.

SEND-MOUSE fills it in again each time.")

(define-window-variable *mouse-pane* nil
  "The pane that the mouse belongs to, or NIL.

It's the one the mouse is in. While a button is down, it stays the one where that went down,
so you can drag out of a pane and still select text in it.")

(define-window-variable *dragged-divider* nil
  "The line between panes that's being dragged, as an entry of DIVIDERS, or NIL.

It starts with the split and the number of the child before the line, which is what
DRAG-DIVIDER needs.")

(defun mouse-cell (x y)
  "The cell of the current pane at the point X, Y, as (row column).

X and Y are in points from the top left of the window. Outside of the pane's text, it's the
nearest cell."
  (list (max 0 (min (1- (terminal-lines *terminal*))
                    (floor (- y (row-y 0)) *cell-height*)))
        (max 0 (min (1- (terminal-columns *terminal*))
                    (floor (- x (column-x 0)) *cell-width*)))))

(defun handle-mouse (x y buttons wheel)
  "Do what the mouse is for: everything it does goes through here.

X and Y are where it is, in points. BUTTONS is a list of the ones that are down now, and
WHEEL is how many notches the wheel turned, up for a positive number. A click goes to a pane
or a tab, and dragging a line between panes moves it. What's left is for the pane, in
HANDLE-PANE-MOUSE. While help is open, only the wheel works."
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
  "Show arrows while the mouse is on DIVIDER, and the usual pointer if that's NIL.

DIVIDER is an entry of DIVIDERS. The arrows point the way that the line can be dragged."
  (set-mouse-cursor (cond ((null divider) :arrow)
                          ((eq :right (split-direction (first divider))) :left-right)
                          (t :up-down))))

(defun handle-pane-mouse (cell pressed released wheel)
  "Do what the mouse is for in the current pane: select, scroll or paste.

CELL is where it is, as (row column). PRESSED and RELEASED are lists of buttons that just
changed, and WHEEL is how far the wheel turned. If the program that's running wants the
mouse, it gets all of this instead, unless you hold Shift."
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
  "Add up the movement of the WHEEL, and scroll when it comes to whole lines.

WHEEL is in notches, up for a positive number, and *SCROLL-SPEED* says how many lines each
is. PROGRAM-WANTS-IT is true if the program that's running handles the wheel itself."
  (incf *wheel-remainder* (* *scroll-speed* wheel))
  (multiple-value-bind (rows remainder) (truncate *wheel-remainder*)
    (setf *wheel-remainder* remainder)
    (unless (zerop rows) (handle-wheel rows program-wants-it))))

(defun handle-wheel (rows program-wants-it)
  "Scroll by ROWS, up for a positive number, in whatever the wheel is for now.

That's help if it's open. A program that wants the mouse gets the wheel itself, which
PROGRAM-WANTS-IT says. One that has the whole screen, such as less, gets the up or down
arrow. Otherwise the view scrolls back or forward, and nothing is selected any more."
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
  "Tell the program in the current terminal what the mouse does.

ACTION is :PRESS, :RELEASE or :MOTION. BUTTON is :LEFT, :MIDDLE or :RIGHT, or :FOUR and
:FIVE for the wheel, or NIL if none is down. The place is *MOUSE-CELL*. libghostty-vt picks
the bytes, and sends nothing that the program didn't ask for."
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
