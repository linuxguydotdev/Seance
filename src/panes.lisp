;;;; panes.lisp — dividing the window. A buffer is a terminal, and lives on its own. A
;;;; pane is a place that shows one, like a window in Emacs. A tab is an arrangement of
;;;; panes. So closing a pane or a tab leaves its buffers, and their shells, running.
;;;;
;;;; *PANE* is the current pane, and it always shows *TERMINAL*: change either with
;;;; SELECT-PANE or SHOW-TERMINAL, or just set *TERMINAL*. Each window has its own tabs and
;;;; panes, and these variables hold the current window's.

(in-package :seance)

(define-window-variable *tabs* '()
  "Every tab of the current window, from left to right, as a list of TABs.

OPEN-TAB adds one, and REMOVE-PANE takes a tab out along with its last pane. For the tabs of
another window, use WINDOW-VALUE.")

(define-window-variable *tab* nil
  "The tab that's shown in the current window, or NIL before there is one.

Go to another with SELECT-PANE, which also takes care of *PANE* and *TERMINAL*:
  (select-pane (tab-pane (second *tabs*)))")

(define-window-variable *pane* nil
  "The current pane, which gets the keys. While a window is drawn, it's the one being drawn.

It always shows *TERMINAL*. Go to another with SELECT-PANE. SELECTED-PANE-P says whether
it's the one you're typing in.")

(defvar *padding* 6
  "How many points there are between the edge of a pane and its text.

It counts on all four sides, and also for help, the tabs and the bottom bar. A change shows
at once, and the terminals get another size to fit.")

(defvar *divider-width* 1
  "How many points there are between two panes, for the line that's drawn there.

*DIVIDER-COLOR* is its color. The mouse can also grab it from a few points away, so 1 is
wide enough.")

(defvar *smallest-pane* '(10 3)
  "The columns and lines that a pane can't be made smaller than, as a list of two numbers.

SPLIT-PANE and dragging the line between panes keep to it. Making the window smaller
doesn't.")

(defclass area ()
  ((x :initform 0 :accessor area-x
      :documentation "Points from the left of the window. ARRANGE sets it.")
   (y :initform 0 :accessor area-y
      :documentation "Points from the top of the window. ARRANGE sets it.")
   (width :initform 0 :accessor area-width
          :documentation "How many points wide it is. ARRANGE sets it.")
   (height :initform 0 :accessor area-height
           :documentation "How many points tall it is. ARRANGE sets it.")
   (share :initform 1 :accessor area-share
          :documentation "Its part of the split it's in, relative to the others there. 2
gets twice the room of 1."))
  (:documentation "A rectangle in the window: a PANE, or a SPLIT that holds more areas.

A tab has one that fills it, which is its root, and the others are inside that. ARRANGE
gives each its place, in points from the top left of the window. Don't set that yourself,
since every frame works it out again. What decides the sizes is AREA-SHARE."))

(defclass pane (area)
  ((terminal :initarg :terminal :accessor pane-terminal
             :documentation "The terminal that it shows. Change it with SHOW-TERMINAL."))
  (:documentation "A place in a tab that shows a terminal, like a window in Emacs.

Closing a pane leaves its terminal running, and two panes can show the same one. SPLIT-PANE
makes a pane, REMOVE-PANE takes one away, and SHOW-TERMINAL changes what's in it."))

(defclass split (area)
  ((direction :initarg :direction :accessor split-direction
              :documentation ":RIGHT if the children are side by side, :DOWN if they're stacked.")
   (children :initarg :children :accessor split-children
             :documentation "The areas in it, from left to right or from top to bottom."))
  (:documentation "Two or more areas next to each other, in a row or in a column.

INSERT-PANE makes one when a pane is split. If there's only one child left, REMOVE-PANE puts
that in the split's place."))

(defclass tab ()
  ((root :initarg :root :accessor tab-root :documentation "The area that fills the tab.")
   (pane :initarg :pane :accessor tab-pane :documentation "The pane that's selected in it.")
   (name :initform nil :accessor tab-name :documentation "NIL, or a name a person chose."))
  (:documentation "An arrangement of panes that fills the window, except for the bars.

*TABS* has those of the current window, and OPEN-TAB makes one. Which panes are in it is
TAB-PANES, and what it's called at the top is TAB-LABEL."))

;;; ---------------------------------------------------------------------------
;;; Finding things

(defun area-panes (area)
  "Every pane in AREA, as a list, from the left or from the top.

A pane has just itself. The panes of a split inside AREA come together, where that split is."
  (if (typep area 'split)
      (loop for child in (split-children area) append (area-panes child))
      (list area)))

(defun tab-panes (&optional (tab *tab*))
  "Every pane in TAB, or in the current tab, as a list.

NEXT-PANE goes through them in this order. It's an empty list if TAB is NIL, as before the
first tab is made."
  (when tab (area-panes (tab-root tab))))

(defun all-panes ()
  "Every pane in every tab of the current window, as a list.

It goes through *TABS* in order. IN-EVERY-WINDOW is the way to get those of other windows
too."
  (loop for tab in *tabs* append (tab-panes tab)))

(defun pane-tab (pane)
  "The tab of the current window that PANE is in, or NIL if it isn't in any.

A pane that was closed, or that's in another window, has none here."
  (find-if (lambda (tab) (member pane (tab-panes tab))) *tabs*))

(defun parent-of (area root)
  "The split inside ROOT that directly holds AREA, or NIL.

It's NIL if AREA is ROOT itself, or isn't in there. For a pane in the current tab, ROOT is
(tab-root *tab*)."
  (when (typep root 'split)
    (if (member area (split-children root))
        root
        (some (lambda (child) (parent-of area child)) (split-children root)))))

(defun selected-pane-p ()
  "Whether *PANE* is the one you're typing in.

While a window is drawn, *PANE* is each of its panes in turn, and this tells which one gets
the solid cursor and isn't faded. It doesn't say whether the window has the keyboard:
SOLID-CURSOR-P does."
  (or (null *tab*) (eq *pane* (tab-pane *tab*))))

(defun terminal-shown-p (terminal)
  "Whether TERMINAL is in the tab that's shown, in any window.

It's true too for a tab that's behind another program. NEXT-BUFFER and others use it to
prefer a buffer that you can't see yet."
  (find terminal (append (tab-panes)
                         (loop for window in (other-windows)
                               append (tab-panes (window-value window '*tab*))))
        :key #'pane-terminal))

;;; ---------------------------------------------------------------------------
;;; Sizes

(defun bar-y ()
  "Where the bottom bar starts, in points from the top of the window.

The bar is as tall as a line of text and 4 points more. The panes end here."
  (- (window-height) *cell-height* 4))

(defun pane-columns (pane)
  "How many characters fit across PANE. It's never less than 2.

FIT-TO-WINDOW makes the pane's terminal that wide, unless a narrower pane shows it too."
  (max 2 (floor (- (area-width pane) (* 2 *padding*)) *cell-width*)))

(defun pane-lines (pane)
  "How many lines fit in PANE, from top to bottom. It's never less than 2.

FIT-TO-WINDOW makes the pane's terminal that tall, unless a shorter pane shows it too."
  (max 2 (floor (- (area-height pane) (* 2 *padding*)) *cell-height*)))

(defun smallest-size (direction)
  "How many points a pane needs along DIRECTION to be as big as *SMALLEST-PANE*.

DIRECTION is :RIGHT for its width, and :DOWN for its height. The *PADDING* at both ends is
included."
  (+ (* 2 *padding*) (if (eq direction :right)
                         (* *cell-width* (first *smallest-pane*))
                         (* *cell-height* (second *smallest-pane*)))))

(defun area-size (area direction)
  "How many points AREA is along DIRECTION: its width for :RIGHT, and its height for :DOWN.

With this, the code for splitting and dragging is the same both ways."
  (if (eq direction :right) (area-width area) (area-height area)))

(defun arrange (area x y width height)
  "Give AREA this place in the window, and divide it among the areas in it.

X, Y, WIDTH and HEIGHT are in points. A split gives each child a part of the room as its
AREA-SHARE says, in whole points because that keeps text sharp, with *DIVIDER-WIDTH* between
them. The last child gets what's left. It only changes these numbers: FIT-TO-WINDOW changes
the terminals."
  (setf (area-x area) x (area-y area) y (area-width area) width (area-height area) height)
  (when (typep area 'split)
    (let* ((across (eq :right (split-direction area)))
           (children (split-children area))
           (room (- (if across width height) (* *divider-width* (1- (length children)))))
           (left room)
           (total (reduce #'+ (mapcar #'area-share children))))
      (loop for (child . more) on children
            ;; Whole points keep the text sharp. The last one gets what's left.
            for size = (if more (round (* room (/ (area-share child) total))) left)
            do (if across
                   (arrange child x y size height)
                   (arrange child x y width size))
               (decf left size)
               (if across
                   (incf x (+ size *divider-width*))
                   (incf y (+ size *divider-width*)))))))

(defun arrange-panes ()
  "Work out where the panes of the current tab are, between the tab bar and the bottom bar.

The frame loop calls it on every frame. Commands that need the size of a new pane right
away, such as SPLIT-PANE, call it as well."
  (when *tab*
    (let ((top (tab-bar-height)))
      (arrange (tab-root *tab*) 0 top (window-width) (- (floor (bar-y)) top)))))

(defun dividers (area)
  "The lines between the panes in AREA, as a list of (split index x y width height).

INDEX is that of the child before the line, counting from 0, and the rest is its place in
points. DRAW-DIVIDERS draws them, and DIVIDER-AT finds the one under the mouse. A pane by
itself has none."
  (when (typep area 'split)
    (append
     (loop for (child next) on (split-children area)
           for index from 0
           when next
             collect (if (eq :right (split-direction area))
                         (list area index (+ (area-x child) (area-width child)) (area-y area)
                               *divider-width* (area-height area))
                         (list area index (area-x area) (+ (area-y child) (area-height child))
                               (area-width area) *divider-width*)))
     (loop for child in (split-children area) append (dividers child)))))

(defun divider-at (x y &optional (reach 3))
  "The line between panes at X, Y in points, as an entry of DIVIDERS, or NIL.

A line that's at most REACH points away counts too, because it's too thin to hit exactly."
  (when *tab*
    (find-if (lambda (divider)
               (destructuring-bind (left top width height) (cddr divider)
                 (and (<= (- left reach) x (+ left width reach))
                      (<= (- top reach) y (+ top height reach)))))
             (dividers (tab-root *tab*)))))

(defun drag-divider (split index x y)
  "Move the line after child INDEX of SPLIT to X, Y, in points.

Only the areas on both sides change size, and neither gets smaller than *SMALLEST-PANE*. For
a line from top to bottom, only X counts, and otherwise only Y. It changes their AREA-SHARE,
so the panes keep their proportions when the window changes size. HANDLE-MOUSE calls this
while you drag."
  (let* ((direction (split-direction split))
         (before (nth index (split-children split)))
         (after (nth (1+ index) (split-children split)))
         (smallest (smallest-size direction)))
    (when (and before after)
      (let ((size (+ (area-size before direction) (area-size after direction)))
            (share (+ (area-share before) (area-share after)))
            (wanted (if (eq direction :right) (- x (area-x before)) (- y (area-y before)))))
        (when (> size (* 2 smallest))
          (let ((part (/ (max smallest (min wanted (- size smallest))) (float size))))
            (setf (area-share before) (* share part)
                  (area-share after) (* share (- 1 part)))))))))

(defun pane-at (x y)
  "The pane of the current tab at X, Y in points, or NIL if there's none.

It's NIL on the line between two panes, and on the bars."
  (find-if (lambda (pane)
             (and (< -1 (- x (area-x pane)) (area-width pane))
                  (< -1 (- y (area-y pane)) (area-height pane))))
           (tab-panes)))

;;; ---------------------------------------------------------------------------
;;; Changing what's shown

(defun select-pane (pane)
  "Go to PANE: type in it from now on, and show the tab it's in. Returns PANE.

It has to be a pane of the current window. This sets *TAB*, *PANE* and *TERMINAL* together,
and notes when the terminal was used, for the order in SWITCH-BUFFER."
  (let ((tab (pane-tab pane)))
    (setf *tab* tab
          (tab-pane tab) pane
          *pane* pane
          *terminal* (pane-terminal pane)
          (terminal-last-used *terminal*) (now))
    pane))

(defun show-terminal (terminal &optional (pane *pane*))
  "Show TERMINAL in PANE, which is the current one if you leave it out. Returns TERMINAL.

What the pane showed before keeps running. It's fine if another pane shows TERMINAL as well:
it then gets the size that fits in both. BUFFER-NAMED finds a terminal by name:
  (show-terminal (buffer-named \"logs\"))"
  (cond (pane (setf (pane-terminal pane) terminal)
              (when (eq pane *pane*) (select-pane pane)))
        (t (setf *terminal* terminal)
           (show-current-terminal)))
  terminal)

(defun show-current-terminal ()
  "Make the current pane show *TERMINAL*, in case something else set that.

The frame loop calls this for each window before it draws, which is why it's enough to set
*TERMINAL*. In a window that has no tabs yet, it makes the first one."
  (when *terminal*
    (unless *tab*
      (let ((pane (make-instance 'pane :terminal *terminal*)))
        (setf *tabs* (list (make-instance 'tab :root pane :pane pane))
              *tab* (first *tabs*)
              *pane* pane)))
    (show-terminal *terminal*)))

(defun replace-area (old new tab)
  "Put the area NEW in the place that OLD has in TAB.

NEW gets OLD's share of the room. If OLD filled the tab, NEW does from now on."
  (let ((parent (parent-of old (tab-root tab))))
    (setf (area-share new) (area-share old))
    (if parent
        (setf (split-children parent) (substitute new old (split-children parent)))
        (setf (tab-root tab) new))))

(defun insert-pane (new old direction)
  "Put the pane NEW next to OLD, with half of its room, and return NEW.

DIRECTION is :RIGHT for beside it, or :DOWN for below it. If OLD is already in a split in
that direction, NEW joins that, and otherwise OLD's place gets a new split with both. It
only changes the arrangement. SPLIT-PANE also starts a shell and goes there."
  (let* ((tab (pane-tab old))
         (parent (parent-of old (tab-root tab))))
    (unless (and parent (eq direction (split-direction parent)))
      (setf parent (make-instance 'split :direction direction :children (list old)))
      (replace-area old parent tab)
      (setf (area-share old) 1))
    (setf (area-share old) (/ (area-share old) 2)
          (area-share new) (area-share old)
          (split-children parent) (loop for child in (split-children parent)
                                        collect child
                                        when (eq child old) collect new))
    new))

(defun remove-pane (pane)
  "Take PANE away, and give its room to the ones beside it.

The terminal in it keeps running. If it was the only pane in its tab, the tab goes too. If
it was the current one, the pane or the tab before it is now. It takes away the last pane of
a window just the same, which leaves the window empty, so CLOSE-PANE doesn't do that."
  (let* ((tab (pane-tab pane))
         (parent (parent-of pane (tab-root tab)))
         (current (eq pane *pane*)))
    (flet ((one-before (item list)
             (nth (max 0 (1- (position item list))) (remove item list))))
      (cond (parent
             (let ((neighbor (one-before pane (split-children parent))))
               (setf (split-children parent) (remove pane (split-children parent)))
               (unless (rest (split-children parent))
                 (replace-area parent (first (split-children parent)) tab))
               (when (eq pane (tab-pane tab))
                 (setf (tab-pane tab) (first (last (area-panes neighbor)))))
               (when current (select-pane (tab-pane tab)))))
            (t
             (let ((next (one-before tab *tabs*)))
               (setf *tabs* (remove tab *tabs*))
               (cond ((null next) (setf *tab* nil *pane* nil))
                     (current (select-pane (tab-pane next))))))))))

(defun other-terminals ()
  "Every terminal except the current one, the most recently used first, as a list.

SWITCH-BUFFER lists them in this order. Those whose shell was ended are in it too."
  (stable-sort (copy-list (remove *terminal* *terminals*)) #'> :key #'terminal-last-used))

(defun other-terminal ()
  "The best terminal to show instead of the current one, or NIL if there's no other.

That's the one you used last, if possible one that isn't on screen. One whose shell was
ended doesn't count. CLOSE-PANES-OF uses it for the last pane of the last window."
  (let ((others (remove-if #'terminal-ended (other-terminals))))
    (or (find-if-not #'terminal-shown-p others) (first others))))

(defun close-panes-of (terminal)
  "Close the panes that show TERMINAL, which is closing, in every window.

A window without panes closes too. Only the last pane of the last window stays, and shows
OTHER-TERMINAL, if there is one. This is on *CLOSE-HOOK*, so CLOSE-TERMINAL does it by
itself."
  (in-every-window
    (let ((panes (all-panes)))
      (dolist (pane panes)
        (when (eq terminal (pane-terminal pane))
          (let ((other (other-terminal)))
            (if (or (rest (all-panes)) (other-windows) (null other))
                (remove-pane pane)
                (show-terminal other pane)))))
      (when (and panes (null *tabs*) (other-windows))
        (setf *terminal* nil)
        (discard-window *window*)))))

(add-hook *close-hook* 'close-panes-of)

;;; ---------------------------------------------------------------------------
;;; Commands

(defun split-pane (direction &optional terminal)
  "Split the current pane, go to the new one, and return that.

DIRECTION is :RIGHT for a new pane beside this one, or :DOWN for one below it. It shows
TERMINAL, or a new shell if you leave that out. It's an error if a pane would get smaller
than *SMALLEST-PANE*."
  (when (< (area-size *pane* direction) (+ *divider-width* (* 2 (smallest-size direction))))
    (error "This pane is too small to split"))
  (let ((new (make-instance 'pane :terminal *terminal*)))
    (insert-pane new *pane* direction)
    (arrange-panes)
    (setf (pane-terminal new)
          (or terminal (open-terminal :columns (pane-columns new) :lines (pane-lines new))))
    (select-pane new)))

(defcommand split-right ()
  (:label "Split right")
  "Split this pane, and start a shell to the right.

The new pane gets half of the room, and you're in it. If that would make a pane smaller than
*SMALLEST-PANE*, nothing happens except that the bottom bar says so.

SPLIT-PANE does the work, and can show a buffer that's already there:
  (split-pane :right (buffer-named \"logs\"))"
  (split-pane :right))

(defcommand split-down ()
  (:label "Split down")
  "Split this pane, and start a shell below.

The new pane gets half of the room, and you're in it. If that would make a pane smaller than
*SMALLEST-PANE*, nothing happens except that the bottom bar says so.

SPLIT-PANE does the work, and can show a buffer that's already there:
  (split-pane :down (buffer-named \"logs\"))"
  (split-pane :down))

(defcommand close-pane ()
  (:label "Close pane")
  "Close this pane, and keep what's in it running.

The panes beside it get its room. SWITCH-BUFFER brings the buffer back. If it's the only pane
in its tab, the tab closes as well. The only pane of a window doesn't close: use CLOSE-WINDOW
for that.

To end the shell too, use KILL-BUFFER. REMOVE-PANE closes any pane from Lisp."
  (let ((label (terminal-label)))
    (cond ((rest (all-panes))
           (remove-pane *pane*)
           (message "~A is still running. Get it back with switch-buffer~@[ (~A)~]."
                    label (where-is 'switch-buffer)))
          (t (message "This is the only pane")))))

(defcommand only-pane ()
  (:label "Close other panes")
  "Close every pane in this tab except this one.

What's in the others keeps running, and SWITCH-BUFFER brings it back. Other tabs stay as they
are. It works by making *PANE* the root of *TAB*, in place of the splits that were there."
  (setf (tab-root *tab*) *pane*))

(defcommand balance-panes ()
  (:label "Same size for all panes")
  "Make the panes in each split the same size.

Panes in a row share its width equally, and panes in a column its height. A split inside
another counts as one there, however many panes it has, so not every pane in the tab has to end
up with the same size. AREA-SHARE is the part that a pane or a split gets."
  (labels ((balance (area)
             (setf (area-share area) 1)
             (when (typep area 'split) (mapc #'balance (split-children area)))))
    (balance (tab-root *tab*))))

(defun step-through (item list amount)
  "The item that's AMOUNT places after ITEM in LIST, going around at the ends.

AMOUNT can be negative to go back. ITEM has to be in LIST. The commands for the next and
previous pane, tab, buffer and window all use this."
  (nth (mod (+ (position item list) amount) (length list)) list))

(defcommand next-pane ()
  (:label "Next pane")
  "Go to the next pane in this tab.

It goes from left to right and from top to bottom, one split at a time, and starts again after
the last one. TAB-PANES has them in that order, and SELECT-PANE goes to a given one."
  (select-pane (step-through *pane* (tab-panes) 1)))

(defcommand previous-pane ()
  (:label "Previous pane")
  "Go to the previous pane in this tab.

It goes the other way through the same order as NEXT-PANE, and on to the last pane after the
first."
  (select-pane (step-through *pane* (tab-panes) -1)))

(defun pane-beside (direction)
  "The pane next to the current one in DIRECTION, or NIL if there's none.

DIRECTION is :LEFT, :RIGHT, :UP or :DOWN. If there are several on that side, it's the one
level with the middle of this pane. GO-TO-PANE goes there."
  (let ((x (+ (area-x *pane*) (floor (area-width *pane*) 2)))
        (y (+ (area-y *pane*) (floor (area-height *pane*) 2)))
        (past (1+ *divider-width*)))
    (flet ((at (x y) (or (pane-at x y)
                         (pane-at (+ x *divider-width*) (+ y *divider-width*)))))
      (ecase direction
        (:left (at (- (area-x *pane*) past) y))
        (:right (at (+ (area-x *pane*) (area-width *pane*) past) y))
        (:up (at x (- (area-y *pane*) past)))
        (:down (at x (+ (area-y *pane*) (area-height *pane*) past)))))))

(defun go-to-pane (direction)
  "Go to the pane next to the current one in DIRECTION, or say that there isn't one.

DIRECTION is :LEFT, :RIGHT, :UP or :DOWN. PANE-LEFT and the other three commands call this."
  (let ((pane (pane-beside direction)))
    (if pane
        (select-pane pane)
        (message "There's no pane ~(~A~) of here" direction))))

(defcommand pane-left ()
  (:label "Go left")
  "Go to the pane on the left.

If there are several, it's the one level with the middle of this pane. If there's none, it says
so. PANE-BESIDE finds the pane, and returns NIL if there isn't one."
  (go-to-pane :left))

(defcommand pane-right ()
  (:label "Go right")
  "Go to the pane on the right.

If there are several, it's the one level with the middle of this pane. If there's none, it says
so. PANE-BESIDE finds the pane, and returns NIL if there isn't one."
  (go-to-pane :right))

(defcommand pane-up ()
  (:label "Go up")
  "Go to the pane above.

If there are several, it's the one above the middle of this pane. If there's none, it says so.
PANE-BESIDE finds the pane, and returns NIL if there isn't one."
  (go-to-pane :up))

(defcommand pane-down ()
  (:label "Go down")
  "Go to the pane below.

If there are several, it's the one below the middle of this pane. If there's none, it says so.
PANE-BESIDE finds the pane, and returns NIL if there isn't one."
  (go-to-pane :down))
