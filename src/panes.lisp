;;;; panes.lisp — dividing the window. A buffer is a terminal, and lives on its own. A
;;;; pane is a place that shows one, like a window in Emacs. A tab is an arrangement of
;;;; panes. So closing a pane or a tab leaves its buffers, and their shells, running.
;;;;
;;;; *PANE* is the current pane, and it always shows *TERMINAL*: change either with
;;;; SELECT-PANE or SHOW-TERMINAL, or just set *TERMINAL*. Each window has its own tabs and
;;;; panes, and these variables hold the current window's.

(in-package :seance)

(define-window-variable *tabs* '() "Every tab, from left to right.")
(define-window-variable *tab* nil "The tab that's shown.")
(define-window-variable *pane* nil "The current pane: the one that gets the keys, or the one being drawn.")

(defvar *padding* 6 "Points between a pane's edge and its text.")
(defvar *divider-width* 1 "Points between two panes.")
(defvar *smallest-pane* '(10 3) "Columns and lines that a pane can't be split or dragged below.")

(defclass area ()
  ((x :initform 0 :accessor area-x)     ; in points, set by ARRANGE
   (y :initform 0 :accessor area-y)
   (width :initform 0 :accessor area-width)
   (height :initform 0 :accessor area-height)
   (share :initform 1 :accessor area-share
          :documentation "Its part of the split it's in, relative to the others there."))
  (:documentation "A rectangle in the window: a PANE, or a SPLIT that holds more areas."))

(defclass pane (area)
  ((terminal :initarg :terminal :accessor pane-terminal))
  (:documentation "A place that shows a terminal."))

(defclass split (area)
  ((direction :initarg :direction :accessor split-direction
              :documentation ":RIGHT if the children are side by side, :DOWN if they're stacked.")
   (children :initarg :children :accessor split-children))
  (:documentation "Areas next to each other."))

(defclass tab ()
  ((root :initarg :root :accessor tab-root :documentation "The area that fills the tab.")
   (pane :initarg :pane :accessor tab-pane :documentation "The pane that's selected in it.")
   (name :initform nil :accessor tab-name :documentation "NIL, or a name a person chose."))
  (:documentation "An arrangement of panes that fills the window."))

;;; ---------------------------------------------------------------------------
;;; Finding things

(defun area-panes (area)
  "Every pane in AREA, from the top left."
  (if (typep area 'split)
      (loop for child in (split-children area) append (area-panes child))
      (list area)))

(defun tab-panes (&optional (tab *tab*))
  (when tab (area-panes (tab-root tab))))

(defun all-panes ()
  "The panes of every tab."
  (loop for tab in *tabs* append (tab-panes tab)))

(defun pane-tab (pane)
  (find-if (lambda (tab) (member pane (tab-panes tab))) *tabs*))

(defun parent-of (area root)
  "The split inside ROOT that holds AREA, or NIL if AREA is ROOT."
  (when (typep root 'split)
    (if (member area (split-children root))
        root
        (some (lambda (child) (parent-of area child)) (split-children root)))))

(defun selected-pane-p ()
  "Whether *PANE* is the one you're typing in. While drawing, it may be another."
  (or (null *tab*) (eq *pane* (tab-pane *tab*))))

(defun terminal-shown-p (terminal)
  "Whether TERMINAL is in the tab that's shown, in any window."
  (find terminal (append (tab-panes)
                         (loop for window in (other-windows)
                               append (tab-panes (window-value window '*tab*))))
        :key #'pane-terminal))

;;; ---------------------------------------------------------------------------
;;; Sizes

(defun bar-y () "Top of the bottom bar." (- (window-height) *cell-height* 4))

(defun pane-columns (pane)
  "How many cells fit across PANE."
  (max 2 (floor (- (area-width pane) (* 2 *padding*)) *cell-width*)))

(defun pane-lines (pane)
  (max 2 (floor (- (area-height pane) (* 2 *padding*)) *cell-height*)))

(defun smallest-size (direction)
  "Points that a pane needs along DIRECTION."
  (+ (* 2 *padding*) (if (eq direction :right)
                         (* *cell-width* (first *smallest-pane*))
                         (* *cell-height* (second *smallest-pane*)))))

(defun area-size (area direction)
  (if (eq direction :right) (area-width area) (area-height area)))

(defun arrange (area x y width height)
  "Give AREA this place in the window, and divide it among the areas in it."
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
  "Work out where the current tab's panes are."
  (when *tab*
    (let ((top (tab-bar-height)))
      (arrange (tab-root *tab*) 0 top (window-width) (- (floor (bar-y)) top)))))

(defun dividers (area)
  "The lines between the panes in AREA, as a list of (split index x y width height).
INDEX is that of the child before the line."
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
  "The divider within REACH points of X, Y, as an entry of DIVIDERS, or NIL."
  (when *tab*
    (find-if (lambda (divider)
               (destructuring-bind (left top width height) (cddr divider)
                 (and (<= (- left reach) x (+ left width reach))
                      (<= (- top reach) y (+ top height reach)))))
             (dividers (tab-root *tab*)))))

(defun drag-divider (split index x y)
  "Move the line after child INDEX of SPLIT to X, Y."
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
  (find-if (lambda (pane)
             (and (< -1 (- x (area-x pane)) (area-width pane))
                  (< -1 (- y (area-y pane)) (area-height pane))))
           (tab-panes)))

;;; ---------------------------------------------------------------------------
;;; Changing what's shown

(defun select-pane (pane)
  "Type in PANE from now on, and show its tab."
  (let ((tab (pane-tab pane)))
    (setf *tab* tab
          (tab-pane tab) pane
          *pane* pane
          *terminal* (pane-terminal pane)
          (terminal-last-used *terminal*) (now))
    pane))

(defun show-terminal (terminal &optional (pane *pane*))
  "Show TERMINAL in PANE."
  (cond (pane (setf (pane-terminal pane) terminal)
              (when (eq pane *pane*) (select-pane pane)))
        (t (setf *terminal* terminal)
           (show-current-terminal)))
  terminal)

(defun show-current-terminal ()
  "Make the current pane show *TERMINAL*, in case something else set it. The frame
loop calls this. It also makes the first tab."
  (when *terminal*
    (unless *tab*
      (let ((pane (make-instance 'pane :terminal *terminal*)))
        (setf *tabs* (list (make-instance 'tab :root pane :pane pane))
              *tab* (first *tabs*)
              *pane* pane)))
    (show-terminal *terminal*)))

(defun replace-area (old new tab)
  "Put NEW where OLD is in TAB."
  (let ((parent (parent-of old (tab-root tab))))
    (setf (area-share new) (area-share old))
    (if parent
        (setf (split-children parent) (substitute new old (split-children parent)))
        (setf (tab-root tab) new))))

(defun insert-pane (new old direction)
  "Give NEW half of the room OLD has, to the :RIGHT of it or :DOWN below it."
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
  "Take PANE away and give its room to the ones beside it. Its tab goes too if it was
the only one there. The pane or tab before it becomes the current one."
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
  "Every terminal but the current one, the most recently used first."
  (stable-sort (copy-list (remove *terminal* *terminals*)) #'> :key #'terminal-last-used))

(defun other-terminal ()
  "The one to show instead of the current terminal, if possible one that isn't on
screen already. A buffer whose shell ended doesn't count."
  (let ((others (remove-if #'terminal-ended (other-terminals))))
    (or (find-if-not #'terminal-shown-p others) (first others))))

(defun close-panes-of (terminal)
  "Close the panes that show TERMINAL, which is closing, in every window. A window without
panes closes too, but the last pane of the last window shows another buffer instead, if
there is one."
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
  "Split the current pane, to the :RIGHT or :DOWN, and go to the new one. It shows
TERMINAL, or a new shell."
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
  "The one AMOUNT places after ITEM in LIST, going around at the ends."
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
  "The pane next to the current one, :LEFT, :RIGHT, :UP or :DOWN, or NIL. If there
are several, it's the one level with the middle of this one."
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
