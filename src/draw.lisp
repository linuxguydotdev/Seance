;;;; draw.lisp — drawing the window. DRAW-FRAME runs on every frame and calls the
;;;; other functions by name, so redefining any of them shows at once.
;;;;
;;;; Positions are in points from the top left. Only the frame loop's thread may
;;;; draw: to draw something of your own, add a function to *FRAME-HOOK*.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; Building blocks

(defun quad (x y width height u v u-width v-height color alpha)
  "Draw a part of *ATLAS* in a rectangle at X, Y, that's WIDTH by HEIGHT points.

The part is U-WIDTH by V-HEIGHT pixels, with its top left corner at U, V. COLOR is (r g b),
and ALPHA goes from 0 for clear to 255 for solid. DRAW-RECTANGLE and DRAW-CHARACTER call
this, and it calls ADD-QUAD, which wants other units."
  (let ((pixel (/ 1f0 +atlas-size+))
        (level (/ 1f0 255)))
    (destructuring-bind (red green blue) color
      (add-quad *atlas* (float x 1f0) (float y 1f0) (float width 1f0) (float height 1f0)
                (* u pixel) (* v pixel) (* u-width pixel) (* v-height pixel)
                (* red level) (* green level) (* blue level) (* alpha level)))))

(defun draw-rectangle (x y width height color &optional (alpha 255))
  "Fill a rectangle with COLOR, with its top left corner at X, Y in points.

COLOR is (r g b), each from 0 to 255. ALPHA is 0 for clear, 255 for solid, or in between to
let what's below show through. For drawing of your own, call it from a function on
*FRAME-HOOK*:
  (draw-rectangle 0 0 (window-width) 2 '(255 80 80))"
  (quad x y width height 1 1 1 1 color alpha))

(defun draw-character (character x y color &key bold italic (alpha 255))
  "Draw CHARACTER in the cell that has its top left corner at X, Y in points.

COLOR is (r g b), and ALPHA goes from 0 for clear to 255. BOLD and ITALIC choose the style.
If no font has the character, nothing is drawn. The background stays as it is. DRAW-TEXT
draws a whole string."
  (let ((glyph (find-glyph character bold italic)))
    (when (and glyph (plusp (glyph-width glyph)))
      (quad (+ x (/ (glyph-left glyph) *scale*)) (+ y (/ (glyph-top glyph) *scale*))
            (/ (glyph-width glyph) *scale*) (/ (glyph-height glyph) *scale*)
            (glyph-x glyph) (glyph-y glyph) (glyph-width glyph) (glyph-height glyph)
            color alpha))))

(defun draw-text (text x y color &key bold italic (alpha 255))
  "Draw TEXT in the terminal's font, with its top left corner at X, Y in points.

It's one line, where every character takes *CELL-WIDTH*, and it isn't cut at the edge of the
window. COLOR is (r g b), and ALPHA goes from 0 for clear to 255. BOLD and ITALIC choose the
style. For text of your own, call it from a function on *FRAME-HOOK*:
  (draw-text \"hello\" 10 10 *foreground*)"
  (loop for character across text
        for i from 0
        unless (char= character #\Space)
          do (draw-character character (+ x (* i *cell-width*)) y color
                             :bold bold :italic italic :alpha alpha)))

(defun draw-outline (x y width height color)
  "Draw the edges of a rectangle in COLOR, 1 point wide, with its top left corner at X, Y.

WIDTH and HEIGHT include the lines. The inside stays as it is. DRAW-CURSOR uses it for the
cursor of a pane that you aren't typing in."
  (draw-rectangle x y width 1 color)
  (draw-rectangle x (+ y height -1) width 1 color)
  (draw-rectangle x y 1 height color)
  (draw-rectangle (+ x width -1) y 1 height color))

(defun column-x (column)
  "Where COLUMN starts in the current pane, in points from the left of the window.

Columns count from 0. If *PANE* is NIL, as while help is drawn, it counts from the edge of
the window. Together with ROW-Y it says where a cell is:
  (draw-rectangle (column-x 4) (row-y 0) *cell-width* *cell-height* '(255 0 0) 90)"
  (+ (if *pane* (area-x *pane*) 0) *padding* (* column *cell-width*)))

(defun row-y (row)
  "Where ROW starts in the current pane, in points from the top of the window.

Rows count from 0, in what's in view. If *PANE* is NIL, as while help is drawn, it counts
from the edge of the window."
  (+ (if *pane* (area-y *pane*) 0) *padding* (* row *cell-height*)))

;;; ---------------------------------------------------------------------------
;;; The frame

(defun draw-frame ()
  "Draw the whole current window: its panes, or the help that covers them, and the bars.

DRAW-WINDOW calls this once a frame, and then calls *FRAME-HOOK*. While a pane is drawn,
*PANE* and *TERMINAL* are that one's. Nothing shows before SHOW-DRAWING."
  (draw-rectangle 0 0 (window-width) (window-height) *background*)
  (cond (*help* (let ((*pane* nil)) (draw-help))) ; it covers every pane, and the tabs
        (t (dolist (pane (tab-panes))
             (let ((*pane* pane) (*terminal* (pane-terminal pane)))
               (draw-pane)))
           (draw-dividers)
           (draw-tab-bar)))
  (draw-bar))

(defvar *other-pane-fade* 70
  "How much to fade the panes you aren't typing in, from 0 to 255.

0 doesn't, and 255 hides them completely. It works by drawing the background's color over them.")

(defun draw-pane ()
  "Draw *TERMINAL* in *PANE*.

The colors are those that its program set, and otherwise the theme's. It draws in layers:
backgrounds, the selection, the cursor and then the text. DRAW-FRAME calls this for each
pane, with both variables bound to it."
  (let ((*foreground* (or (terminal-foreground *terminal*) *foreground*))
        (*background* (or (terminal-background *terminal*) *background*))
        (*cursor-color* (or (terminal-cursor-color *terminal*) *cursor-color*)))
    (flet ((cover (alpha)
             (draw-rectangle (area-x *pane*) (area-y *pane*)
                             (area-width *pane*) (area-height *pane*) *background* alpha)))
      (when (terminal-background *terminal*) (cover 255))
      (draw-backgrounds)
      (draw-selection)
      (draw-cursor)
      (draw-cells)
      (unless (selected-pane-p) (cover *other-pane-fade*)))))

(defun draw-dividers ()
  "Draw the lines between the panes of the current tab.

They're *DIVIDER-WIDTH* wide, and *DIVIDER-COLOR* or a mix of the theme's colors."
  (loop for (nil nil x y width height) in (dividers (tab-root *tab*))
        do (draw-rectangle x y width height
                           (or *divider-color* (mix *background* *foreground* 0.3)))))

(defun cell-colors (cell)
  "The colors to draw CELL with, as two values: the text's and the background's.

It works out what bold, faint and inverse text looks like. The background is NIL if it's the
pane's own, so that nothing has to be drawn there. The text's color doesn't count the cursor
or the selection, which DRAW-CELL adds."
  (let* ((flags (cell-flags cell))
         (foreground (or (cell-foreground cell)
                         (and (logtest flags vt:+style-bold+) *bold-color*)
                         *foreground*))
         (background (cell-background cell)))
    (when (logtest flags vt:+style-inverse+)
      (rotatef foreground background)
      (unless foreground (setf foreground *background*)))
    (when (logtest flags vt:+style-faint+)
      (setf foreground (mix foreground (or background *background*) 0.5)))
    (values foreground background)))

(defun draw-backgrounds ()
  "Draw the background of each cell in *TERMINAL* that has one of its own.

DRAW-PANE calls this first, so that everything else lands on top."
  (loop for row across (terminal-screen *terminal*)
        for y from 0
        do (loop for cell across row
                 for x from 0
                 do (let ((background (nth-value 1 (cell-colors cell))))
                      (when background
                        (draw-rectangle (column-x x) (row-y y) *cell-width* *cell-height*
                                        background))))))

(defun draw-cells ()
  "Draw the text of every cell in *TERMINAL*.

If some of it blinks, this also asks for the frame where that changes. DRAW-PANE calls this
last."
  (redraw-blinking-text)
  (loop for row across (terminal-screen *terminal*)
        for y from 0
        do (loop for cell across row
                 for x from 0
                 do (draw-cell cell x y))))

(defvar *blink-seconds* 0.5
  "How many seconds blinking text is shown, and then hidden, or NIL to never hide it.

It can be a fraction. While there's blinking text in view, Seance draws each time it
changes.")

(defun blinked-off-p ()
  "Whether blinking text is hidden right now.

It depends only on the time, so all blinking text goes on and off together. It's NIL if
*BLINK-SECONDS* is."
  (and *blink-seconds* (oddp (floor (now) *blink-seconds*))))

(defun redraw-blinking-text ()
  "Ask for a frame when BLINKED-OFF-P changes, if there's text in *TERMINAL* that blinks.

Without such text it does nothing, so Seance can sleep."
  (when (and *blink-seconds*
             (loop for row across (terminal-screen *terminal*)
                     thereis (loop for cell across row
                                     thereis (logtest (cell-flags cell) vt:+style-blink+))))
    (redraw (- *blink-seconds* (mod (now) *blink-seconds*)))))

(defun underline-color (cell)
  "The color that a program gave the underline of CELL, as (r g b), or NIL if it didn't.

CELL-UNDERLINE-COLOR can be a number in *PALETTE*, which this looks up. With NIL, the
underline has the color of the text."
  (let ((color (cell-underline-color cell)))
    (if (integerp color) (aref *palette* color) color)))

(defun draw-underline (kind x y color)
  "Underline the cell that has its top left corner at X, Y, in COLOR.

KIND is the number that programs use for it: 1 for a line, 2 for a double one, 3 for a curly
one, 4 for a dotted one and 5 for a dashed one. Each joins with the one in the next cell."
  (let ((bottom (+ y *cell-height* -2)))
    (flet ((line (from to height)
             (draw-rectangle (+ x (* from *cell-width*)) (- bottom height)
                             (* (- to from) *cell-width*) 1 color)))
      (case kind
        (2 (line 0 1 1) (line 0 1 -1))  ; double
        (3 (loop for step below 8       ; curly: a wave as wide as the cell
                 do (line (/ step 8) (/ (1+ step) 8) (sin (* 2 pi (/ (+ step 0.5) 8))))))
        (4 (loop for step below 6 by 2  ; dotted
                 do (line (/ step 6) (/ (1+ step) 6) 0)))
        (5 (line 0 1/4 0) (line 3/4 1 0)) ; dashed: these join with the next cell's
        (t (line 0 1 0))))))

(defun draw-cell (cell column row)
  "Draw the text of CELL, which is at COLUMN and ROW of *TERMINAL*.

Its background, the selection and the cursor are there already. This picks the color that
goes with those, and also draws lines under, over and through the text. It draws nothing for
a blank cell, or for text that's hidden."
  (let ((text (cell-text cell))
        (flags (cell-flags cell))
        (cursor (and (solid-cursor-p) (terminal-cursor *terminal*))))
    (unless (or (logtest flags vt:+style-invisible+)
                (and (logtest flags vt:+style-blink+) (blinked-off-p))
                (and (zerop flags) (or (string= text "") (string= text " "))))
      (let ((color (cond ((and (eql column (first cursor)) (eql row (second cursor)))
                          (or *cursor-text-color* *background*)) ; on the cursor block
                         ((and *selection-text-color* (cell-selected-p column row))
                          *selection-text-color*)
                         (t (cell-colors cell))))
            (x (column-x column))
            (y (row-y row)))
        (loop for character across text
              ;; Skip joiners and variation selectors, which have no shape.
              unless (or (char= character #\Space)
                         (<= #x200b (char-code character) #x200d)
                         (<= #xfe00 (char-code character) #xfe0f))
                do (draw-character character x y color
                                   :bold (logtest flags vt:+style-bold+)
                                   :italic (logtest flags vt:+style-italic+)))
        (when (logtest flags vt:+style-underline-mask+)
          (draw-underline (ldb (byte 3 vt:+style-underline-shift+) flags) x y
                          (or (underline-color cell) color)))
        (when (logtest flags vt:+style-overline+)
          (draw-rectangle x y *cell-width* 1 color))
        (when (logtest flags vt:+style-strikethrough+)
          (draw-rectangle x (+ y (/ *cell-height* 2)) *cell-width* 1 color))))))

(defun draw-selection ()
  "Draw the color behind the selected text of *TERMINAL*, if there is any.

It's *SELECTION-COLOR*. DRAW-CELL draws the text on top."
  (when (terminal-selection *terminal*)
    (loop for (row start end) in (selected-spans)
          do (draw-rectangle (column-x start) (row-y row) (* *cell-width* (- end start))
                             *cell-height* *selection-color*))))

(defun solid-cursor-p ()
  "Whether the keys you press go to *PANE*.

If so, its cursor is a solid block. If not, because you're in another pane, another window
or another program, it's an outline."
  (and (selected-pane-p) (or (null *window*) (window-focused *window*))))

(defun draw-cursor ()
  "Draw the cursor of *TERMINAL*, unless the program there has hidden it.

It's in *CURSOR-COLOR*, as a block or as an outline: see SOLID-CURSOR-P. The text is drawn
on top of it afterwards."
  (when (terminal-cursor *terminal*)
    (destructuring-bind (column row) (terminal-cursor *terminal*)
      (if (solid-cursor-p)
          (draw-rectangle (column-x column) (row-y row) *cell-width* *cell-height*
                          *cursor-color*)
          (draw-outline (column-x column) (row-y row) *cell-width* *cell-height*
                        *cursor-color*)))))
