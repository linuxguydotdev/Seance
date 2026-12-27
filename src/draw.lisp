;;;; draw.lisp — drawing the window. DRAW-FRAME runs on every frame and calls the
;;;; other functions by name, so redefining any of them shows at once.
;;;;
;;;; Positions are in points from the top left. Only the frame loop's thread may
;;;; draw: to draw something of your own, add a function to *FRAME-HOOK*.

(in-package :seance)

(defvar *padding* 6 "Points between the window's edge and the text.")

;;; ---------------------------------------------------------------------------
;;; Building blocks

(declaim (inline quad))
(defun quad (x y width height u v u-width v-height color alpha)
  (let ((x0 (float x 1f0)) (y0 (float y 1f0))
        (x1 (float (+ x width) 1f0)) (y1 (float (+ y height) 1f0))
        (u0 (/ u (float +atlas-size+ 1f0))) (v0 (/ v (float +atlas-size+ 1f0)))
        (u1 (/ (+ u u-width) (float +atlas-size+ 1f0)))
        (v1 (/ (+ v v-height) (float +atlas-size+ 1f0))))
    (rl-set-texture *atlas*)
    (rl-begin +quads+)
    (rl-color (first color) (second color) (third color) alpha)
    (rl-tex-coord u0 v0) (rl-vertex x0 y0)
    (rl-tex-coord u0 v1) (rl-vertex x0 y1)
    (rl-tex-coord u1 v1) (rl-vertex x1 y1)
    (rl-tex-coord u1 v0) (rl-vertex x1 y0)
    (rl-end)))

(defun draw-rectangle (x y width height color &optional (alpha 255))
  "Fill a rectangle with its top left corner at X, Y. ALPHA 0 is clear, 255 is solid."
  (quad x y width height 1 1 1 1 color alpha))

(defun draw-character (character x y color &key bold (alpha 255))
  "Draw CHARACTER in the cell whose top left corner is at X, Y."
  (let ((glyph (find-glyph character bold)))
    (when (and glyph (plusp (glyph-width glyph)))
      (quad (+ x (/ (glyph-left glyph) *scale*)) (+ y (/ (glyph-top glyph) *scale*))
            (/ (glyph-width glyph) *scale*) (/ (glyph-height glyph) *scale*)
            (glyph-x glyph) (glyph-y glyph) (glyph-width glyph) (glyph-height glyph)
            color alpha))))

(defun draw-text (text x y color &key bold (alpha 255))
  "Draw TEXT in the terminal's font, with its top left corner at X, Y."
  (loop for character across text
        for i from 0
        unless (char= character #\Space)
          do (draw-character character (+ x (* i *cell-width*)) y color
                             :bold bold :alpha alpha)))

(defun column-x (column) "Left edge of COLUMN." (+ *padding* (* column *cell-width*)))
(defun row-y (row) "Top of ROW." (+ *padding* (* row *cell-height*)))
(defun window-width () "In points." (rl-screen-width))
(defun window-height () "In points." (rl-screen-height))
(defun bar-y () "Top of the bottom bar." (- (window-height) *cell-height* 4))

;;; ---------------------------------------------------------------------------
;;; The frame

(defun draw-frame ()
  "Draw the whole window: the terminal, or help if it's open, and the bottom bar."
  (draw-rectangle 0 0 (window-width) (window-height) *background*)
  (cond (*help* (draw-help))
        (t (draw-backgrounds)
           (draw-selection)
           (draw-cursor)
           (draw-cells)))
  (draw-bar))

(defun cell-colors (cell)
  "The colors to draw CELL with, as two values. The background is NIL if it's
the window's own."
  (let ((foreground (or (cell-foreground cell) *foreground*))
        (background (cell-background cell))
        (flags (cell-flags cell)))
    (when (logtest flags vt:+style-inverse+)
      (rotatef foreground background)
      (unless foreground (setf foreground *background*)))
    (when (logtest flags vt:+style-faint+)
      (setf foreground (mix foreground (or background *background*) 0.5)))
    (values foreground background)))

(defun draw-backgrounds ()
  (loop for row across (terminal-screen *terminal*)
        for y from 0
        do (loop for cell across row
                 for x from 0
                 do (let ((background (nth-value 1 (cell-colors cell))))
                      (when background
                        (draw-rectangle (column-x x) (row-y y) *cell-width* *cell-height*
                                        background))))))

(defun draw-cells ()
  (loop for row across (terminal-screen *terminal*)
        for y from 0
        do (loop for cell across row
                 for x from 0
                 do (draw-cell cell x y))))

(defun draw-cell (cell column row)
  "Draw the text of CELL. Its background is already there."
  (let ((text (cell-text cell))
        (flags (cell-flags cell))
        (cursor (terminal-cursor *terminal*)))
    (unless (or (logtest flags vt:+style-invisible+)
                (and (zerop flags) (or (string= text "") (string= text " "))))
      (let ((color (if (and (eql column (first cursor)) (eql row (second cursor)))
                       *background*     ; on top of the cursor block
                       (cell-colors cell)))
            (x (column-x column))
            (y (row-y row)))
        (loop for character across text
              ;; Skip joiners and variation selectors, which have no shape.
              unless (or (char= character #\Space)
                         (<= #x200b (char-code character) #x200d)
                         (<= #xfe00 (char-code character) #xfe0f))
                do (draw-character character x y color
                                   :bold (logtest flags vt:+style-bold+)))
        (when (logtest flags vt:+style-underline-mask+)
          (draw-rectangle x (+ y *cell-height* -2) *cell-width* 1 color))
        (when (logtest flags vt:+style-strikethrough+)
          (draw-rectangle x (+ y (/ *cell-height* 2)) *cell-width* 1 color))))))

(defun draw-selection ()
  (when (terminal-selection *terminal*)
    (loop for (row start end) in (selected-spans)
          do (draw-rectangle (column-x start) (row-y row) (* *cell-width* (- end start))
                             *cell-height* *selection-color*))))

(defun draw-cursor ()
  (when (terminal-cursor *terminal*)
    (destructuring-bind (column row) (terminal-cursor *terminal*)
      (draw-rectangle (column-x column) (row-y row) *cell-width* *cell-height*
                      *cursor-color*))))
