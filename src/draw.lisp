;;;; draw.lisp — drawing the window. DRAW-FRAME runs on every frame and calls the
;;;; other functions by name, so redefining any of them shows at once.
;;;;
;;;; Positions are in points from the top left. Only the frame loop's thread may
;;;; draw: to draw something of your own, add a function to *FRAME-HOOK*.

(in-package :seance)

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

(defun draw-outline (x y width height color)
  (draw-rectangle x y width 1 color)
  (draw-rectangle x (+ y height -1) width 1 color)
  (draw-rectangle x y 1 height color)
  (draw-rectangle (+ x width -1) y 1 height color))

(defun column-x (column)
  "Where COLUMN starts in the current pane."
  (+ (if *pane* (area-x *pane*) 0) *padding* (* column *cell-width*)))
(defun row-y (row)
  "Where ROW starts in the current pane."
  (+ (if *pane* (area-y *pane*) 0) *padding* (* row *cell-height*)))

;;; ---------------------------------------------------------------------------
;;; The frame

(defun draw-frame ()
  "Draw the whole window: the terminal, or help if it's open, and the bottom bar."
  (draw-rectangle 0 0 (window-width) (window-height) *background*)
  (cond (*help* (let ((*pane* nil)) (draw-help))) ; it covers every pane, and the tabs
        (t (dolist (pane (tab-panes))
             (let ((*pane* pane) (*terminal* (pane-terminal pane)))
               (draw-pane)))
           (draw-dividers)
           (draw-tab-bar)))
  (draw-bar))

(defvar *other-pane-fade* 70
  "How much to fade the panes you aren't typing in, from 0 (not at all) to 255.")

(defun draw-pane ()
  "Draw *TERMINAL* in *PANE*, in the colors its program set and otherwise the theme's."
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
  "Draw the lines between panes."
  (loop for (nil nil x y width height) in (dividers (tab-root *tab*))
        do (draw-rectangle x y width height
                           (or *divider-color* (mix *background* *foreground* 0.3)))))

(defun cell-colors (cell)
  "The colors to draw CELL with, as two values. The background is NIL if it's
the window's own."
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
        (cursor (and (selected-pane-p) (terminal-cursor *terminal*))))
    (unless (or (logtest flags vt:+style-invisible+)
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
      (if (selected-pane-p)
          (draw-rectangle (column-x column) (row-y row) *cell-width* *cell-height*
                          *cursor-color*)
          (draw-outline (column-x column) (row-y row) *cell-width* *cell-height*
                        *cursor-color*)))))
