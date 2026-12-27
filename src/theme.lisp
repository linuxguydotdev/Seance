;;;; theme.lisp — colors. A color is a list (r g b), each from 0 to 255.

(in-package :seance)

(defvar *foreground* '(230 230 230) "Color of text that has none of its own.")
(defvar *background* '(18 18 24) "Color of the window.")
(defvar *cursor-color* '(255 176 82) "Color of the cursor, and of headings in help.")
(defvar *selection-color* '(70 90 140) "Color behind selected text and the chosen line.")
(defvar *bar-foreground* '(200 200 210) "Color of text in the bottom bar.")
(defvar *bar-background* '(44 44 58) "Color of the bottom bar.")

(defun mix (color other amount)
  "A color AMOUNT (0 to 1) of the way from COLOR to OTHER."
  (mapcar (lambda (a b) (round (+ a (* amount (- b a))))) color other))

(defvar *themes*
  '((:night  :background (18 18 24)    :foreground (230 230 230) :cursor (255 176 82))
    (:paper  :background (250 246 236) :foreground (50 46 42)    :cursor (200 80 40))
    (:forest :background (16 30 24)    :foreground (205 224 200) :cursor (150 220 110))
    (:plum   :background (36 20 44)    :foreground (238 220 240) :cursor (255 120 190)))
  "Each theme is a name followed by its colors.")

(defvar *theme* :night "The name of the current theme. Change it with USE-THEME.")

(defun use-theme (name)
  "Set the colors to the theme called NAME, one of *THEMES*."
  (destructuring-bind (&key background foreground cursor)
      (rest (or (assoc name *themes*) (error "No theme named ~S" name)))
    (setf *theme* name
          *background* background
          *foreground* foreground
          *cursor-color* cursor
          *bar-background* (mix background foreground 0.15)
          *bar-foreground* (mix background foreground 0.85)
          *selection-color* (mix background cursor 0.35))))

(defcommand next-theme ()
  "Switch to the next color theme."
  (let* ((names (mapcar #'first *themes*))
         (next (or (second (member *theme* names)) (first names))))
    (use-theme next)
    (message "Theme: ~(~A~)" next)))
