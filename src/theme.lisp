;;;; theme.lisp — colors and themes. A color is a list (r g b), each from 0 to 255.
;;;; A theme can also write one as "#rrggbb".
;;;;
;;;; USE-THEME copies a theme's colors into the variables below, and everything is
;;;; drawn from those. So setting one, or an element of *PALETTE*, shows at once.

(in-package :seance)

(defvar *foreground* nil "Color of text that has none of its own.")
(defvar *background* nil "Color of the window.")
(defvar *bold-color* nil
  "Color of bold text that has none of its own. NIL for the same as other text.")
(defvar *cursor-color* nil "Color of the cursor, and of headings in help.")
(defvar *cursor-text-color* nil
  "Color of the character under the cursor. NIL for the window's color.")
(defvar *selection-color* nil "Color behind selected text and the chosen line.")
(defvar *selection-text-color* nil
  "Color of selected text. NIL to leave each character its own.")
(defvar *bar-foreground* nil "Color of text in the bars.")
(defvar *bar-background* nil "Color of the bottom bar and the tab bar.")
(defvar *divider-color* nil
  "Color of the lines between panes. NIL for one between background and foreground.")
(defvar *palette* nil
  "The 256 colors that programs choose by number, as a vector. The first 16 are the
ANSI colors, in the order of *ANSI-COLORS*.")

(defvar *default-colors*
  '(:background "#ffffff" :foreground "#000000" :cursor "#000000"
    :selection "#000000" :selection-text "#ffffff"
    :black "#000000" :red "#cd0000" :green "#00cd00" :yellow "#cdcd00"
    :blue "#0000ee" :magenta "#cd00cd" :cyan "#00cdcd" :white "#e5e5e5"
    :bright-black "#7f7f7f" :bright-red "#ff0000" :bright-green "#00ff00"
    :bright-yellow "#ffff00" :bright-blue "#5c5cff" :bright-magenta "#ff00ff"
    :bright-cyan "#00ffff" :bright-white "#ffffff")
  "The colors a theme gets if it leaves them out. They're the ones xterm has if you
don't configure it.")

(cffi:defcfun ("ghostty_color_palette_default" %default-palette) :void
  (colors :pointer))

(defun default-palette ()
  "The 256 colors libghostty-vt starts with, as a vector. From 16 up they're the
same as xterm's: a cube of 216 colors, then 24 grays."
  (cffi:with-foreign-object (bytes :uint8 768)
    (%default-palette bytes)
    (coerce (loop for i below 768 by 3
                  collect (loop for j from i below (+ i 3)
                                collect (cffi:mem-aref bytes :uint8 j)))
            'simple-vector)))

(defparameter *ansi-colors*
  '(:black :red :green :yellow :blue :magenta :cyan :white
    :bright-black :bright-red :bright-green :bright-yellow
    :bright-blue :bright-magenta :bright-cyan :bright-white)
  "What a theme calls colors 0 to 15 of the palette.")

(defparameter *theme-keys*
  (append '(:background :foreground :bold :cursor :cursor-text :selection :selection-text
            :bar-background :bar-foreground :divider :palette)
          *ansi-colors*)
  "Everything a theme can set.")

(defun mix (color other amount)
  "A color AMOUNT (0 to 1) of the way from COLOR to OTHER."
  (mapcar (lambda (a b) (round (+ a (* amount (- b a))))) color other))

(defun parse-color (color)
  "COLOR as (r g b). It can be that already, or a string like \"#ff8800\"."
  (cond ((and (stringp color) (= 7 (length color)) (char= #\# (char color 0))
              (every (lambda (character) (digit-char-p character 16)) (subseq color 1)))
         (loop for i from 1 below 7 by 2
               collect (parse-integer color :start i :end (+ i 2) :radix 16)))
        ((and (listp color) (eql 3 (list-length color))
              (every (lambda (part) (typep part '(unsigned-byte 8))) color))
         color)
        (t (error "~S isn't a color. Write (255 136 0) or \"#ff8800\"" color))))

;;; ---------------------------------------------------------------------------
;;; Themes

(defvar *themes*
  `((:xterm ,@*default-colors*)
    ;; The light text on black that xterm's own settings file suggests.
    (:xterm-dark :background "#000000" :foreground "#e5e5e5" :cursor "#e5e5e5"
                 :selection "#e5e5e5" :selection-text "#000000"))
  "Each theme is a name followed by its colors. Add one with DEFINE-THEME.")

(defvar *theme* nil "The name of the current theme. Change it with USE-THEME.")

(defun theme-colors (name)
  "The colors of the theme called NAME, the way they were written."
  (rest (or (assoc name *themes*) (error "There's no theme called ~(~S~)" name))))

(defun parse-theme (colors)
  "COLORS with each one as (r g b). An error if something in it isn't right."
  (loop for (key value) on colors by #'cddr
        unless (member key *theme-keys*)
          do (error "~S isn't something a theme can set" key)
        collect key
        collect (cond ((null value) nil)
                      ((eq key :palette)
                       (loop for (number color) on value by #'cddr
                             unless (typep number '(integer 0 255))
                               do (error "~S isn't a color number from 0 to 255" number)
                             collect number collect (parse-color color)))
                      (t (parse-color value)))))

(defun define-theme (name &rest colors)
  "Add a theme, or replace the one called NAME. If it's the current one, it changes
at once. *THEME-KEYS* is what COLORS can set, and all of them are optional:

  (define-theme :mine
    :background \"#101418\" :foreground \"#d8dee4\" :cursor \"#ffb052\"
    :red \"#e06c75\" :bright-red \"#ff8a93\"
    :palette (208 \"#ff8800\" 236 \"#1c2228\"))      ; any of the 256, by number

The first of two values for a color counts, so this changes one color of a theme:

  (apply 'define-theme :my-other :red \"#ff5544\" (theme-colors :mine))"
  (parse-theme colors)
  (let ((theme (assoc name *themes*)))
    (if theme
        (setf *themes* (substitute (cons name colors) theme *themes*))
        (setf *themes* (append *themes* (list (cons name colors))))))
  (when (eq name *theme*) (use-theme name))
  name)

(defun use-theme (name)
  "Set the colors to the theme called NAME, one of *THEMES*. If there's no such theme,
say so and keep the colors, so the rest of init.lisp still loads."
  (cond ((assoc name *themes*)
         (set-colors (theme-colors name))
         (setf *theme* name)
         t)
        (t (message "There's no theme called ~(~S~). Define it before use-theme, or load ~
                     a plugin that does." name)
           nil)))

(defun set-colors (colors)
  "Draw in COLORS, written like a theme's. The ones left out are made from the others,
or are the default ones."
  (let* ((colors (parse-theme colors))
         (defaults (parse-theme *default-colors*))
         (background (or (getf colors :background) (getf defaults :background)))
         (foreground (or (getf colors :foreground) (getf defaults :foreground)))
         (cursor (or (getf colors :cursor) foreground))
         (palette (default-palette)))
    (loop for key in *ansi-colors*
          for number from 0
          do (setf (aref palette number) (or (getf colors key) (getf defaults key))))
    (loop for (number color) on (getf colors :palette) by #'cddr
          do (setf (aref palette number) color))
    (setf *background* background
          *foreground* foreground
          *bold-color* (getf colors :bold)
          *cursor-color* cursor
          *cursor-text-color* (getf colors :cursor-text)
          *selection-color* (or (getf colors :selection) (mix background cursor 0.35))
          *selection-text-color* (getf colors :selection-text)
          *bar-background* (or (getf colors :bar-background) (mix background foreground 0.15))
          *bar-foreground* (or (getf colors :bar-foreground) (mix background foreground 0.85))
          *divider-color* (getf colors :divider)
          *palette* palette)))

(defparameter *theme-variables*
  '(*foreground* *background* *bold-color* *cursor-color* *cursor-text-color*
    *selection-color* *selection-text-color* *bar-foreground* *bar-background*
    *divider-color* *palette*)
  "Everything SET-COLORS sets.")

(defun current-colors ()
  "The colors in use now, for RESTORE-COLORS."
  (mapcar #'symbol-value *theme-variables*))

(defun restore-colors (colors)
  "Go back to COLORS, from CURRENT-COLORS."
  (mapc #'set *theme-variables* colors))

(defcommand next-theme ()
  (:label "Next theme")
  "Switch to the next color theme.

It goes through *THEMES* in the order they were defined, and starts again after the last one.
The theme is for every window, until Seance quits. To keep one, put (use-theme NAME) in
init.lisp. SEARCH-THEMES finds one by name."
  (let* ((names (mapcar #'first *themes*))
         (next (or (second (member *theme* names)) (first names))))
    (when (use-theme next)
      (message "Theme: ~(~A~)" next))))

;; At the start only, so that loading this file again keeps the theme.
(unless *palette* (use-theme :xterm))
