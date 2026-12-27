;;;; theme.lisp — colors and themes. A color is a list (r g b), each from 0 to 255.
;;;; A theme can also write one as "#rrggbb".
;;;;
;;;; USE-THEME copies a theme's colors into the variables below, and everything is
;;;; drawn from those. So setting one, or an element of *PALETTE*, shows at once.

(in-package :seance)

(defvar *foreground* '(230 230 230) "Color of text that has none of its own.")
(defvar *background* '(18 18 24) "Color of the window.")
(defvar *bold-color* nil
  "Color of bold text that has none of its own. NIL for the same as other text.")
(defvar *cursor-color* '(255 176 82) "Color of the cursor, and of headings in help.")
(defvar *cursor-text-color* nil
  "Color of the character under the cursor. NIL for the window's color.")
(defvar *selection-color* '(70 90 140) "Color behind selected text and the chosen line.")
(defvar *selection-text-color* nil
  "Color of selected text. NIL to leave each character its own.")
(defvar *bar-foreground* '(200 200 210) "Color of text in the bars.")
(defvar *bar-background* '(44 44 58) "Color of the bottom bar and the tab bar.")
(defvar *divider-color* nil
  "Color of the lines between panes. NIL for one between background and foreground.")

(cffi:defcfun ("ghostty_color_palette_default" %default-palette) :void
  (colors :pointer))

(defun default-palette ()
  "The 256 colors libghostty-vt starts with, as a vector. From 16 up they're the
same in most terminals: a cube of 216 colors, then 24 grays."
  (cffi:with-foreign-object (bytes :uint8 768)
    (%default-palette bytes)
    (coerce (loop for i below 768 by 3
                  collect (loop for j from i below (+ i 3)
                                collect (cffi:mem-aref bytes :uint8 j)))
            'simple-vector)))

(defvar *palette* (default-palette)
  "The 256 colors that programs choose by number. The first 16 are the ANSI colors,
in the order of *ANSI-COLORS*.")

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
  '((:night
     :background "#121218" :foreground "#e6e6e6" :cursor "#ffb052"
     :black "#2a2a38" :red "#f2777a" :green "#9ccc7a" :yellow "#ffcc66"
     :blue "#7aa2f7" :magenta "#c792ea" :cyan "#6fd0d8" :white "#c8c8d2"
     :bright-black "#6b6b80" :bright-red "#ff9a9c" :bright-green "#b8e49a"
     :bright-yellow "#ffdf94" :bright-blue "#a3c0ff" :bright-magenta "#dfb6ff"
     :bright-cyan "#9ae6ec" :bright-white "#ffffff")
    (:paper                             ; light, so its whites are dark enough to read
     :background "#faf6ec" :foreground "#322e2a" :cursor "#c85028"
     :black "#322e2a" :red "#b3261e" :green "#4a7018" :yellow "#8a5a00"
     :blue "#1f5fa8" :magenta "#8a3a8f" :cyan "#0f6e6e" :white "#756c5f"
     :bright-black "#8a8072" :bright-red "#c8382c" :bright-green "#527a1a"
     :bright-yellow "#946200" :bright-blue "#2b6dbc" :bright-magenta "#a24aa8"
     :bright-cyan "#127a79" :bright-white "#8a8072")
    (:forest
     :background "#101e18" :foreground "#cde0c8" :cursor "#96dc6e"
     :black "#1f3329" :red "#e67e73" :green "#8fcf6a" :yellow "#dcc06a"
     :blue "#7fb4d6" :magenta "#c99ad0" :cyan "#74c9b0" :white "#b9ceb5"
     :bright-black "#64806f" :bright-red "#ffa195" :bright-green "#b4e88f"
     :bright-yellow "#f3dc92" :bright-blue "#a5d0ee" :bright-magenta "#e3bbe8"
     :bright-cyan "#9ee3cd" :bright-white "#f0faec")
    (:plum
     :background "#24142c" :foreground "#eedcf0" :cursor "#ff78be"
     :black "#3b2546" :red "#ff7a90" :green "#a3d98a" :yellow "#f5c97a"
     :blue "#8fb0ff" :magenta "#e08cf0" :cyan "#7fd6dc" :white "#d6c2da"
     :bright-black "#8a6c96" :bright-red "#ffa3b1" :bright-green "#c3eeac"
     :bright-yellow "#ffe0a3" :bright-blue "#b5cbff" :bright-magenta "#f2b5fc"
     :bright-cyan "#a9ebef" :bright-white "#fff5ff"))
  "Each theme is a name followed by its colors. Add one with DEFINE-THEME.")

(defvar *theme* :night "The name of the current theme. Change it with USE-THEME.")

(defun theme-colors (name)
  "The colors of the theme called NAME, the way they were written."
  (rest (or (assoc name *themes*) (error "No theme named ~S" name))))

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

  (apply 'define-theme :my-forest :red \"#ff5544\" (theme-colors :forest))"
  (parse-theme colors)
  (let ((theme (assoc name *themes*)))
    (if theme
        (setf *themes* (substitute (cons name colors) theme *themes*))
        (setf *themes* (append *themes* (list (cons name colors))))))
  (when (eq name *theme*) (use-theme name))
  name)

(defun use-theme (name)
  "Set the colors to the theme called NAME, one of *THEMES*. The ones it leaves out
are made from its others, or are what terminals normally have."
  (let* ((colors (parse-theme (theme-colors name)))
         (background (or (getf colors :background) '(18 18 24)))
         (foreground (or (getf colors :foreground) '(230 230 230)))
         (cursor (or (getf colors :cursor) foreground))
         (palette (default-palette)))
    (loop for key in *ansi-colors*
          for number from 0
          when (getf colors key)
            do (setf (aref palette number) (getf colors key)))
    (loop for (number color) on (getf colors :palette) by #'cddr
          do (setf (aref palette number) color))
    (setf *theme* name
          *background* background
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

(defcommand next-theme ()
  "Switch to the next color theme."
  (let* ((names (mapcar #'first *themes*))
         (next (or (second (member *theme* names)) (first names))))
    (use-theme next)
    (message "Theme: ~(~A~)" next)))
