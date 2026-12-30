;;;; theme.lisp — colors and themes. A color is a list (r g b), each from 0 to 255.
;;;; A theme can also write one as "#rrggbb".
;;;;
;;;; USE-THEME copies a theme's colors into the variables below, and everything is
;;;; drawn from those. So setting one, or an element of *PALETTE*, shows at once.

(in-package :seance)

(defvar *foreground* nil
  "The color of text that has none of its own, as (r g b) with numbers from 0 to 255.

A theme sets it, with USE-THEME. A program can choose another for its own terminal, and
while that pane is drawn, this has the program's color. Setting it shows at once.")

(defvar *background* nil
  "The color of the window behind the text, as (r g b).

A theme sets it, with USE-THEME. A program can choose another for its own terminal, and
while that pane is drawn, this has the program's color.")

(defvar *bold-color* nil
  "The color of bold text that has none of its own, as (r g b), or NIL.

NIL gives it the same color as other text, *FOREGROUND*. In a theme it's :BOLD.")

(defvar *cursor-color* nil
  "The color of the cursor, as (r g b).

Headings in help and the cursor in a prompt have it too. A theme that doesn't set :CURSOR
has it the same as the text. A program can choose another for its own terminal.")

(defvar *cursor-text-color* nil
  "The color of the character under the cursor, as (r g b), or NIL.

NIL gives it the color of the window, *BACKGROUND*. It only counts for the solid cursor of
the pane you're typing in. In a theme it's :CURSOR-TEXT.")

(defvar *selection-color* nil
  "The color behind selected text, and behind the chosen line in a list, as (r g b).

If a theme doesn't set :SELECTION, it's a mix of the background and the cursor's color.")

(defvar *selection-text-color* nil
  "The color of selected text and of the chosen line in a list, as (r g b), or NIL.

NIL leaves each selected character the color it has. In a theme it's :SELECTION-TEXT.")

(defvar *bar-foreground* nil
  "The color of text in the bottom bar and the tab bar, as (r g b).

If a theme doesn't set :BAR-FOREGROUND, it's a little closer to the background than other
text.")

(defvar *bar-background* nil
  "The color of the bottom bar and the tab bar, as (r g b).

If a theme doesn't set :BAR-BACKGROUND, it's a little closer to the text than the background
is. The tab you're in has the color of the window instead.")

(defvar *divider-color* nil
  "The color of the lines between panes, as (r g b), or NIL.

NIL makes one between *BACKGROUND* and *FOREGROUND*. In a theme it's :DIVIDER.
*DIVIDER-WIDTH* is how wide they are.")

(defvar *palette* nil
  "The 256 colors that programs choose by number, as a vector of (r g b).

The first 16 are the ANSI colors, in the order of *ANSI-COLORS*. A theme sets those, and can
set any other with :PALETTE. The rest are xterm's, from DEFAULT-PALETTE. Setting an element
shows at once:
  (setf (aref *palette* 1) '(224 108 117))")

(defvar *default-colors*
  '(:background "#ffffff" :foreground "#000000" :cursor "#000000"
    :selection "#000000" :selection-text "#ffffff"
    :black "#000000" :red "#cd0000" :green "#00cd00" :yellow "#cdcd00"
    :blue "#0000ee" :magenta "#cd00cd" :cyan "#00cdcd" :white "#e5e5e5"
    :bright-black "#7f7f7f" :bright-red "#ff0000" :bright-green "#00ff00"
    :bright-yellow "#ffff00" :bright-blue "#5c5cff" :bright-magenta "#ff00ff"
    :bright-cyan "#00ffff" :bright-white "#ffffff")
  "The colors that a theme gets if it leaves them out, written like a theme's.

They're the ones that xterm has if you don't configure it. The bars, the divider and a few
others aren't here, because SET-COLORS makes them from the theme's own colors.")

(cffi:defcfun ("ghostty_color_palette_default" %default-palette) :void
  "Write libghostty-vt's 256 colors to COLORS, a pointer to room for 768 bytes.

Each color is a byte for red, one for green and one for blue. DEFAULT-PALETTE returns them as
a Lisp vector, and is the one to use."
  (colors :pointer))

(defun default-palette ()
  "The 256 colors that libghostty-vt starts with, as a fresh vector of (r g b).

From number 16 up they're the same as xterm's: a cube of 216 colors, and then 24 grays.
SET-COLORS puts the theme's colors over the first 16."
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
  "What a theme calls the colors 0 to 15 of *PALETTE*, in that order.

These are the colors that most programs use. The first eight are the normal ones, and the
others are their bright versions.")

(defparameter *theme-keys*
  (append '(:background :foreground :bold :cursor :cursor-text :selection :selection-text
            :bar-background :bar-foreground :divider :palette)
          *ansi-colors*)
  "Everything that a theme can set, as a list of keywords.

DEFINE-THEME takes these, and it's an error to give it another. *ANSI-COLORS* are part of
it. All take one color, except :PALETTE, which takes numbers and colors in turn.")

(defun mix (color other amount)
  "A color that's part of the way from COLOR to OTHER, both as (r g b).

AMOUNT says how far: 0 is COLOR, 1 is OTHER, and 0.5 is in the middle. Use it for something
that has to fit with any theme, such as (mix *background* *foreground* 0.2) for a quiet
line."
  (mapcar (lambda (a b) (round (+ a (* amount (- b a))))) color other))

(defun parse-color (color)
  "COLOR as (r g b), with numbers from 0 to 255.

COLOR can be that already, or a string such as \"#ff8800\". It's an error if it's anything
else, with a message that says how to write one."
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
  "Every theme, in the order they were defined, as a list of (name . colors).

DEFINE-THEME adds to it. The colors are how they were written, a keyword and a color in
turn. NEXT-THEME and SEARCH-THEMES go through this list.")

(defvar *theme* nil
  "The name of the current theme, such as :XTERM.

Change it with USE-THEME, because setting this doesn't change any color.")

(defun theme-colors (name)
  "The colors of the theme called NAME, the way they were written in DEFINE-THEME.

It's a list with a keyword and a color in turn, so it can go at the end of another
DEFINE-THEME, to make a theme that only differs in a few colors. It's an error if there's no
such theme."
  (rest (or (assoc name *themes*) (error "There's no theme called ~(~S~)" name))))

(defun parse-theme (colors)
  "COLORS, written like a theme's, with each color as (r g b).

It's an error if a key isn't one of *THEME-KEYS*, or if something isn't a color.
DEFINE-THEME calls this to check a theme when it's defined, not only when you use it."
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
  "Add a theme, or replace the one called NAME, and return NAME.

*THEME-KEYS* is what COLORS can set, and all of them are optional:

  (define-theme :mine
    :background \"#101418\" :foreground \"#d8dee4\" :cursor \"#ffb052\"
    :red \"#e06c75\" :bright-red \"#ff8a93\"
    :palette (208 \"#ff8800\" 236 \"#1c2228\"))      ; any of the 256, by number

The first of two values for a color counts, so this changes one color of a theme:

  (apply 'define-theme :my-other :red \"#ff5544\" (theme-colors :mine))

If NAME is the current theme, the colors change at once. If not, USE-THEME switches to it.
It's an error if a color isn't one."
  (parse-theme colors)
  (let ((theme (assoc name *themes*)))
    (if theme
        (setf *themes* (substitute (cons name colors) theme *themes*))
        (setf *themes* (append *themes* (list (cons name colors))))))
  (when (eq name *theme*) (use-theme name))
  name)

(defun use-theme (name)
  "Switch to the theme called NAME, one of *THEMES*, in every window.

  (use-theme :xterm-dark)

Returns true if it worked. If there's no such theme, it says so, keeps the colors there are
and returns NIL, so the rest of init.lisp still loads. A theme has to be defined first, with
DEFINE-THEME or by a plugin."
  (cond ((assoc name *themes*)
         (set-colors (theme-colors name))
         (setf *theme* name)
         t)
        (t (message "There's no theme called ~(~S~). Define it before use-theme, or load ~
                     a plugin that does." name)
           nil)))

(defun set-colors (colors)
  "Draw in COLORS from now on, written like a theme's.

The ones that are left out are made from the others, or are the ones in *DEFAULT-COLORS*. It
sets all of *THEME-VARIABLES*, but not *THEME*. SEARCH-THEMES uses it to show a theme before
you've chosen it. It's an error if something in COLORS isn't right, and then nothing
changes."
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
  "The names of the variables that SET-COLORS sets, for CURRENT-COLORS and RESTORE-COLORS.

Each holds what's drawn with now, whichever theme it came from.")

(defun current-colors ()
  "The colors in use now, as a list, for RESTORE-COLORS to go back to.

They're the values of *THEME-VARIABLES*, in that order. Colors that you set yourself after
choosing a theme are in it as well."
  (mapcar #'symbol-value *theme-variables*))

(defun restore-colors (colors)
  "Go back to COLORS, a list from CURRENT-COLORS.

SEARCH-THEMES does this if you leave it with Escape. *THEME* isn't changed."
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
