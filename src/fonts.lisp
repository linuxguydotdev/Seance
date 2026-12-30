;;;; fonts.lisp — turning characters into pictures on the graphics card.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; Settings. Change any of them while Seance runs.

(defvar *font* nil
  "The font: a family, such as \"Menlo\", or a font file.

A family can have a style after it, such as \"Menlo Bold\". Of a file with several fonts, it's
the first one. If the font isn't there, the bottom bar says so and Seance uses another.
SEARCH-FONTS lists the families that are installed. Changes show at once:
  (setf *font* \"JetBrains Mono\" *font-size* 16)

Bold and italic text comes from the same family, unless *BOLD-FONT* and *ITALIC-FONT* say
otherwise.")

(defvar *bold-font* nil
  "The font for bold text, written like *FONT*, or NIL.

NIL is the bold style of *FONT*'s family. If you name one with a style, such as \"Menlo
Bold\", it's used as it is. For a family, *BOLD-WEIGHT* says how heavy it is.")

(defvar *italic-font* nil
  "The font for italic text, written like *FONT*, or NIL.

NIL is the italic style of *FONT*'s family. If you name one with a style, it's used as it
is. Text that's bold too comes from the same family as this, with the weight of bold text.")

(defvar *font-weight* nil
  "How heavy normal text is: a number from 100 to 900, one of *WEIGHT-NAMES*, or NIL.

A family that doesn't have the weight uses its closest one. NIL is regular, or the style
that *FONT* names. A font file only has other weights if it's installed as well.")

(defvar *bold-weight* nil
  "How heavy bold text is, like *FONT-WEIGHT*. NIL is the same as :BOLD.

A family that doesn't have the weight uses its closest one. Try :SEMI-BOLD if bold text is
too much.")

(defvar *italic-weight* nil
  "How heavy italic text is, like *FONT-WEIGHT*. NIL is the same as normal text.

Italic text that's also bold has the weight of bold text instead.")

(defvar *fallback-fonts* '()
  "Where to look for characters that the main font doesn't have: a list of families and files.

They're tried in order, and the first one that has the character is used. If none has,
nothing is drawn. FIND-FONTS sets it at startup to fonts that this system has. To add one in
init.lisp:
  (push \"Symbols Nerd Font Mono\" *fallback-fonts*)")

(defun find-fonts ()
  "Set *FONT* and *FALLBACK-FONTS* to fonts that are on this computer.

It runs at startup, before init.lisp, which can change them. DEFAULT-FONT and
DEFAULT-FALLBACK-FONTS choose the fonts, in a way that's different on each system. The bold
and italic fonts are left to *FONT*'s family."
  (setf *font* (default-font)
        *bold-font* nil
        *italic-font* nil
        *fallback-fonts* (default-fallback-fonts)))

(defvar *font-size* 20
  "The height of a line of text, in points.

It's from the top of the tallest letter to the bottom of the lowest one, so the letters
themselves are smaller. Changing it shows at once, in every window, and each terminal gets
as many lines as fit. BIGGER-TEXT and SMALLER-TEXT change it by 2.")

;;; ---------------------------------------------------------------------------
;;; Glyphs. Characters are rasterized the first time they're drawn and kept in
;;; one big texture, so a frame is one texture and a pile of rectangles.

(defconstant +atlas-size+ 2048
  "How many pixels wide and tall *ATLAS* is, the picture that has all the characters.

It has room for a few thousand characters. When it's full, they're all forgotten, and the
ones on screen are made again.")

(define-window-variable *atlas* nil
  "The big picture on the graphics card that has every character drawn so far, or NIL.

Each window has its own. RASTERIZE adds a character the first time it's needed, and QUAD
draws a part of it. The corner at the top left is white, for plain rectangles.")

(define-window-variable *atlas-x* 0
  "Where the next character goes in *ATLAS*, in pixels from the left.

Characters are put in rows. STORE-GLYPH moves this along, and starts a new row when one is
full.")

(define-window-variable *atlas-y* 0
  "The top of the row that's being filled in *ATLAS*, in pixels.

See *ATLAS-X*, which is the place in the row.")

(define-window-variable *atlas-row-height* 0
  "The height of the tallest character so far in the current row of *ATLAS*, in pixels.

It says where the next row starts.")

(define-window-variable *glyphs* (make-hash-table :test 'equal) 
  "Every character that's in *ATLAS*, as a table from (character . style) to a GLYPH.

The style is a number from FONT-STYLE. A character that no font has is in it as :NONE, so
that it isn't looked for again. FIND-GLYPH reads and fills it, and CLEAR-ATLAS empties it.")

(define-window-variable *open-fonts* (make-hash-table)
  "The fonts that are open at the current size, as a table from FONT-FACE to OPEN-FONT.

OPEN-FONT adds to it, and CLOSE-FONTS empties it. Each window has its own, since its screen
can need another size in pixels.")

(define-window-variable *faces* nil
  "The fonts for each FONT-STYLE, as a vector with a list of FONT-FACEs for each, or NIL.

The first of a list is the one to use, and the others are the fallbacks, for characters it
doesn't have. OPEN-FONTS makes it from the settings.")

(define-window-variable *loaded-font* nil
  "The settings that the characters in *ATLAS* were made with, or NIL.

UPDATE-FONT compares it with what the settings are now. Set it to NIL to have every
character made again.")

(define-window-variable *cell-width* 10
  "How wide a character of the terminal is, in points.

It's the width of an M in *FONT*, in whole pixels. UPDATE-FONT works it out. COLUMN-X turns
a column into a place in the window.")

(define-window-variable *cell-height* 20
  "How tall a line of the terminal is, in points.

It's *FONT-SIZE*, in whole pixels. UPDATE-FONT works it out. ROW-Y turns a row into a place
in the window.")

(defstruct glyph
  "Where a character is in *ATLAS*, and where it goes in its cell.

All its numbers are in pixels. FIND-GLYPH returns one for a character, and STORE-GLYPH makes
it."
  (x 0 :type fixnum) (y 0 :type fixnum)
  (width 0 :type fixnum) (height 0 :type fixnum)
  (left 0 :type fixnum) (top 0 :type fixnum))

(document-slots glyph
  x "Where it is in the atlas, in pixels from the left."
  y "Where it is in the atlas, in pixels from the top."
  width "How many pixels wide it is. 0 if there's nothing to draw."
  height "How many pixels tall it is."
  left "How many pixels right of the cell's left edge it's drawn."
  top "How many pixels below the cell's top edge it's drawn.")

(defstruct open-font
  "A font that's open at the current size.

The function of the same name opens one, and *OPEN-FONTS* keeps it. The numbers in it are in
pixels."
  pointer
  (ascent 0)
  (advance 0))

(document-slots open-font
  pointer "SDL_ttf's pointer to the font, for functions in the package SDL."
  ascent "Pixels from the top of a line to the baseline, which letters stand on."
  advance "Pixels from the start of an M to the start of the next one.")

(defun open-font-file (file number size)
  "Open the font at NUMBER in FILE at SIZE, and return SDL_ttf's pointer to it.

A file can hold several fonts, and 0 is the first. If it can't be opened, the result is a
null pointer, and not an error. Whoever calls this has to close the font again."
  (let ((properties (sdl:create-properties)))
    (unwind-protect
         (progn
           (sdl:set-string-property properties "SDL_ttf.font.create.filename" file)
           (sdl:set-number-property properties "SDL_ttf.font.create.face" number)
           (sdl:set-float-property properties "SDL_ttf.font.create.size" size)
           (sdl:ttf-open-font-with-properties properties))
      (sdl:destroy-properties properties))))

(defun face-number (face)
  "Which of the fonts in its file FACE is, as a number that OPEN-FONT-FILE takes.

macOS doesn't say, so for a face that doesn't know, this looks for its name in the file and
remembers the answer. The styles of a variable font count too: number 2 of the first font is
2 * 65536. If it can't be found, it's 0."
  (or (font-face-number face)
      (setf (font-face-number face) (or (find-face-number face) 0))))

(defun find-face-number (face)
  "Look through FACE's file for the font with its name and style, and return its number.

If no font has both, it's the first one with the right style, or NIL if there's none. This
opens every font in the file, so FACE-NUMBER only calls it once for each face."
  (let ((fonts 1) (same-style nil))
    (loop for font from 0
          while (< font fonts)
          do (loop for style from 0
                   for number = (+ font (ash style 16))
                   for pointer = (open-font-file (font-face-file face) number 10.0)
                   until (cffi:null-pointer-p pointer)
                   do (setf fonts (sdl:ttf-get-num-font-faces pointer))
                      (let ((family (sdl:ttf-get-font-family-name pointer))
                            (its-style (sdl:ttf-get-font-style-name pointer)))
                        (sdl:ttf-close-font pointer)
                        (when (equal its-style (font-face-style face))
                          (if (equal family (font-face-family face))
                              (return-from find-face-number number)
                              (setf same-style (or same-style number)))))))
    same-style))

(defun open-font (face)
  "The OPEN-FONT for FACE at the current size.

It's opened the first time, and kept in *OPEN-FONTS*. *FONT-SIZE* is the height from the
highest letter to the lowest, so this measures the font first to find the size that gives
that. It's an error if the file can't be opened."
  (or (gethash face *open-fonts*)
      (let* ((pixels (round (* *font-size* *scale*)))
             (font (sdl-check (open-font-file (font-face-file face)
                                              (face-number face) 1000.0)))
             ;; SDL_ttf wants the size of the font's design square. *FONT-SIZE* is from
             ;; the highest letter to the lowest, so measure those in a big size first.
             (ascent (sdl:ttf-get-font-ascent font))
             (size (/ (float pixels) (- ascent (sdl:ttf-get-font-descent font))))
             ;; In a small size this would be rounded up, and leave gaps between letters.
             (advance (if (sdl:ttf-font-has-glyph font (char-code #\M))
                          (nth-value 2 (glyph-measures font #\M))
                          0)))         ; a font of symbols
        (sdl:ttf-set-font-hinting font sdl:+hinting-none+)
        (sdl-check (sdl:ttf-set-font-size font (* 1000.0 size)))
        (setf (gethash face *open-fonts*)
              (make-open-font :pointer font :ascent (floor (* size ascent))
                              :advance (floor (* size advance)))))))

(defun close-fonts ()
  "Close every font in *OPEN-FONTS* of the current window.

CLEAR-ATLAS and DESTROY-WINDOW call this. OPEN-FONT opens a font again when it's needed."
  (loop for font being the hash-values of *open-fonts*
        do (sdl:ttf-close-font (open-font-pointer font)))
  (clrhash *open-fonts*))

(defun clear-atlas ()
  "Forget every character that was drawn, close the fonts, and start with an empty *ATLAS*.

It also puts the white block in the corner that DRAW-RECTANGLE uses. UPDATE-FONT calls this
when a setting changed. To have it done yourself, set *LOADED-FONT* to NIL."
  (clrhash *glyphs*)
  (close-fonts)
  (when *atlas* (free-texture *atlas*))
  (setf *atlas* (make-texture +atlas-size+ +atlas-size+))
  ;; A white block in the corner lets plain rectangles share the texture.
  (cffi:with-foreign-object (white :uint32 16)
    (dotimes (i 16) (setf (cffi:mem-aref white :uint32 i) #xffffffff))
    (update-texture *atlas* 0 0 4 4 white 16))
  (setf *atlas-x* 6 *atlas-y* 0 *atlas-row-height* 6))

(defun glyph-measures (font character)
  "Where CHARACTER goes on a line, in FONT, SDL_ttf's pointer to a font, as three values.

They're in pixels: from its start to its left edge, from the baseline up to its top edge,
and from its start to where the next character starts."
  (cffi:with-foreign-objects ((left :int) (right :int) (bottom :int) (top :int) (advance :int))
    (sdl-check (sdl:ttf-get-glyph-metrics font (char-code character)
                                          left right bottom top advance))
    (values (cffi:mem-ref left :int) (cffi:mem-ref top :int) (cffi:mem-ref advance :int))))

(defun rasterize (character face)
  "Draw CHARACTER from the font FACE into *ATLAS*, and return its GLYPH.

It's NIL if the font doesn't have the character. One without a shape, such as a space, gets
a GLYPH that's 0 pixels wide. FIND-GLYPH calls this once for each character."
  (let ((font (open-font face)))
    (when (sdl:ttf-font-has-glyph (open-font-pointer font) (char-code character))
      (multiple-value-bind (left top) (glyph-measures (open-font-pointer font) character)
        (let ((image (sdl:ttf-get-glyph-image (open-font-pointer font) (char-code character)
                                              (cffi:null-pointer))))
          (if (cffi:null-pointer-p image) ; a space, for instance
              (store-glyph image left 0)
              (let ((pixels (sdl:convert-surface image sdl:+pixels-rgba+)))
                (unwind-protect
                     (store-glyph (sdl-check pixels) left (- (open-font-ascent font) top))
                  (sdl:destroy-surface pixels)
                  (sdl:destroy-surface image)))))))))

(defun store-glyph (image left top)
  "Put IMAGE into the next free place in *ATLAS*, and return a GLYPH for it.

IMAGE is a surface of SDL's, or a null pointer for a character without a shape. LEFT and TOP
are where it goes in a cell, in pixels. If the atlas is full, everything in it is made again
at the next frame, and this character is blank until then."
  (let ((width 0) (height 0))
    (unless (cffi:null-pointer-p image)
      (setf width (sdl:surface-width image) height (sdl:surface-height image)))
    (when (> (+ *atlas-x* width 1) +atlas-size+)
      (setf *atlas-x* 0)
      (incf *atlas-y* (1+ *atlas-row-height*))
      (setf *atlas-row-height* 0))
    (when (> (+ *atlas-y* height 1) +atlas-size+)
      ;; Full. Start over on the next frame; this glyph is blank until then.
      (setf *loaded-font* nil width 0 height 0))
    (when (plusp (* width height))
      (update-texture *atlas* *atlas-x* *atlas-y* width height
                      (sdl:surface-pixels image) (sdl:surface-pitch image)))
    (prog1 (make-glyph :x *atlas-x* :y *atlas-y* :width width :height height
                       :left left :top top)
      (incf *atlas-x* (1+ width))
      (setf *atlas-row-height* (max *atlas-row-height* height)))))

(defun font-style (bold italic)
  "The number for text that's BOLD, ITALIC, both or neither: 0 to 3.

It's the place in *FACES* of the fonts for that text, and part of the key in *GLYPHS*."
  (+ (if bold 1 0) (if italic 2 0)))

(defun find-glyph (character &optional bold italic)
  "The GLYPH for CHARACTER, in BOLD or ITALIC if those are true, or NIL if no font has it.

The first time, it's drawn into *ATLAS* from the first font in *FACES* that has it. An error
in a font is reported, and the next one is tried. DRAW-CHARACTER calls this."
  (let* ((style (font-style bold italic))
         (key (cons character style)))
    (declare (dynamic-extent key))
    (let ((glyph (or (gethash key *glyphs*)
                     (setf (gethash (cons character style) *glyphs*)
                           (or (loop for face in (aref *faces* style)
                                     thereis (reporting-errors ("Font")
                                               (rasterize character face)))
                               :none)))))
      (if (eq glyph :none) nil glyph))))

(defun opened (face)
  "Return FACE, after checking that its font opens.

It's an error if it doesn't. OPEN-FONTS uses it to find that out while there's still another
font to choose."
  (open-font face)
  face)

(defun choose-face (name weight usual-weight &key italic (main *font*))
  "The FONT-FACE for a pair of settings, such as *BOLD-FONT* and *BOLD-WEIGHT*.

NAME is a font, or NIL for the family of MAIN. WEIGHT is how heavy it should be, or NIL for
USUAL-WEIGHT, which is a number. If NAME says which style it wants, it gets exactly that,
unless WEIGHT is set. ITALIC is true for the italic style.

It's an error if there's no such font, or if it doesn't open."
  (multiple-value-bind (face styled) (named-face (or name main))
    (opened (if (and name styled (null weight))
                face
                (sibling-face face :weight (if weight (weight-number weight) usual-weight)
                                   :italic italic)))))

(defun open-fonts ()
  "Set *FACES* to the fonts that the settings ask for, one list for each FONT-STYLE.

If one isn't there, the bottom bar says so and something else takes its place: DEFAULT-FONT
for *FONT*, and the normal font for the others. A fallback that isn't there is left out.
UPDATE-FONT calls this."
  (flet ((choose (&rest arguments)
           (reporting-errors ("Font") (apply 'choose-face arguments))))
    (let* ((main (if (choose *font* nil 400) *font* (default-font)))
           (normal (or (choose main *font-weight* 400) (opened (named-face main))))
           (bold (or (choose *bold-font* *bold-weight* 700 :main main) normal))
           (italic (or (choose *italic-font* *italic-weight* (font-face-weight normal)
                               :main main :italic t)
                       normal))
           (bold-italic (or (reporting-errors ("Font")
                              (opened (sibling-face italic :italic t
                                                           :weight (font-face-weight bold))))
                            bold))
           (fallbacks (loop for name in *fallback-fonts*
                            for face = (choose name nil 400)
                            when face collect face)))
      (setf *faces* (map 'vector (lambda (face) (cons face fallbacks))
                         (list normal bold italic bold-italic))))))

(defun update-font ()
  "Load the fonts again if a setting has changed, and return whether it had.

A window that moved to a screen with another resolution also needs that. It sets
*CELL-WIDTH* and *CELL-HEIGHT*. The frame loop calls this for each window on every frame, so
setting *FONT* or *FONT-SIZE* is all it takes to change them."
  (let ((settings (list *font* *bold-font* *italic-font* *fallback-fonts* *font-weight*
                        *bold-weight* *italic-weight* *font-size* *scale*)))
    (unless (equal settings *loaded-font*)
      (setf *loaded-font* settings)
      (clear-atlas)
      (open-fonts)
      (setf *cell-width* (/ (open-font-advance (open-font (first (aref *faces* 0)))) *scale*)
            *cell-height* (/ (round (* *font-size* *scale*)) *scale*))
      t)))
