;;;; fonts.lisp — turning characters into pictures on the graphics card.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; Settings. Change any of them while Seance runs.

(defvar *font* nil
  "The font: a family, such as \"Menlo\", or a font file. A family can have a style after it,
such as \"Menlo Bold\". Of a file with several fonts, it's the first one. SEARCH-FONTS, from
M-x, lists the families that are installed.")

(defvar *bold-font* nil
  "The font for bold text, like *FONT*. NIL is the bold style of *FONT*'s family.")

(defvar *italic-font* nil
  "The font for italic text, like *FONT*. NIL is the italic style of *FONT*'s family.")

(defvar *font-weight* nil
  "How heavy normal text is: a number from 100 to 900, or a name, such as :LIGHT, :REGULAR or
:MEDIUM. A family that doesn't have it uses its closest one. NIL is regular, or the style that
*FONT* names. A font file only has other weights if it's installed.")

(defvar *bold-weight* nil "How heavy bold text is, like *FONT-WEIGHT*. NIL is :BOLD.")

(defvar *italic-weight* nil
  "How heavy italic text is, like *FONT-WEIGHT*. NIL is the same as normal text. Text that's
also bold has *BOLD-WEIGHT*.")

(defvar *fallback-fonts* '()
  "Where to look for characters the main font doesn't have: a list of families and files.")

(defun find-fonts ()
  "Pick fonts that are installed. init.lisp can change them afterwards."
  (setf *font* (default-font)
        *bold-font* nil
        *italic-font* nil
        *fallback-fonts* (default-fallback-fonts)))

(defvar *font-size* 20 "Height of a line of text, in points.")

;;; ---------------------------------------------------------------------------
;;; Glyphs. Characters are rasterized the first time they're drawn and kept in
;;; one big texture, so a frame is one texture and a pile of rectangles.

(defconstant +atlas-size+ 2048)

(define-window-variable *atlas* nil "The big texture.")
(define-window-variable *atlas-x* 0 "Where the next glyph goes in it.")
(define-window-variable *atlas-y* 0 "The top of the row it's in.")
(define-window-variable *atlas-row-height* 0 "The tallest glyph in that row.")
(define-window-variable *glyphs* (make-hash-table :test 'equal) 
  "(character . style) to GLYPH or :NONE. STYLE is a FONT-STYLE.")
(define-window-variable *open-fonts* (make-hash-table) "FONT-FACE to an OPEN-FONT.")
(define-window-variable *faces* nil
  "For each FONT-STYLE, a list of FONT-FACEs: the one to use, and then the fallbacks.")
(define-window-variable *loaded-font* nil "The settings the glyphs were made with.")
(define-window-variable *cell-width* 10 "In points.")
(define-window-variable *cell-height* 20 "In points.")

(defstruct glyph
  (x 0 :type fixnum) (y 0 :type fixnum)             ; place in the atlas
  (width 0 :type fixnum) (height 0 :type fixnum)
  (left 0 :type fixnum) (top 0 :type fixnum))       ; offset inside the cell

(defstruct open-font
  pointer                               ; SDL_ttf's, for sdl:ttf- functions
  (ascent 0)                            ; pixels from the top of a line to the baseline
  (advance 0))                          ; pixels from one M to the next

(defun open-font-file (file number size)
  "SDL_ttf's pointer to the font that's at NUMBER in FILE. It's a null pointer if that fails."
  (let ((properties (sdl:create-properties)))
    (unwind-protect
         (progn
           (sdl:set-string-property properties "SDL_ttf.font.create.filename" file)
           (sdl:set-number-property properties "SDL_ttf.font.create.face" number)
           (sdl:set-float-property properties "SDL_ttf.font.create.size" size)
           (sdl:ttf-open-font-with-properties properties))
      (sdl:destroy-properties properties))))

(defun face-number (face)
  "Where in its file FACE is. macOS doesn't say, so this may have to look for its name. The
styles of a variable font count too: number 2 of the first font is 2 * 65536."
  (or (font-face-number face)
      (setf (font-face-number face) (or (find-face-number face) 0))))

(defun find-face-number (face)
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
  "The font FACE at the current size, opened once."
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
  (loop for font being the hash-values of *open-fonts*
        do (sdl:ttf-close-font (open-font-pointer font)))
  (clrhash *open-fonts*))

(defun clear-atlas ()
  "Forget every glyph."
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
  "For CHARACTER in SDL_ttf's FONT, pixels from its start to its left edge, from the baseline
to its top edge, and from its start to the next character."
  (cffi:with-foreign-objects ((left :int) (right :int) (bottom :int) (top :int) (advance :int))
    (sdl-check (sdl:ttf-get-glyph-metrics font (char-code character)
                                          left right bottom top advance))
    (values (cffi:mem-ref left :int) (cffi:mem-ref top :int) (cffi:mem-ref advance :int))))

(defun rasterize (character face)
  "Draw CHARACTER from the font FACE into the atlas. NIL if the font lacks it."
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
  "Put IMAGE, an SDL surface or a null pointer, into the atlas."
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
  "The place in *FACES* of text that's BOLD, ITALIC, both or neither."
  (+ (if bold 1 0) (if italic 2 0)))

(defun find-glyph (character &optional bold italic)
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
  "FACE, after checking that it opens."
  (open-font face)
  face)

(defun choose-face (name weight usual-weight &key italic (main *font*))
  "The FONT-FACE for the settings NAME and WEIGHT. If they're NIL, it's the one of MAIN's
family that has USUAL-WEIGHT. A name that says which style it wants gets that, unless WEIGHT is set."
  (multiple-value-bind (face styled) (named-face (or name main))
    (opened (if (and name styled (null weight))
                face
                (sibling-face face :weight (if weight (weight-number weight) usual-weight)
                                   :italic italic)))))

(defun open-fonts ()
  "Look up the fonts in the settings and open them, for each FONT-STYLE. Something else takes
the place of one that isn't there, after saying so."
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
  "Load the font again if a setting changed or the window moved to another screen. True if it
did."
  (let ((settings (list *font* *bold-font* *italic-font* *fallback-fonts* *font-weight*
                        *bold-weight* *italic-weight* *font-size* *scale*)))
    (unless (equal settings *loaded-font*)
      (setf *loaded-font* settings)
      (clear-atlas)
      (open-fonts)
      (setf *cell-width* (/ (open-font-advance (open-font (first (aref *faces* 0)))) *scale*)
            *cell-height* (/ (round (* *font-size* *scale*)) *scale*))
      t)))
