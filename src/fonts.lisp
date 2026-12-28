;;;; fonts.lisp — turning characters into pictures on the graphics card.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; Settings. Change any of them while Seance runs.

(defun first-existing-file (&rest files)
  (find-if #'probe-file files))

(defvar *font* nil "A font file: .ttf, .otf, or the first font in a .ttc.")
(defvar *bold-font* nil "A font file for bold text.")
(defvar *fallback-fonts* '() "Where to look for characters the main font doesn't have.")

(defun find-fonts ()
  "Pick fonts that this Mac has. init.lisp can change them afterwards."
  (setf *font* (first-existing-file (user-file "Library/Fonts/TerminessNerdFontMono-Regular.ttf")
                                    "/System/Library/Fonts/SFNSMono.ttf"
                                    "/System/Library/Fonts/Monaco.ttf")
        *bold-font* (first-existing-file (user-file "Library/Fonts/TerminessNerdFontMono-Bold.ttf")
                                         *font*)
        *fallback-fonts* (remove-if-not
                          #'probe-file
                          '("/System/Library/Fonts/Apple Symbols.ttf"
                            "/System/Library/Fonts/Supplemental/Arial Unicode.ttf"))))

(defvar *font-size* 20 "Height of a line of text, in points.")

;;; ---------------------------------------------------------------------------
;;; Glyphs. Characters are rasterized the first time they're drawn and kept in
;;; one big texture, so a frame is one texture and a pile of rectangles.

(defconstant +atlas-size+ 2048)

(define-window-variable *atlas* nil "The big texture.")
(define-window-variable *atlas-x* 0 "Where the next glyph goes in it.")
(define-window-variable *atlas-y* 0 "The top of the row it's in.")
(define-window-variable *atlas-row-height* 0 "The tallest glyph in that row.")
(define-window-variable *glyphs* (make-hash-table :test 'equal) "(character . bold) to GLYPH or :NONE.")
(define-window-variable *open-fonts* (make-hash-table :test 'equal) "File name to an OPEN-FONT.")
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

(defun open-font (file)
  "The font in FILE at the current size, opened once."
  (or (gethash file *open-fonts*)
      (let* ((pixels (round (* *font-size* *scale*)))
             (font (sdl-check (sdl:ttf-open-font (namestring file) 1000.0)))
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
        (setf (gethash file *open-fonts*)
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

(defun rasterize (character file)
  "Draw CHARACTER from the font FILE into the atlas. NIL if the font lacks it."
  (let ((font (open-font file)))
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

(defun find-glyph (character bold)
  (let ((key (cons character bold)))
    (declare (dynamic-extent key))
    (let ((glyph (or (gethash key *glyphs*)
                     (setf (gethash (cons character bold) *glyphs*)
                           (or (loop for file in (list* (if bold *bold-font* *font*)
                                                        *font* *fallback-fonts*)
                                     thereis (reporting-errors ("Font")
                                               (rasterize character file)))
                               :none)))))
      (if (eq glyph :none) nil glyph))))

(defun update-font ()
  "Load the font again if a setting changed or the window moved to another screen."
  (let ((settings (list *font* *bold-font* *fallback-fonts* *font-size* *scale*)))
    (unless (equal settings *loaded-font*)
      (setf *loaded-font* settings)
      (clear-atlas)
      (setf *cell-width* (/ (open-font-advance (open-font *font*)) *scale*)
            *cell-height* (/ (round (* *font-size* *scale*)) *scale*)))))
