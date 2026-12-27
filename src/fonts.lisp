;;;; fonts.lisp — turning characters into pictures on the graphics card.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; Settings. Change any of them while Seance runs.

(defun first-existing-file (&rest files)
  (find-if #'probe-file files))

(defvar *font* nil "A .ttf file. Collections (.ttc) don't work.")
(defvar *bold-font* nil "A .ttf file for bold text.")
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
(defconstant +quads+ 7)
(defconstant +gray-alpha+ 2)

(defvar *atlas* nil "Texture id.")
(defvar *atlas-x* 0)
(defvar *atlas-y* 0)
(defvar *atlas-row-height* 0)
(defvar *glyphs* (make-hash-table :test 'equal) "(character . bold) to GLYPH or :NONE.")
(defvar *font-data* (make-hash-table :test 'equal) "File name to (pointer . size).")
(defvar *loaded-font* nil "The settings the glyphs were made with.")
(defvar *scale* 1.0 "Pixels per point: 2 on a Retina screen.")
(defvar *cell-width* 10 "In points.")
(defvar *cell-height* 20 "In points.")

(defstruct glyph
  (x 0 :type fixnum) (y 0 :type fixnum)             ; place in the atlas
  (width 0 :type fixnum) (height 0 :type fixnum)
  (left 0 :type fixnum) (top 0 :type fixnum)        ; offset inside the cell
  (advance 0 :type fixnum))

(defun font-data (file)
  "The contents of FILE in C memory, read once."
  (or (gethash file *font-data*)
      (with-open-file (in file :element-type '(unsigned-byte 8))
        (let* ((size (file-length in))
               (bytes (make-array size :element-type '(unsigned-byte 8)))
               (pointer (cffi:foreign-alloc :uint8 :count size)))
          (read-sequence bytes in)
          (dotimes (i size) (setf (cffi:mem-aref pointer :uint8 i) (aref bytes i)))
          (setf (gethash file *font-data*) (cons pointer size))))))

(defun clear-atlas ()
  "Forget every glyph."
  (clrhash *glyphs*)
  (when *atlas* (rl-unload-texture *atlas*))
  (let ((blank (cffi:foreign-funcall "calloc" :size (* +atlas-size+ +atlas-size+) :size 2
                                              :pointer)))
    ;; A white block in the corner lets plain rectangles share the texture.
    (loop for y below 4
          do (loop for x below 8
                   do (setf (cffi:mem-aref blank :uint8 (+ x (* 2 y +atlas-size+))) 255)))
    (setf *atlas* (rl-load-texture blank +atlas-size+ +atlas-size+ +gray-alpha+ 1))
    (cffi:foreign-free blank))
  (setf *atlas-x* 6 *atlas-y* 0 *atlas-row-height* 6))

(defun rasterize (character file)
  "Draw CHARACTER from the font FILE into the atlas. NIL if the font lacks it."
  (destructuring-bind (data . size) (font-data file)
    (cffi:with-foreign-objects ((codepoint :int) (count :int))
      (setf (cffi:mem-ref codepoint :int) (char-code character)
            (cffi:mem-ref count :int) 0)
      (let ((info (rl-load-font-data data size (round (* *font-size* *scale*))
                                     codepoint 1 0 count)))
        (unless (cffi:null-pointer-p info)
          (unwind-protect
               (when (plusp (cffi:mem-ref count :int))
                 (cffi:with-foreign-slots ((offset-x offset-y advance-x) info (:struct rl-glyph))
                   (let ((image (cffi:foreign-slot-pointer info '(:struct rl-glyph) 'image)))
                     (cffi:with-foreign-slots ((data width height) image (:struct rl-image))
                       (store-glyph data width height offset-x offset-y advance-x)))))
            (rl-unload-font-data info (cffi:mem-ref count :int))))))))

(defun store-glyph (data width height left top advance)
  (when (cffi:null-pointer-p data) (setf width 0 height 0))
  (when (> (+ *atlas-x* width 1) +atlas-size+)
    (setf *atlas-x* 0)
    (incf *atlas-y* (1+ *atlas-row-height*))
    (setf *atlas-row-height* 0))
  (when (> (+ *atlas-y* height 1) +atlas-size+)
    ;; Full. Start over on the next frame; this glyph is blank until then.
    (setf *loaded-font* nil width 0 height 0))
  (when (plusp (* width height))
    (cffi:with-foreign-object (pixels :uint8 (* 2 width height))
      (dotimes (i (* width height))
        (setf (cffi:mem-aref pixels :uint8 (* 2 i)) 255
              (cffi:mem-aref pixels :uint8 (1+ (* 2 i))) (cffi:mem-aref data :uint8 i)))
      (rl-update-texture *atlas* *atlas-x* *atlas-y* width height +gray-alpha+ pixels)))
  (prog1 (make-glyph :x *atlas-x* :y *atlas-y* :width width :height height
                     :left left :top top :advance advance)
    (incf *atlas-x* (1+ width))
    (setf *atlas-row-height* (max *atlas-row-height* height))))

(defun find-glyph (character bold)
  (let ((key (cons character bold)))
    (declare (dynamic-extent key))
    (let ((glyph (or (gethash key *glyphs*)
                     (setf (gethash (cons character bold) *glyphs*)
                           (or (loop for file in (list* (if bold *bold-font* *font*)
                                                        *font* *fallback-fonts*)
                                     thereis (rasterize character file))
                               :none)))))
      (if (eq glyph :none) nil glyph))))

(defun update-font ()
  "Load the font again if a setting changed or the window moved to another screen."
  (setf *scale* (max 1.0 (/ (rl-render-width) (float (max 1 (rl-screen-width))))))
  (let ((settings (list *font* *bold-font* *fallback-fonts* *font-size* *scale*)))
    (unless (equal settings *loaded-font*)
      (setf *loaded-font* settings)
      (clear-atlas)
      (let ((m (or (find-glyph #\M nil)
                   (error "Can't read the font ~A" *font*))))
        (setf *cell-width* (/ (glyph-advance m) *scale*)
              *cell-height* (/ (round (* *font-size* *scale*)) *scale*))))))
