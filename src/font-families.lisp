;;;; font-families.lisp — finding fonts by the name of their family, such as "Menlo". What
;;;; asks macOS or Linux is at the end. The rest is the same on both.

(in-package :seance)

(defstruct font-face
  "One style of a font, such as Menlo Bold."
  family                   ; NIL for a file that isn't installed
  style                    ; such as "Bold Italic"
  full-name                ; what other programs may call it, or NIL. It can be shorter.
  file
  number                   ; its place in FILE, which can hold several. NIL if it isn't known.
  (weight 400)             ; 400 is regular and 700 is bold
  (width 0)                ; 0 is normal, and a condensed one is less
  italic
  fixed-width)             ; whether every character is as wide as the others

(defvar *installed-fonts* '()
  "A FONT-FACE for every font that INSTALLED-FONTS found.")

(defun installed-fonts (&key again)
  "A FONT-FACE for every installed font. It only looks the first time, unless AGAIN is true."
  (when (or again (null *installed-fonts*))
    (setf *installed-fonts* (read-installed-fonts)))
  *installed-fonts*)

(defun font-families ()
  "The installed fonts as a list of (family face ...), in alphabetical order, but those with a
fixed width first."
  (let ((families (make-hash-table :test 'equalp)))
    (dolist (face (installed-fonts))
      (push face (gethash (font-face-family face) families)))
    (flet ((before-p (a b)
             (let ((a-fixed (fixed-width-family-p a)) (b-fixed (fixed-width-family-p b)))
               (if (eq a-fixed b-fixed) (string-lessp (first a) (first b)) a-fixed))))
      (sort (loop for faces being the hash-values of families
                  collect (cons (font-face-family (first faces)) faces))
            #'before-p))))

(defun fixed-width-family-p (family)
  "Whether FAMILY, one of FONT-FAMILIES, suits a terminal."
  (and (some #'font-face-fixed-width (rest family)) t))

(defun best-face (faces &key (weight 400) (width 0) italic)
  "The one of FACES that's closest to what's asked for. ITALIC matters most, then WIDTH."
  (flet ((badness (face)
           (+ (if (eq (and (font-face-italic face) t) (and italic t)) 0 100000)
              (* 10000 (abs (- (font-face-width face) width)))
              (abs (- (font-face-weight face) weight)))))
    (let ((best nil))
      (dolist (face faces best)
        (when (or (null best) (< (badness face) (badness best))) (setf best face))))))

(defun ends-with-style-p (name face)
  "Whether NAME ends with the name of FACE's style."
  (uiop:string-suffix-p (string-downcase name) (string-downcase (font-face-style face))))

(defun face-by-short-name (name)
  "The face that NAME means, if it's the short name of a family and then a style. NIL if not."
  ;; The full name of a regular style is often just a short name for the family:
  ;; "MonaspiceRn NFM" is MonaspiceRn Nerd Font Mono.
  (dolist (face (installed-fonts))
    (let* ((short (font-face-full-name face))
           (end (length short)))
      (when (and short (< end (length name)) (char= #\Space (char name end))
                 (string-equal short name :end2 end) (not (ends-with-style-p short face)))
        (let ((found (find-if (lambda (other)
                                (and (equal (font-face-family other) (font-face-family face))
                                     (string-equal (font-face-style other) name
                                                   :start2 (1+ end))))
                              (installed-fonts))))
          (when found (return found)))))))

(defun installed-face (name)
  "The face that NAME means: a family, such as \"Menlo\", or a family and a style, such as
\"Menlo Bold\", or a font's full name. The second value is true if it had a style. NIL if it
isn't installed."
  (flet ((faces-called (function)
           (remove-if-not (lambda (face) (string-equal name (funcall function face)))
                          (installed-fonts))))
    (let ((family (faces-called #'font-face-family)))
      (if family
          (values (best-face family) nil)
          (let ((face (first (or (faces-called (lambda (face)
                                                 (format nil "~A ~A" (font-face-family face)
                                                         (font-face-style face))))
                                 (faces-called (lambda (face)
                                                 (or (font-face-full-name face) "")))
                                 (uiop:ensure-list (face-by-short-name name))))))
            (values face (and face (ends-with-style-p name face))))))))

(defun font-file-p (name)
  "Whether NAME is a font file, and not a family."
  (or (pathnamep name)
      (find #\/ name)
      (member (string-downcase (subseq name (1+ (or (position #\. name :from-end t) -1))))
              '("ttf" "otf" "ttc" "otc") :test #'string=)))

(defun full-font-file (name)
  "The full name of the font file NAME, or NIL if it isn't there. A string is taken as it is,
because [ and * mean something in Lisp's file names, and some fonts have a [ in theirs."
  (let ((file (cond ((pathnamep name) name)
                    ((eql 0 (search "~/" name))
                     (concatenate 'string (sb-ext:native-namestring (user-homedir-pathname))
                                  (subseq name 2)))
                    (t name))))
    (when (stringp file) (setf file (sb-ext:parse-native-namestring file)))
    (when (probe-file file)
      (sb-ext:native-namestring (merge-pathnames file)))))

(defun named-face (name)
  "The FONT-FACE for NAME, a font file or what INSTALLED-FACE takes. The second value is true
if NAME says which style it wants, as a file does. An error if there's none."
  (if (font-file-p name)
      (let ((file (or (full-font-file name) (error "There's no font file ~A" name))))
        (values (make-font-face :file file :number 0) t))
      (loop for again in '(nil t)       ; it may have been installed since the last time
            do (installed-fonts :again again)
               (multiple-value-bind (face styled) (installed-face name)
                 (when face (return (values face styled))))
            finally (error "There's no font called ~A. ~@[~A ~]search-fonts lists them." name
                           (where-is 'execute-command)))))

(defun sibling-face (face &key weight italic)
  "The face of FACE's family that's closest to WEIGHT, which is FACE's own if it's NIL, and
ITALIC or not. That's FACE itself if it isn't installed."
  (let ((known (if (font-face-family face)
                   face
                   (find (font-face-file face) (installed-fonts)
                         :key #'font-face-file :test #'equal))))
    (if known
        (best-face (remove (font-face-family known) (installed-fonts)
                           :key #'font-face-family :test-not #'equal)
                   :weight (or weight (font-face-weight known))
                   :width (font-face-width known) :italic italic)
        face)))

;;; ---------------------------------------------------------------------------
;;; Weights, in the numbers that font makers use: 400 is regular and 700 is bold

(defvar *weight-names*
  '(:thin 100 :extra-light 200 :light 300 :regular 400 :medium 500 :semi-bold 600 :bold 700
    :extra-bold 800 :black 900)
  "Names for weights, for *FONT-WEIGHT* and the others.")

(defun weight-number (weight)
  "WEIGHT as a number. It can be one already, or one of *WEIGHT-NAMES*."
  (if (realp weight)
      weight
      (or (getf *weight-names* weight)
          (error "~S isn't a weight. Use a number from 100 to 900, or one of ~{~(~S~)~^, ~}."
                 weight (loop for name in *weight-names* by #'cddr collect name)))))

(defun convert-weight (weight table)
  "A system's own WEIGHT as one of our numbers. TABLE has what it calls 100, 200 and so on. A
weight between two of those is between them here too, to the nearest 10."
  (loop for (low high) on table
        for number from 100 by 100
        when (or (null high) (<= weight low)) return number
        when (< weight high)
          return (+ number (* 10 (round (* 10 (- weight low)) (- high low))))))

;;; ---------------------------------------------------------------------------
;;; macOS, through its Core Text library

#+darwin
(defun default-font ()
  "The font to use until init.lisp picks one."
  (find-if #'probe-file (list (user-file "Library/Fonts/TerminessNerdFontMono-Regular.ttf")
                              "/System/Library/Fonts/SFNSMono.ttf"
                              "/System/Library/Fonts/Monaco.ttf")))

#+darwin
(defun default-fallback-fonts ()
  "Fonts with many characters that others don't have."
  (remove-if-not #'probe-file '("/System/Library/Fonts/Apple Symbols.ttf"
                                "/System/Library/Fonts/Supplemental/Arial Unicode.ttf")))

#+darwin
(defun core-text-keys ()
  "The names of the keys that CORE-TEXT-FACE uses, each with the key itself, which Core Text
has as a variable. Finding one is slow, so do it once for all fonts."
  (loop for name in '("kCTFontFamilyNameAttribute" "kCTFontStyleNameAttribute"
                      "kCTFontDisplayNameAttribute"
                      "kCTFontURLAttribute" "kCTFontTraitsAttribute" "kCTFontSymbolicTrait"
                      "kCTFontWeightTrait" "kCTFontWidthTrait")
        collect (cons name (cffi:mem-ref (cffi:foreign-symbol-pointer name) :pointer))))

#+darwin
(defun core-text-string (function object &rest arguments)
  "The text that FUNCTION writes into a buffer for OBJECT. NIL if OBJECT is a null pointer."
  (unless (cffi:null-pointer-p object)
    (cffi:with-foreign-pointer (buffer 4096 size)
      (when (apply function object buffer size arguments)
        (cffi:foreign-string-to-lisp buffer :encoding :utf-8)))))

#+darwin
(defun core-text-face (descriptor keys)
  "The FONT-FACE for DESCRIPTOR, Core Text's description of a font. NIL if it isn't in a file.
KEYS are the CORE-TEXT-KEYS. The weight is still Core Text's: see CONVERT-CORE-TEXT-WEIGHTS."
  (labels ((key (name)
             (rest (assoc name keys :test #'string=)))
           (call-with-attribute (name function)
             (let ((value (cffi:foreign-funcall "CTFontDescriptorCopyAttribute"
                                                :pointer descriptor
                                                :pointer (key name) :pointer)))
               (unwind-protect (funcall function value)
                 (unless (cffi:null-pointer-p value)
                   (cffi:foreign-funcall "CFRelease" :pointer value :void)))))
           (text (value)
             (core-text-string (lambda (string buffer size)
                                 (cffi:foreign-funcall
                                  "CFStringGetCString" :pointer string :pointer buffer
                                  :long size :uint32 #x08000100 sdl:bool)) ; UTF-8
                               value))
           (file (value)
             (core-text-string (lambda (url buffer size)
                                 (cffi:foreign-funcall
                                  "CFURLGetFileSystemRepresentation" :pointer url
                                  sdl:bool t :pointer buffer :long size sdl:bool))
                               value))
           (trait (traits name)
             (let ((number (if (cffi:null-pointer-p traits)
                               traits
                               (cffi:foreign-funcall "CFDictionaryGetValue" :pointer traits
                                                     :pointer (key name) :pointer))))
               (if (cffi:null-pointer-p number)
                   0
                   (cffi:with-foreign-object (value :double)
                     (cffi:foreign-funcall "CFNumberGetValue" :pointer number
                                           :long 13 :pointer value sdl:bool) ; a double
                     (cffi:mem-ref value :double))))))
    (let ((family (call-with-attribute "kCTFontFamilyNameAttribute" #'text))
          (file (call-with-attribute "kCTFontURLAttribute" #'file)))
      ;; Names that start with a dot are macOS's own business.
      (when (and family file (string/= family "") (char/= #\. (char family 0)))
        (call-with-attribute
         "kCTFontTraitsAttribute"
         (lambda (traits)
           (let ((bits (round (trait traits "kCTFontSymbolicTrait"))))
             (make-font-face
              :family family :file file
              :style (call-with-attribute "kCTFontStyleNameAttribute" #'text)
              :full-name (call-with-attribute "kCTFontDisplayNameAttribute" #'text)
              :weight (trait traits "kCTFontWeightTrait")
              :width (trait traits "kCTFontWidthTrait")
              :italic (logbitp 0 bits) :fixed-width (logbitp 10 bits)))))))))

(defun convert-core-text-weights (faces)
  "Give FACES, which have Core Text's weights, ours. Returns FACES."
  ;; Apple's own fonts and everyone else's have different scales: -0.4 is light in one, and
  ;; extra light in the other. Apple's can also be installed by hand, such as SF Mono, but
  ;; then its family has some weight that isn't on the other scale.
  (let ((apples '()))
    (flet ((apple-p (face)
             (or (eql 0 (search "/System/" (font-face-file face)))
                 (member (font-face-weight face) '(-0.8 0.23 0.56 0.62)
                         :test (lambda (a b) (< (abs (- a b)) 0.001))))))
      (dolist (face faces)
        (when (apple-p face) (pushnew (font-face-family face) apples :test #'equal))))
    (dolist (face faces faces)
      (setf (font-face-weight face)
            (convert-weight (font-face-weight face)
                            (if (member (font-face-family face) apples :test #'equal)
                                '(-0.8 -0.6 -0.4 0 0.23 0.3 0.4 0.56 0.62)
                                '(-0.6 -0.4 -0.23 0 0.2 0.3 0.4 0.6 0.8)))))))

#+darwin
(defun read-installed-fonts ()
  "Ask macOS for a FONT-FACE for every installed font."
  ;; Sly's thread has floating-point traps on, which C code doesn't expect.
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
    (let* ((collection (cffi:foreign-funcall "CTFontCollectionCreateFromAvailableFonts"
                                             :pointer (cffi:null-pointer) :pointer))
           (fonts (cffi:foreign-funcall "CTFontCollectionCreateMatchingFontDescriptors"
                                        :pointer collection :pointer))
           (keys (core-text-keys)))
      (unwind-protect
           (unless (cffi:null-pointer-p fonts)
             (convert-core-text-weights
              (loop for i below (cffi:foreign-funcall "CFArrayGetCount" :pointer fonts :long)
                    for face = (core-text-face
                                (cffi:foreign-funcall "CFArrayGetValueAtIndex" :pointer fonts
                                                      :long i :pointer)
                                keys)
                    when face collect face)))
        (cffi:foreign-funcall "CFRelease" :pointer collection :void)
        (unless (cffi:null-pointer-p fonts)
          (cffi:foreign-funcall "CFRelease" :pointer fonts :void))))))

;;; ---------------------------------------------------------------------------
;;; Linux and others, through the programs that come with fontconfig

#-darwin
(defun fontconfig-lines (program &rest arguments)
  "What fontconfig's PROGRAM prints, as a list of lines."
  (uiop:run-program (cons program arguments) :output :lines :external-format :utf-8))

#-darwin
(defun default-font ()
  "The font to use until init.lisp picks one: the system's choice for terminals."
  (let ((family (first (fontconfig-lines "fc-match" "--format" "%{family[0]}\\n"
                                         "monospace"))))
    (if (and family (installed-face family))
        family
        ;; It can be one that Seance can't draw.
        (or (first (first (font-families))) (error "There are no fonts installed")))))

#-darwin
(defun default-fallback-fonts ()
  "Families with characters that the ones before them don't have."
  (let ((families (remove-if-not #'installed-face
                                 (remove-duplicates
                                  (fontconfig-lines "fc-match" "--sort" "--format"
                                                    "%{family[0]}\\n" "monospace")
                                  :test #'string-equal :from-end t))))
    (subseq families 0 (min 20 (length families)))))

#-darwin
(defun read-installed-fonts ()
  "Ask fontconfig for a FONT-FACE for every installed font that Seance can draw."
  (loop for line in (fontconfig-lines
                     "fc-list" "--format"
                     (format nil "~{%{~A}~^\\t~}\\n"
                             '("family[0]" "style[0]" "file" "index" "weight" "width" "slant"
                               "spacing" "color" "variable")))
        for (family style file number weight width slant spacing color variable)
          = (uiop:split-string line :separator '(#\Tab))
        ;; Not bitmaps and emoji. A variable font is also listed once for each of its styles.
        when (and (string/= family "") (font-file-p file)
                  (member (pathname-type (sb-ext:parse-native-namestring file))
                          '("ttf" "otf" "ttc" "otc") :test #'string-equal)
                  (string/= color "True") (string/= variable "True"))
          collect (flet ((number (text default)
                           (or (parse-integer text :junk-allowed t) default)))
                    (make-font-face
                     :family family :style style :file file :number (number number 0)
                     :weight (convert-weight (number weight 80)
                                             '(0 40 50 80 100 180 200 205 210))
                     :width (/ (- (number width 100) 100) 100)
                     :italic (plusp (number slant 0))
                     :fixed-width (>= (number spacing 0) 90)))))
