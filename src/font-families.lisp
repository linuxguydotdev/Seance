;;;; font-families.lisp — finding fonts by the name of their family, such as "Menlo". What
;;;; asks macOS or Linux is at the end. The rest is the same on both.

(in-package :seance)

(defstruct font-face
  "One style of a font, such as Menlo Bold, and where its file is.

INSTALLED-FONTS makes one for every font on this computer, and NAMED-FACE finds the one that
a setting such as *FONT* means. An OPEN-FONT is a face that's been opened at the current
size."
  family style full-name file number
  (weight 400)
  (width 0)
  italic fixed-width)

(document-slots font-face
  family "The name of its family, such as \"Menlo\", or NIL for a file that isn't installed."
  style "The name of its style, such as \"Bold Italic\"."
  full-name "What other programs may call it, or NIL. It can be a shorter name."
  file "The full name of the file it's in, as a string."
  number "Its place in the file, or NIL if it isn't known. See FACE-NUMBER."
  weight "How heavy it is: 400 is regular and 700 is bold."
  width "How wide it is: 0 is normal, and a condensed one is less."
  italic "Whether it's italic."
  fixed-width "Whether every character is as wide as the others.")

(defvar *installed-fonts* '()
  "The FONT-FACEs that INSTALLED-FONTS found, or an empty list if it hasn't looked yet.

It's kept because looking is slow. (installed-fonts :again t) fills it again.")

(defun installed-fonts (&key again)
  "A list with a FONT-FACE for every font that's installed on this computer.

It only looks the first time and keeps the answer in *INSTALLED-FONTS*, unless AGAIN is
true. On Linux it leaves out fonts that Seance can't draw, such as bitmaps and color emoji."
  (when (or again (null *installed-fonts*))
    (setf *installed-fonts* (read-installed-fonts)))
  *installed-fonts*)

(defun font-families ()
  "The installed fonts by family, as a list of (family face ...).

Families with a fixed width come first, since those suit a terminal, and each group is in
alphabetical order. SEARCH-FONTS shows this list."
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
  "Whether every character in FAMILY is as wide as the others, as a terminal needs.

FAMILY is one of FONT-FAMILIES. It's enough if one of its faces says so, because some fonts
only say it for one style."
  (and (some #'font-face-fixed-width (rest family)) t))

(defun best-face (faces &key (weight 400) (width 0) italic)
  "The one of FACES that's closest to what's asked for, or NIL if FACES is empty.

WEIGHT is a number, 400 for regular and 700 for bold. WIDTH is 0 for normal and less for
condensed. ITALIC is true or false. Whether it's italic matters most, then the width, and
then the weight."
  (flet ((badness (face)
           (+ (if (eq (and (font-face-italic face) t) (and italic t)) 0 100000)
              (* 10000 (abs (- (font-face-width face) width)))
              (abs (- (font-face-weight face) weight)))))
    (let ((best nil))
      (dolist (face faces best)
        (when (or (null best) (< (badness face) (badness best))) (setf best face))))))

(defun ends-with-style-p (name face)
  "Whether NAME ends with the name of FACE's style, as \"Menlo Bold\" does, in any case.

It's how INSTALLED-FACE knows that a name asks for one style and not for a whole family."
  (uiop:string-suffix-p (string-downcase name) (string-downcase (font-face-style face))))

(defun face-by-short-name (name)
  "The face that NAME means if it's a short name for a family and then a style, or NIL.

Fonts can have a shorter full name: that of MonaspiceRn Nerd Font Mono is \"MonaspiceRn NFM\".
Then \"MonaspiceRn NFM Bold\" also works, although no font says it's called that.
INSTALLED-FACE tries this last."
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
  "The FONT-FACE that NAME means, or NIL if it isn't installed.

NAME can be a family, such as \"Menlo\", a family and a style, such as \"Menlo Bold\", or a
font's full name, in any case. For a family it's the regular style. The second value is true
if NAME says which style it wants."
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
  "Whether NAME means a font file, and not the name of a family.

That's so if it's a pathname, has a slash in it, or ends in .ttf, .otf, .ttc or .otc. It
doesn't look whether the file is there."
  (or (pathnamep name)
      (find #\/ name)
      (member (string-downcase (subseq name (1+ (or (position #\. name :from-end t) -1))))
              '("ttf" "otf" "ttc" "otc") :test #'string=)))

(defun full-font-file (name)
  "The full name of the font file NAME as a string, or NIL if it isn't there.

NAME can start with ~/ for your home folder. A string is taken as it is, because [ and *
mean something in Lisp's file names, and some fonts have a [ in theirs."
  (let ((file (cond ((pathnamep name) name)
                    ((eql 0 (search "~/" name))
                     (concatenate 'string (sb-ext:native-namestring (user-homedir-pathname))
                                  (subseq name 2)))
                    (t name))))
    (when (stringp file) (setf file (sb-ext:parse-native-namestring file)))
    (when (probe-file file)
      (sb-ext:native-namestring (merge-pathnames file)))))

(defun named-face (name)
  "The FONT-FACE for NAME, which is anything that *FONT* can be.

For a font file it's the first font in there. Otherwise it's what INSTALLED-FACE finds, and
if that's nothing, it looks once more in case the font was installed just now. The second
value is true if NAME says which style it wants, as a file does.

It's an error if there's no such font, with a message that names SEARCH-FONTS."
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
  "The face in the same family as FACE that's closest to WEIGHT, and ITALIC or not.

It's how one setting gives bold and italic text their fonts. If WEIGHT is NIL, it's FACE's
own weight. The width stays the same if it can. If FACE comes from a file that isn't
installed, nothing is known about its family, so it returns FACE itself."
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
  "Names for how heavy a font is, each followed by its number, from :THIN to :BLACK.

*FONT-WEIGHT*, *BOLD-WEIGHT* and *ITALIC-WEIGHT* can be one of these or a number. 400 is
regular and 700 is bold, as in web pages.")

(defun weight-number (weight)
  "WEIGHT as a number. It can be one already, or one of *WEIGHT-NAMES*.

It's an error if it's anything else, with a message that lists the names."
  (if (realp weight)
      weight
      (or (getf *weight-names* weight)
          (error "~S isn't a weight. Use a number from 100 to 900, or one of ~{~(~S~)~^, ~}."
                 weight (loop for name in *weight-names* by #'cddr collect name)))))

(defun convert-weight (weight table)
  "A system's own WEIGHT as one of our numbers, from 100 to 900.

TABLE is a list of what that system calls 100, 200 and so on. A weight between two of those
is between them here too, to the nearest 10. One that's off either end becomes 100 or the
last."
  (loop for (low high) on table
        for number from 100 by 100
        when (or (null high) (<= weight low)) return number
        when (< weight high)
          return (+ number (* 10 (round (* 10 (- weight low)) (- high low))))))

;;; ---------------------------------------------------------------------------
;;; macOS, through its Core Text library

#+darwin
(defun default-font ()
  "The font that *FONT* starts as, before init.lisp picks one.

On a Mac it's the first of a few files that's there: Terminess, a Nerd Font, if it's in your
own fonts folder, and otherwise one that comes with macOS."
  (find-if #'probe-file (list (user-file "Library/Fonts/TerminessNerdFontMono-Regular.ttf")
                              "/System/Library/Fonts/SFNSMono.ttf"
                              "/System/Library/Fonts/Monaco.ttf")))

#+darwin
(defun default-fallback-fonts ()
  "The fonts that *FALLBACK-FONTS* starts as.

On a Mac those are two files that come with macOS and have many characters which others
don't. One that isn't there is left out."
  (remove-if-not #'probe-file '("/System/Library/Fonts/Apple Symbols.ttf"
                                "/System/Library/Fonts/Supplemental/Arial Unicode.ttf")))

#+darwin
(defun core-text-keys ()
  "The names of the keys that CORE-TEXT-FACE uses, each with the key itself.

Core Text has every key as a variable in its library. Finding one is slow, so
READ-INSTALLED-FONTS calls this once for all fonts."
  (loop for name in '("kCTFontFamilyNameAttribute" "kCTFontStyleNameAttribute"
                      "kCTFontDisplayNameAttribute"
                      "kCTFontURLAttribute" "kCTFontTraitsAttribute" "kCTFontSymbolicTrait"
                      "kCTFontWeightTrait" "kCTFontWidthTrait")
        collect (cons name (cffi:mem-ref (cffi:foreign-symbol-pointer name) :pointer))))

#+darwin
(defun core-text-string (function object &rest arguments)
  "The text that FUNCTION writes into a buffer for OBJECT, or NIL if there's none.

FUNCTION gets OBJECT, a pointer to the buffer, the size of that and then ARGUMENTS, and
returns whether it worked. OBJECT can be a null pointer, and then this returns NIL without
calling it."
  (unless (cffi:null-pointer-p object)
    (cffi:with-foreign-pointer (buffer 4096 size)
      (when (apply function object buffer size arguments)
        (cffi:foreign-string-to-lisp buffer :encoding :utf-8)))))

#+darwin
(defun core-text-face (descriptor keys)
  "The FONT-FACE for DESCRIPTOR, Core Text's description of a font.

It's NIL if the font isn't in a file, or if it's one that macOS keeps to itself. KEYS are
the CORE-TEXT-KEYS. The weight is still Core Text's own number, which
CONVERT-CORE-TEXT-WEIGHTS changes afterwards for all fonts together."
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
  "Change the weights of FACES from Core Text's numbers to ours, and return FACES.

It needs all faces of a family at once. Apple's own fonts use a different scale than
everyone else's, and the weights in a family are what tells which one it is.
READ-INSTALLED-FONTS calls this."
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
  "Ask macOS for a FONT-FACE for every installed font.

This is the slow part of INSTALLED-FONTS, which keeps the answer, so call that instead."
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
  "What a PROGRAM of fontconfig's prints when it's run with ARGUMENTS, as a list of lines.

Fontconfig is what knows the fonts on Linux, and PROGRAM is \"fc-list\" or \"fc-match\". It's an
error if that isn't installed or fails."
  (uiop:run-program (cons program arguments) :output :lines :external-format :utf-8))

#-darwin
(defun default-font ()
  "The font that *FONT* starts as, before init.lisp picks one.

On Linux it's the family that the system uses for terminals and code. If Seance can't draw
that one, it's the first of FONT-FAMILIES. It's an error if there are no fonts at all."
  (let ((family (first (fontconfig-lines "fc-match" "--format" "%{family[0]}\\n"
                                         "monospace"))))
    (if (and family (installed-face family))
        family
        ;; It can be one that Seance can't draw.
        (or (first (first (font-families))) (error "There are no fonts installed")))))

#-darwin
(defun default-fallback-fonts ()
  "The fonts that *FALLBACK-FONTS* starts as.

On Linux those are the families that the system itself would try for a character, in its
order, and 20 at most."
  (let ((families (remove-if-not #'installed-face
                                 (remove-duplicates
                                  (fontconfig-lines "fc-match" "--sort" "--format"
                                                    "%{family[0]}\\n" "monospace")
                                  :test #'string-equal :from-end t))))
    (subseq families 0 (min 20 (length families)))))

#-darwin
(defun read-installed-fonts ()
  "Ask fontconfig for a FONT-FACE for every installed font that Seance can draw.

That leaves out bitmaps, color emoji, and the entry for a variable font as a whole, since
each of its styles has one too. This is the slow part of INSTALLED-FONTS, which keeps the
answer, so call that instead."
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
