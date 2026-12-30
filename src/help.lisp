;;;; help.lisp — reading about Seance inside Seance, on the keys after Option-H.
;;;;
;;;; It asks the running Lisp, not a list kept somewhere, so what init.lisp and
;;;; plugins define is here as soon as it's loaded. The first half looks things up
;;;; and returns plain strings. SHOW-HELP and what's below it puts one on screen.
;;;;
;;;; People write the text: help never makes any up. Where nobody has, it says so, and
;;;; FIND-UNDOCUMENTED at the end lists those places.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; Looking things up

(defvar *help-packages* '(:seance :cl-libghostty :common-lisp)
  "The packages where help looks for names, in the order it lists them.

All names are listed from Seance's own package, and only the exported ones from the others.
A plugin with a package of its own can add that:
  (setf *help-packages* (append *help-packages* '(:my-plugin)))")

(defun help-kinds (symbol)
  "What SYMBOL is the name of, as a list, or NIL if it's nothing.

It can have :COMMAND, :FUNCTION, :MACRO, :SPECIAL-OPERATOR, :VARIABLE, :CONSTANT and :TYPE.
A command is only listed as that, and not as a function too."
  (append (cond ((not (fboundp symbol)) '())
                ((member symbol *commands*) '(:command))
                ((special-operator-p symbol) '(:special-operator))
                ((macro-function symbol) '(:macro))
                (t '(:function)))
          (case (sb-int:info :variable :kind symbol)
            ((:special :global) '(:variable))
            (:constant '(:constant)))
          (when (find-class symbol nil) '(:type))))

(defun help-symbols ()
  "Every name there is help for, as a list of symbols.

Those of each package in *HELP-PACKAGES* are together, in alphabetical order."
  (loop for name in *help-packages*
        for package = (find-package name)
        append (sort (let ((symbols '()))
                       (if (eq package (find-package :seance))
                           (do-symbols (symbol package)
                             (when (eq (symbol-package symbol) package)
                               (pushnew symbol symbols)))
                           (do-external-symbols (symbol package) (push symbol symbols)))
                       (delete-if-not #'help-kinds symbols))
                     #'string<)))

(defun help-name (symbol)
  "SYMBOL the way you'd type it in init.lisp, as a string.

It's in small letters, and has its package in front if it isn't in Seance's own or Common
Lisp's."
  (let ((*package* (find-package :seance)) (*print-case* :downcase))
    (prin1-to-string symbol)))

(defun slot-documentation (name)
  "What's written about the slot that the function NAME reads, or NIL.

It's for the functions that a DEFCLASS makes for its slots, such as TERMINAL-CURSOR, which
have no docstring of their own. Those of a DEFSTRUCT get one from DOCUMENT-SLOTS."
  (let ((function (fdefinition name)))
    (when (typep function 'generic-function)
      (loop for method in (sb-mop:generic-function-methods function)
            when (typep method 'sb-mop:standard-accessor-method)
              return (documentation (sb-mop:accessor-method-slot-definition method) t)))))

(defun help-documentation (symbol kind)
  "The docstring of SYMBOL as a KIND, one of its HELP-KINDS, or NIL if it has none.

For a function that reads a slot, it's what's written about the slot."
  (case kind
    ((:variable :constant) (documentation symbol 'variable))
    (:type (documentation symbol 'type))
    (t (or (documentation symbol 'function)
           (and (eq kind :function) (slot-documentation symbol))))))

(defun matching-help (text &key kinds documentation)
  "The names that contain every word of TEXT, as a list of symbols. An exact match is first.

KINDS is a list of HELP-KINDS to limit it to. If DOCUMENTATION is true, a word can also be
in the docstring. Capitals don't matter."
  (let* ((words (split-words text))
         (found (remove-if-not
                 (lambda (symbol)
                   (let ((its-kinds (help-kinds symbol)))
                     (and (or (null kinds) (intersection kinds its-kinds))
                          (contains-words-p
                           words
                           (if documentation
                               (format nil "~A~{ ~@[~A~]~}" symbol
                                       (mapcar (lambda (kind) (help-documentation symbol kind))
                                               its-kinds))
                               (symbol-name symbol))))))
                 (help-symbols))))
    (flet ((exact-p (symbol) (string-equal symbol text)))
      (append (remove-if-not #'exact-p found) (remove-if #'exact-p found)))))

(defun keymap-bindings (keymap &optional (prefix "") with-prefixes)
  "Every key sequence in KEYMAP and what it runs, as a list of (keys . command).

The list is sorted by keys. It goes into the keymaps inside KEYMAP too. PREFIX is put in
front of all keys. If WITH-PREFIXES is true, the list also has the keys that others follow,
as (keys . keymap)."
  (sort (loop for key being the hash-keys of keymap using (hash-value binding)
              for keys = (concatenate 'string prefix key)
              when (or with-prefixes (not (hash-table-p binding)))
                collect (cons keys binding)
              when (hash-table-p binding)
                append (keymap-bindings binding (concatenate 'string keys " ") with-prefixes))
        #'string< :key #'car))

(defun help-definition-place (symbol kind)
  "Where SYMBOL was defined as a KIND, as text for a help page.

A file is named from Seance's folder or your home folder if it's in one of those."
  (let ((file (definition-place symbol kind)))
    (cond (file
           (let ((ours (enough-namestring file *seance-directory*))
                 (home (enough-namestring file (user-homedir-pathname))))
             (format nil "Defined in ~A"
                     (cond ((string/= ours (namestring file)) ours)
                           ((string/= home (namestring file)) (format nil "~~/~A" home))
                           (t (namestring file))))))
          ((eq (symbol-package symbol) (find-package :common-lisp)) "Part of Common Lisp")
          (t "Not from a file that's here"))))

(defun help-value (symbol)
  "The value that the variable SYMBOL has now, as text, or \"not set\".

It's cut short if it's long, and if it can't be printed it says so."
  (if (boundp symbol)
      (let ((*package* (find-package :seance)) (*print-case* :downcase) (*print-pretty* t)
            (*print-length* 20) (*print-level* 4) (*print-lines* 12)
            (*print-right-margin* 76))
        (handler-case (prin1-to-string (symbol-value symbol))
          (error (condition) (format nil "can't be printed: ~A" (type-of condition)))))
      "not set"))

(defun plain-names (form)
  "FORM with the names of other packages printed without those packages.

FORM is a list of arguments, for HELP-CALL to show. That makes the names of a library's
arguments easier to read. The result is only for printing."
  (cond ((consp form) (cons (plain-names (car form)) (plain-names (cdr form))))
        ((and (symbolp form)
              (not (member (symbol-package form)
                           (mapcar #'find-package '(:seance :common-lisp :keyword)))))
         (make-symbol (symbol-name form)))
        (t form)))

(defun help-call (symbol)
  "How to call the function or macro SYMBOL, such as \"(row-text row &optional start)\".

It's the name and the arguments it takes, as a string."
  (let ((*package* (find-package :seance)) (*print-case* :downcase) (*print-pretty* nil)
        (*print-gensym* nil))
    (prin1-to-string (cons symbol (plain-names (ignore-errors
                                                (sb-introspect:function-lambda-list
                                                 symbol)))))))

(defun help-slots (symbol)
  "The slots of the class or structure SYMBOL as text, a line for each, or NIL.

Each has what's written about it, from the :DOCUMENTATION in a DEFCLASS or from
DOCUMENT-SLOTS. It's NIL if SYMBOL is another kind of type."
  (let ((class (find-class symbol)))
    (when (typep class '(or standard-class structure-class))
      (sb-mop:finalize-inheritance class)
      (format nil "~{~A~^~%~}"
              (loop for slot in (sb-mop:class-slots class)
                    for name = (sb-mop:slot-definition-name slot)
                    collect (format nil "~(~A~)~@[: ~A~]" name
                                    (if (typep class 'standard-class)
                                        (documentation slot t)
                                        ;; DOCUMENT-SLOTS puts it there.
                                        (documentation (slot-reader symbol name)
                                                       'function))))))))

(defun indent (text)
  "TEXT with two spaces in front of each line, except for empty ones.

On a help page, a line without them is a heading."
  (format nil "~{~:[  ~A~;~*~]~^~%~}"
          (loop for line in (uiop:split-string text :separator '(#\Newline))
                collect (string= "" (string-trim " " line))
                collect line)))

(defvar *help-keymaps* '((nil . *global-map*) ("help" . *help-map*))
  "Where help looks for the keys of a command, as a list of (name . variable).

The value of the variable is a keymap. The name is what those keys are listed with, such as
\"<help> q\", because they only work at certain times. It's NIL for keys that always work.

A plugin with keys of its own adds them:
  (pushnew '(\"normal\" . *modal-normal-map*) *help-keymaps* :test 'equal)")

(defun keys-of (command)
  "Every key sequence that runs COMMAND, as a list of strings.

It looks in all of *HELP-KEYMAPS*. Keys from one that has a name start with that, such as
\"<help> q\". WHERE-IS gives only the shortest one from *GLOBAL-MAP*."
  (remove-duplicates
   (loop for (name . variable) in (sort (copy-list *help-keymaps*) #'< ; NIL's first
                                        :key (lambda (entry) (if (car entry) 1 0)))
         append (loop for (keys . binding) in (keymap-bindings (symbol-value variable))
                      when (eq binding command)
                        collect (format nil "~@[<~A> ~]~A" name keys)))
   :test #'string= :from-end t))

(defun words-list (words)
  "WORDS, a list of strings, as in a sentence: \"a\", \"a and b\", or \"a, b and c\".

It's \"\" if there are none."
  (format nil "~{~#[~;~A~;~A and ~A~:;~@{~A~#[~; and ~:;, ~]~}~]~}" words))

(defun help-part (heading text)
  "TEXT under HEADING, the way a help page has it, or NIL if TEXT is NIL.

The text is indented and the heading isn't, which is how DRAW-HELP tells them apart."
  (when text (format nil "~A~%~A" heading (indent text))))

(defun shorten-docstring (code docstring)
  "CODE, the text of a definition, with only the first line of its DOCSTRING and dots.

It comes back as it is if DOCSTRING has only one line, or isn't in there."
  (let* ((end (position #\Newline docstring))
         (written (with-output-to-string (out)
                    (loop for character across docstring
                          do (when (find character "\\\"") (write-char #\\ out))
                             (write-char character out))))
         (start (when end (search written code))))
    (if start
        (concatenate 'string (subseq code 0 (+ start (position #\Newline written))) " ..."
                     (subseq code (+ start (length written))))
        code)))

(defun help-source-text (symbol kind)
  "Where SYMBOL is defined as a KIND, and the code that defines it.

This is the end of its help page. The docstring in the code is cut to its first line,
because the page has all of it already. If there's no code to show, it's only the place."
  (let ((code (source-text symbol kind)) (docstring (help-documentation symbol kind)))
    (format nil "~A~@[~2%~A~]" (help-definition-place symbol kind)
            (if (and code docstring) (shorten-docstring code docstring) code))))

(defun help-missing (symbol kind)
  "What help says about SYMBOL, as a KIND, in place of a docstring that nobody has written.

Help never makes up a text. If there's a source to open, this says which key does that."
  (format nil "Not documented.~:[~; Press s to open the source and write it.~]"
          (definition-place symbol kind)))

(defun help-section (symbol kind &optional keys)
  "What there is to read about SYMBOL as a KIND, one of its HELP-KINDS, as a string.

It has the value or how to call it, the keys of a command, the documentation, the slots of a
type, and the source. With KEYS, a string such as \"s-t\", it starts with a sentence about
those, as DESCRIBE-KEY does."
  (let ((bound-to (when (eq kind :command) (keys-of symbol)))
        (value (member kind '(:variable :constant))))
    (format nil "~{~A~^~2%~}"
            (remove nil
                    (list (if keys
                              (format nil "~A~2%~A" keys
                                      (indent (key-sentence keys symbol kind bound-to)))
                              (format nil "~A (~(~A~))" (help-name symbol)
                                      (substitute #\Space #\- (symbol-name kind))))
                          (cond (value (help-part "Value" (help-value symbol)))
                                ((not (eq kind :type))
                                 (help-part "Signature" (help-call symbol))))
                          (when (and (eq kind :command) (not keys))
                            (help-part "Keys" (if bound-to
                                                  (format nil "~{~A~^, ~}" bound-to)
                                                  "None")))
                          (help-part "Documentation" (or (help-documentation symbol kind)
                                                         (help-missing symbol kind)))
                          (when (eq kind :type)
                            (let ((slots (help-slots symbol)))
                              (when (and slots (string/= slots ""))
                                (help-part "Slots" slots))))
                          (help-part "Source" (help-source-text symbol kind)))))))

(defun key-sentence (keys symbol kind bound-to)
  "What DESCRIBE-KEY says first: that KEYS run SYMBOL, a KIND, and where that's defined.

BOUND-TO is a list of all the keys that run it, and if there are others than KEYS, there's a
sentence about them too."
  (let ((place (help-definition-place symbol kind)))
    (format nil "~A runs the ~:[function~;command~] ~A~@[, ~A~].~:[~;~%It is bound to ~:*~A.~]"
            keys (eq kind :command) (help-name symbol)
            (when (eql 0 (search "Defined" place)) (string-downcase place :end 1))
            (unless (equal bound-to (list keys)) (words-list bound-to)))))

(defun help-text (symbol &optional keys)
  "Everything there is to read about SYMBOL, as one string.

If it's the name of several things, there's a HELP-SECTION for each. With KEYS, it starts
with what those do, and leaves out what else SYMBOL may be the name of. SHOW-SYMBOL-HELP
puts it on screen."
  (if (and keys (fboundp symbol))
      (help-section symbol (first (help-kinds symbol)) keys)
      (format nil "~{~A~^~3%~}" (mapcar (lambda (kind) (help-section symbol kind))
                                        (help-kinds symbol)))))

;;; ---------------------------------------------------------------------------
;;; Showing it. Help covers the terminal until you close it, and the shell keeps
;;; running underneath. SHOW-HELP is the only way in, so replace that to show
;;; help somewhere else.

(defstruct help-page
  "The help that's open in a window: its text, and how far you've scrolled in it.

SHOW-HELP makes one, and *HELP* has the one of the current window."
  text
  symbol
  (scroll 0))

(document-slots help-page
  text "Everything on the page, as a string. Lines that don't start with a space are headings."
  symbol "What it's about, if it's about one definition, or NIL."
  scroll "The first line in view, counting from 0.")

(defvar *help-map* (make-keymap)
  "The keys that work while help is open.

Any other bound key works as usual, and closes help first unless its command is in
*HELP-COMMANDS*. One that isn't bound does nothing. Add to it with DEFINE-KEYS, like any
keymap.")

(defvar *help-keys* (make-keymap)
  "The keys for getting help, which follow Option-H, or H after the leader key.

To have them after another key as well:
  (define-key *global-map* \"s-h\" *help-keys*)")

(defvar *help-commands*
  '(eval-expression find-function bigger-text smaller-text next-theme screenshot)
  "Commands that leave help open, besides those in *HELP-MAP* and *HELP-KEYS*.

Any other command closes help first, so that it doesn't act on a terminal that you can't
see. Add your own if they have nothing to do with the terminal.")

(defun show-help (text &optional symbol)
  "Cover the terminal of the current window with TEXT until it's closed.

A line of TEXT that doesn't start with a space is a heading, and a line that's too long is
wrapped. SYMBOL is what it's about, if it's about one definition, so that s can open its
source. The shell keeps running underneath.

This is the only way to put help on screen, so redefine it to show help somewhere else.
Returns NIL."
  (setf *help* (make-help-page :text text :symbol symbol))
  nil)

(defun show-symbol-help (symbol &optional keys)
  "Show the help page about SYMBOL, or say that it isn't defined.

With KEYS, a string such as \"s-t\", the page starts with what those do. DESCRIBE-SYMBOL asks
for a name and then calls this."
  (if (help-kinds symbol)
      (show-help (help-text symbol keys) symbol)
      (message "~A isn't defined" (help-name symbol))))

(defun wrap-line (line width)
  "LINE as a list of lines of at most WIDTH characters, broken at spaces.

The lines after the first are indented like that one. A word that's too long for a line is
cut."
  (let* ((indent (or (position #\Space line :test #'char/=) 0))
         (space (and (> (length line) width)
                     (position #\Space line :from-end t :end (1+ width))))
         (break (if (and space (> space indent)) space width)))
    (if (or (<= (length line) width) (<= width (+ indent 1)))
        (list line)
        (cons (subseq line 0 break)
              (wrap-line (concatenate 'string (subseq line 0 indent)
                                      (string-left-trim " " (subseq line break)))
                         width)))))

(defun help-rows ()
  "How many lines of help fit in the current window. It's never less than 1.

HELP-NEXT-PAGE goes by it."
  (max 1 (floor (- (bar-y) (* 2 *padding*)) *cell-height*)))

(defun help-lines ()
  "The open help as a list of lines that fit in the width of the window.

It's worked out again each time, because the window can change size. Only call it while help
is open."
  (let ((width (max 10 (floor (- (window-width) (* 2 *padding*)) *cell-width*))))
    (loop for line in (uiop:split-string (help-page-text *help*) :separator '(#\Newline))
          append (wrap-line line width))))

(defun draw-help ()
  "Draw the open help where the terminal would be.

Headings are bold and in the color of the cursor. If you've scrolled too far, it goes back
to the end. DRAW-FRAME calls this."
  (let* ((lines (help-lines))
         (last (max 0 (- (length lines) (help-rows)))))
    ;; Here, because the window may have changed size since the last key.
    (setf (help-page-scroll *help*) (max 0 (min last (help-page-scroll *help*))))
    (loop for line in (nthcdr (help-page-scroll *help*) lines)
          for row below (help-rows)
          for heading = (and (string/= line "") (char/= (char line 0) #\Space))
          do (draw-text line *padding* (row-y row) (if heading *cursor-color* *foreground*)
                        :bold heading))))

(defun help-mode-line ()
  "The text of the bottom bar while help is open, as a string.

It says how much there is below, and the keys to close it, to open the source and to get
more help. DRAW-BAR calls this in place of MODE-LINE."
  (let ((below (- (length (help-lines)) (help-page-scroll *help*) (help-rows))))
    (format nil "Help~@[  ~D more line~:P~]   q close~:[~;  s source~]~@[  ~A more help~]"
            (when (plusp below) below) (help-page-symbol *help*) (where-is 'help-for-help))))

(defun scroll-help (lines)
  "Go LINES down in the open help. Negative goes up.

It stops at both ends once it's drawn. It does nothing if no help is open."
  (when *help* (incf (help-page-scroll *help*) lines)))

(defcommand close-help ()
  (:label "Close help")
  "Close help and go back to the terminal.

The shell kept running underneath. From Lisp, that's (setf *help* nil). Help also closes by
itself when you run a command that acts on the terminal, unless it's in *HELP-COMMANDS*."
  (setf *help* nil))

(defcommand help-next-line ()
  (:label "Down a line")
  "Go down a line in help.

SCROLL-HELP goes any number of lines. It does nothing if no help is open."
  (scroll-help 1))

(defcommand help-previous-line ()
  (:label "Up a line")
  "Go up a line in help.

SCROLL-HELP goes any number of lines, and a negative number is up. It does nothing if no help
is open."
  (scroll-help -1))

(defcommand help-next-page ()
  (:label "Down a page")
  "Go down a page in help.

The last line you could see is then the first one, so you don't lose your place. HELP-ROWS is
how many lines fit in the window."
  (scroll-help (1- (help-rows))))

(defcommand help-previous-page ()
  (:label "Up a page")
  "Go up a page in help.

The first line you could see is then the last one, so you don't lose your place. HELP-ROWS is
how many lines fit in the window."
  (scroll-help (- 1 (help-rows))))

(defcommand help-top ()
  (:label "Go to the start")
  "Go to the start of the help that's open.

It does nothing if no help is open. HELP-PAGE-SCROLL is the first line in view, counting from
0."
  (when *help* (setf (help-page-scroll *help*) 0)))

(defcommand help-bottom ()
  (:label "Go to the end")
  "Go to the end of the help that's open.

For a function or a variable, that's where its source is. It does nothing if no help is open."
  (when *help* (setf (help-page-scroll *help*) (length (help-lines)))))

(defcommand help-copy ()
  (:label "Copy this help")
  "Copy all of the help that's open.

That's the whole page, also the part that's out of view, without the line breaks that were only
made to fit the window. HELP-PAGE-TEXT has it as a string."
  (when *help*
    (setf (clipboard-text) (help-page-text *help*))
    (message "Copied this help")))

(defcommand help-source ()
  (:label "Open the source")
  "Open the source of what this help is about in your editor.

It only works for a page about a function, a variable or another definition, and says so if the
page isn't about one. If the name has several meanings, it opens the first on the page.
EDIT-DEFINITION does the work, and *EDITOR* is the program that opens files."
  (let ((symbol (and *help* (help-page-symbol *help*))))
    (if symbol
        (edit-definition symbol (first (help-kinds symbol)))
        (message "This help isn't about one definition"))))

;;; ---------------------------------------------------------------------------
;;; The commands after Option-H

(defun help-line (symbol &optional (kind (first (help-kinds symbol))))
  "How a list in help shows SYMBOL, as a string: its name, its kind and its first line of docs.

KIND is one of its HELP-KINDS, and the first of them if you leave it out."
  (let ((text (or (help-documentation symbol kind) "Not documented")))
    (format nil "~30A ~9A ~A" (help-name symbol) (string-downcase kind)
            (subseq text 0 (position #\Newline text)))))

(defun ask-for-help (prompt &rest options)
  "Ask for a name in the bottom bar with PROMPT, and show its help page.

OPTIONS are those of MATCHING-HELP, such as :KINDS, and decide what's in the list.
DESCRIBE-FUNCTION and the others like it call this."
  (let ((kinds (getf options :kinds)) (last-text nil) (found '()))
    (ask prompt 'show-symbol-help
         ;; Asked for on every frame, but it only changes when the text does.
         :candidates (lambda (text)
                       (unless (equal text last-text)
                         (setf found (apply 'matching-help text options)
                               last-text text))
                       found)
         ;; Something can be both a function and a variable: list the one asked for.
         :describe (lambda (symbol)
                     (help-line symbol (find-if (lambda (kind)
                                                  (or (null kinds) (member kind kinds)))
                                                (help-kinds symbol)))))))

(defcommand describe-symbol (&optional name)
  (:label "Describe anything")
  "Read about anything that has a name.

It asks for the name, and finds functions, macros, commands, variables, constants and types: of
Seance, init.lisp and plugins, and also of libghostty-vt and Common Lisp. *HELP-PACKAGES* says
where it looks. If a name has several meanings, the page has them all.

NAME is a symbol to read about without being asked: (describe-symbol 'cell)."
  (if name (show-symbol-help name) (ask-for-help "Describe: ")))

(defcommand describe-function (&optional name)
  (:label "Describe function")
  "Read about a function, macro or command.

The page has how to call it, its keys if it's a command, its documentation, and its source.
Press s there to open that in your editor.

NAME is a symbol to read about without being asked: (describe-function 'split-pane)."
  (if name
      (show-symbol-help name)
      (ask-for-help "Describe function: "
                    :kinds '(:command :function :macro :special-operator))))

(defcommand describe-variable (&optional name)
  (:label "Describe variable")
  "Read about a variable, and see its value.

The value is what it was when you asked, in the window you're in, and it's cut short if it's
long. The source shows what it was at first.

NAME is a symbol to read about without being asked: (describe-variable '*font-size*)."
  (if name
      (show-symbol-help name)
      (ask-for-help "Describe variable: " :kinds '(:variable :constant))))

(defcommand describe-command (&optional name)
  (:label "Describe command")
  "Read about a command.

It lists only commands, the functions that you can run by name or bind to a key. The page has
the command's keys, its documentation, and its source.

NAME is a symbol to read about without being asked: (describe-command 'paste)."
  (if name (show-symbol-help name) (ask-for-help "Describe command: " :kinds '(:command))))

(defcommand search-help ()
  (:label "Search documentation")
  "Find words in names and in what's written about them.

Type any words, in any order. It finds what has all of them, in the name or the docstring, and
Return shows the page. DESCRIBE-SYMBOL looks only at names, so it's better when you know the
name. From Lisp, MATCHING-HELP returns what it finds."
  (ask-for-help "Search help: " :documentation t))

(defun binding-text (binding &optional (label (binding-label binding)))
  "What a list of keys, such as which-key's, says about BINDING, as a string.

It's LABEL if there is one, which is what somebody wrote. If not, it's the command's name or
the expression, or how many keys follow. The second value is true if it was LABEL, so that a
list can show the others in another color."
  (values (cond (label)
                ((hash-table-p binding) (format nil "+~D more" (hash-table-count binding)))
                (t (command-name binding)))
          (and label t)))

(defun binding-line (binding &key (keymap *global-map*) (prefix ""))
  "How help lists BINDING, which is (keys . command) or (keys . keymap), as a string.

KEYMAP is where it's from. The line has the keys with PREFIX in front, their label, and the
command's name."
  (destructuring-bind (keys . command) binding
    (let ((label (key-label keymap keys)))
      (string-right-trim
       " " (if (and label command (symbolp command))
               (format nil "~12A ~26A ~A" (concatenate 'string prefix keys) label
                       (command-name command))
               (format nil "~12A ~A" (concatenate 'string prefix keys)
                       (binding-text command label)))))))

(defun binding-lines (keymap &key (prefix "") (if (constantly t)) with-prefixes)
  "How a help page lists the keys in KEYMAP, as a list of indented lines.

IF is a function that gets each key sequence and says whether to list it. PREFIX is put in
front of the keys. WITH-PREFIXES also lists keys that others follow, as for KEYMAP-BINDINGS."
  (loop for binding in (keymap-bindings keymap "" with-prefixes)
        when (funcall if (car binding))
          collect (indent (binding-line binding :keymap keymap :prefix prefix))))

(defun show-prefix-help (keys keymap)
  "Show a help page about KEYS, which others follow: what the group is for, and its keys.

KEYMAP has the keys that follow. DEFINE-PREFIX is what gives the group its description."
  (show-help (format nil "~A (prefix)~2%~A~2%Keys~%~{~A~^~%~}" keys
                     (indent (or (keymap-description keymap) "Not documented."))
                     (binding-lines keymap :prefix (concatenate 'string keys " ")
                                           :with-prefixes t))))

(defun show-binding-help (keys command)
  "Show what there is to read about COMMAND, which KEYS are bound to.

COMMAND can be anything that a key can have: a command, a keymap, or an expression, for
which the page has its description and its code. DESCRIBE-KEY calls this."
  (cond ((hash-table-p command) (show-prefix-help keys command))
        ((symbolp command) (show-symbol-help command keys))
        (t (let ((summary (command-summary command)))
             (show-help (format nil "~A (key)~2%~A~2%Runs~%~A" keys
                                (indent (if (string= summary "") "Not documented." summary))
                                (indent (command-name command))))))))

(defcommand describe-bindings ()
  (:label "List all keys")
  "List every key, and read about the one you choose.

Type part of the keys, the label or the command's name. A key that others follow is in the list
too, with a + before what its group is for, and choosing it lists the keys in the group.

These are the keys in *GLOBAL-MAP*, which includes the leader key's. HELP-FOR-HELP lists the
ones that work while help is open."
  (ask "Key: " (lambda (binding)
                 (show-binding-help (car binding) (cdr binding)))
       :candidates (lambda (text)
                     (remove-if-not (lambda (binding)
                                      (contains-words-p (split-words text)
                                                        (binding-line binding)))
                                    (keymap-bindings *global-map* "" t)))
       :describe 'binding-line))

(defcommand describe-key ()
  (:label "Describe key")
  "Read about what the next key you press does.

Press the whole sequence, such as the leader key, B and then K. The page says which command it
runs and which other keys do, and then has all there is to read about that command. If the key
isn't bound, the bottom bar says where it goes instead.

It works by setting *READ-KEY-FUNCTION*, which gets the next keys in place of their command.
KEY-BINDING says from Lisp what keys do."
  (read-key-to-describe 'show-binding-help))

(defcommand describe-key-briefly ()
  (:label "Say what key does")
  "Say what the next key you press does, in the bottom bar.

It gives the command's name and the first line of its docstring. DESCRIBE-KEY shows the whole
page."
  (read-key-to-describe (lambda (keys command)
                          (let ((summary (command-summary command)))
                            (message "~A runs ~A~@[: ~A~]" keys (command-name command)
                                     (when (string/= summary "") summary))))))

(defun read-key-to-describe (function)
  "Call FUNCTION with the next key sequence that's pressed and what it's bound to.

If it isn't bound, the bottom bar says what happens with it instead, and FUNCTION isn't
called. This returns right away. It sets *READ-KEY-FUNCTION*."
  (message "Describe key: press it now")
  (setf *read-key-function*
        (lambda (keys binding)
          (if binding
              (funcall function keys binding)
              (message "~A isn't bound, so it ~A" keys
                       (cond ((member keys *system-keys* :test #'string=)
                              "does what the system uses it for")
                             ((search "s-" keys) "does nothing")
                             (t "goes to the shell")))))))

(defcommand view-messages ()
  (:label "Show messages")
  "Read earlier messages and errors, newest first.

These are all the lines that the bottom bar has shown since Seance started, from *MESSAGES*.
For more about the last error, look at *LAST-ERROR*. To have errors open the debugger instead,
set *DEBUG-ON-ERROR* to T."
  (show-help (format nil "Messages~2%~{~A~^~%~}" (mapcar #'indent *messages*))))

(defcommand help-for-help ()
  (:label "List help keys")
  "List the keys for getting help, and the ones that work while it's open.

They're in *HELP-KEYS* and *HELP-MAP*, where DEFINE-KEY can add more."
  (show-help
   (format nil "Getting help~2%  ~@[Press ~A, then one of these.~2%~]~{~A~^~%~}~3%~
                While help is open~2%~{~A~^~%~}"
           (help-prefix) (binding-lines *help-keys*) (binding-lines *help-map*))))

(defun help-prefix ()
  "The key that *HELP-KEYS* follow, such as \"M-h\", as a string, or NIL if there's none.

If there are several, it's the shortest."
  (where-is *help-keys*))

;;; ---------------------------------------------------------------------------
;;; What nobody has written about yet

(defun structure-function-p (name)
  "Whether DEFSTRUCT made the function NAME to make, copy or recognize a structure.

Those need no docs, because the structure's say enough. The functions that read a slot don't
count, because there's something to say about a slot: see DOCUMENT-SLOTS."
  (let ((made (sb-int:info :function :source-transform name)))
    (and (consp made) (member (cdr made) '(:constructor :copier :predicate)) t)))

(defun missing-help (name kind)
  "What's still to be written about NAME as a KIND, one of its HELP-KINDS, as a list, or NIL.

The list can have \"label\", for a command, and \"docstring\"."
  (append (when (and (eq kind :command) (null (command-label name))) '("label"))
          (unless (or (help-documentation name kind)
                      (and (eq kind :function) (structure-function-p name)))
            '("docstring"))))

(defun undocumented (&optional (kinds '(:command :function :macro :variable :constant :type)))
  "What has no docstring, or no label if it's a command, as a list of (name kind . missing).

Missing is what MISSING-HELP says. It covers Seance itself, init.lisp and plugins, as far as
they're in the package seance. KINDS limits it to some of the HELP-KINDS. A plugin's tests
can check that it's NIL."
  (loop for name in (let ((*help-packages* '(:seance))) (help-symbols))
        append (loop for kind in (help-kinds name)
                     for missing = (when (member kind kinds) (missing-help name kind))
                     when missing collect (list* name kind missing))))

(defun undocumented-line (entry)
  "How FIND-UNDOCUMENTED lists ENTRY, one of UNDOCUMENTED, as a string.

It has the name, the kind, and what's missing."
  (destructuring-bind (name kind . missing) entry
    (format nil "~34A ~9A no ~{~A~^ or ~}" (help-name name) (string-downcase kind) missing)))

(defcommand find-undocumented ()
  (:label "Find missing docs")
  "List what still needs a docstring or a label, and open the source of the one you choose.

This is for writing docs, in Seance and in your own init.lisp and plugins. It asks the
running Lisp, so load a file again after writing them. Commands come first, since those are
the ones that people run into.

UNDOCUMENTED returns the same as a list, which a plugin's tests can check:
  (undocumented '(:command))"
  (let ((entries (append (undocumented '(:command))
                         (undocumented '(:function :macro :variable :constant :type)))))
    (if entries
        (ask "Not documented: " (lambda (entry) (edit-definition (first entry) (second entry)))
             :candidates (lambda (text)
                           (let ((words (split-words text)))
                             (remove-if-not (lambda (entry)
                                              (contains-words-p words
                                                                (undocumented-line entry)))
                                            entries)))
             :describe 'undocumented-line)
        (message "Everything is documented"))))
