;;;; help.lisp — reading about Seance inside Seance, on the keys after Option-H.
;;;;
;;;; It asks the running Lisp, not a list kept somewhere, so what init.lisp and
;;;; plugins define is here as soon as it's loaded. The first half looks things up
;;;; and returns plain strings. SHOW-HELP and what's below it puts one on screen.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; Looking things up

(defvar *help-packages* '(:seance :cl-libghostty :common-lisp)
  "Where help looks for names, in the order it lists them. All names are listed from
Seance's own package, and the exported ones from others.")

(defun help-kinds (symbol)
  "What SYMBOL is the name of: a list of :command, :function, :macro,
:special-operator, :variable, :constant and :type."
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
  "Every name there is help for."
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
  "SYMBOL the way you'd type it in init.lisp."
  (let ((*package* (find-package :seance)) (*print-case* :downcase))
    (prin1-to-string symbol)))

(defun slot-documentation (name)
  "If the function NAME reads a slot of an object, what the slot is documented to hold."
  (let ((function (fdefinition name)))
    (when (typep function 'generic-function)
      (loop for method in (sb-mop:generic-function-methods function)
            when (typep method 'sb-mop:standard-accessor-method)
              return (documentation (sb-mop:accessor-method-slot-definition method) t)))))

(defun help-documentation (symbol kind)
  "The docstring of SYMBOL as a KIND, one of its HELP-KINDS. NIL if it has none."
  (case kind
    ((:variable :constant) (documentation symbol 'variable))
    (:type (documentation symbol 'type))
    (t (or (documentation symbol 'function)
           (and (eq kind :function) (slot-documentation symbol))))))

(defun matching-help (text &key kinds documentation)
  "Names that contain every word of TEXT, an exact match first. KINDS limits what
they can be. With DOCUMENTATION, words can be in the docstring instead."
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
  "Every key sequence in KEYMAP and what it runs, as a sorted list of (keys . command).
WITH-PREFIXES also lists the keys that others follow, as (keys . keymap)."
  (sort (loop for key being the hash-keys of keymap using (hash-value binding)
              for keys = (concatenate 'string prefix key)
              when (or with-prefixes (not (hash-table-p binding)))
                collect (cons keys binding)
              when (hash-table-p binding)
                append (keymap-bindings binding (concatenate 'string keys " ") with-prefixes))
        #'string< :key #'car))

(defun help-definition-place (symbol kind)
  "Where SYMBOL was defined, in words."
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
  "The value of the variable SYMBOL as text, cut short if it's long."
  (if (boundp symbol)
      (let ((*package* (find-package :seance)) (*print-case* :downcase) (*print-pretty* t)
            (*print-length* 20) (*print-level* 4) (*print-lines* 12)
            (*print-right-margin* 76))
        (handler-case (prin1-to-string (symbol-value symbol))
          (error (condition) (format nil "can't be printed: ~A" (type-of condition)))))
      "not set"))

(defun plain-names (form)
  "FORM without the package prefixes that another library's argument names print with."
  (cond ((consp form) (cons (plain-names (car form)) (plain-names (cdr form))))
        ((and (symbolp form)
              (not (member (symbol-package form)
                           (mapcar #'find-package '(:seance :common-lisp :keyword)))))
         (make-symbol (symbol-name form)))
        (t form)))

(defun help-call (symbol)
  "How to call the function or macro SYMBOL, such as (row-text row &optional start)."
  (let ((*package* (find-package :seance)) (*print-case* :downcase) (*print-pretty* nil)
        (*print-gensym* nil))
    (prin1-to-string (cons symbol (plain-names (ignore-errors
                                                (sb-introspect:function-lambda-list
                                                 symbol)))))))

(defun help-slots (symbol)
  "The slots of the class SYMBOL, a line for each, or NIL."
  (let ((class (find-class symbol)))
    (when (typep class '(or standard-class structure-class))
      (sb-mop:finalize-inheritance class)
      (format nil "~{~A~^~%~}"
              (loop for slot in (sb-mop:class-slots class)
                    collect (format nil "~(~A~)~@[: ~A~]" (sb-mop:slot-definition-name slot)
                                    ;; Slots of a DEFSTRUCT can't have any.
                                    (when (typep class 'standard-class)
                                      (documentation slot t))))))))

(defun indent (text)
  "TEXT with two spaces before each line."
  (format nil "~{~:[  ~A~;~*~]~^~%~}"
          (loop for line in (uiop:split-string text :separator '(#\Newline))
                collect (string= "" (string-trim " " line))
                collect line)))

(defun help-section (symbol kind)
  "What there is to read about SYMBOL as a KIND, one of its HELP-KINDS."
  (let ((parts
          (list (case kind
                  ((:variable :constant) (format nil "Value: ~A" (help-value symbol)))
                  (:type nil)
                  (t (help-call symbol)))
                (when (eq kind :command)
                  (format nil "Keys: ~:[none~;~:*~{~A~^, ~}~]"
                          (loop for (keys . command) in (append (keymap-bindings *global-map*)
                                                                (keymap-bindings *help-map*))
                                when (eq command symbol)
                                  collect keys into found
                                finally (return (remove-duplicates found :test #'string=)))))
                (or (help-documentation symbol kind) "It has no documentation.")
                (when (eq kind :type)
                  (let ((slots (help-slots symbol)))
                    (when (and slots (string/= slots ""))
                      (format nil "Slots:~%~A" (indent slots)))))
                (help-definition-place symbol kind))))
    (format nil "~A (~(~A~))~2%~{~A~^~2%~}" (help-name symbol)
            (substitute #\Space #\- (symbol-name kind))
            (mapcar #'indent (remove nil parts)))))

(defun help-text (symbol)
  "Everything there is to read about SYMBOL, as one string."
  (format nil "~{~A~^~3%~}" (mapcar (lambda (kind) (help-section symbol kind))
                                    (help-kinds symbol))))

;;; ---------------------------------------------------------------------------
;;; Showing it. Help covers the terminal until you close it, and the shell keeps
;;; running underneath. SHOW-HELP is the only way in, so replace that to show
;;; help somewhere else.

(defstruct help-page
  text                     ; lines that don't start with a space are headings
  symbol                   ; what it's about, or NIL
  (scroll 0))              ; the first line in view

(defvar *help-map* (make-keymap)
  "Keys while help is open. Any other bound key works as usual, and closes help first
unless its command is in *HELP-COMMANDS*.")

(defvar *help-keys* (make-keymap)
  "The keys for getting help, which follow Option-H. To have them after another key as well:
(define-key *global-map* \"s-h\" *help-keys*).")

(defvar *help-commands*
  '(eval-expression find-function bigger-text smaller-text next-theme screenshot)
  "Commands that leave help open, besides those in *HELP-MAP* and *HELP-KEYS*.")

(defun show-help (text &optional symbol)
  "Show TEXT until it's closed. SYMBOL is what it's about, if it's about one."
  (setf *help* (make-help-page :text text :symbol symbol))
  nil)

(defun show-symbol-help (symbol)
  (if (help-kinds symbol)
      (show-help (help-text symbol) symbol)
      (message "~A isn't defined" (help-name symbol))))

(defun wrap-line (line width)
  "LINE as a list of lines of at most WIDTH characters, broken at spaces."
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
  "How many lines of help fit in the window."
  (max 1 (floor (- (bar-y) (* 2 *padding*)) *cell-height*)))

(defun help-lines ()
  "The open help as a list of lines that fit in the window."
  (let ((width (max 10 (floor (- (window-width) (* 2 *padding*)) *cell-width*))))
    (loop for line in (uiop:split-string (help-page-text *help*) :separator '(#\Newline))
          append (wrap-line line width))))

(defun draw-help ()
  "Draw the open help where the terminal would be."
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
  "The text of the bottom bar while help is open."
  (let ((below (- (length (help-lines)) (help-page-scroll *help*) (help-rows))))
    (format nil "Help~@[  ~D more line~:P~]   q close~:[~;  s source~]~@[  ~A more help~]"
            (when (plusp below) below) (help-page-symbol *help*) (where-is 'help-for-help))))

(defun scroll-help (lines)
  "Move LINES down in the open help. Negative goes up."
  (when *help* (incf (help-page-scroll *help*) lines)))

(defcommand close-help ()
  "Close help and go back to the terminal."
  (setf *help* nil))

(defcommand help-next-line () "Go down a line in help." (scroll-help 1))
(defcommand help-previous-line () "Go up a line in help." (scroll-help -1))
(defcommand help-next-page () "Go down a page in help." (scroll-help (1- (help-rows))))
(defcommand help-previous-page () "Go up a page in help." (scroll-help (- 1 (help-rows))))

(defcommand help-top ()
  "Go to the start of the help that's open."
  (when *help* (setf (help-page-scroll *help*) 0)))

(defcommand help-bottom ()
  "Go to the end of the help that's open."
  (when *help* (setf (help-page-scroll *help*) (length (help-lines)))))

(defcommand help-copy ()
  "Copy all of the help that's open."
  (when *help*
    (setf (clipboard-text) (help-page-text *help*))
    (message "Copied this help")))

(defcommand help-source ()
  "Open the source of what the open help is about in your editor."
  (let ((symbol (and *help* (help-page-symbol *help*))))
    (if symbol
        (edit-definition symbol (first (help-kinds symbol)))
        (message "This help isn't about one definition"))))

;;; ---------------------------------------------------------------------------
;;; The commands after Option-H

(defun help-line (symbol &optional (kind (first (help-kinds symbol))))
  "How a name is listed when help asks for one."
  (let ((text (or (help-documentation symbol kind) "")))
    (format nil "~30A ~9A ~A" (help-name symbol) (string-downcase kind)
            (subseq text 0 (position #\Newline text)))))

(defun ask-for-help (prompt &rest options)
  "Ask for a name and show its help. OPTIONS are the ones of MATCHING-HELP."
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
  "Read about anything that has a name."
  (if name (show-symbol-help name) (ask-for-help "Describe: ")))

(defcommand describe-function (&optional name)
  "Read about a function, macro or command."
  (if name
      (show-symbol-help name)
      (ask-for-help "Describe function: "
                    :kinds '(:command :function :macro :special-operator))))

(defcommand describe-variable (&optional name)
  "Read about a variable and see its value."
  (if name
      (show-symbol-help name)
      (ask-for-help "Describe variable: " :kinds '(:variable :constant))))

(defcommand describe-command (&optional name)
  "Read about a command."
  (if name (show-symbol-help name) (ask-for-help "Describe command: " :kinds '(:command))))

(defcommand search-help ()
  "Find words in names and in what's written about them."
  (ask-for-help "Search help: " :documentation t))

(defun binding-text (command)
  "How what a key is bound to is listed, a keymap included: what it is, and what it's for.
An expression that has a description is listed as only that."
  (if (hash-table-p command)
      (format nil "~24A ~@[~A~]" (format nil "+~D more" (hash-table-count command))
              (keymap-description command))
      (let ((summary (command-summary command)))
        (cond ((symbolp command) (format nil "~24A ~A" (command-name command) summary))
              ((string= summary "") (command-name command)) ; there's room for all of it
              ((key-action-p command) summary)
              (t (format nil "~24A ~A" (command-name command 24) summary))))))

(defun binding-line (binding)
  "How (keys . command), or (keys . keymap), is listed."
  (format nil "~12A ~A" (car binding) (binding-text (cdr binding))))

(defun show-prefix-help (keys keymap)
  "Show what the keys after KEYS, the ones in KEYMAP, are for, and list them."
  (show-help (format nil "~A (prefix)~2%~A~2%~{~A~^~%~}" keys
                     (indent (or (keymap-description keymap) "It has no description."))
                     (mapcar (lambda (binding) (indent (binding-line binding)))
                             (keymap-bindings keymap (concatenate 'string keys " ") t)))))

(defun show-binding-help (keys command)
  "Show what there is to read about COMMAND, which KEYS are bound to."
  (cond ((hash-table-p command) (show-prefix-help keys command))
        ((symbolp command) (show-symbol-help command))
        (t (let ((summary (command-summary command)))
             (show-help (format nil "~A (key)~2%~A~2%  Runs: ~A" keys
                                (indent (if (string= summary "")
                                            "It has no description."
                                            summary))
                                (command-name command)))))))

(defcommand describe-bindings ()
  "List every key, and read about the one you choose."
  (ask "Key: " (lambda (binding)
                 (show-binding-help (car binding) (cdr binding)))
       :candidates (lambda (text)
                     (remove-if-not (lambda (binding)
                                      (contains-words-p (split-words text)
                                                        (binding-line binding)))
                                    (keymap-bindings *global-map* "" t)))
       :describe 'binding-line))

(defcommand describe-key ()
  "Read about what the next key you press does."
  (read-key-to-describe 'show-binding-help))

(defcommand describe-key-briefly ()
  "Say what the next key you press does, in the bottom bar."
  (read-key-to-describe (lambda (keys command)
                          (let ((summary (command-summary command)))
                            (message "~A runs ~A~@[: ~A~]" keys (command-name command)
                                     (when (string/= summary "") summary))))))

(defun read-key-to-describe (function)
  "Call FUNCTION with the next key sequence and its command, if it has one."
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
  "Read earlier messages and errors, newest first."
  (show-help (format nil "Messages~2%~{~A~^~%~}" (mapcar #'indent *messages*))))

(defcommand help-for-help ()
  "List the keys for getting help."
  (flet ((lines (keymap)
           (mapcar (lambda (binding) (indent (binding-line binding)))
                   (keymap-bindings keymap))))
    (show-help
     (format nil "Getting help~2%  ~@[Press ~A, then one of these.~2%~]~{~A~^~%~}~3%~
                  While help is open~2%~{~A~^~%~}"
             (help-prefix) (lines *help-keys*) (lines *help-map*)))))

(defun help-prefix ()
  "The key that *HELP-KEYS* follow, or NIL if there's none."
  (where-is *help-keys*))
