;;;; develop.lisp — changing Seance while it runs: evaluating Lisp, finding source,
;;;; loading files again, plugins, and the server that Emacs connects to.

(in-package :seance)

(defvar *lisp-history* '()
  "What you typed at EVAL-EXPRESSION, the newest first, as a list of strings.

The up arrow there goes through it. It starts empty each time Seance does.")

(defcommand eval-expression ()
  (:label "Evaluate Lisp")
  "Evaluate a Lisp expression inside the running terminal.

It's read in the package seance, so every function and variable of Seance is there by its plain
name. What it returns shows in the bottom bar, and so does an error, which changes nothing
else. Only the first expression on the line counts.

*TERMINAL*, *PANE* and *WINDOW* are the ones you're in. The up arrow brings back earlier lines
from *LISP-HISTORY*. Definitions last until Seance quits, so put the ones to keep in init.lisp."
  (ask "Lisp: "
       (lambda (text)
         (let ((*package* (find-package :seance)))
           (message "~{~S~^, ~}"
                    (multiple-value-list (eval (read-from-string text))))))
       :history '*lisp-history*))

;;; ---------------------------------------------------------------------------
;;; Opening source files

(defvar *editor* '(#+darwin "/opt/homebrew/bin/emacsclient" #-darwin "emacsclient" "-n")
  "The command that opens a file: a list with a program and its arguments.

In an argument, {file} and {line} are filled in. If none has {file}, +LINE and the file go
at the end, which is what Emacs and vi expect. For VS Code:
  (setf *editor* '(\"/usr/local/bin/code\" \"--goto\" \"{file}:{line}\"))

Give the program's full name, or else it has to be on Seance's PATH, which is a short one
for an app on a Mac. At first it's emacsclient. If it fails, *FALLBACK-EDITOR* opens the
file.")

(defvar *fallback-editor* '#+darwin ("/usr/bin/open" "-t") #-darwin ("xdg-open")
  "The command that opens a file when *EDITOR* fails, such as when no Emacs server is running.

It's a list with a program and its arguments, and the file goes at the end. It isn't told
the line. At first it's the system's own way to open a text file.")

(defun run-editor (command &rest arguments)
  "Run COMMAND, a list with a program and its arguments, with more ARGUMENTS after those.

It waits until the program is done. Returns whether that went well, and what it printed on
one line, or why it couldn't be run."
  (handler-case
      (let* ((output (make-string-output-stream))
             (process (sb-ext:run-program (first command) (append (rest command) arguments)
                                          :search t :output output :error output)))
        (values (eql 0 (sb-ext:process-exit-code process))
                (format nil "~{~A~^ ~}"
                        (split-words (substitute #\Space #\Newline
                                                 (get-output-stream-string output))))))
    (error (condition) (values nil (princ-to-string condition)))))

(defun fill-in (argument file line)
  "ARGUMENT, one of *EDITOR*'s, with FILE and LINE in place of {file} and {line}.

Each is replaced once. An argument without them comes back as it is."
  (flet ((put (value name text)
           (let ((start (search name text)))
             (if start
                 (concatenate 'string (subseq text 0 start) value
                              (subseq text (+ start (length name))))
                 text))))
    ;; The file goes last, since its name can hold anything.
    (put file "{file}" (put (princ-to-string line) "{line}" argument))))

(defun emacs-window-p ()
  "Go to a window of the Emacs that *EDITOR* talks to, and return whether it has one.

Emacs that was started as a daemon may have no window. It then opens files without showing
them anywhere, and says that went well. So EDITOR-COMMAND asks for a new window if this is
NIL."
  (multiple-value-bind (worked answer)
      ;; With -n it wouldn't wait for the answer.
      (run-editor (remove-if (lambda (argument)
                               (or (string= argument "-n") (find #\{ argument)))
                             *editor*)
                  "-e"
                  "(let ((frame (seq-find (lambda (f) (and (display-graphic-p f)
                                                           (frame-visible-p f)))
                                          (frame-list))))
                     (when frame (select-frame-set-input-focus frame) t))")
    (and worked (string= answer "t"))))

(defun editor-command (file line)
  "The command that opens FILE at LINE, as a list with a program and its arguments.

It's *EDITOR* with those filled in. For emacsclient, this also makes sure that there's a
window to see the file in, which can take a moment."
  (let ((command *editor*))
    (unless (some (lambda (argument) (search "{file}" argument)) command)
      (setf command (append command '("+{line}" "{file}"))))
    (when (and (string= (file-namestring (first command)) "emacsclient")
               (not (member "-c" command :test #'string=))
               (not (emacs-window-p)))
      (setf command (list* (first command) "-c" (rest command)))) ; in a new window
    (mapcar (lambda (argument) (fill-in argument file line)) command)))

(defun open-in-editor (file line)
  "Open FILE at LINE, wait until that's done, and return what to say about it.

It uses *EDITOR*, and *FALLBACK-EDITOR* if that fails. EDIT-FILE does this without making
the terminal wait."
  (let ((program (first *editor*)))
    (multiple-value-bind (worked problem) (run-editor (editor-command file line))
      (cond (worked (format nil "Opened ~A" file))
            ((run-editor *fallback-editor* file)
             (format nil "Opened ~A without ~A: ~A" file (file-namestring program) problem))
            (t (format nil "Couldn't open ~A: ~A" file problem))))))

(defun edit-file (file &optional (line 1))
  "Open FILE at LINE in your editor, and say in the bottom bar how that went.

FILE is a string or a pathname, and LINE is 1 if you leave it out. It returns right away,
and a thread does the rest. *EDITOR* is the program that opens the file."
  (let ((file (namestring file)))
    (message "Opening ~A" file)
    ;; Emacs can take a while, and the terminal shouldn't wait for it.
    (sb-thread:make-thread
     (lambda ()
       (reporting-errors ("Editor")
         (let ((result (open-in-editor file line)))
           (with-lock (message "~A" result)))))
     :name "editor")))

(defun next-form-start (text position)
  "Where the next form in TEXT starts, from POSITION on, or NIL if there are no more.

It skips comments, and forms that #+ or #- says are for another system. For one that's for
this system, it's where the #+ starts."
  (loop
    (let ((start (position-if-not (lambda (character)
                                    (member character '(#\Space #\Tab #\Newline #\Return #\Page)))
                                  text :start position)))
      (flet ((at-p (prefix)
               (eql start (search prefix text :start2 start
                                              :end2 (min (length text) (+ start 2))))))
        (cond ((null start) (return nil))
              ((at-p ";") (setf position (or (position #\Newline text :start start)
                                             (length text))))
              ((at-p "#|") (setf position (+ 2 (or (search "|#" text :start2 start)
                                                   (- (length text) 2)))))
              ((or (at-p "#+") (at-p "#-"))
               (multiple-value-bind (feature end)
                   (let ((*package* (find-package :keyword)))
                     (read-from-string text t nil :start (+ start 2)))
                 (if (eq (at-p "#+") (and (uiop:featurep feature) start))
                     (return start)
                     (setf position (nth-value 1 (let ((*read-suppress* t))
                                                   (read-from-string text t nil
                                                                     :start end)))))))
              (t (return start)))))))

(defun source-forms (text)
  "The top-level forms in TEXT, which is what a Lisp file says, as a list of (form start end).

TEXT from start to end is how the form is written. IN-PACKAGE counts for the forms after it,
as when the file is loaded. Nothing is evaluated, unless there's a #. in TEXT. It's an error
if TEXT can't be read."
  (let ((*package* (find-package :seance)))
    (loop with position = 0
          for start = (next-form-start text position)
          while start
          collect (multiple-value-bind (form end)
                        (read-from-string text t nil :start start :preserve-whitespace t)
                    (when (and (consp form) (eq 'in-package (first form)))
                      (setf *package* (or (find-package (second form)) *package*)))
                    (setf position end)
                    (list form start end)))))

(defun line-of-form (file index)
  "The line of FILE where its top-level form number INDEX starts.

Forms count from 0, and lines from 1. It's 1 if there's no such form."
  (let* ((text (uiop:read-file-string file))
         (start (second (nth index (source-forms text)))))
    (1+ (count #\Newline text :end (or start 0)))))

(defun definition-place (name &optional (kind :function))
  "Where NAME is defined as a KIND, one of its HELP-KINDS, as three values, or NIL.

They're the file, the number of the form in it, and the file it was compiled from, which may
not be on this computer. It's NIL if NAME wasn't defined in a file that's here, for example
because you evaluated it."
  (loop for type in (case kind
                      ((:variable :constant) '(:variable :constant))
                      (:type '(:class :structure :condition))
                      ;; A slot's accessor is only known as a method.
                      (t '(:function :macro :generic-function :method)))
        do (dolist (source (ignore-errors
                            (sb-introspect:find-definition-sources-by-name name type)))
             (let* ((file (sb-introspect:definition-source-pathname source))
                    (ours (and file (ignore-errors (probe-file (local-source file))))))
               (when ours
                 (return-from definition-place
                   (values ours
                           (first (sb-introspect:definition-source-form-path source))
                           file)))))))

(defun defines-p (form name)
  "Whether FORM looks like the definition of NAME, such as (defun name ...).

It only looks at the second part of FORM, which can also be a list that starts with NAME."
  (and (consp form) (consp (rest form))
       (or (eq name (second form))
           (and (consp (second form)) (eq name (first (second form))))))) ; as in DEFSTRUCT

(defun source-text (name &optional (kind :function))
  "The Lisp code that defines NAME as a KIND, one of its HELP-KINDS, as a string, or NIL.

It's as written in its file, with comments. For what you evaluated without a file, it's how
Lisp remembers it. What a macro or a DEFCLASS made has no code of its own, so then it's the
form that made it. Help shows this at the end of a page.

It reads the file as it is now. If that changed since it was loaded, the form is looked up
by its name."
  (multiple-value-bind (file index) (definition-place name kind)
    (if file
        ;; Another library's file, or SBCL's own, may not make sense to read from here.
        (handler-case
            (let* ((text (uiop:read-file-string file))
                   (forms (handler-bind ((warning #'muffle-warning)) (source-forms text)))
                   (form (nth (or index 0) forms)))
              ;; The file may have changed since it was loaded, so look for the name first.
              (unless (and form (defines-p (first form) name))
                (setf form (or (find-if (lambda (form) (defines-p (first form) name)) forms)
                               form)))
              (when form (subseq text (second form) (third form))))
          (error () nil))
        (when (member kind '(:function :command))
          (evaluated-source-text name)))))

(defun evaluated-source-text (name)
  "The function NAME as Lisp remembers it, for one that was evaluated and not loaded, or NIL.

That's a string without comments and in Lisp's own layout. SOURCE-TEXT calls this if there's
no file."
  (let ((code (ignore-errors (function-lambda-expression (fdefinition name)))))
    (when code
      (destructuring-bind (arguments &rest body) (rest code)
        ;; SBCL 2.7 adds a declaration of its own, which older ones don't have a symbol for.
        (setf body (remove-if (lambda (form)
                                (and (consp form) (eq 'declare (first form))
                                     (consp (second form)) (symbolp (first (second form)))
                                     (string= "LAMBDA-FOR-DEFUN" (first (second form)))))
                              body))
        (let ((block (first (last body))))
          (when (and (consp block) (eq 'block (first block)))
            (setf body (append (butlast body) (cddr block)))))
        (let ((*package* (find-package :seance)) (*print-case* :downcase) (*print-pretty* t)
              (*print-right-margin* 88) (*print-length* nil) (*print-level* nil))
          (prin1-to-string `(defun ,name ,arguments ,@body)))))))

(defun matching-line (line file other)
  "The line of OTHER that says the same as line number LINE of FILE, or 1 if none does.

It finds a definition in a file that may have changed since the app was built."
  (let ((text (nth (1- line) (uiop:read-file-lines file))))
    (1+ (or (position text (uiop:read-file-lines other) :test #'equal) 0))))

(defun edit-definition (name &optional (kind :function))
  "Open the source of NAME in your editor, at the line where it's defined.

KIND says which definition, if NAME has several: it's one of its HELP-KINDS. In Seance.app,
this opens the file that the app was built from if it's on this computer, and otherwise the
app's own copy, which is read-only. If NAME wasn't defined in a file that's here, the bottom
bar says so."
  (multiple-value-bind (file form original) (definition-place name kind)
    (if file
        ;; Another library's file may not make sense to read from here.
        (let ((line (or (and form (ignore-errors (line-of-form file form))) 1))
              (original (ignore-errors (probe-file original))))
          (if (and original (not (equal original file)))
              ;; It may have changed since the app was built.
              (edit-file original (or (ignore-errors (matching-line line file original)) 1))
              (edit-file file line)))
        (message "~(~A~) wasn't defined in a file that's here" name))))

(defcommand find-function ()
  (:label "Open command's source")
  "Choose a command, and open its source in your editor.

It opens the file at the line where the command is defined. In Seance.app that's the file the
app was built from, if it's on this computer, or else the app's own copy, which is read-only.

EDIT-DEFINITION does it for any function, variable or type, and so does s in its help page.
*EDITOR* is the program that opens files."
  (ask "Find function: " 'edit-definition
       :candidates 'matching-commands :describe 'command-line))

(defcommand edit-init ()
  (:label "Edit init.lisp")
  "Open init.lisp, your configuration, in your editor.

The file is *INIT-FILE*, in ~/.config/seance/ unless XDG_CONFIG_HOME says otherwise. *EDITOR*
is the program that opens it, and *FALLBACK-EDITOR* the one that does if that fails. After
saving the file, RELOAD-INIT makes your changes count."
  (edit-file *init-file*))

;;; ---------------------------------------------------------------------------
;;; Loading files again

(defun load-quietly (file)
  "Load FILE, a Lisp file, without the warnings about things that are defined again.

It's read in the package seance, so the file doesn't need an IN-PACKAGE. An error in it
isn't caught here. RELOAD-INIT and the plugins use this."
  (let ((*package* (find-package :seance)))
    (handler-bind ((warning #'muffle-warning))
      (load file))))

(defcommand reload-init ()
  (:label "Reload init.lisp")
  "Load init.lisp again, and with it the plugins it uses.

Seance and its shells keep running. If something in the file fails, the bottom bar says what,
and the rest of the file isn't loaded. A plugin that fails doesn't stop the rest.

It only adds and replaces. A key, hook or function that you took out of the file is still there
until you restart, and DEFVAR doesn't change a variable that already has a value: use SETF."
  (let ((before *messages*))
    (load-quietly *init-file*)
    ;; Leave a plugin's error in view.
    (when (eq before *messages*)
      (message "Loaded ~A" (file-namestring *init-file*)))))

(defvar *source-files*
  ;; Loading sdl.lisp again would load the C libraries twice, and the others
  ;; have nothing to restore.
  (loop for file in (asdf:component-children (asdf:find-system :seance))
        for name = (asdf:component-name file)
        unless (or (member name '("package" "sdl" "app") :test #'string=)
                   (not (uiop:featurep (or (asdf::component-if-feature file) :common-lisp))))
          collect name)
  "The files that RESTORE-FUNCTIONS loads, as a list of names such as \"draw\".

They're in the order of seance.asd, without the ones that have nothing to restore, or that
are for another system.")

(defcommand restore-functions ()
  (:label "Restore Seance's functions")
  "Undo live changes, by loading Seance's own functions again.

This is for when you've replaced a function of Seance and want the original back. It loads the
files in *SOURCE-FILES*. The default keys come back as well, so RELOAD-INIT afterwards for
yours.

Your shells keep running, and settings made with DEFVAR keep their values. Functions that you
added yourself stay. Advice does too: UNADVISE takes that off."
  (dolist (name *source-files*)
    (load-quietly (source-file name)))
  (message "Seance's functions are back to how they are in src/~@[. ~A loads init.lisp again~]"
           (where-is 'reload-init)))

;;; ---------------------------------------------------------------------------
;;; Plugins: a file, or a folder with an ASDF system, in plugins/ next to init.lisp

(defvar *plugins* '()
  "The names of the plugins that init.lisp uses, for RELOAD-PLUGIN to list.

USE-PLUGIN adds to it, also if the plugin fails to load.")

(defun plugin-file (name)
  "The file to load for the plugin NAME, as a pathname.

In the folder plugins/ next to init.lisp, it's NAME/NAME.asd if there is one, and otherwise
NAME.lisp. The second doesn't have to be there."
  (flet ((file (control)
           (merge-pathnames (format nil control (string-downcase name)) (config-directory))))
    (or (probe-file (file "plugins/~A/~:*~A.asd"))
        (file "plugins/~A.lisp"))))

(defun load-plugin (name)
  "Load the plugin NAME from source, all of it.

One with a NAME.asd is loaded with ASDF, which may load other libraries as well. Every file
is loaded, also those that haven't changed, because the plugin could have old copies of
Seance's macros. It's an error if that fails. USE-PLUGIN is the one for init.lisp."
  (let ((file (plugin-file name)))
    (if (string= (pathname-type file) "asd")
        (handler-bind ((warning #'muffle-warning))
          (asdf:load-asd file)
          (asdf:operate 'asdf:load-source-op (string-downcase name) :force t))
        (load-quietly file))))

(defun use-plugin (name)
  "Load the plugin called NAME, a keyword such as :which-key, and return NAME.

  (use-plugin :which-key)

It's in the folder plugins/ next to init.lisp: see PLUGIN-FILE. If it fails, the bottom bar
says so and this returns NIL, so the rest of init.lisp still loads."
  (with-lock
    (pushnew name *plugins* :test #'string-equal)
    (reporting-errors ((format nil "Plugin ~(~A~)" name))
      (load-plugin name)
      name)))

(defun matching-plugins (text)
  "The plugins in *PLUGINS* that have TEXT in their name, in any case, as a list.

RELOAD-PLUGIN lists these."
  (remove-if-not (lambda (name) (search text (string name) :test #'char-equal)) *plugins*))

(defcommand reload-plugin ()
  (:label "Reload plugin")
  "Choose a plugin, and load it again after editing it.

It loads all of the plugin's files from source, with USE-PLUGIN. The list has the plugins that
init.lisp uses. If loading fails, the bottom bar says why, and what was defined up to there
counts.

It only adds and replaces, like RELOAD-INIT, so what you took out of the plugin is still there
until you restart."
  (ask "Reload plugin: "
       (lambda (name)
         (when (use-plugin name) (message "Loaded ~(~A~)" name)))
       :candidates 'matching-plugins :describe 'string-downcase))

;;; ---------------------------------------------------------------------------
;;; Connecting from Emacs

(defvar *slynk-port* 4005
  "The port where Emacs connects with M-x sly-connect, or NIL for no server.

Set it in init.lisp. If the port is taken, START-EDITOR-SERVER tries the next ones, says
which one it is and puts that in here. Setting it later does nothing by itself.")

(defun start-editor-server ()
  "Let Emacs connect to this Lisp, on *SLYNK-PORT*.

It calls the function START-SLYNK from your ~/.sbclrc, and does nothing if there's none. It
runs once at startup, after init.lisp. Whoever can reach the port can run anything as you,
and it's only open to this computer unless START-SLYNK says otherwise."
  (let ((start-slynk (find-symbol "START-SLYNK" :cl-user)))
    (when (and *slynk-port* start-slynk (fboundp start-slynk))
      (loop for port from *slynk-port* repeat 10
            do (handler-case
                   (let ((*standard-output* (make-broadcast-stream)))
                     (funcall start-slynk :port port)
                     (redraw-after-evaluating)
                     (unless (= port *slynk-port*)
                       (message "Port ~D is taken, so Emacs can connect on port ~D"
                                *slynk-port* port))
                     (return (setf *slynk-port* port)))
                 (sb-bsd-sockets:address-in-use-error ())
                 (error (condition)
                   (return (message "No server for Emacs: ~A" condition))))))))

(defun redraw-after-evaluating ()
  "Have Seance draw each time Emacs has had something evaluated.

That may change what's on screen, and Seance otherwise wouldn't know. START-EDITOR-SERVER
calls this once the server is there."
  (let ((hook (find-symbol "*PRE-REPLY-HOOK*" (or (find-package :slynk) :cl))))
    (when (and hook (boundp hook))
      (pushnew 'redraw-after-other-thread (symbol-value hook)))))
