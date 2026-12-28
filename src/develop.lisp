;;;; develop.lisp — changing Seance while it runs: evaluating Lisp, finding source,
;;;; loading files again, plugins, and the server that Emacs connects to.

(in-package :seance)

(defvar *lisp-history* '())

(defcommand eval-expression ()
  "Evaluate Lisp inside the running terminal."
  (ask "Lisp: "
       (lambda (text)
         (let ((*package* (find-package :seance)))
           (message "~{~S~^, ~}"
                    (multiple-value-list (eval (read-from-string text))))))
       :history '*lisp-history*))

;;; ---------------------------------------------------------------------------
;;; Opening source files

(defvar *editor* '(#+darwin "/opt/homebrew/bin/emacsclient" #-darwin "emacsclient" "-n")
  "The command that opens a file: a program, with its folder, and its arguments. Without a
folder it has to be on Seance's PATH, which on a Mac is a short one. {file}
and {line} in an argument are filled in. Without {file}, +LINE and the file go at the
end, which is what Emacs and vi expect.")

(defvar *fallback-editor* '#+darwin ("/usr/bin/open" "-t") #-darwin ("xdg-open")
  "Opens a file when *EDITOR* fails, such as when no Emacs server is running.")

(defun run-editor (command &rest arguments)
  "Run COMMAND, a program and its arguments, with more ARGUMENTS. Returns whether it
worked, and what it printed."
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
  "ARGUMENT of *EDITOR* with {file} and {line} replaced."
  (flet ((put (value name text)
           (let ((start (search name text)))
             (if start
                 (concatenate 'string (subseq text 0 start) value
                              (subseq text (+ start (length name))))
                 text))))
    ;; The file goes last, since its name can hold anything.
    (put file "{file}" (put (princ-to-string line) "{line}" argument))))

(defun emacs-window-p ()
  "Go to a window of the Emacs that *EDITOR* talks to. NIL if it has none: started as a
daemon, Emacs opens files without showing them anywhere, and says that went well."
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
  "*EDITOR* as the command that opens FILE at LINE."
  (let ((command *editor*))
    (unless (some (lambda (argument) (search "{file}" argument)) command)
      (setf command (append command '("+{line}" "{file}"))))
    (when (and (string= (file-namestring (first command)) "emacsclient")
               (not (member "-c" command :test #'string=))
               (not (emacs-window-p)))
      (setf command (list* (first command) "-c" (rest command)))) ; in a new window
    (mapcar (lambda (argument) (fill-in argument file line)) command)))

(defun open-in-editor (file line)
  "Open FILE at LINE, wait until that's done, and return what to say about it."
  (let ((program (first *editor*)))
    (multiple-value-bind (worked problem) (run-editor (editor-command file line))
      (cond (worked (format nil "Opened ~A" file))
            ((run-editor *fallback-editor* file)
             (format nil "Opened ~A without ~A: ~A" file (file-namestring program) problem))
            (t (format nil "Couldn't open ~A: ~A" file problem))))))

(defun edit-file (file &optional (line 1))
  "Open FILE at LINE in your editor, and say in the bottom bar how that went."
  (let ((file (namestring file)))
    (message "Opening ~A" file)
    ;; Emacs can take a while, and the terminal shouldn't wait for it.
    (sb-thread:make-thread
     (lambda ()
       (reporting-errors ("Editor")
         (let ((result (open-in-editor file line)))
           (with-lock (message "~A" result)))))
     :name "editor")))

(defun line-of-form (file index)
  "The line where top-level form number INDEX of FILE starts."
  (with-open-file (in file)
    (let ((*package* (find-package :seance)))
      (loop repeat index do (read in nil))
      (peek-char t in nil)
      (let ((end (file-position in)))
        (file-position in 0)
        (1+ (loop repeat end count (eql (read-char in nil) #\Newline)))))))

(defun definition-place (name &optional (kind :function))
  "The file where NAME is defined as a KIND, one of its HELP-KINDS, the number of the
form in it, and the file it was compiled from, which may not be here. NIL if it isn't
from a file that's here."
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

(defun matching-line (line file other)
  "The line of OTHER that says the same as line number LINE of FILE, or 1."
  (let ((text (nth (1- line) (uiop:read-file-lines file))))
    (1+ (or (position text (uiop:read-file-lines other) :test #'equal) 0))))

(defun edit-definition (name &optional (kind :function))
  "Open the source of NAME in your editor. In Seance.app, that's the file the app was
built from if this Mac has it, and otherwise the app's own copy, which is read-only."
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
  "Open the source of a command in your editor."
  (ask "Find function: " 'edit-definition
       :candidates 'matching-commands :describe 'command-line))

(defcommand edit-init ()
  "Open init.lisp in your editor."
  (edit-file *init-file*))

;;; ---------------------------------------------------------------------------
;;; Loading files again

(defun load-quietly (file)
  "Load FILE, keeping redefinition warnings out of the way."
  (let ((*package* (find-package :seance)))
    (handler-bind ((warning #'muffle-warning))
      (load file))))

(defcommand reload-init ()
  "Load init.lisp again."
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
  "The files RESTORE-FUNCTIONS loads, from the list in seance.asd.")

(defcommand restore-functions ()
  "Undo live changes: load Seance's own functions again."
  (dolist (name *source-files*)
    (load-quietly (source-file name)))
  (message "Seance's functions are back to how they are in src/~@[. ~A loads init.lisp again~]"
           (where-is 'reload-init)))

;;; ---------------------------------------------------------------------------
;;; Plugins: a file, or a folder with an ASDF system, in plugins/ next to init.lisp

(defvar *plugins* '() "The plugins init.lisp uses, for RELOAD-PLUGIN.")

(defun plugin-file (name)
  "What to load for the plugin NAME: plugins/NAME/NAME.asd if there is one,
and otherwise plugins/NAME.lisp."
  (flet ((file (control)
           (merge-pathnames (format nil control (string-downcase name)) (config-directory))))
    (or (probe-file (file "plugins/~A/~:*~A.asd"))
        (file "plugins/~A.lisp"))))

(defun load-plugin (name)
  "Load the plugin NAME from source, all of it. ASDF's LOAD-SYSTEM would skip
files that haven't changed, and keep old copies of Seance's macros."
  (let ((file (plugin-file name)))
    (if (string= (pathname-type file) "asd")
        (handler-bind ((warning #'muffle-warning))
          (asdf:load-asd file)
          (asdf:operate 'asdf:load-source-op (string-downcase name) :force t))
        (load-quietly file))))

(defun use-plugin (name)
  "Load the plugin called NAME, such as :which-key. If it fails, say so and
return NIL, so the rest of init.lisp still loads."
  (with-lock
    (pushnew name *plugins* :test #'string-equal)
    (reporting-errors ((format nil "Plugin ~(~A~)" name))
      (load-plugin name)
      name)))

(defun matching-plugins (text)
  (remove-if-not (lambda (name) (search text (string name) :test #'char-equal)) *plugins*))

(defcommand reload-plugin ()
  "Load a plugin again after editing it."
  (ask "Reload plugin: "
       (lambda (name)
         (when (use-plugin name) (message "Loaded ~(~A~)" name)))
       :candidates 'matching-plugins :describe 'string-downcase))

;;; ---------------------------------------------------------------------------
;;; Connecting from Emacs

(defvar *slynk-port* 4005 "Port for M-x sly-connect, or the next free one after it.
NIL doesn't start a server. Set it in init.lisp.")

(defun start-editor-server ()
  "Let Emacs connect to this Lisp, with START-SLYNK from ~/.sbclrc."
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
  "Draw each time Emacs has had something evaluated, since that may change what's on screen."
  (let ((hook (find-symbol "*PRE-REPLY-HOOK*" (or (find-package :slynk) :cl))))
    (when (and hook (boundp hook))
      (pushnew 'redraw-after-other-thread (symbol-value hook)))))
