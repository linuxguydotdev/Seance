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

(defcommand describe-key ()
  "Say what the next key you press does."
  (message "Describe key: press it now")
  (setf *read-key-function*
        (lambda (keys binding)
          (if binding
              (message "~A runs ~(~A~): ~A" keys binding (command-summary binding))
              (message "~A isn't bound, so it ~:[goes to the shell~;does nothing~]"
                       keys (search "s-" keys))))))

;;; ---------------------------------------------------------------------------
;;; Opening source files

(defvar *editor* '("/opt/homebrew/bin/emacsclient" "-n")
  "Program and arguments that open a file. It gets +LINE and the file name.")

(defun edit-file (file &optional (line 1))
  (let ((file (namestring file)))
    (handler-case
        (sb-ext:run-program (first *editor*)
                            (append (rest *editor*) (list (format nil "+~D" line) file))
                            :wait nil
                            ;; No Emacs server running: let macOS pick an editor.
                            :status-hook
                            (lambda (process)
                              (when (and (eq (sb-ext:process-status process) :exited)
                                         (plusp (sb-ext:process-exit-code process)))
                                (sb-ext:run-program "/usr/bin/open" (list "-t" file)
                                                    :wait nil))))
      (error () (sb-ext:run-program "/usr/bin/open" (list "-t" file) :wait nil)))
    (message "Opening ~A" file)))

(defun line-of-form (file index)
  "The line where top-level form number INDEX of FILE starts."
  (with-open-file (in file)
    (let ((*package* (find-package :seance)))
      (loop repeat index do (read in nil))
      (peek-char t in nil)
      (let ((end (file-position in)))
        (file-position in 0)
        (1+ (loop repeat end count (eql (read-char in nil) #\Newline)))))))

(defcommand find-function ()
  "Open the source of a command in your editor."
  (ask "Find function: "
       (lambda (name)
         (let* ((source (sb-introspect:find-definition-source (fdefinition name)))
                (file (sb-introspect:definition-source-pathname source))
                (form (first (sb-introspect:definition-source-form-path source))))
           (if file
               (let ((file (local-source file)))
                 (edit-file file (if form (line-of-form file form) 1)))
               (message "~(~A~) was defined at a prompt, not in a file" name))))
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
  ;; Loading raylib.lisp again would load the C libraries twice, and the others
  ;; have nothing to restore.
  (remove-if (lambda (name) (member name '("package" "raylib" "app") :test #'string=))
             (mapcar #'asdf:component-name
                     (asdf:component-children (asdf:find-system :seance))))
  "The files RESTORE-FUNCTIONS loads, from the list in seance.asd.")

(defcommand restore-functions ()
  "Undo live changes: load Seance's own functions again."
  (dolist (name *source-files*)
    (load-quietly (source-file name)))
  (message "Seance's functions are back to how they are in src/. Cmd-R loads init.lisp again."))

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
                     (unless (= port *slynk-port*)
                       (message "Port ~D is taken, so Emacs can connect on port ~D"
                                *slynk-port* port))
                     (return (setf *slynk-port* port)))
                 (sb-bsd-sockets:address-in-use-error ())
                 (error (condition)
                   (return (message "No server for Emacs: ~A" condition))))))))
