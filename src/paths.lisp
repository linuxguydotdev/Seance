;;;; paths.lisp — where Seance finds its files. Run from source, that's the project
;;;; folder. In Seance.app, it's Contents/Resources, which has a copy of src/.

(in-package :seance)

(defvar *in-app* nil
  "True when Seance runs as an app that was built, and NIL when it runs from source.

START-APP sets it. An app has its own copy of the C libraries and of the source, so what
looks for files or shows the debugger checks this first.")

(defvar *seance-directory* (asdf:system-source-directory :seance)
  "The folder that holds src/ and the init.lisp that new users start with.

From source that's the project's folder. In Seance.app it's Contents/Resources, and
START-APP changes it to that. SOURCE-FILE looks in it.")

(defvar *init-file* nil
  "The full name of your configuration file, or NIL before FIND-INIT-FILE has set it.

It's ~/.config/seance/init.lisp, unless XDG_CONFIG_HOME names another folder than ~/.config.")

(defun user-file (name)
  "The full name of the file NAME in your home folder, as a string.

NAME is relative to that folder, such as \"Library/Fonts/\". With \"\" it's the folder itself.
The file doesn't have to be there."
  (namestring (merge-pathnames name (user-homedir-pathname))))

(defun config-directory ()
  "The folder that has init.lisp and plugins/, as a pathname.

It's seance/ in the folder that XDG_CONFIG_HOME names, or in ~/.config if that isn't set. It
may not be there yet: FIND-INIT-FILE makes it."
  (let ((base (sb-posix:getenv "XDG_CONFIG_HOME")))
    (merge-pathnames "seance/" (if (and base (string/= base ""))
                                   (uiop:ensure-directory-pathname base)
                                   (user-file ".config/")))))

(defun find-init-file ()
  "Set *INIT-FILE* to your init.lisp, and make that file if there isn't one.

A new one is a copy of the example in *SEANCE-DIRECTORY*. A file that's already there is
left as it is. Returns its name. It doesn't load the file."
  (setf *init-file* (merge-pathnames "init.lisp" (config-directory)))
  (unless (probe-file *init-file*)
    (ensure-directories-exist *init-file*)
    (uiop:copy-file (merge-pathnames "init.lisp" *seance-directory*) *init-file*)
    ;; The example inside a signed app may be read-only.
    (sb-posix:chmod *init-file* #o644))
  *init-file*)

(defun source-file (name)
  "The file of Seance's own source that's called NAME, such as \"draw\", as a pathname.

It's src/NAME.lisp in *SEANCE-DIRECTORY*. It doesn't check that there is one."
  (merge-pathnames (format nil "src/~A.lisp" name) *seance-directory*))

(defun local-source (file)
  "FILE, or the copy on this computer if FILE is part of Seance's source.

The code in Seance.app remembers the folder that it was built in, which other computers
don't have. So a file in a folder called src is looked up by name with SOURCE-FILE, and
that's what this returns if it's there. Any other FILE comes back unchanged."
  (let ((ours (source-file (pathname-name file))))
    (if (and (equal (last (pathname-directory file)) '("src")) (probe-file ours))
        ours
        file)))
