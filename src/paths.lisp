;;;; paths.lisp — where Seance finds its files. Run from source, that's the project
;;;; folder. In Seance.app, it's Contents/Resources, which has a copy of src/.

(in-package :seance)

(defvar *in-app* nil "True when running as Seance.app.")

(defvar *seance-directory* (asdf:system-source-directory :seance)
  "The folder that holds src/ and the init.lisp new users start with.")

(defvar *init-file* nil "Your configuration: ~/.config/seance/init.lisp.")

(defun user-file (name)
  "The full name of a file in your home folder."
  (namestring (merge-pathnames name (user-homedir-pathname))))

(defun config-directory ()
  (let ((base (sb-posix:getenv "XDG_CONFIG_HOME")))
    (merge-pathnames "seance/" (if (and base (string/= base ""))
                                   (uiop:ensure-directory-pathname base)
                                   (user-file ".config/")))))

(defun find-init-file ()
  "Set *INIT-FILE*, and make the file from the example if it isn't there yet."
  (setf *init-file* (merge-pathnames "init.lisp" (config-directory)))
  (unless (probe-file *init-file*)
    (ensure-directories-exist *init-file*)
    (uiop:copy-file (merge-pathnames "init.lisp" *seance-directory*) *init-file*)
    ;; The example inside a signed app may be read-only.
    (sb-posix:chmod *init-file* #o644))
  *init-file*)

(defun source-file (name)
  "The file of Seance's own source called NAME, such as \"draw\"."
  (merge-pathnames (format nil "src/~A.lisp" name) *seance-directory*))

(defun local-source (file)
  "FILE, or our copy of it if it's part of Seance. Code in Seance.app remembers
the folder it was built in, which other Macs don't have."
  (let ((ours (source-file (pathname-name file))))
    (if (and (equal (last (pathname-directory file)) '("src")) (probe-file ours))
        ours
        file)))
