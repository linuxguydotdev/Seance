;;;; app.lisp — what's different when Seance runs as Seance.app: scripts/build.sh
;;;; saves the loaded program with SAVE-APP, and macOS starts it in APP-MAIN.

(in-package :seance)

(defun save-app (core)
  "Write everything that's loaded to the file CORE, and exit."
  (forget-libraries)
  ;; Apps opened from Finder have no locale to work these out from.
  (setf sb-impl::*default-external-format* :utf-8
        sb-alien::*default-c-string-external-format* :utf-8)
  (sb-ext:save-lisp-and-die core :toplevel 'app-main))

(defun app-main ()
  (sb-ext:disable-debugger)             ; there's no shell to type into it from
  (let ((contents (uiop:pathname-parent-directory-pathname
                   (uiop:pathname-directory-pathname
                    (truename sb-ext:*runtime-pathname*)))))
    (setf *in-app* t
          *seance-directory* (merge-pathnames "Resources/" contents)
          *default-pathname-defaults* (user-homedir-pathname))
    (load-bundled-libraries (merge-pathnames "Frameworks/" contents)))
  (load-lisp-init)
  (start)
  (sb-ext:exit :code 0 :abort t))

(defun load-lisp-init ()
  "Load ~/.sbclrc, as the sbcl command does. START-SLYNK is defined there, so
without it Emacs can't connect."
  (let ((home (find-symbol "*QUICKLISP-HOME*" (or (find-package :ql-setup) :cl)))
        (file (user-file ".sbclrc")))
    (when home (setf (symbol-value home) (pathname (user-file "quicklisp/"))))
    (when (probe-file file)
      (handler-case (let ((*package* (find-package :cl-user)))
                      (handler-bind ((warning #'muffle-warning)) (load file)))
        (error (condition) (message "~~/.sbclrc: ~A" condition))))))
