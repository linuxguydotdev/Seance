;;;; load.lisp — build libghostty-vt if it's missing, then load Seance without
;;;; starting it. Used by run.lisp, scripts/test.sh and the scripts that build the app.

;;; Usually ~/.sbclrc has loaded Quicklisp, but the build scripts leave that file out.
(unless (find-package :ql)
  (let ((setup (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))
    (unless (probe-file setup)
      (error "Seance needs Quicklisp, and ~A isn't there." setup))
    (load setup)))

(let* ((here (uiop:pathname-directory-pathname *load-truename*))
       (binding (merge-pathnames "vendor/cl-libghostty/" here)))
  (unless (or (uiop:getenvp "LIBGHOSTTY_VT") ; the name of one that's built already
              (probe-file (merge-pathnames #+darwin "libghostty-vt.1.dylib"
                                           #-darwin "libghostty-vt.so.1"
                                           binding)))
    (format t "Building libghostty-vt (once, about a minute)...~%")
    (uiop:run-program (list "sh" (namestring (merge-pathnames "libghostty.sh" binding)))
                      :output t :error-output t))
  (asdf:load-asd (merge-pathnames "cl-libghostty.asd" binding))
  (asdf:load-asd (merge-pathnames "seance.asd" here))
  (funcall (find-symbol "QUICKLOAD" "QL") :seance :silent t))
