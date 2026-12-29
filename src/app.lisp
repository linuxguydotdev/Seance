;;;; app.lisp — what's different when Seance runs as an app: Seance.app on a Mac, or a folder
;;;; on Linux. scripts/build.sh or scripts/build-linux.sh saves the loaded program with
;;;; SAVE-APP, and the system starts it in APP-MAIN.

(in-package :seance)

(defun save-app (core)
  "Write everything that's loaded to the file CORE, and exit."
  (forget-libraries)
  ;; Apps opened from Finder have no locale to work these out from.
  (setf sb-impl::*default-external-format* :utf-8
        sb-alien::*default-c-string-external-format* :utf-8)
  ;; On Linux it's one file that runs, and what follows its name is for APP-MAIN, not SBCL.
  (sb-ext:save-lisp-and-die core :toplevel 'app-main
                                 #-darwin :executable #-darwin t
                                 #-darwin :save-runtime-options #-darwin t))

(defun app-main ()
  (sb-ext:disable-debugger)             ; there's no shell to type into it from
  #+linux (when (ask-running-seance) (sb-ext:exit :code 0 :abort t))
  (let ((folder (uiop:pathname-directory-pathname (truename sb-ext:*runtime-pathname*))))
    #+darwin (setf folder (uiop:pathname-parent-directory-pathname folder)) ; Contents
    (setf *in-app* t
          *seance-directory* #+darwin (merge-pathnames "Resources/" folder) #-darwin folder
          *default-pathname-defaults* (user-homedir-pathname))
    (load-bundled-libraries #+darwin (merge-pathnames "Frameworks/" folder) #-darwin folder))
  (load-lisp-init)
  (start)
  #+linux (stop-listening-for-windows)
  (handler-case (finish-update)
    (error (condition) (format *error-output* "Update: ~A~%" condition)))
  (when *restart* (open-again-after-exit))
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
