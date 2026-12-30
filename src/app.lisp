;;;; app.lisp — what's different when Seance runs as an app: Seance.app on a Mac, or a folder
;;;; on Linux. scripts/build.sh or scripts/build-linux.sh saves the loaded program with
;;;; SAVE-APP, and the system starts it in APP-MAIN.

(in-package :seance)

(defun save-app (core)
  "Write everything that's loaded to the file CORE, and exit.

scripts/build.sh and scripts/build-linux.sh call this after loading Seance. When that file
is started, APP-MAIN is what runs. On Linux it's a program by itself, and on a Mac SBCL
needs to be next to it."
  (forget-libraries)
  ;; Apps opened from Finder have no locale to work these out from.
  (setf sb-impl::*default-external-format* :utf-8
        sb-alien::*default-c-string-external-format* :utf-8)
  ;; On Linux it's one file that runs, and what follows its name is for APP-MAIN, not SBCL.
  (sb-ext:save-lisp-and-die core :toplevel 'app-main
                                 #-darwin :executable #-darwin t
                                 #-darwin :save-runtime-options #-darwin t))

(defun app-main ()
  "Run Seance as an app, from start to finish. It never returns.

It finds the app's own files and libraries, loads ~/.sbclrc and calls START. When that's
done, it puts an update in place, if one is waiting, opens Seance again if RESTART-SEANCE
asked for that, and exits. On Linux it first asks a Seance that's running already for a
window, and exits if it gets one."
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
  "Load ~/.sbclrc, your settings for SBCL, as the sbcl command does.

START-SLYNK can be defined there, and without that Emacs can't connect. An error in it is
shown in the bottom bar, and Seance goes on. It does nothing if there's no such file. From
source, SBCL has loaded it already."
  (let ((home (find-symbol "*QUICKLISP-HOME*" (or (find-package :ql-setup) :cl)))
        (file (user-file ".sbclrc")))
    (when home (setf (symbol-value home) (pathname (user-file "quicklisp/"))))
    (when (probe-file file)
      (handler-case (let ((*package* (find-package :cl-user)))
                      (handler-bind ((warning #'muffle-warning)) (load file)))
        (error (condition) (message "~~/.sbclrc: ~A" condition))))))
