;;;; run.lisp — load everything and open the window.
;;;; Started by ./seance. The window has to run on the main thread on macOS, so
;;;; start it from a shell, not from inside Emacs, then connect with M-x sly-connect.

(load (merge-pathnames "load.lisp" *load-truename*))
(uiop:symbol-call :seance :start)
(sb-ext:exit :code 0 :abort t)
