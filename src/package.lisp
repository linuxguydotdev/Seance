;;;; One package holds the whole terminal, and init.lisp is written in it too.
;;;; Like Emacs, nothing is private: your config sees what the terminal sees.

(defpackage :seance
  (:use :cl)
  (:local-nicknames (:vt :cl-libghostty)))
