;;;; One package holds the whole terminal, and init.lisp is written in it too.
;;;; Like Emacs, nothing is private: your config sees what the terminal sees.
;;;;
;;;; The C functions of SDL3 are apart, in SDL, so that code which calls them directly
;;;; stands out. Seance's own code goes through window.lisp instead.

(defpackage :sdl
  (:documentation "SDL3 and SDL3_ttf: the C libraries for windows, input, drawing and fonts.")
  (:use :cl))

(defpackage :seance
  (:use :cl)
  (:local-nicknames (:vt :cl-libghostty)))
