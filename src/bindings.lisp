;;;; bindings.lisp — the default keys. Rebind any of them in init.lisp with DEFINE-KEY.
;;;; core.lisp explains how keys are written; s- is Cmd.

(in-package :seance)

(loop for (keys command)
        in '(("s-x" execute-command) ("s-e" eval-expression)
             ("s-/" describe-key) ("s-." find-function)
             ("s-c" copy) ("s-v" paste) ("s-k" clear-screen)
             ("s-=" bigger-text) ("s-+" bigger-text) ("s--" smaller-text)
             ("s-<up>" scroll-up) ("s-<down>" scroll-down) ("s-<end>" scroll-to-bottom)
             ("S-<prior>" scroll-up) ("S-<next>" scroll-down)
             ("s-t" next-theme) ("s-," edit-init) ("s-r" reload-init))
      do (define-key *global-map* keys command))
