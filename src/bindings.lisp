;;;; bindings.lisp — the default keys. Rebind any of them in init.lisp with DEFINE-KEY.
;;;; core.lisp explains how keys are written; s- is Cmd.

(in-package :seance)

(loop for (keys command)
        in '(("s-x" execute-command) ("s-e" eval-expression)
             ("s-/" describe-key-briefly) ("s-." find-function)
             ("s-c" copy) ("s-v" paste) ("s-k" clear-screen)
             ("s-=" bigger-text) ("s-+" bigger-text) ("s--" smaller-text)
             ("s-<up>" scroll-up) ("s-<down>" scroll-down) ("s-<end>" scroll-to-bottom)
             ("S-<prior>" scroll-up) ("S-<next>" scroll-down)
             ("s-t" next-theme) ("s-," edit-init) ("s-r" reload-init)
             ;; help, on the letters Emacs has after C-h
             ("s-h o" describe-symbol) ("s-h f" describe-function)
             ("s-h v" describe-variable) ("s-h x" describe-command)
             ("s-h k" describe-key) ("s-h c" describe-key-briefly)
             ("s-h b" describe-bindings) ("s-h a" search-help)
             ("s-h e" view-messages) ("s-h ?" help-for-help) ("s-h s-h" help-for-help))
      do (define-key *global-map* keys command))

;;; While help is open
(loop for (keys command)
        in '(("q" close-help) ("ESC" close-help) ("C-g" close-help)
             ("<down>" help-next-line) ("C-n" help-next-line) ("j" help-next-line)
             ("<up>" help-previous-line) ("C-p" help-previous-line) ("k" help-previous-line)
             ("SPC" help-next-page) ("<next>" help-next-page) ("s-<down>" help-next-page)
             ("DEL" help-previous-page) ("<prior>" help-previous-page)
             ("s-<up>" help-previous-page)
             ("<home>" help-top) ("<end>" help-bottom)
             ("s" help-source) ("s-c" help-copy))
      do (define-key *help-map* keys command))
;; The same keymap, so that asking for more help leaves the page in view.
(define-key *help-map* "s-h" (lookup-key *global-map* "s-h"))
