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
             ("s-T" next-theme) ("s-," edit-init) ("s-r" reload-init)
             ;; buffers
             ("s-n" new-buffer) ("s-b" switch-buffer) ("s-w" kill-buffer)
             ("s-<left>" previous-buffer) ("s-<right>" next-buffer)
             ;; panes
             ("s-d" split-right) ("s-D" split-down) ("s-W" close-pane)
             ("S-s-RET" only-pane) ("s-]" next-pane) ("s-[" previous-pane)
             ("M-s-<left>" pane-left) ("M-s-<right>" pane-right)
             ("M-s-<up>" pane-up) ("M-s-<down>" pane-down)
             ;; tabs
             ("s-t" new-tab) ("s-}" next-tab) ("s-{" previous-tab)
             ("s-1" select-tab) ("s-2" select-tab) ("s-3" select-tab)
             ("s-4" select-tab) ("s-5" select-tab) ("s-6" select-tab)
             ("s-7" select-tab) ("s-8" select-tab) ("s-9" select-tab))
      do (define-key *global-map* keys command))
