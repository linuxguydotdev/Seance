;;;; bindings.lisp — the default keys, by subject. Each part has the Cmd keys first, and
;;;; then the ones after the leader key, on the letters Doom Emacs has where they fit.
;;;; Rebind any of them in init.lisp with DEFINE-KEY.
;;;; core.lisp explains how keys are written; s- is Cmd.

(in-package :seance)

(use-leader-key (or *leader-key* "M-SPC"))
(setf (keymap-description *leader-map*) "The leader key")

;;; Commands and Lisp

(define-keys *global-map*
  "M-x" 'execute-command
  "M-:" 'eval-expression
  "s-," 'edit-init
  "s-r" 'reload-init)

(define-keys *leader-map*
  ":" 'execute-command
  ";" 'eval-expression)

;;; Text: copying, scrolling and its size

(define-keys *global-map*
  "s-c" 'copy
  "s-v" 'paste
  "s-k" 'clear-screen
  "s-<up>" 'scroll-up
  "s-<down>" 'scroll-down
  "s-<end>" 'scroll-to-bottom
  "s-=" 'bigger-text
  "s-+" 'bigger-text
  "s--" 'smaller-text)

;;; Buffers

(define-keys *global-map*
  "s-b" 'switch-buffer
  "s-w" 'kill-buffer
  "s-<left>" 'previous-buffer
  "s-<right>" 'next-buffer)

(define-prefix *leader-map* "b" "Buffers")
(define-keys *leader-map*
  "b b" 'switch-buffer
  "b k" 'kill-buffer
  "b p" 'previous-buffer
  "b n" 'next-buffer
  "b N" 'new-buffer
  "b r" 'rename-buffer)

;;; Panes, which Emacs calls windows

(define-keys *global-map*
  "s-d" 'split-right
  "s-D" 'split-down
  "s-W" 'close-pane
  "S-s-RET" 'only-pane
  "s-]" 'next-pane
  "s-[" 'previous-pane
  "M-s-<left>" 'pane-left
  "M-s-<down>" 'pane-down
  "M-s-<up>" 'pane-up
  "M-s-<right>" 'pane-right)

(define-prefix *leader-map* "w" "Panes")
(define-keys *leader-map*
  "w v" 'split-right
  "w s" 'split-down
  "w c" 'close-pane
  "w o" 'only-pane
  "w =" 'balance-panes
  "w w" 'next-pane
  "w W" 'previous-pane
  "w h" 'pane-left
  "w j" 'pane-down
  "w k" 'pane-up
  "w l" 'pane-right)

;;; Tabs

(define-keys *global-map*
  "s-t" 'new-tab
  "s-}" 'next-tab
  "s-{" 'previous-tab)

(define-prefix *leader-map* "TAB" "Tabs")
(define-keys *leader-map*
  "TAB n" 'new-tab
  "TAB d" 'close-tab
  "TAB r" 'rename-tab
  "TAB ]" 'next-tab
  "TAB [" 'previous-tab)

(loop for number from 1 to 9            ; Cmd-1 or TAB 1 goes to the first tab
      do (define-key *global-map* (format nil "s-~D" number) 'select-tab)
         (define-key *leader-map* (format nil "TAB ~D" number) 'select-tab))

;;; Windows, which Doom calls frames, and quitting

(define-keys *global-map*
  "s-n" 'new-window
  "s-`" 'next-window)

(define-prefix *leader-map* "o" "Open")
(define-keys *leader-map*
  "o f" 'new-window)

(define-prefix *leader-map* "q" "Quit")
(define-keys *leader-map*
  "q f" 'close-window
  "q q" 'quit)

;;; Help, on the letters Emacs has after C-h

(define-prefix *global-map* "s-h" "Help")
(define-keys *global-map*
  "s-h o" 'describe-symbol
  "s-h f" 'describe-function
  "s-h v" 'describe-variable
  "s-h x" 'describe-command
  "s-h k" 'describe-key
  "s-h c" 'describe-key-briefly
  "s-h b" 'describe-bindings
  "s-h a" 'search-help
  "s-h e" 'view-messages
  "s-h ?" 'help-for-help
  "s-h s-h" 'help-for-help)

;; The same keys after the leader key, and while help is open, where asking for more
;; help leaves the page in view.
(define-key *leader-map* "h" (lookup-key *global-map* "s-h"))
(define-key *help-map* "s-h" (lookup-key *global-map* "s-h"))

;;; While help is open

(define-keys *help-map*
  "q" 'close-help
  "ESC" 'close-help
  "C-g" 'close-help
  "s-w" 'close-help                     ; not the shell underneath
  "s-W" 'close-help
  "<down>" 'help-next-line
  "C-n" 'help-next-line
  "j" 'help-next-line
  "<up>" 'help-previous-line
  "C-p" 'help-previous-line
  "k" 'help-previous-line
  "SPC" 'help-next-page
  "<next>" 'help-next-page
  "s-<down>" 'help-next-page
  "DEL" 'help-previous-page
  "<prior>" 'help-previous-page
  "s-<up>" 'help-previous-page
  "<home>" 'help-top
  "<end>" 'help-bottom
  "s" 'help-source
  "s-c" 'help-copy)
