;;;; bindings.lisp — the default keys, by subject. Each part has the Mac's Cmd keys first,
;;;; or what Linux has for them, with Ctrl and Shift. Then come the ones after the leader key,
;;;; which are the same on both, on the letters Doom Emacs has where they fit. Linux has fewer
;;;; of its own because desktops take the keys with Super, its Cmd. "C-C" is Ctrl-Shift-C.
;;;; Rebind any of them in init.lisp with DEFINE-KEY. What which-key shows for a key is the
;;;; :LABEL in its command's definition, unless the key has a :DESCRIPTION here.
;;;; core.lisp explains how keys are written; s- is Cmd.

(in-package :seance)

(use-leader-key (or *leader-key* "M-SPC"))
(setf (keymap-description *leader-map*) "The leader key")

;;; Commands and Lisp

(define-keys *global-map*
  "M-x" 'execute-command
  "M-:" 'eval-expression)

#+darwin
(define-keys *global-map*
  "s-," 'edit-init
  "s-r" 'reload-init)

(define-prefix *leader-map* "c" "Configuration")
(define-keys *leader-map*
  ":" 'execute-command
  ";" 'eval-expression
  "c e" 'edit-init
  "c r" 'reload-init)

;;; Text: copying, scrolling and its size

#+darwin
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

#+linux
(define-keys *global-map*
  "C-C" 'copy
  "C-V" 'paste
  "S-<prior>" 'scroll-up
  "S-<next>" 'scroll-down
  "S-<end>" 'scroll-to-bottom
  "C-=" 'bigger-text
  "C-+" 'bigger-text
  "C--" 'smaller-text)

(define-prefix *leader-map* "t" "Text")
(define-keys *leader-map*
  "t =" 'bigger-text
  "t +" 'bigger-text
  "t -" 'smaller-text
  "t u" 'scroll-up
  "t d" 'scroll-down
  "t b" 'scroll-to-bottom
  "t k" 'clear-screen)

;;; Buffers

#+darwin
(define-keys *global-map*
  "s-b" 'switch-buffer
  "s-w" 'kill-buffer
  "s-<left>" 'previous-buffer
  "s-<right>" 'next-buffer)

#+linux
(define-key *global-map* "C-W" 'kill-buffer)

(define-prefix *leader-map* "b" "Buffers")
(define-keys *leader-map*
  "b b" 'switch-buffer
  "b k" 'kill-buffer
  "b p" 'previous-buffer
  "b n" 'next-buffer
  "b N" 'new-buffer
  "b r" 'rename-buffer)

;;; Panes, which Emacs calls windows

#+darwin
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

#+darwin
(define-keys *global-map*
  "s-t" 'new-tab
  "s-}" 'next-tab
  "s-{" 'previous-tab)

#+linux
(define-key *global-map* "C-T" 'new-tab)

(define-prefix *leader-map* "TAB" "Tabs")
(define-keys *leader-map*
  "TAB n" 'new-tab
  "TAB d" 'close-tab
  "TAB r" 'rename-tab
  "TAB ]" 'next-tab
  "TAB [" 'previous-tab)

(loop for number from 1 to 9            ; Cmd-1 or TAB 1 goes to the first tab
      do #+darwin
         (define-key *global-map* (format nil "s-~D" number) 'select-tab
           (format nil "Go to tab ~D" number))
         (define-key *leader-map* (format nil "TAB ~D" number) 'select-tab
           (format nil "Go to tab ~D" number)))

;;; Windows, which Doom calls frames, and quitting

#+darwin                                ; where Cmd-Q quits from the menu
(define-keys *global-map*
  "s-n" 'new-window
  "s-`" 'next-window)

#+linux
(define-keys *global-map*
  "C-N" 'new-window
  "C-Q" 'quit)

(define-prefix *leader-map* "o" "Open")
(define-keys *leader-map*
  "o f" 'new-window
  "o o" 'next-window)

(define-prefix *leader-map* "q" "Quit")
(define-keys *leader-map*
  "q f" 'close-window
  "q r" 'restart-seance
  "q u" 'update-seance
  "q q" 'quit)

;;; Help, on the letters Emacs has after C-h

(setf (keymap-description *help-keys*) "Help")
(define-keys *help-keys*
  "o" 'describe-symbol
  "f" 'describe-function
  "v" 'describe-variable
  "x" 'describe-command
  "k" 'describe-key
  "c" 'describe-key-briefly
  "b" 'describe-bindings
  "a" 'search-help
  "e" 'view-messages
  "?" 'help-for-help
  "M-h" 'help-for-help)

(define-key *global-map* "M-h" *help-keys*)
(define-key *leader-map* "h" *help-keys*)

;;; While help is open

(define-keys *help-map*
  "q" 'close-help
  "ESC" 'close-help
  "C-g" 'close-help
  "<down>" 'help-next-line
  "C-n" 'help-next-line
  "j" 'help-next-line
  "<up>" 'help-previous-line
  "C-p" 'help-previous-line
  "k" 'help-previous-line
  "SPC" 'help-next-page
  "<next>" 'help-next-page
  "DEL" 'help-previous-page
  "<prior>" 'help-previous-page
  "<home>" 'help-top
  "<end>" 'help-bottom
  "s" 'help-source)

#+darwin
(define-keys *help-map*
  "s-w" 'close-help                     ; not the shell underneath
  "s-W" 'close-help
  "s-<down>" 'help-next-page
  "s-<up>" 'help-previous-page
  "s-c" 'help-copy)

#+linux
(define-keys *help-map*
  "C-W" 'close-help
  "S-<next>" 'help-next-page
  "S-<prior>" 'help-previous-page
  "C-C" 'help-copy)
