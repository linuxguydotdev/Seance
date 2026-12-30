;;;; init.lisp — your configuration. It's loaded when the terminal starts, and
;;;; again when you press Cmd-R.
;;;;
;;;; It's in the terminal's own package, so every function and variable in src/
;;;; is here to call, change or replace. Keys are written like in Emacs, and s-
;;;; is Cmd: "s-o" is Cmd-O, "s-j l" is Cmd-J and then L.

(in-package :seance)

;;; Settings

;; (setf *font* "Menlo")               ; a font family, or a file. M-x search-fonts lists them.
(setf *font-size* 20)
(use-theme :xterm)                      ; or :xterm-dark, or one of your own

;;; A command of your own: find the last web address on screen and open it.

(defcommand open-link ()
  (:label "Open link")                  ; what the which-key plugin shows for its key
  "Open the last web address on the screen.

It takes the last word that starts with http:// or https://, and opens it in your browser.
Help shows all of this text, and Option-X only the first line."
  (let* ((words (split-words (substitute #\Space #\Newline (screen-text))))
         (link (find-if (lambda (word)
                          (or (eql 0 (search "https://" word)) (eql 0 (search "http://" word))))
                        words :from-end t)))
    (cond (link (open-with-system link)
                (message "Opening ~A" link))
          (t (message "There's no web address on screen")))))

(define-key *global-map* "s-o" 'open-link)

;;; A key that types something for you.

(defcommand list-files ()
  (:label "List files")
  "Run ls -la in the shell.

It types the command as you would, so it only works at the shell's prompt."
  (send-string (format nil "ls -la~%")))

(define-key *global-map* "s-j l" 'list-files)

;;; Things to try. Remove the #| and |# around one, then press Cmd-R.

#|
;; Colors of your own, instead of xterm's. The README lists every one a theme can set.
(define-theme :dusk
  :background "#1a1b26" :foreground "#c8d0f0" :cursor "#ff9e64"
  :red "#f7768e" :green "#9ece6a" :yellow "#e0af68" :blue "#7aa2f7")
(use-theme :dusk)
|#

#|
;; Replace a function of the terminal: a clock in the bottom bar.
(defun mode-line ()
  (multiple-value-bind (second minute hour) (get-decoded-time)
    (format nil "~2,'0D:~2,'0D:~2,'0D   ~A" hour minute second
            (terminal-title *terminal*))))
|#

#|
;; Wrap a function instead of replacing it: a cursor that breathes.
;; (unadvise 'draw-cursor 'breathe) takes it off again.
(advise 'draw-cursor 'breathe
        (lambda (original)
          (let ((*cursor-color* (mix *cursor-color* *background*
                                     (* 0.4 (+ 1 (sin (* 4 (now))))))))
            (funcall original))
          (redraw)))                    ; keep drawing, because it moves
|#

#|
;; Draw on top of every frame: a line under the row the cursor is on. COLUMN-X and
;; ROW-Y count from the pane you're typing in.
(defun underline-current-row ()
  (when (terminal-cursor *terminal*)
    (draw-rectangle (column-x 0) (row-y (1+ (second (terminal-cursor *terminal*))))
                    (* *cell-width* (terminal-columns *terminal*)) 1
                    *cursor-color* 120)))
(add-hook *frame-hook* 'underline-current-row)
|#
