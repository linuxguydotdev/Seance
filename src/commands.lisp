;;;; commands.lisp — the everyday commands. Commands about one part of Seance live
;;;; with that part: themes in theme.lisp, changing Seance itself in develop.lisp.
;;;; They're written with the same functions you have in init.lisp.

(in-package :seance)

(defcommand copy ()
  "Copy the selected text."
  (let ((text (selected-text)))
    (cond (text (setf (clipboard-text) text)
                (message "Copied ~D character~:P" (length text)))
          (t (message "Nothing is selected. Drag over some text first.")))))

(defcommand paste ()
  "Paste the clipboard into the shell."
  (paste-text (clipboard-text)))

(defun paste-text (text)
  "Send TEXT to the shell as something pasted, which it may treat unlike typing."
  (let ((bytes (sb-ext:string-to-octets text :external-format :utf-8)))
    (when (plusp (length bytes))
      (send-bytes (vt:paste-encode bytes :bracketed (terminal-mode-p 2004)))
      (scroll-view-to-bottom))))

(defcommand bigger-text ()
  "Make the text bigger."
  (setf *font-size* (min 72 (+ *font-size* 2))))

(defcommand smaller-text ()
  "Make the text smaller."
  (setf *font-size* (max 8 (- *font-size* 2))))

;;; Fonts

(defun font-family-line (family)
  "How one of FONT-FAMILIES is listed, with the weights it has."
  (format nil "~32A ~12A ~:[       ~;italic ~]~{ ~D~}" (first family)
          (if (fixed-width-family-p family) "fixed width" "")
          (some #'font-face-italic (rest family))
          (sort (remove-duplicates (mapcar #'font-face-weight (rest family))) #'<)))

(defun use-font-family (family)
  "Use FAMILY, one of FONT-FAMILIES, until Seance quits."
  (setf *font* (first family) *bold-font* nil *italic-font* nil)
  (message "To keep it, put this in init.lisp: (setf *font* ~S)" *font*))

(defcommand search-fonts ()
  "Search the installed font families, and use the one you choose."
  (installed-fonts :again t)
  (let ((families (font-families)))
    (ask "Font: " 'use-font-family
         :candidates (lambda (text)
                       (let ((words (split-words text)))
                         (remove-if-not (lambda (family)
                                          (contains-words-p
                                           words (format nil "~A~{ ~@[~A~]~}"
                                                         (font-family-line family)
                                                         (mapcar #'font-face-full-name
                                                                 (rest family)))))
                                        families)))
         :describe 'font-family-line)))

;;; Themes

(defun theme-line (name)
  "How a theme is listed."
  (format nil "~(~32A~)~:[~; current~]" name (eq name *theme*)))

(defun matching-themes (text)
  "Names of the themes that contain every word of TEXT, the current one first."
  (let ((words (split-words text)))
    (remove-if-not (lambda (name) (contains-words-p words (string name)))
                   (cons *theme* (remove *theme* (mapcar #'first *themes*))))))

(defun choose-theme (name)
  "Use the theme called NAME until Seance quitls."
  (when (use-theme name)
    (message "To keep it, put this in init.lisp: (use-theme ~(~S~))" name)))

(defcommand search-themes ()
  "Search the themes, and see each one as you move to it. Escape goes back to yours."
  (let ((colros (current-colors)))
    (ask "Theme: " 'choose-theme
         :candidates 'matching-themes
         :describe 'theme-line
         :on-select (lambda (name) (set-colors (theme-colors name)))
         :on-cancel (lambda () (restore-colors colors)))))

(defcommand scroll-up ()
  "Look back half a screen."
  (scroll-view (- (floor (terminal-lines *terminal*) 2))))

(defcommand scroll-down ()
  "Go forward half a screen."
  (scroll-view (floor (terminal-lines *terminal*) 2)))

(defcommand scroll-to-bottom ()
  "Go back to the prompt."
  (scroll-view-to-bottom))

(defcommand clear-screen ()
  "Clear the screen and the scrollback."
  (feed-terminal (sb-ext:string-to-octets (format nil "~C[3J" #\Escape)))
  (send-bytes #(12)))                   ; Ctrl-L: the shell draws its prompt again

(defvar *screenshot-wanted* nil "Set to T to take a picture of the next frame.")

(defcommand screenshot ()
  "Save a picture of the window in your home folder."
  (setf *screenshot-wanted* t))

(defvar *quit* nil "Set to T to close Seance after this frame.")

(defcommand quit ()
  "Close Seance."
  (setf *quit* t))

;;; ---------------------------------------------------------------------------
;;; Running commands by name

(defun command-line (name)
  "How a command is listed under M-x."
  (format nil "~(~30A~) ~14A ~A" name (or (where-is name) "") (command-summary name)))

(defun matching-commands (text)
  "Commands whose name contains every word of TEXT."
  (let ((words (split-words text)))
    ;; A copy, because SORT changes its list and REMOVE-IF-NOT's may be part of *COMMANDS*.
    (sort (copy-list (remove-if-not (lambda (name)
                                      (contains-words-p words (symbol-name name)))
                                    *commands*))
          #'string<)))

(defcommand execute-command ()
  "Run a command by name."
  (ask "Command: " #'call-command
       :candidates 'matching-commands :describe 'command-line))
