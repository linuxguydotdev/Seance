;;;; commands.lisp — the everyday commands. Commands about one part of Seance live
;;;; with that part: themes in theme.lisp, changing Seance itself in develop.lisp.
;;;; They're written with the same functions you have in init.lisp.

(in-package :seance)

(defcommand copy ()
  (:label "Copy selection")
  "Copy the selected text.

The text goes to the system's clipboard, and the bottom bar says how many characters that was.
Lines that only wrapped because the window is narrow are joined again. With nothing selected,
the clipboard keeps what it had.

SELECTED-TEXT returns the text and (setf (clipboard-text) ...) puts any other string there, so
a command of your own can copy something else."
  (let ((text (selected-text)))
    (cond (text (setf (clipboard-text) text)
                (message "Copied ~D character~:P" (length text)))
          (t (message "Nothing is selected. Drag over some text first.")))))

(defcommand paste ()
  (:label "Paste")
  "Paste the clipboard into the shell.

The program that's running is told that the text was pasted, if it wants to know. That's why a
shell doesn't run a line before you press Return. The view goes to the bottom, where the text
lands. In a prompt in the bottom bar, the same key pastes there.

PASTE-TEXT does the same with any string. SEND-STRING types a string instead, so that a
newline in it runs the line."
  (paste-text (clipboard-text)))

(defun paste-text (text)
  "Send TEXT, a string, to the current terminal's shell as something pasted.

A program that wants to know the difference is told, so a shell doesn't run the lines in it
right away. The view goes to the bottom. It does nothing if TEXT is \"\". PASTE does this with
the clipboard. SEND-STRING types text instead."
  (let ((bytes (sb-ext:string-to-octets text :external-format :utf-8)))
    (when (plusp (length bytes))
      (send-bytes (vt:paste-encode bytes :bracketed (terminal-mode-p 2004)))
      (scroll-view-to-bottom))))

(defcommand bigger-text ()
  (:label "Bigger text")
  "Make the text 2 points bigger, up to 72.

This is for every window, until Seance quits. Each terminal gets fewer columns and lines, since
the windows stay the same size. The size is in *FONT-SIZE*: set it in init.lisp to keep it."
  (setf *font-size* (min 72 (+ *font-size* 2))))

(defcommand smaller-text ()
  (:label "Smaller text")
  "Make the text 2 points smaller, down to 8.

This is for every window, until Seance quits. Each terminal gets more columns and lines, since
the windows stay the same size. The size is in *FONT-SIZE*: set it in init.lisp to keep it."
  (setf *font-size* (max 8 (- *font-size* 2))))

;;; Fonts

(defun font-family-line (family)
  "How SEARCH-FONTS lists FAMILY, one of FONT-FAMILIES, as a string.

It has the name, whether it has a fixed width and italics, and the weights it comes in."
  (format nil "~32A ~12A ~:[       ~;italic ~]~{ ~D~}" (first family)
          (if (fixed-width-family-p family) "fixed width" "")
          (some #'font-face-italic (rest family))
          (sort (remove-duplicates (mapcar #'font-face-weight (rest family))) #'<)))

(defun use-font-family (family)
  "Use FAMILY, one of FONT-FAMILIES, for all text until Seance quits.

It clears *BOLD-FONT* and *ITALIC-FONT*, so that those come from the same family, and says
in the bottom bar what to put in init.lisp to keep it."
  (setf *font* (first family) *bold-font* nil *italic-font* nil)
  (message "To keep it, put this in init.lisp: (setf *font* ~S)" *font*))

(defcommand search-fonts ()
  (:label "Choose font")
  "Search the installed font families, and use the one you choose.

Type part of a name. \"fixed\" finds the ones where every character is as wide as the others,
which a terminal needs, and \"italic\" or a weight such as 300 finds the ones that have it.
Families with a fixed width come first.

The font is for every window, until Seance quits. The bottom bar says what to put in init.lisp
to keep it. It clears *BOLD-FONT* and *ITALIC-FONT*, so that those styles come from the new
family too.

It looks for fonts each time, so one that you just installed is there. INSTALLED-FONTS and
FONT-FAMILIES return what it lists."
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
  "How SEARCH-THEMES lists the theme called NAME, as a string. It says which one is current.

NAME is a keyword, one of those in *THEMES*."
  (format nil "~(~32A~)~:[~; current~]" name (eq name *theme*)))

(defun matching-themes (text)
  "The names of the themes that contain every word of TEXT, the current one first.

The others are in the order of *THEMES*. With \"\" it's all of them."
  (let ((words (split-words text)))
    (remove-if-not (lambda (name) (contains-words-p words (string name)))
                   (cons *theme* (remove *theme* (mapcar #'first *themes*))))))

(defun choose-theme (name)
  "Use the theme called NAME until Seance quits, and say how to keep it.

SEARCH-THEMES calls this with your choice. In init.lisp, use USE-THEME."
  (when (use-theme name)
    (message "To keep it, put this in init.lisp: (use-theme ~(~S~))" name)))

(defcommand search-themes ()
  (:label "Choose theme")
  "Search the themes, and see each one as you move to it.

Return uses the theme until Seance quits, and says what to put in init.lisp to keep it. Escape
goes back to the colors you had.

It lists *THEMES*: the ones that come with Seance, and those from DEFINE-THEME in init.lisp and
plugins. USE-THEME is how to choose one from Lisp."
  (let ((colors (current-colors)))
    (ask "Theme: " 'choose-theme
         :candidates 'matching-themes
         :describe 'theme-line
         :on-select (lambda (name) (set-colors (theme-colors name)))
         :on-cancel (lambda () (restore-colors colors)))))

(defcommand scroll-up ()
  (:label "Scroll up")
  "Look back half a screen.

It stops at the first line that's kept, which *SCROLLBACK-LINES* decides. New output doesn't
bring the view back down, but typing does.

SCROLL-VIEW scrolls by any number of rows, and SCROLLED-BACK says how far up the view is."
  (scroll-view (- (floor (terminal-lines *terminal*) 2))))

(defcommand scroll-down ()
  (:label "Scroll down")
  "Go forward half a screen, after looking back.

It stops at the bottom. SCROLL-VIEW scrolls by any number of rows, and SCROLL-TO-BOTTOM goes
all the way."
  (scroll-view (floor (terminal-lines *terminal*) 2)))

(defcommand scroll-to-bottom ()
  (:label "Back to the prompt")
  "Scroll down to where the shell is now.

Typing or pasting does this by itself. From Lisp, SCROLL-VIEW-TO-BOTTOM is the function
underneath, and it acts on *TERMINAL*."
  (scroll-view-to-bottom))

(defcommand clear-screen ()
  (:label "Clear")
  "Clear the screen, and forget everything above it.

The text that you could scroll back to is gone for good. Then the program that's running gets
Ctrl-L: a shell answers by clearing the screen and drawing its prompt again, and one that uses
the whole screen, such as vim, by drawing itself again."
  (feed-terminal (sb-ext:string-to-octets (format nil "~C[3J" #\Escape)))
  (send-bytes #(12)))                   ; Ctrl-L: the shell draws its prompt again

(defvar *screenshot-wanted* nil
  "Set to T to save a picture of the next frame that's drawn.

SCREENSHOT does. DRAW-WINDOW takes the picture and sets it back to NIL.")

(defcommand screenshot ()
  (:label "Take screenshot")
  "Save a picture of this window in your home folder.

The file is seance-screenshot.png, and it replaces an earlier one. The picture has everything
in the window except its title bar, at the screen's full resolution.

It's taken when the next frame is drawn, which *SCREENSHOT-WANTED* asks for, so the file isn't
there yet when this returns. The bottom bar says when it is. Help stays open, so you can take a
picture of that too."
  (setf *screenshot-wanted* t))

(defvar *quit* nil
  "Set to T to close Seance after this frame.

QUIT does, and so does closing the last window. It doesn't ask anything. The frame loop
looks at it between frames.")

(defcommand quit ()
  (:label "Quit Seance")
  "Close every window and end every shell.

It doesn't ask first, even if a program is still running. CLOSE-WINDOW does ask. An update that
UPDATE-SEANCE downloaded takes this app's place now.

All it does is set *QUIT* to T, which the frame loop looks at after each frame."
  (setf *quit* t))

;;; ---------------------------------------------------------------------------
;;; Running commands by name

(defun command-line (name)
  "How M-x lists the command NAME, as a string.

It has the name, the shortest keys that run it, and the first line of its docstring."
  (let ((summary (command-summary name)))
    (format nil "~(~30A~) ~14A ~A" name (or (where-is name) "")
            (if (string= summary "") "Not documented" summary))))

(defun matching-commands (text)
  "The names of the commands that contain every word of TEXT, in alphabetical order.

The words can be parts of the name, in any order. With \"\" it's all of them."
  (let ((words (split-words text)))
    ;; A copy, because SORT changes its list and REMOVE-IF-NOT's may be part of *COMMANDS*.
    (sort (copy-list (remove-if-not (lambda (name)
                                      (contains-words-p words (symbol-name name)))
                                    *commands*))
          #'string<)))

(defcommand execute-command ()
  (:label "Run command")
  "Run a command by name.

Type any parts of the name, in any order: \"pane cl\" finds close-pane. The list shows each
command's keys, if it has any, and the first line of its docstring. Arrows choose and Return
runs it.

The command runs as it would from a key, but *THIS-KEY* is NIL. The list is *COMMANDS*, which
DEFCOMMAND adds to. From Lisp, call the command like any function."
  (ask "Command: " #'call-command
       :candidates 'matching-commands :describe 'command-line))
