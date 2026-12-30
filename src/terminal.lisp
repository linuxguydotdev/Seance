;;;; terminal.lisp — a terminal: libghostty-vt's idea of the screen, a copy of it
;;;; in Lisp cells, and the shell that prints to it.
;;;;
;;;; Functions here act on *TERMINAL*, the current one, the way Emacs functions act
;;;; on the current buffer. To use another, bind it:
;;;;   (let ((*terminal* other)) (send-string "hi"))

(in-package :seance)

(define-window-variable *terminal* nil
  "The current terminal: the one that's shown in the current pane and gets its keys.

It's like Emacs' current buffer. SEND-STRING, SCREEN-TEXT and most other functions act on
it. To use them on another one, bind it:
  (let ((*terminal* (buffer-named \"logs\"))) (send-string \"hi\"))

Setting it shows that terminal in the current pane, as SHOW-TERMINAL does. Each window has
its own. While hooks run, it can be a terminal that isn't shown.")

(defvar *terminals* '()
  "Every open terminal, in the order they were opened.

Their shells all keep running, whether or not a pane shows them. It also has the terminals
whose shell was ended while their text was kept: see TERMINAL-ENDED. OPEN-TERMINAL and
CLOSE-TERMINAL change this list.")

(defvar *columns* 100
  "How many characters wide a new window is.

A window that's open keeps its size when you change this. For how wide a terminal is now,
see TERMINAL-COLUMNS.")

(defvar *lines* 30
  "How many lines tall a new window is, without the bottom bar.

A window that's open keeps its size when you change this. For how tall a terminal is now,
see TERMINAL-LINES.")

(defvar *scrollback-lines* 10000
  "How many lines each terminal keeps to scroll back to.

A change counts at once, and a smaller number drops the oldest lines. Memory is only taken
as lines come in: 1 KB for each at 120 columns, and more if the window is wider or the text
has many colors. 0 keeps none.")

(defclass terminal ()
  ((handle :accessor terminal-handle
           :documentation "libghostty-vt's terminal, to pass to functions in the package VT.")
   (render-state :accessor terminal-render-state
                 :documentation "libghostty-vt's picture of the screen, which UPDATE-SCREEN
copies from.")
   (row-iterator :accessor terminal-row-iterator
                 :documentation "What libghostty-vt uses to go through the rows of the
screen. UPDATE-SCREEN uses it.")
   (row-cells :accessor terminal-row-cells
              :documentation "What libghostty-vt uses to go through the cells of a row.
UPDATE-SCREEN uses it.")
   (shell :initform nil :accessor terminal-shell
          :documentation "The SHELL that prints to it, or NIL if it only holds text that
Lisp put there or its shell was ended.")
   (name :initarg :name :accessor terminal-name
         :documentation "What the buffer is called. No two are the same.")
   (first-name :initarg :first-name :accessor terminal-first-name
               :documentation "What it was called at first, without a number.")
   (renamed :initform nil :accessor terminal-renamed
            :documentation "True once a person chose the name.")
   (last-used :initform 0 :accessor terminal-last-used
              :documentation "When it last was the current terminal.")
   (ended :initform nil :accessor terminal-ended
          :documentation "NIL, or when its shell was ended while its text was kept to read.")
   (columns :initarg :columns :accessor terminal-columns
            :documentation "How many characters wide it is. RESIZE-TERMINAL changes it.")
   (lines :initarg :lines :accessor terminal-lines
          :documentation "How many lines tall it is. RESIZE-TERMINAL changes it.")
   (title :initform "" :accessor terminal-title
          :documentation "The title set by the program that's running.")
   (screen :accessor terminal-screen
           :documentation "A vector of rows. Each row is a vector of CELLs.")
   (wrapped :accessor terminal-wrapped
            :documentation "For each row, true if its text continues on the next one.")
   (cursor :initform nil :accessor terminal-cursor
           :documentation "(column row), or NIL when it's hidden.")
   (selection :initform nil :accessor terminal-selection
              :documentation "NIL, or where the drag began and ended, as ((row column)
(row column)).")
   (colors :initform nil :accessor terminal-colors
           :documentation "The colors libghostty-vt was last given for it.")
   (scrollback :initform nil :accessor terminal-scrollback
               :documentation "The number of lines libghostty-vt was last told to keep.")
   (foreground :initform nil :accessor terminal-foreground
               :documentation "The text color its program set, or NIL for the theme's.")
   (background :initform nil :accessor terminal-background
               :documentation "The background its program set, or NIL for the theme's.")
   (cursor-color :initform nil :accessor terminal-cursor-color
                 :documentation "The cursor color its program set, or NIL for the theme's.")
   (stale :initform t :accessor terminal-stale
          :documentation "True when the screen changed since it was last copied."))
  (:documentation "A shell and its screen, which is what Seance calls a buffer.

OPEN-TERMINAL makes one, and CLOSE-TERMINAL ends it. libghostty-vt keeps the real screen and
understands what programs print. The slots here have a copy of what's in view, as Lisp
objects, which is what's drawn and what ROW-TEXT and SCREEN-TEXT read."))

(defstruct cell
  "One character's place on the screen, with its text, colors and style.

TERMINAL-SCREEN is made of these, and UPDATE-CELL fills them in. The character at column 3 of
the first row is (cell-text (aref (aref (terminal-screen *terminal*) 0) 3))."
  (text "" :type string)
  (foreground nil)
  (background nil)
  (flags 0 :type fixnum)
  (underline-color nil)
  (width :narrow))

(document-slots cell
  text "What's in the cell: usually one character, and \"\" if it's blank."
  foreground "The color of the text, as (r g b), or NIL for the terminal's own."
  background "The color behind the text, as (r g b), or NIL for the terminal's own."
  flags "Bold, underlined and so on, as bits, such as vt:+style-bold+. Use LOGTEST."
  underline-color "(r g b), a number in *PALETTE*, or NIL for the same color as the text."
  width ":NARROW or :WIDE. Next to a wide one is a :SPACER-TAIL or :SPACER-HEAD.")

(cffi:defcallback write-pty-callback :void
    ((terminal :pointer) (userdata :pointer) (data :pointer) (length :size))
  (declare (ignore terminal userdata))    ; it answers while we feed *TERMINAL*
  ;; The terminal answering a question a program asked, such as "where's the cursor?"
  (let ((bytes (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (i length) (setf (aref bytes i) (cffi:mem-aref data :uint8 i)))
    (send-bytes bytes)))

(defun unique-terminal-name (name &optional terminal)
  "NAME, or NAME<2>, NAME<3> and so on if another terminal has it, as in Emacs.

TERMINAL is one whose own name doesn't count, for giving it a new name. Every buffer's name
is different, so that BUFFER-NAMED finds one."
  (loop for number from 1
        for candidate = (if (= number 1) name (format nil "~A<~D>" name number))
        unless (find candidate (remove terminal *terminals*) :key #'terminal-name :test #'string=)
          return candidate))

(defun terminal-label (&optional (terminal *terminal*))
  "What to call TERMINAL on screen, as a string.

It's the name that a person gave it, or else the title that its program set, or else the
name it started with. Tabs, the mode line and the window's title bar show this.
TERMINAL-NAME is the one to find it by."
  (if (or (terminal-renamed terminal) (string= (terminal-title terminal) ""))
      (terminal-name terminal)
      (terminal-title terminal)))

(defun open-terminal (&key (columns *columns*) (lines *lines*) (shell t)
                        (name (if shell (file-namestring *shell*) "text")))
  "Make a terminal with a new shell in it, make it the current one, and return it.

COLUMNS and LINES are its size, which changes to fit the pane that shows it. NAME is what
the buffer is called, usually after the shell, with a number added if there's one already.
With :SHELL NIL there's no shell, only the text that you give to FEED-TERMINAL:
  (open-terminal :shell nil :name \"notes\")

The current pane shows it at the next frame. NEW-TAB, SPLIT-PANE and NEW-WINDOW put it
somewhere else."
  (let ((terminal (make-instance 'terminal :columns columns :lines lines
                                           :first-name name
                                           :name (unique-terminal-name name))))
    (setf (terminal-shell terminal) (when shell (start-shell columns lines))
          (terminal-handle terminal) (vt:terminal-new columns lines)
          (terminal-render-state terminal) (vt:render-state-new)
          (terminal-row-iterator terminal) (vt:row-iterator-new)
          (terminal-row-cells terminal) (vt:row-cells-new))
    (vt:terminal-set-write-pty (terminal-handle terminal) (cffi:callback write-pty-callback))
    (make-screen terminal)
    (let ((*terminal* terminal)) (update-colors) (update-scrollback))
    (setf *terminals* (append *terminals* (list terminal))
          *terminal* terminal)))

(defun close-terminal (&optional (terminal *terminal*))
  "End TERMINAL for good: hang up on its shell, and forget its text.

It doesn't ask, even if a program is still running, which KILL-BUFFER does. *CLOSE-HOOK* is
called with it, and that closes the panes that show it. If it was the current one, the first
of *TERMINALS* is now. It does nothing if TERMINAL is closed already."
  (when (member terminal *terminals*)
    (setf *terminals* (remove terminal *terminals*))
    (when (terminal-shell terminal) (stop-shell (terminal-shell terminal)))
    (run-hook *close-hook* terminal)
    (vt:row-cells-free (terminal-row-cells terminal))
    (vt:row-iterator-free (terminal-row-iterator terminal))
    (vt:render-state-free (terminal-render-state terminal))
    (vt:terminal-free (terminal-handle terminal))
    (when (eq terminal *terminal*)
      (setf *terminal* (first *terminals*)))))

(defvar *ended-buffers* 20
  "How many buffers to keep to read after closing a window ended their shells.

The oldest are forgotten when there are more. With 0, none are kept. SWITCH-BUFFER lists
them near the end.")

(defun end-terminal (terminal)
  "End TERMINAL's shell, but keep its text to read.

CLOSE-WINDOW does this with the shells in the window. The buffer stays in *TERMINALS*, and
TERMINAL-ENDED is then true, but typing in it does nothing. If there are now more than
*ENDED-BUFFERS* of them, the oldest are closed. It does nothing if TERMINAL has no shell."
  (when (terminal-shell terminal)
    (stop-shell (terminal-shell terminal))
    (setf (terminal-shell terminal) nil
          (terminal-ended terminal) (now)
          (terminal-selection terminal) nil)
    ;; A copy, because SORT changes its list and REMOVE-IF-NOT's may be part of *TERMINALS*.
    (let ((ended (sort (copy-list (remove-if-not #'terminal-ended *terminals*))
                       #'> :key #'terminal-ended)))
      (mapc #'close-terminal (nthcdr *ended-buffers* ended)))))

(defun make-screen (terminal)
  "Give TERMINAL blank cells for the size it has, for UPDATE-SCREEN to fill in.

What was selected isn't any more, since the text may move. OPEN-TERMINAL and RESIZE-TERMINAL
call this."
  (let ((columns (terminal-columns terminal)) (lines (terminal-lines terminal)))
    (setf (terminal-screen terminal)
          (coerce (loop repeat lines
                        collect (coerce (loop repeat columns collect (make-cell))
                                        'simple-vector))
                  'simple-vector)
          (terminal-wrapped terminal) (make-array lines :initial-element nil)
          (terminal-selection terminal) nil
          (terminal-stale terminal) t)))

(defun resize-terminal (columns lines cell-width cell-height)
  "Make the current terminal COLUMNS wide and LINES tall, and tell its shell.

CELL-WIDTH and CELL-HEIGHT are the size of a character in pixels, for programs that draw
pictures. Long lines are wrapped again to fit. The frame loop does this with FIT-TO-WINDOW,
so a size that you set yourself doesn't last for a terminal that a pane shows."
  (setf (terminal-columns *terminal*) columns
        (terminal-lines *terminal*) lines)
  (vt:terminal-resize (terminal-handle *terminal*) columns lines
                      :cell-width cell-width :cell-height cell-height)
  (when (terminal-shell *terminal*)
    (resize-shell (terminal-shell *terminal*) columns lines
                  (* columns cell-width) (* lines cell-height)))
  (make-screen *terminal*))

(defun set-library-colors (option colors)
  "Give libghostty-vt a list of COLORS, each (r g b), for the current terminal.

OPTION says which ones they are. It's the number of a GHOSTTY_TERMINAL_OPT_COLOR in the
library's terminal.h, because the Lisp binding only names two of those. UPDATE-COLORS calls
this."
  (cffi:with-foreign-object (bytes :uint8 (* 3 (length colors)))
    (loop for byte in (apply #'append colors)
          for i from 0
          do (setf (cffi:mem-aref bytes :uint8 i) byte))
    (vt::terminal-set-pointer (terminal-handle *terminal*) option bytes)))

(defun update-colors ()
  "Tell the current terminal's libghostty-vt about the theme's colors, if they changed.

It uses them for the colors that programs choose by number, and to answer programs that ask
what the colors are. The frame loop calls this for every terminal on every frame, so setting
a color such as *FOREGROUND* is all it takes."
  (let ((colors (list* *foreground* *background* *cursor-color* (coerce *palette* 'list))))
    (unless (equal colors (terminal-colors *terminal*))
      ;; First, so that a color that's wrong is reported once and not on every frame.
      (setf (terminal-colors *terminal*) colors
            (terminal-stale *terminal*) t)
      (reporting-errors ("Colors")
        (set-library-colors 12 (list *foreground*))
        (set-library-colors 13 (list *background*))
        (set-library-colors 14 (list *cursor-color*))
        (set-library-colors 15 (coerce *palette* 'list))))))

(defun update-scrollback ()
  "Tell the current terminal how many lines to keep, if *SCROLLBACK-LINES* changed.

The frame loop calls this for every terminal on every frame. If the setting isn't a whole
number from 0 up, the bottom bar says so, once for each terminal, and nothing changes."
  (unless (eql *scrollback-lines* (terminal-scrollback *terminal*))
    ;; First, as in UPDATE-COLORS, so that a wrong value is reported once.
    (setf (terminal-scrollback *terminal*) *scrollback-lines*
          (terminal-stale *terminal*) t)
    (reporting-errors ("Scrollback")
      (check-type *scrollback-lines* (integer 0))
      ;; There's also a limit in bytes, which is a few hundred lines if nobody sets it. This
      ;; is the highest number it takes, for no such limit.
      (vt:set-scrollback (terminal-handle *terminal*) :lines *scrollback-lines*
                                                      :bytes (1- (expt 2 64))))))

(defun update-program-colors ()
  "Note which colors the program in the current terminal has set for itself.

Programs do that with the escape codes OSC 10, 11 and 12, for the text, the background and
the cursor. libghostty-vt has the color that counts, so one that's different from the
theme's is the program's. DRAW-PANE draws with TERMINAL-FOREGROUND and the others that this
sets."
  (let ((state (terminal-render-state *terminal*)))
    (destructuring-bind (foreground background cursor &rest palette)
        (terminal-colors *terminal*)
      (declare (ignore palette))
      (flet ((unless-theme (color theme-color)
               (unless (equal color theme-color) color)))
        (setf (terminal-foreground *terminal*)
              (unless-theme (vt:render-foreground state) foreground)
              (terminal-background *terminal*)
              (unless-theme (vt:render-background state) background)
              ;; 7 is GHOSTTY_RENDER_STATE_DATA_COLOR_CURSOR, which the binding leaves out.
              (terminal-cursor-color *terminal*)
              (unless-theme (vt::render-color state 7) cursor))))))

(defun feed-terminal (bytes)
  "Show BYTES, a vector, in the current terminal, as if its shell had printed them.

Escape codes for colors and the like work, and a new line needs both #\\Return and #\\Newline.
The shell knows nothing of it. It's the way to put text in a terminal without a shell:
  (feed-terminal (sb-ext:string-to-octets \"hello\"))

SEND-STRING goes the other way, to the shell."
  (vt:terminal-write (terminal-handle *terminal*) bytes)
  (setf (terminal-stale *terminal*) t))

(defvar *last-activity* 0
  "When a shell last printed something or a key was last pressed, as NOW says it.

It's for all terminals together. Compare it with NOW to find out how long nothing has
happened. Seance itself doesn't use it.")

(defun read-shell-output ()
  "Take in what the current terminal's shell has printed, and show it.

It spends a few milliseconds at most, shared by all the shells, so that the windows stay
responsive when a program prints a lot. The rest comes at the next frame. *OUTPUT-HOOK* is
called with each piece.

Returns true if there was anything, NIL if not, and :EOF if the shell has exited."
  (loop with shell = (terminal-shell *terminal*)
        with deadline = (+ (now) (/ 0.008d0 (max 1 (length *terminals*))))
        with any = nil
        for bytes = (read-shell shell)
        do (cond ((eq bytes :eof) (return :eof))
                 (bytes (feed-terminal bytes)
                        (run-hook *output-hook* bytes)
                        (setf any t)))
           ;; macOS hands over about 1 KB at a time, so in the middle of a lot of
           ;; output, give the program a moment to print more.
           (when (or (> (now) deadline)
                     (and (null bytes) (not (and any (wait-for-output shell 1)))))
             (when any
               (setf (terminal-title *terminal*)
                     (vt:terminal-title (terminal-handle *terminal*))
                     *last-activity* (now)))
             (return any))))

(defun update-screen ()
  "Copy the rows that changed from libghostty-vt into the current terminal's cells.

Then TERMINAL-SCREEN, TERMINAL-WRAPPED and TERMINAL-CURSOR are up to date. The frame loop
does this before it draws, for the terminals that are shown. If you FEED-TERMINAL and want
to read the result at once, or read one that no pane shows, call this first. It does nothing
if nothing changed."
  (when (terminal-stale *terminal*)
    (setf (terminal-stale *terminal*) nil)
    (let ((state (terminal-render-state *terminal*))
          (rows (terminal-row-iterator *terminal*))
          (cells (terminal-row-cells *terminal*))
          (screen (terminal-screen *terminal*)))
      (vt:render-state-update state (terminal-handle *terminal*))
      (update-program-colors)
      (vt:row-iterator-load state rows)
      (loop for y = (vt:row-next-dirty rows)
            while y
            when (< y (length screen))
              do (setf (aref (terminal-wrapped *terminal*) y) (vt:row-wrapped-p rows))
                 (vt:row-cells-load rows cells)
                 (loop for cell across (aref screen y)
                       while (vt:cell-next cells)
                       do (update-cell cell cells)))
      (vt:render-state-clean state)
      (multiple-value-bind (x y visible) (vt:render-cursor state)
        (setf (terminal-cursor *terminal*) (and visible x y (list x y)))))))

(defun update-cell (cell cells)
  "Fill CELL from the one that CELLS, libghostty-vt's place in a row, is at.

It sets every slot of CELL. This runs for every character of every row that changed, so it
only looks up what the cell has."
  (let ((styled (vt:cell-styled-p cells)))
    (setf (cell-text cell) (vt:cell-text cells)
          (cell-width cell) (vt:cell-width cells)
          (cell-background cell) (vt:cell-background cells)
          (cell-foreground cell) (and styled (vt:cell-foreground cells))
          (cell-flags cell) 0
          (cell-underline-color cell) nil)
    (when styled (update-cell-style cell cells))))

(defun update-cell-style (cell cells)
  "Fill in the style of CELL, besides its colors, from where CELLS is in a row.

That's CELL-FLAGS, with bold, italic and so on, and CELL-UNDERLINE-COLOR. UPDATE-CELL only
calls this for a cell that has a style."
  ;; The binding has a function for the flags, but none for the underline's color.
  (cffi:with-foreign-object (style '(:struct vt:style))
    (vt::check (vt::%cell-get cells :style style))
    (cffi:with-foreign-slots ((vt::flags vt::underline-tag vt::underline-r vt::underline-g
                               vt::underline-b)
                              style (:struct vt:style))
      (setf (cell-flags cell) vt::flags
            (cell-underline-color cell)
            (case vt::underline-tag
              (1 vt::underline-r)
              (2 (list vt::underline-r vt::underline-g vt::underline-b)))))))

;;; ---------------------------------------------------------------------------
;;; Asking about the screen

(defun row-text (row &optional (start 0) (end (terminal-columns *terminal*)))
  "The text in ROW of the current terminal, from column START up to END, as a string.

Rows and columns count from 0, in what's in view. Spaces at the end are left out, and a
character that's two cells wide is in it once. To read a whole screen, use SCREEN-TEXT."
  (string-right-trim
   " "
   (with-output-to-string (out)
     (loop for x from start below (min end (length (aref (terminal-screen *terminal*) row)))
           for cell = (aref (aref (terminal-screen *terminal*) row) x)
           do (case (cell-width cell)
                ((:spacer-tail :spacer-head))
                (t (write-string (if (string= (cell-text cell) "") " " (cell-text cell))
                                 out)))))))

(defun screen-text ()
  "Everything that's in view in the current terminal, as one string.

There's a line for each row, also when a long line was wrapped over several. It's what was
last copied by UPDATE-SCREEN. It doesn't have the lines that you can scroll back to."
  (with-lock
    (format nil "~{~A~^~%~}"
            (loop for y below (length (terminal-screen *terminal*)) collect (row-text y)))))

(defun terminal-mode-p (mode)
  "Whether the program in the current terminal has turned on MODE, a number.

These are the DEC private modes, which programs set with escape codes. 2004 is on if it
wants to know about pasting, for example. FULL-SCREEN-PROGRAM-P asks for some of them."
  (cffi:with-foreign-object (config '(:struct vt::terminal-mode-config))
    (setf (cffi:foreign-slot-value config '(:struct vt::terminal-mode-config) 'vt::mode) mode
          (cffi:foreign-slot-value config '(:struct vt::terminal-mode-config) 'vt::enabled) nil)
    (vt::check (vt::%terminal-get (terminal-handle *terminal*) vt::+terminal-data-mode+ config))
    (cffi:foreign-slot-value config '(:struct vt::terminal-mode-config) 'vt::enabled)))

(defun full-screen-program-p ()
  "Whether a program such as vim or less has the whole screen of the current terminal.

Such a program uses the alternate screen, where there's nothing to scroll back to. So the
wheel then sends it arrow keys instead."
  (or (terminal-mode-p 1049) (terminal-mode-p 1047) (terminal-mode-p 47)))

(defun scrolled-back ()
  "How many lines the current terminal's view is above the bottom. 0 is at the bottom.

SCROLL-VIEW changes it. The mode line shows it while you're looking back."
  (multiple-value-bind (offset total visible) (vt:terminal-scrollbar (terminal-handle *terminal*))
    (max 0 (- total offset visible))))

;;; ---------------------------------------------------------------------------
;;; The selection

(defun selected-spans ()
  "The selected part of each row, as a list of (row start end), from the top.

The part goes from column START up to END. It works out which end of the selection is first,
since you can drag either way. Only call it if TERMINAL-SELECTION isn't NIL. SELECTED-TEXT
and DRAW-SELECTION use it."
  (destructuring-bind ((row-a column-a) (row-b column-b)) (terminal-selection *terminal*)
    (when (or (< row-b row-a) (and (= row-a row-b) (< column-b column-a)))
      (rotatef row-a row-b)
      (rotatef column-a column-b))
    (loop with columns = (terminal-columns *terminal*)
          for row from row-a to (min row-b (1- (terminal-lines *terminal*)))
          collect (list row
                        (if (= row row-a) column-a 0)
                        (if (= row row-b) (min columns (1+ column-b)) columns)))))

(defun cell-selected-p (column row)
  "Whether the cell at COLUMN and ROW of the current terminal is selected.

DRAW-CELL asks this if selected text has a color of its own. It's NIL if nothing is
selected."
  (when (terminal-selection *terminal*)
    (flet ((place (row column) (+ column (* row (terminal-columns *terminal*)))))
      (destructuring-bind (from to) (terminal-selection *terminal*)
        (let ((from (apply #'place from)) (to (apply #'place to)))
          (<= (min from to) (place row column) (max from to)))))))

(defun selected-text ()
  "The text that's selected in the current terminal, as a string, or NIL if there's none.

A line that only wrapped because it was too long is joined again, and other rows are
separated by a newline. COPY puts this on the clipboard."
  (when (terminal-selection *terminal*)
    (with-output-to-string (out)
      (loop for ((row start end) . more) on (selected-spans)
            do (write-string (row-text row start end) out)
               (when (and more (not (aref (terminal-wrapped *terminal*) row)))
                 (terpri out))))))

;;; ---------------------------------------------------------------------------
;;; Sending things to the shell

(defun send-bytes (bytes)
  "Send BYTES, a vector, to the current terminal's shell, as if they'd been typed.

Use it for what isn't text: (send-bytes #(3)) is Ctrl-C. SEND-STRING is for text. The bytes
go out at the next frame. It does nothing if there's no shell. It doesn't take the lock,
which only matters outside of a command."
  (when (terminal-shell *terminal*)
    (write-shell (terminal-shell *terminal*) bytes)))

(defun send-string (text)
  "Type TEXT into the current terminal's shell, and return TEXT.

End it with a newline to run it as a command:
  (send-string (format nil \"ls -la~%\"))

It goes to whatever program is running, just like typing does, and the view goes to the
bottom. PASTE-TEXT tells the program that the text was pasted."
  (with-lock
    (send-bytes (sb-ext:string-to-octets (substitute #\Return #\Newline text)
                                         :external-format :utf-8))
    (scroll-view-to-bottom)
    text))

(defun scroll-view (rows)
  "Scroll the current terminal by ROWS. Negative goes back to earlier lines.

It stops at the first line that's kept and at the bottom. SCROLL-UP and SCROLL-DOWN go half
a screen, and SCROLL-VIEW-TO-BOTTOM goes all the way."
  (vt:scroll-viewport (terminal-handle *terminal*) rows)
  (setf (terminal-stale *terminal*) t))

(defun scroll-view-to-bottom ()
  "Scroll the current terminal down to where its shell is now.

Typing and pasting call this, so that you see what you type. It does nothing if the view is
there already."
  (vt:scroll-to-bottom (terminal-handle *terminal*))
  (setf (terminal-stale *terminal*) t))
