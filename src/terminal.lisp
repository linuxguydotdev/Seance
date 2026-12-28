;;;; terminal.lisp — a terminal: libghostty-vt's idea of the screen, a copy of it
;;;; in Lisp cells, and the shell that prints to it.
;;;;
;;;; Functions here act on *TERMINAL*, the current one, the way Emacs functions act
;;;; on the current buffer. To use another, bind it:
;;;;   (let ((*terminal* other)) (send-string "hi"))

(in-package :seance)

(define-window-variable *terminal* nil
  "The current terminal: the one that's shown in the current window and gets its keys.")
(defvar *terminals* '() "Every open terminal. Their shells all keep running.")

(defvar *columns* 100 "How many cells wide the window is when it opens.")
(defvar *lines* 30 "How many lines tall it is, without the bottom bar.")
(defvar *scrollback-lines* 10000
  "How many lines each terminal keeps to scroll back to. A change counts at once, and a
smaller number drops the oldest lines. Memory is only taken as lines come in: 1 KB for each
at 120 columns, and more if the window is wider or the text has many colors.")

(defclass terminal ()
  ((handle :accessor terminal-handle
           :documentation "libghostty-vt's terminal, to pass to vt: functions.")
   (render-state :accessor terminal-render-state)
   (row-iterator :accessor terminal-row-iterator)
   (row-cells :accessor terminal-row-cells)
   (shell :initform nil :accessor terminal-shell
          :documentation "NIL if the terminal only holds text that Lisp put there.")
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
   (columns :initarg :columns :accessor terminal-columns)
   (lines :initarg :lines :accessor terminal-lines)
   (title :initform "" :accessor terminal-title
          :documentation "The title set by the program that's running.")
   (screen :accessor terminal-screen
           :documentation "A vector of rows. Each row is a vector of CELLs.")
   (wrapped :accessor terminal-wrapped
            :documentation "For each row, true if its text continues on the next one.")
   (cursor :initform nil :accessor terminal-cursor
           :documentation "(column row), or NIL when it's hidden.")
   (selection :initform nil :accessor terminal-selection
              :documentation "NIL, or ((row column) (row column)): where the drag began and ended.")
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
  (:documentation "One shell and its screen."))

(defstruct cell
  (text "" :type string)   ; usually one character; empty for a blank cell
  (foreground nil)         ; (r g b), or NIL for the default color
  (background nil)
  (flags 0 :type fixnum)   ; test against vt:+style-bold+ and friends
  (underline-color nil)    ; (r g b), a number in *PALETTE*, or NIL for the text's color
  (width :narrow))         ; :narrow, :wide, :spacer-tail or :spacer-head


(cffi:defcallback write-pty-callback :void
    ((terminal :pointer) (userdata :pointer) (data :pointer) (length :size))
  (declare (ignore terminal userdata))    ; it answers while we feed *TERMINAL*
  ;; The terminal answering a question a program asked, such as "where's the cursor?"
  (let ((bytes (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (i length) (setf (aref bytes i) (cffi:mem-aref data :uint8 i)))
    (send-bytes bytes)))

(defun unique-terminal-name (name &optional terminal)
  "NAME, or NAME<2> and so on if a terminal other than TERMINAL has it, like Emacs'
buffer names."
  (loop for number from 1
        for candidate = (if (= number 1) name (format nil "~A<~D>" name number))
        unless (find candidate (remove terminal *terminals*) :key #'terminal-name :test #'string=)
          return candidate))

(defun terminal-label (&optional (terminal *terminal*))
  "What to call TERMINAL on screen: the name a person gave it, or the title its
program set, or the name it started with."
  (if (or (terminal-renamed terminal) (string= (terminal-title terminal) ""))
      (terminal-name terminal)
      (terminal-title terminal)))

(defun open-terminal (&key (columns *columns*) (lines *lines*) (shell t)
                        (name (if shell (file-namestring *shell*) "text")))
  "Start a shell in a new terminal and make it the current one. With :SHELL NIL
there's no shell, only the text you give to FEED-TERMINAL."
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
  "Hang up on TERMINAL's shell and forget it. Another one becomes current, if there is one."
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
  "How many buffers to keep to read after closing a window ended their shells.")

(defun end-terminal (terminal)
  "Hang up on TERMINAL's shell, but keep its text. The oldest such terminals are forgotten
when there are more than *ENDED-BUFFERS*."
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
  "Give TERMINAL blank cells, to be filled in by UPDATE-SCREEN."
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
  "Make the current terminal COLUMNS by LINES. The cell's size is in pixels."
  (setf (terminal-columns *terminal*) columns
        (terminal-lines *terminal*) lines)
  (vt:terminal-resize (terminal-handle *terminal*) columns lines
                      :cell-width cell-width :cell-height cell-height)
  (when (terminal-shell *terminal*)
    (resize-shell (terminal-shell *terminal*) columns lines
                  (* columns cell-width) (* lines cell-height)))
  (make-screen *terminal*))

(defun set-library-colors (option colors)
  "Give libghostty-vt a list of COLORS for the current terminal. OPTION is the number
of a GHOSTTY_TERMINAL_OPT_COLOR in its terminal.h, as the binding only names two."
  (cffi:with-foreign-object (bytes :uint8 (* 3 (length colors)))
    (loop for byte in (apply #'append colors)
          for i from 0
          do (setf (cffi:mem-aref bytes :uint8 i) byte))
    (vt::terminal-set-pointer (terminal-handle *terminal*) option bytes)))

(defun update-colors ()
  "Tell the current terminal about the theme's colors if they changed. It looks up
the ones that programs choose by number, and answers programs that ask for them."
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
  "Tell the current terminal how many lines to keep if *SCROLLBACK-LINES* changed."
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
  "Note which colors the program in the current terminal set for itself, with the
escape codes OSC 10, 11 and 12. The library has them, or else the theme's."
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
  "Show BYTES as if the shell had printed them."
  (vt:terminal-write (terminal-handle *terminal*) bytes)
  (setf (terminal-stale *terminal*) t))

(defvar *last-activity* 0 "When the shell last printed something or a key was pressed.")

(defun read-shell-output ()
  "Take in what the shell has printed, for a few milliseconds at most, shared by all
the shells, so the window stays responsive. Return :EOF if the shell has exited."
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
  "Copy the rows that changed into the terminal's cells."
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
  "Fill CELL from the one that libghostty-vt's cursor CELLS is at."
  (let ((styled (vt:cell-styled-p cells)))
    (setf (cell-text cell) (vt:cell-text cells)
          (cell-width cell) (vt:cell-width cells)
          (cell-background cell) (vt:cell-background cells)
          (cell-foreground cell) (and styled (vt:cell-foreground cells))
          (cell-flags cell) 0
          (cell-underline-color cell) nil)
    (when styled (update-cell-style cell cells))))

(defun update-cell-style (cell cells)
  "Fill in what SGR codes say about CELL, besides its colors."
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
  "The text in ROW from column START up to END, without trailing spaces."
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
  "Everything on screen, as one string."
  (with-lock
    (format nil "~{~A~^~%~}"
            (loop for y below (length (terminal-screen *terminal*)) collect (row-text y)))))

(defun terminal-mode-p (mode)
  "Whether the running program has turned on DEC private MODE."
  (cffi:with-foreign-object (config '(:struct vt::terminal-mode-config))
    (setf (cffi:foreign-slot-value config '(:struct vt::terminal-mode-config) 'vt::mode) mode
          (cffi:foreign-slot-value config '(:struct vt::terminal-mode-config) 'vt::enabled) nil)
    (vt::check (vt::%terminal-get (terminal-handle *terminal*) vt::+terminal-data-mode+ config))
    (cffi:foreign-slot-value config '(:struct vt::terminal-mode-config) 'vt::enabled)))

(defun full-screen-program-p ()
  "True while something like vim or less has the whole screen."
  (or (terminal-mode-p 1049) (terminal-mode-p 1047) (terminal-mode-p 47)))

(defun scrolled-back ()
  "How many lines the view is above the bottom."
  (multiple-value-bind (offset total visible) (vt:terminal-scrollbar (terminal-handle *terminal*))
    (max 0 (- total offset visible))))

;;; ---------------------------------------------------------------------------
;;; The selection

(defun selected-spans ()
  "The selected part of each row, as a list of (row start end)."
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
  (when (terminal-selection *terminal*)
    (flet ((place (row column) (+ column (* row (terminal-columns *terminal*)))))
      (destructuring-bind (from to) (terminal-selection *terminal*)
        (let ((from (apply #'place from)) (to (apply #'place to)))
          (<= (min from to) (place row column) (max from to)))))))

(defun selected-text ()
  "The text that's selected, or NIL."
  (when (terminal-selection *terminal*)
    (with-output-to-string (out)
      (loop for ((row start end) . more) on (selected-spans)
            do (write-string (row-text row start end) out)
               (when (and more (not (aref (terminal-wrapped *terminal*) row)))
                 (terpri out))))))

;;; ---------------------------------------------------------------------------
;;; Sending things to the shell

(defun send-bytes (bytes)
  "Send BYTES to the shell, as if they'd been typed."
  (when (terminal-shell *terminal*)
    (write-shell (terminal-shell *terminal*) bytes)))

(defun send-string (text)
  "Type TEXT into the shell. End it with a newline (~%) to run it:
  (send-string (format nil \"ls -la~%\"))"
  (with-lock
    (send-bytes (sb-ext:string-to-octets (substitute #\Return #\Newline text)
                                         :external-format :utf-8))
    (scroll-view-to-bottom)
    text))

(defun scroll-view (rows)
  "Scroll by ROWS. Negative goes back in time."
  (vt:scroll-viewport (terminal-handle *terminal*) rows)
  (setf (terminal-stale *terminal*) t))

(defun scroll-view-to-bottom ()
  (vt:scroll-to-bottom (terminal-handle *terminal*))
  (setf (terminal-stale *terminal*) t))
