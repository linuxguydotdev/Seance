;;;; core.lisp — the parts that make this Emacs-like: commands, keymaps, hooks,
;;;; advice and messages. Nothing here knows about terminals.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; The lock. libghostty-vt isn't thread-safe, and code you evaluate from Emacs
;;; runs on another thread. The frame loop holds this lock while it works and
;;; lets go between frames. Commands take it for you.

(defvar *lock* (sb-thread:make-mutex :name "terminal")
  "Held by whoever is using a terminal. Take it with WITH-LOCK.

libghostty-vt isn't thread-safe, and what you evaluate from Emacs runs on another thread
than the windows. The frame loop holds this lock while it works, and lets go between frames.
A command takes it by itself. The same thread can take it several times.")

(defmacro with-lock (&body body)
  "Run BODY while the frame loop is between frames, and return what it returns.

Use it around code on another thread, such as Sly's, that touches a terminal or anything
else the windows show. The windows are drawn again afterwards, since BODY may have changed
something, also if it fails. They stand still until BODY is done, so keep it short.

Commands and hooks have the lock already. Taking it again in there does no harm."
  `(sb-thread:with-recursive-lock (*lock*)
     (unwind-protect (progn ,@body)
       (redraw-after-other-thread))))

;;; ---------------------------------------------------------------------------
;;; Docs for the slots of a structure. DEFSTRUCT has no place for them.

(defmacro document-slots (structure &body slots-and-docs)
  "Say what the slots of STRUCTURE, made with DEFSTRUCT, hold.

Each slot's name is followed by a string, as in this example from terminal.lisp:
  (document-slots cell
    text \"The characters in the cell, usually one.\"
    flags \"Bold, italic and so on, as bits.\")

The string becomes the docstring of the function that reads the slot, such as CELL-TEXT, so
help shows it for that and in the list of slots of the structure. It's an error if there's no
such slot. Slots of a DEFCLASS don't need this, because they can have a :DOCUMENTATION."
  `(progn
     ,@(loop for (slot documentation) on slots-and-docs by #'cddr
             collect `(setf (documentation (slot-reader ',structure ',slot) 'function)
                            ,documentation))
     ',structure))

(defun slot-reader (structure slot)
  "The name of the function that reads SLOT of STRUCTURE, a DEFSTRUCT, such as CELL-TEXT.

Both are symbols. An error if STRUCTURE has no such slot."
  (let ((found (find slot (sb-kernel:dd-slots (sb-kernel:find-defstruct-description structure))
                     :key #'sb-kernel:dsd-name :test #'string=)))
    (if found
        (sb-kernel:dsd-accessor-name found)
        (error "~S has no slot called ~S" structure slot))))

;;; ---------------------------------------------------------------------------
;;; When to draw. The frame loop, in main.lisp, sleeps until something happens: a key, the
;;; mouse, output from a shell, a command from Emacs, or the time REDRAW was given.

(defvar *redraw-at* 0
  "When to draw next, as NOW says it, or NIL if nothing has asked for it.

REDRAW sets it, and each frame clears it before it draws. TIME-TO-DRAW reads it, and draws
once in a while even if it's NIL.")

(defvar *frame-thread* nil
  "The thread that runs the frame loop, or NIL before it starts.

That's the main thread, and the only one that may draw. START sets it. WAKE-FRAME-LOOP and
REDRAW-AFTER-OTHER-THREAD compare it with the thread they're on.")

(defun redraw (&optional (seconds 0))
  "Draw the windows again SECONDS from now, or as soon as possible.

Seance only draws when something happens, so whatever changes what's on screen, or moves,
has to call this. SECONDS can be a fraction. If several ask, the earliest one counts, and
each frame has to ask again. So a function on *FRAME-HOOK* that moves something calls
(redraw) every time, and one that shows a clock calls (redraw 60).

Any thread may call it. Returns NIL."
  (sb-thread:with-recursive-lock (*lock*)
    (let ((time (+ (now) seconds)))
      (setf *redraw-at* (if *redraw-at* (min *redraw-at* time) time))))
  (wake-frame-loop)
  nil)

(defun redraw-after-other-thread ()
  "Call REDRAW, unless this is the frame loop's own thread, which knows what it did itself.

WITH-LOCK, MESSAGE and the server for Emacs call this, so that a change made from Emacs
shows at once. It does nothing before the frame loop has started."
  (when (and *frame-thread* (not (eq *frame-thread* sb-thread:*current-thread*)))
    (redraw)))

;;; ---------------------------------------------------------------------------
;;; Window variables, like Emacs' buffer-local ones. They're ordinary variables that hold
;;; what belongs to the current window, such as *PANE* and *HELP*. SELECT-WINDOW, in
;;; window.lisp, puts them away and brings out those of the next one.

(defvar *window-variables* '()
  "Every window variable, as a list of (name . function).

The function takes no arguments and returns the value for a new window.
DEFINE-WINDOW-VARIABLE adds to this, and SELECT-WINDOW goes through it to put away the
values of one window and bring out those of another.")

(defmacro define-window-variable (name value documentation)
  "Define NAME like DEFVAR does, but with a value of its own for each window.

VALUE is evaluated again for each new window, and DOCUMENTATION is the docstring, which has
to be there. Use it for what belongs to one window, such as what's open in its bottom bar:
  (define-window-variable *my-panel* nil \"The panel that's open in this window, or NIL.\")

It's an ordinary variable that holds the current window's value. SELECT-WINDOW swaps it, and
WITH-WINDOW, IN-EVERY-WINDOW and WINDOW-VALUE get at the ones of other windows. Don't go to
another window inside a LET of such a variable, because then the wrong value is put away."
  `(progn
     (defvar ,name ,value ,documentation)
     (note-window-variable ',name (lambda () ,value))
     ',name))

(defun note-window-variable (name function)
  "Remember that NAME is a window variable, and that FUNCTION makes its value for a new window.

DEFINE-WINDOW-VARIABLE calls this. If NAME is known already, only FUNCTION is replaced, so
loading a file again does no harm."
  (let ((known (assoc name *window-variables*)))
    (if known
        (setf (cdr known) function)
        (push (cons name function) *window-variables*))))

;;; ---------------------------------------------------------------------------
;;; Messages

(defvar *messages* '()
  "Everything that MESSAGE has said since Seance started, newest first, as a list of strings.

It's for all windows together. VIEW-MESSAGES shows it.")

(define-window-variable *shown-message* nil
  "The last message that was said in this window, or NIL.

It stays here after it has gone from the bottom bar. CURRENT-MESSAGE says whether it still
shows.")

(define-window-variable *message-time* 0
  "When *SHOWN-MESSAGE* was said, as NOW says it.

A message shows for *MESSAGE-SECONDS* from then. CLEAR-MESSAGE sets this back, so that the
time is up at once.")

(defvar *message-seconds* 6
  "How many seconds a message covers the mode line, the usual text in the bottom bar.

Change it any time. Messages that are gone are still in VIEW-MESSAGES.")

(defun now ()
  "The time in seconds since some moment in the past, as a number with a fraction.

It's for measuring how long something takes, or when it's time for something: compare two of
these. It isn't the time of day, and the moment it counts from is different each time the
computer or Seance starts."
  ;; On Linux, Lisp's own clock only moves every 4 milliseconds, a quarter of a frame.
  #+linux (multiple-value-bind (seconds nanoseconds) (sb-unix::clock-gettime 1)
            (+ seconds (/ nanoseconds 1d9)))
  #-linux (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun message (control &rest arguments)
  "Show a line in the current window's bottom bar, for *MESSAGE-SECONDS*.

CONTROL and ARGUMENTS are the same as FORMAT's: (message \"Copied ~D lines\" 3). The line
replaces the one that was there, and is added to *MESSAGES*, where VIEW-MESSAGES finds it.
While a prompt is open, the prompt is shown instead.

It can be called from any thread. Returns the text."
  (let ((text (apply #'format nil control arguments)))
    (push text *messages*)
    (setf *shown-message* text *message-time* (now))
    (redraw-after-other-thread)
    text))

(defun current-message ()
  "The message that the bottom bar shows now, or NIL once its time is up.

DRAW-BAR calls this to choose between a message and the mode line."
  (when (< (- (now) *message-time*) *message-seconds*) *shown-message*))

(defun clear-message ()
  "Take the message out of the bottom bar before its time is up.

It stays in *MESSAGES*. It does nothing if no message shows."
  (setf *message-time* (- (now) *message-seconds*)))

(define-window-variable *minibuffer* nil
  "The prompt that's open in this window's bottom bar, as a MINIBUFFER, or NIL.

ASK opens one and CANCEL-MINIBUFFER closes it. While there is one, HANDLE-KEY gives it every
key.")

(define-window-variable *help* nil
  "The help that covers the terminal in this window, as a HELP-PAGE, or NIL.

SHOW-HELP opens it, and setting this to NIL closes it. While it's open, the keys in
*HELP-MAP* work, and nothing you type goes to the shell.")

;;; ---------------------------------------------------------------------------
;;; Errors

(defvar *debug-on-error* nil
  "Whether an error opens the debugger. NIL shows it in the bottom bar and carries on.

T opens the debugger, in Emacs if Sly is connected and otherwise in the terminal that Seance
was started from. Everything in Seance waits until you pick a restart, and CARRY-ON is the
one that goes back to normal. An app without Sly has nowhere to show the debugger, so there
T does the same as NIL: see DEBUGGER-AVAILABLE-P.")

(defvar *last-error* nil
  "The last condition that REPORTING-ERRORS caught, or NIL.

The bottom bar only shows its text. With (describe *last-error*) in Emacs you can see the
rest.")

(defun debugger-available-p ()
  "Whether there's a place to show the debugger.

From source there is: the terminal that Seance was started from. An app has none, so there
it takes a connection from Sly. *DEBUG-ON-ERROR* only counts if this is true."
  (or (not *in-app*)
      (let ((connections (find-symbol "*CONNECTIONS*" (or (find-package :slynk) :cl))))
        (and connections (boundp connections) (symbol-value connections)))))

(defmacro reporting-errors ((what) &body body)
  "Run BODY and return what it returns. If it fails, say so in the bottom bar and return NIL.

WHAT is a string that comes before the error, such as \"init.lisp\", or a form that makes one,
which is evaluated even if nothing fails. It's in parentheses:
  (reporting-errors (\"My plugin\") (load-my-settings))

Use it for anything where a mistake shouldn't stop Seance. Commands and hooks have it around
them already. The error is in *LAST-ERROR*, and *DEBUG-ON-ERROR* opens the debugger instead.
Warnings are left alone."
  `(call-reporting-errors ,what (lambda () ,@body)))

(defun call-reporting-errors (what function)
  "Call FUNCTION, which takes no arguments, and handle an error the way REPORTING-ERRORS says.

WHAT is the string to put before the error. The error's text is put on one line. This is the
function that REPORTING-ERRORS expands to, so the macro stays small and this can be replaced
while Seance runs."
  (restart-case
      (handler-bind ((error
                       (lambda (condition)
                         (setf *last-error* condition)
                         (unless (and *debug-on-error* (debugger-available-p))
                           (message "~A: ~A" what
                                    (format nil "~{~A~^ ~}"
                                            (split-words
                                             (substitute #\Space #\Newline
                                                         (princ-to-string condition)))))
                           (invoke-restart 'carry-on)))))
        (funcall function))
    (carry-on ()
      :report "Give up on this and keep the terminal running."
      nil)))

;;; ---------------------------------------------------------------------------
;;; Commands: functions you can bind to a key or run by name with M-x.

(defvar *commands* '()
  "The names of all commands, as a list of symbols, the newest first.

DEFCOMMAND adds to it, and M-x lists it. To take a command out:
  (setf *commands* (remove 'my-command *commands*))")

(defun split-command-body (body)
  "The parts of BODY, what's in a DEFCOMMAND after its arguments, as three values.

They're the label and the docstring, each NIL if it isn't there, and the list of forms that
are left. The label and the docstring can be in either order. A string at the very end is
what the command returns, and not a docstring."
  (let ((label nil) (docstring nil))
    (loop for form = (first body)
          do (cond ((and (null label) (consp form) (eq :label (first form)))
                    (setf label (second form)))
                   ;; A string at the end is what the command returns.
                   ((and (null docstring) (stringp form) (rest body))
                    (setf docstring form))
                   (t (return (values label docstring body))))
             (pop body))))

(defmacro defcommand (name lambda-list &body body)
  "Define NAME as a function that's also a command, which a key can run and M-x lists.

  (defcommand say-hello (&optional (name \"you\"))
    (:label \"Say hello\")
    \"Greet NAME in the bottom bar.

NAME is who to greet, or \\\"you\\\" if it's left out, as it is from a key.\"
    (message \"Hello, ~A\" name))

The label is what which-key shows for its keys: a few words, starting with a capital and
without a period. COMMAND-LABEL reads it. The docstring is for help. Its first line is a
sentence that makes sense by itself, because M-x shows only that. After an empty line it
says the rest: what the command acts on, what the arguments mean, what happens in unusual
cases, and which functions and variables are involved. You can leave out both while you're
trying something, and FIND-UNDOCUMENTED lists what still needs them.

A key calls the command without arguments, so make them all optional. BODY runs while
holding the lock, so a command can also be called from another thread."
  (multiple-value-bind (label docstring body) (split-command-body body)
    `(progn
       (defun ,name ,lambda-list
         ,@(when docstring (list docstring))
         (with-lock ,@body))
       (setf (command-label ',name) ,label)
       (pushnew ',name *commands*)
       ',name)))

(defun command-label (name)
  "The few words that which-key shows for the command NAME, or NIL if nobody wrote any.

DEFCOMMAND sets it from its :LABEL. To have other words for a command that isn't yours:
  (setf (command-label 'only-pane) \"Maximize\")
For other words on a single key, give DEFINE-KEYS a :DESCRIPTION."
  (get name 'command-label))

(defun (setf command-label) (label name)
  (setf (get name 'command-label) label))

(defvar *this-command* nil
  "The command that's running, or NIL when none is.

It's a command's name, or whatever else the key was bound to. CALL-COMMAND binds it, so it's
NIL when you call the command like a function. Compare *LAST-COMMAND*.")

(defvar *last-command* nil
  "The command that ran before this one, from a key or from M-x, or NIL if there wasn't any.

A command can look at it to do something else the second time in a row:
  (if (eq *last-command* *this-command*) ...)")

(defvar *this-key* nil
  "The keys that ran the command, such as \"s-1\" or \"M-SPC b b\", or NIL.

It's NIL if the command wasn't run from a key. SELECT-TAB uses it, so that one command can
be on nine keys and go to the tab with the number of the key.")

(defstruct key-action
  "What a key runs when DEFINE-KEYS was given an expression and not a command's name.

It keeps the code next to the function, so that help and which-key can say what the key
does. KEY-BINDING-FORM writes the code that makes one, and CALL-COMMAND runs it."
  function form description)

(document-slots key-action
  function "A function without arguments that evaluates the expression."
  form "The expression as it was written, for help to show."
  description "What the key is for, as text, or NIL if nobody has said.")

(defun call-command (command)
  "Run COMMAND the way a key does, and return it.

COMMAND is a command's name, or whatever else a key can be bound to: a function or a
KEY-ACTION. It's called without arguments. An error is reported in the bottom bar.
*THIS-COMMAND* is COMMAND in the meantime, and *LAST-COMMAND* is from then on.

To run a command as part of your own code, call it like any function instead."
  (let ((*this-command* command))
    (reporting-errors ((command-name command 40))
      (funcall (if (key-action-p command) (key-action-function command) command))))
  (setf *last-command* command))

(defun command-name (command &optional width)
  "COMMAND as text on one line, the way it's shown in help.

COMMAND is a name, or whatever else a key is bound to: for an expression it's the code. If
the text is longer than WIDTH, it's cut and ends in three dots. Without WIDTH it's never
cut."
  (let* ((*package* (find-package :seance)) (*print-case* :downcase) (*print-pretty* nil)
         (text (substitute #\Space #\Newline
                           (typecase command
                             (symbol (string-downcase command))
                             (key-action (prin1-to-string (key-action-form command)))
                             (function (prin1-to-string (sb-kernel:%fun-name command)))
                             (t (prin1-to-string command))))))
    (if (and width (> (length text) width))
        (concatenate 'string (subseq text 0 (- width 3)) "...")
        text)))

(defun command-summary (command)
  "The first line of what's written about COMMAND, or \"\" if there's nothing.

For a command's name or a function that's from its docstring, and for a KEY-ACTION it's the
description that DEFINE-KEYS was given. M-x and DESCRIBE-KEY-BRIEFLY show it."
  (let ((text (or (typecase command
                    (key-action (key-action-description command))
                    ((or symbol function) (documentation command 'function)))
                  "")))
    (subseq text 0 (position #\Newline text))))

;;; ---------------------------------------------------------------------------
;;; Keymaps. Keys are written the way Emacs writes them: "s-x" is Cmd-X (s is
;;; super), "C-c" Ctrl-C, "M-b" Option-B, "s-<up>" Cmd-Up, and "s-j w" is Cmd-J
;;; followed by W. Shift shows in the character: "s-X", "s-+". Special keys are
;;; RET TAB ESC SPC DEL <up> <down> <left> <right> <prior> <next> <home> <end>
;;; <deletechar> <f1>..<f12>, and take S- for shift.

(defun make-keymap ()
  "Make a new, empty keymap, for DEFINE-KEY and DEFINE-KEYS to add to.

A keymap is a hash table from a key, spelled as in Emacs, to what it does. That's a command,
or another keymap for the keys that follow. Bind a keymap to a key to have a group of keys
after it."
  (make-hash-table :test 'equal))

(defvar *global-map* (make-keymap)
  "The keys that Seance handles itself. Any other key goes to the shell.

These always work, except that a prompt in the bottom bar takes every key, and *HELP-MAP*
comes first while help is open. DEFINE-KEYS adds to it: (define-keys *global-map* \"s-g\"
'my-command). What's in it at first is in bindings.lisp.")

(defun split-words (string)
  "The parts of STRING between spaces, as a list of strings.

Several spaces in a row count as one, and an empty string has no parts. Keys such as \"C-x b\"
and what you type to search are split with this. A newline isn't a space here."
  (loop with start = 0
        for end = (position #\Space string :start start)
        for word = (subseq string start end)
        unless (string= word "") collect word
        while end
        do (setf start (1+ end))))

(defun contains-words-p (words text)
  "Whether every one of WORDS, a list of strings, is somewhere in TEXT.

The order doesn't matter, nor whether letters are capitals, and a word can be part of a
longer one. It's true if WORDS is empty. All the lists that you search by typing use this."
  (every (lambda (word) (search word text :test #'char-equal)) words))

(defun canonical-key (key)
  "KEY, one key such as \"s-C-x\", with its modifiers in the order C- M- S- s-.

Then different spellings of the same key are equal. DEFINE-KEY and KEY-BINDING do this to
every key, so in init.lisp you can write the modifiers in any order. A key without modifiers
comes back as it is."
  (let ((modifiers '()))
    (loop while (and (> (length key) 2)
                     (char= (char key 1) #\-)
                     (find (char key 0) "CMSs"))
          do (push (char key 0) modifiers)
             (setf key (subseq key 2)))
    (format nil "~{~C-~}~A"
            (loop for m across "CMSs" when (member m modifiers) collect m)
            key)))

(defvar *key-labels* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "The labels that single keys have of their own, apart from their command's.

For each keymap that has any, it's a table from the key to its label. SET-KEY-LABEL changes
it and KEY-LABEL reads it. A keymap that's no longer used goes from here by itself.")

(defun define-key (keymap keys command &optional label)
  "Make KEYS run COMMAND in KEYMAP, and return COMMAND.

KEYS is a string with one key or several, separated by spaces: \"s-g\" or \"C-c g s\". For
several, the keymaps in between are made when they're needed, in place of a command on one
of the first keys. COMMAND is a symbol, a function, or a keymap for the keys that follow.
NIL unbinds KEYS.

LABEL is what which-key shows for these keys instead of the label that the command has. For
a keymap it's what the group is for, as with DEFINE-PREFIX.

DEFINE-KEYS is easier in init.lisp, and can also bind keys to an expression. This is a
function, so it's the one for keys that have to be worked out."
  (loop for (key . more) on (mapcar #'canonical-key (split-words keys))
        do (cond ((and more (hash-table-p (gethash key keymap)))
                  (setf keymap (gethash key keymap)))
                 (more (setf keymap (setf (gethash key keymap) (make-keymap))))
                 (t (if command
                        (setf (gethash key keymap) command)
                        (remhash key keymap))
                    ;; Also without a LABEL, because an old one was about the old command.
                    (set-key-label keymap key (and (not (hash-table-p command)) label))
                    (when (and label (hash-table-p command))
                      (setf (keymap-description command) label)))))
  command)

(defun set-key-label (keymap key label)
  "Give KEY in KEYMAP a LABEL of its own, or take it away if LABEL is NIL.

KEY is a single key, spelled as CANONICAL-KEY has it. DEFINE-KEY calls this, also without a
label, because an old one was about the old command."
  (let ((labels (gethash keymap *key-labels*)))
    (cond (label
           (unless labels
             (setf labels (setf (gethash keymap *key-labels*) (make-hash-table :test 'equal))))
           (setf (gethash key labels) label))
          (labels (remhash key labels)))))

(defmacro define-keys (keymap &body keys-and-commands)
  "Bind several keys in KEYMAP. Each has a command's name, or an expression to evaluate.

  (define-keys *leader-map*
    \"g c\" 'git-commit
    \"g C\" 'git-commit-all :description \"Commit everything\"
    \"g s\" (send-string (format nil \"git status~%\")) :description \"Git status\")

An expression is evaluated each time the key is pressed. What's quoted, a variable, NIL,
#'NAME and (lambda () ...) are bound as they are, as DEFINE-KEY does it, and NIL unbinds the
key.

A :DESCRIPTION is what which-key and help show for the key. A command has a label already,
so it only needs one to say something else on this key. Use DEFINE-KEY for keys that have to
be worked out."
  (let ((map (gensym "KEYMAP")) (label (gensym "LABEL")))
    `(let ((,map ,keymap))
       ,@(loop while keys-and-commands
               collect (let ((keys (pop keys-and-commands)))
                         (when (or (keywordp keys) (null keys-and-commands))
                           (error "DEFINE-KEYS: ~S isn't a key with something to run" keys))
                         (let* ((form (pop keys-and-commands))
                                (description (when (eq :description (first keys-and-commands))
                                               (pop keys-and-commands)
                                               (pop keys-and-commands))))
                           `(let ((,label ,description))
                              (declare (ignorable ,label))
                              (define-key ,map ,keys
                                ,(key-binding-form form (and description label))
                                ,label)))))
       nil)))

(defun key-binding-form (form description)
  "The code that DEFINE-KEYS writes for binding a key to FORM.

A quoted name, a function or a variable is bound as it is. For any other expression the code
makes a KEY-ACTION that evaluates it, holding the lock, each time the key is pressed.
DESCRIPTION is the code for what the key is for, or NIL. This runs when DEFINE-KEYS is
expanded, so it works on code, not on values."
  (let ((as-it-is (or (atom form) (member (first form) '(quote function lambda)))))
    (cond ((not as-it-is)
           `(make-key-action :function (lambda () (with-lock ,form))
                             :form ',form :description ,description))
          (description `(describe-binding ,form ',form ,description))
          (t form))))

(defun describe-binding (binding form description)
  "Return BINDING with DESCRIPTION attached, for a key that DEFINE-KEYS binds to it.

FORM is the code that BINDING came from. A keymap gets the description itself, as with
DEFINE-PREFIX. A function is put in a KEY-ACTION, so the description only counts for this
key. A command's name comes back as it is, since DEFINE-KEY keeps the label for the key.
It's an error if BINDING is anything else."
  (etypecase binding
    (null nil)
    (hash-table (setf (keymap-description binding) description) binding)
    (symbol binding)                    ; DEFINE-KEY remembers it for the key
    (function (make-key-action :function binding :form form :description description))))

(defun lookup-key (keymap key)
  "What the single key KEY does in KEYMAP: a command, a keymap if more keys follow, or NIL.

KEY has to be spelled as CANONICAL-KEY has it. KEY-BINDING takes a whole sequence, in any
spelling."
  (values (gethash key keymap)))

(defun key-binding (keymap keys)
  "What the sequence KEYS does in KEYMAP: a command, a keymap if more keys follow, or NIL.

KEYS is a string such as \"M-SPC b b\". It can also return a function or a KEY-ACTION, if
that's what the keys were bound to. WHERE-IS goes the other way, from a command to its keys."
  (loop for key in (mapcar #'canonical-key (split-words keys))
        for binding = (lookup-key keymap key) then (and (hash-table-p binding)
                                                        (lookup-key binding key))
        finally (return binding)))

(defun binding-label (binding)
  "The words that somebody wrote to say what BINDING does, or NIL if nobody has.

BINDING is whatever a key can be bound to: a command's name, an expression, a function, or a
keymap, which gets a + in front. KEY-LABEL also knows about labels that belong to a single
key."
  (typecase binding
    (null nil)
    (symbol (command-label binding))
    (hash-table (let ((description (keymap-description binding)))
                  (when description (concatenate 'string "+" description))))
    (key-action (key-action-description binding))))

(defun key-label (keymap keys)
  "The words that somebody wrote to say what the sequence KEYS does in KEYMAP, or NIL.

A label for these keys themselves, from DEFINE-KEYS or DEFINE-KEY, comes before the one of
the command. Which-key shows this, and BINDING-TEXT has what to show instead if it's NIL."
  (let* ((words (mapcar #'canonical-key (split-words keys)))
         (map (if (rest words)
                  (key-binding keymap (format nil "~{~A~^ ~}" (butlast words)))
                  keymap)))
    (when (hash-table-p map)
      (let ((key (first (last words))) (labels (gethash map *key-labels*)))
        (or (and labels (gethash key labels))
            (binding-label (lookup-key map key)))))))

(defun where-is (command &optional (keymap *global-map*) (prefix ""))
  "The shortest key sequence that runs COMMAND, as a string, or NIL if none does.

It looks in KEYMAP and the keymaps inside it. COMMAND can also be a keymap, to find the key
that the others follow. PREFIX is put in front of what it finds, which is how it calls
itself for the keymaps inside. KEYS-OF returns all of a command's keys, from every keymap
that help knows."
  (let ((found '()))
    (loop for key being the hash-keys of keymap using (hash-value binding)
          do (cond ((eq binding command) (push (concatenate 'string prefix key) found))
                   ((hash-table-p binding)
                    (let ((deeper (where-is command binding
                                            (concatenate 'string prefix key " "))))
                      (when deeper (push deeper found))))))
    (first (sort found (lambda (a b) (or (< (length a) (length b))
                                         (and (= (length a) (length b)) (string> a b))))))))

;;; A keymap can say what its keys are for, which help shows for the key before them.

(defvar *keymap-descriptions* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "What each keymap that has a description is for, as a table from the keymap to a string.

Set one with DEFINE-PREFIX and read it with KEYMAP-DESCRIPTION. A keymap that's no longer
used goes from here by itself.")

(defun keymap-description (keymap)
  "What the keys in KEYMAP are for, such as \"Git\", or NIL if nobody has said.

Which-key shows it with a + for the key that comes before them, and DESCRIBE-KEY shows it
above the list. DEFINE-PREFIX sets it, and so does (setf (keymap-description keymap) \"Git\")."
  (values (gethash keymap *keymap-descriptions*)))

(defun (setf keymap-description) (description keymap)
  "Say what the keys in KEYMAP are for. DESCRIPTION is a string, or NIL to say nothing."
  (setf (gethash keymap *keymap-descriptions*) description))

(defun define-prefix (keymap keys description)
  "Say what the group of keys that follow KEYS is for, and return its keymap.

  (define-prefix *leader-map* \"g\" \"Git\")

DESCRIPTION is a few words, which which-key shows as \"+Git\" and help above the list of the
keys. This can come before or after the DEFINE-KEYS for the keys themselves. If KEYS has no
keymap yet, it gets an empty one, in place of a command that was on KEYS."
  (let ((prefix (key-binding keymap keys)))
    (unless (hash-table-p prefix)
      (setf prefix (make-keymap))
      (define-key keymap keys prefix))
    (setf (keymap-description prefix) description)
    prefix))

;;; The leader key comes before every key in *LEADER-MAP*, like Space in Doom Emacs. A
;;; plain Space has to reach the shell, so it's Meta-Space, as in Doom while you type.

(defvar *leader-map* (make-keymap)
  "The keys that follow the leader key, which is Option-Space unless you change it.

  (define-keys *leader-map* \"b b\" 'switch-buffer)

They're the same on a Mac and on Linux, and the first letter is what they're about, as in
Doom Emacs. Programs can't use them, so this is the best place for keys of your own.
USE-LEADER-KEY changes the key they follow.")

(defvar *leader-key* nil
  "The keys that come before the ones in *LEADER-MAP*, such as \"M-SPC\", or NIL for none.

Change it with USE-LEADER-KEY, because setting this doesn't bind anything.")

(defun use-leader-key (keys)
  "Make KEYS the leader key instead of the current one, and return KEYS.

KEYS is a string such as \"M-SPC\" or \"M-m\". The old one goes back to doing nothing, or to the
shell, unless it has been bound to something else since. With NIL there's no leader key, and
*LEADER-MAP* keeps its keys for the next one."
  (with-lock
    (when (and *leader-key*
               ;; Something else may have that key by now.
               (eq *leader-map* (key-binding *global-map* *leader-key*)))
      (define-key *global-map* *leader-key* nil))
    (setf *leader-key* keys)
    (when keys (define-key *global-map* keys *leader-map*))
    keys))

;;; ---------------------------------------------------------------------------
;;; Hooks: lists of functions to call when something happens.

(defvar *startup-hook* '()
  "Functions to call once, when the first window is open and its shell is running.

They get no arguments. Use it in init.lisp for what needs a window or a terminal, because
init.lisp itself is loaded before there are any:
  (add-hook *startup-hook* 'split-right)")

(defvar *output-hook* '()
  "Functions to call with each vector of bytes that a shell prints, after the screen has them.

*TERMINAL* is the terminal of that shell, which may be one that no pane shows. A piece of
output can begin or end anywhere, also in the middle of a character. All output waits for
these functions, so they should be quick.")

(defvar *close-hook* '()
  "Functions to call with each terminal that closes, just before it's freed.

The terminal is no longer in *TERMINALS* and its shell has been hung up, but its text can
still be read. Keep CLOSE-PANES-OF in this list: it closes the panes that show the terminal.")

(defvar *frame-hook* '()
  "Functions to call each time a window has been drawn, to draw on top of it.

They get no arguments, and *WINDOW* is the one that was drawn. This is the only place for
drawing of your own, with functions such as DRAW-TEXT and DRAW-RECTANGLE. Seance only draws
when something happens, so a function that shows something that moves has to call REDRAW
every time.

One that fails is reported and taken out of the list, as RUN-HOOK does.")

(defmacro add-hook (hook function)
  "Add FUNCTION to HOOK, a variable with a list of functions, unless it's already there.

FUNCTION is best a symbol, as in (add-hook *frame-hook* 'my-function). Then a new definition
of it counts at once, and REMOVE-HOOK can find it. The newest one is called first. HOOK
isn't quoted."
  `(with-lock (pushnew ,function ,hook)))

(defmacro remove-hook (hook function)
  "Take FUNCTION out of HOOK: (remove-hook *frame-hook* 'my-function).

It does nothing if FUNCTION isn't in there. A LAMBDA can only be taken out if you kept the
function itself, which is why a symbol is better."
  `(with-lock (setf ,hook (remove ,function ,hook))))

(defmacro run-hook (hook &rest arguments)
  "Call each function in HOOK with ARGUMENTS, in the order of the list.

One that fails is reported in the bottom bar and taken out of the list, so a mistake in a
function on *FRAME-HOOK* doesn't repeat 60 times a second. The rest are still called. HOOK
is the variable itself, not quoted, and what the functions return is ignored."
  (let ((function (gensym)) (ok (gensym)))
    `(dolist (,function ,hook)
       (let ((,ok nil))
         (reporting-errors ((format nil "~(~A~) removed from ~(~A~)" ,function ',hook))
           (funcall ,function ,@arguments)
           (setf ,ok t))
         (unless ,ok (setf ,hook (remove ,function ,hook)))))))

;;; ---------------------------------------------------------------------------
;;; Advice: wrap any function of the terminal without rewriting it.

(defun advise (name label wrapper)
  "Have WRAPPER called instead of the function NAME, and return NAME.

WRAPPER gets the original function and then the arguments, so it can do something before or
after, or not call it at all:
  (advise 'mode-line 'my-clock
          (lambda (original) (format nil \"~A  ~A\" (funcall original) (my-time))))

LABEL is a symbol that names this piece of advice. Using the same one again replaces it, and
UNADVISE takes it off. Several labels on one function are wrapped around each other. The
advice stays when the function is defined again."
  (with-lock
    (sb-int:encapsulate name label wrapper)
    name))

(defun unadvise (name label)
  "Take the advice called LABEL off the function NAME, and return NAME.

The function then does what it did before ADVISE. It does nothing if there's no such advice.
Other advice on NAME stays."
  (with-lock
    (sb-int:unencapsulate name label)
    name))
