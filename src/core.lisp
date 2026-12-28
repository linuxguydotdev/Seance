;;;; core.lisp — the parts that make this Emacs-like: commands, keymaps, hooks,
;;;; advice and messages. Nothing here knows about terminals.

(in-package :seance)

;;; ---------------------------------------------------------------------------
;;; The lock. libghostty-vt isn't thread-safe, and code you evaluate from Emacs
;;; runs on another thread. The frame loop holds this lock while it works and
;;; lets go between frames. Commands take it for you.

(defvar *lock* (sb-thread:make-mutex :name "terminal")
  "Held by whoever is using a terminal. Take it with WITH-LOCK.")

(defmacro with-lock (&body body)
  "Run BODY while the frame loop is between frames. If that's from another thread, such as
Sly's, the windows are drawn again afterwards, since BODY may have changed something."
  `(sb-thread:with-recursive-lock (*lock*)
     (unwind-protect (progn ,@body)
       (redraw-after-other-thread))))

;;; ---------------------------------------------------------------------------
;;; When to draw. The frame loop, in main.lisp, sleeps until something happens: a key, the
;;; mouse, output from a shell, a command from Emacs, or the time REDRAW was given.

(defvar *redraw-at* 0 "When to draw next, as NOW says it, or NIL if nothing has asked.")
(defvar *frame-thread* nil "The thread that runs the frame loop, or NIL before it starts.")

(defun redraw (&optional (seconds 0))
  "Draw the windows again SECONDS from now, or as soon as possible. The earliest one that's
asked for counts, and each frame has to ask again. So a function on *FRAME-HOOK* that moves
something calls (redraw), and one that changes once a minute (redraw 60)."
  (sb-thread:with-recursive-lock (*lock*)
    (let ((time (+ (now) seconds)))
      (setf *redraw-at* (if *redraw-at* (min *redraw-at* time) time))))
  (wake-frame-loop)
  nil)

(defun redraw-after-other-thread ()
  "REDRAW, if this isn't the frame loop. It knows what it did itself."
  (when (and *frame-thread* (not (eq *frame-thread* sb-thread:*current-thread*)))
    (redraw)))

;;; ---------------------------------------------------------------------------
;;; Window variables, like Emacs' buffer-local ones. They're ordinary variables that hold
;;; what belongs to the current window, such as *PANE* and *HELP*. SELECT-WINDOW, in
;;; window.lisp, puts them away and brings out those of the next one.

(defvar *window-variables* '()
  "Each is (name . function). The function returns the value for a new window.")

(defmacro define-window-variable (name value documentation)
  "Like DEFVAR, but each window has its own. VALUE is evaluated again for each."
  `(progn
     (defvar ,name ,value ,documentation)
     (note-window-variable ',name (lambda () ,value))
     ',name))

(defun note-window-variable (name function)
  (let ((known (assoc name *window-variables*)))
    (if known
        (setf (cdr known) function)
        (push (cons name function) *window-variables*))))

;;; ---------------------------------------------------------------------------
;;; Messages

(defvar *messages* '() "Everything MESSAGE has said, newest first.")
(define-window-variable *shown-message* nil "The last message said in this window.")
(define-window-variable *message-time* 0 "When that was.")
(defvar *message-seconds* 6 "How long a message covers the mode line.")

(defun now ()
  "Seconds since some moment in the past, for measuring time."
  ;; On Linux, Lisp's own clock only moves every 4 milliseconds, a quarter of a frame.
  #+linux (multiple-value-bind (seconds nanoseconds) (sb-unix::clock-gettime 1)
            (+ seconds (/ nanoseconds 1d9)))
  #-linux (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun message (control &rest arguments)
  "Show a line in the current window's bottom bar. Arguments are the same as FORMAT's."
  (let ((text (apply #'format nil control arguments)))
    (push text *messages*)
    (setf *shown-message* text *message-time* (now))
    (redraw-after-other-thread)
    text))

(defun current-message ()
  (when (< (- (now) *message-time*) *message-seconds*) *shown-message*))

(defun clear-message ()
  "Take the message out of the bottom bar. It stays in *MESSAGES*."
  (setf *message-time* (- (now) *message-seconds*)))

(define-window-variable *minibuffer* nil
  "The prompt that's open in the bottom bar, or NIL.")
(define-window-variable *help* nil
  "The help that covers the terminal, or NIL. See help.lisp.")

;;; ---------------------------------------------------------------------------
;;; Errors

(defvar *debug-on-error* nil
  "NIL shows an error in the bottom bar and carries on. T opens the debugger,
in Emacs if Sly is connected. The window freezes until you pick a restart.")

(defvar *last-error* nil "The last condition that was caught.")

(defun debugger-available-p ()
  "Seance.app has no shell to show SBCL's debugger in, so there it needs Sly."
  (or (not *in-app*)
      (let ((connections (find-symbol "*CONNECTIONS*" (or (find-package :slynk) :cl))))
        (and connections (boundp connections) (symbol-value connections)))))

(defmacro reporting-errors ((what) &body body)
  "Run BODY. If it fails, say so in the bottom bar and return NIL."
  `(call-reporting-errors ,what (lambda () ,@body)))

(defun call-reporting-errors (what function)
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

(defvar *commands* '() "Names of all commands.")

(defmacro defcommand (name lambda-list &body body)
  "Define NAME as a function, and list it as a command. It's called with no
arguments from a key, so make any arguments optional."
  (multiple-value-bind (docstring body)
      (if (and (stringp (first body)) (rest body))
          (values (first body) (rest body))
          (values nil body))
    `(progn
       (defun ,name ,lambda-list
         ,@(when docstring (list docstring))
         (with-lock ,@body))
       (pushnew ',name *commands*)
       ',name)))

(defvar *this-command* nil "The command that's running.")
(defvar *last-command* nil "The command that ran before it.")
(defvar *this-key* nil "The keys that ran it, such as \"s-1\", or NIL if it wasn't run from a key.")

(defun call-command (name)
  "Run the command NAME the way a key does. An error is reported in the bottom bar."
  (let ((*this-command* name))
    (reporting-errors ((string-downcase name))
      (funcall name)))
  (setf *last-command* name))

(defun command-summary (name)
  "The first line of NAME's documentation."
  (let ((text (or (documentation name 'function) "")))
    (subseq text 0 (position #\Newline text))))

;;; ---------------------------------------------------------------------------
;;; Keymaps. Keys are written the way Emacs writes them: "s-x" is Cmd-X (s is
;;; super), "C-c" Ctrl-C, "M-b" Option-B, "s-<up>" Cmd-Up, and "s-j w" is Cmd-J
;;; followed by W. Shift shows in the character: "s-X", "s-+". Special keys are
;;; RET TAB ESC SPC DEL <up> <down> <left> <right> <prior> <next> <home> <end>
;;; <deletechar> <f1>..<f12>, and take S- for shift.

(defun make-keymap ()
  "A new, empty keymap for DEFINE-KEY."
  (make-hash-table :test 'equal))

(defvar *global-map* (make-keymap)
  "Keys the terminal handles itself. Any other key goes to the shell.")

(defun split-words (string)
  "The parts of STRING between spaces, as a list."
  (loop with start = 0
        for end = (position #\Space string :start start)
        for word = (subseq string start end)
        unless (string= word "") collect word
        while end
        do (setf start (1+ end))))

(defun contains-words-p (words text)
  "True if every one of WORDS is somewhere in TEXT, in either case."
  (every (lambda (word) (search word text :test #'char-equal)) words))

(defun canonical-key (key)
  "KEY with its modifiers in the order C- M- S- s-, so that spellings compare equal."
  (let ((modifiers '()))
    (loop while (and (> (length key) 2)
                     (char= (char key 1) #\-)
                     (find (char key 0) "CMSs"))
          do (push (char key 0) modifiers)
             (setf key (subseq key 2)))
    (format nil "~{~C-~}~A"
            (loop for m across "CMSs" when (member m modifiers) collect m)
            key)))

(defun define-key (keymap keys command)
  "Make KEYS run COMMAND, a symbol. NIL unbinds them."
  (loop for (key . more) on (mapcar #'canonical-key (split-words keys))
        do (cond ((and more (hash-table-p (gethash key keymap)))
                  (setf keymap (gethash key keymap)))
                 (more (setf keymap (setf (gethash key keymap) (make-keymap))))
                 (command (setf (gethash key keymap) command))
                 (t (remhash key keymap))))
  command)

(defun define-keys (keymap &rest keys-and-commands)
  "DEFINE-KEY for several: (define-keys *leader-map* \"g s\" 'git-status \"g c\" 'git-commit)."
  (loop for (keys command) on keys-and-commands by #'cddr
        do (define-key keymap keys command)))

(defun lookup-key (keymap key)
  "What KEY does in KEYMAP: a command, another keymap if more keys follow, or NIL."
  (values (gethash key keymap)))

(defun key-binding (keymap keys)
  "What the sequence KEYS does in KEYMAP, as LOOKUP-KEY says it for one key."
  (loop for key in (mapcar #'canonical-key (split-words keys))
        for binding = (lookup-key keymap key) then (and (hash-table-p binding)
                                                        (lookup-key binding key))
        finally (return binding)))

(defun where-is (command &optional (keymap *global-map*) (prefix ""))
  "The first key sequence that runs COMMAND, or NIL."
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
  "What each keymap that has a description is for. Set one with DEFINE-PREFIX.")

(defun keymap-description (keymap)
  "What the keys in KEYMAP are for, or NIL if nobody has said."
  (values (gethash keymap *keymap-descriptions*)))

(defun (setf keymap-description) (description keymap)
  (setf (gethash keymap *keymap-descriptions*) description))

(defun define-prefix (keymap keys description)
  "Say what the keys that follow KEYS are for: (define-prefix *leader-map* \"g\" \"Git\").
It can come before or after their DEFINE-KEY. A command on KEYS itself is replaced."
  (let ((prefix (key-binding keymap keys)))
    (unless (hash-table-p prefix)
      (setf prefix (make-keymap))
      (define-key keymap keys prefix))
    (setf (keymap-description prefix) description)
    prefix))

;;; The leader key comes before every key in *LEADER-MAP*, like Space in Doom Emacs. A
;;; plain Space has to reach the shell, so it's Meta-Space, as in Doom while you type.

(defvar *leader-map* (make-keymap)
  "The keys that follow the leader key: (define-key *leader-map* \"b b\" 'switch-buffer).")

(defvar *leader-key* nil "The leader key. Change it with USE-LEADER-KEY.")

(defun use-leader-key (keys)
  "Make KEYS, such as \"M-SPC\" or \"M-m\", the leader key instead of the current one.
With NIL there isn't one."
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

(defvar *startup-hook* '() "Called once, when the window is open and the shell is running.")
(defvar *output-hook* '() "Called with each vector of bytes the shell prints.")
(defvar *close-hook* '() "Called with each terminal that closes, just before it's freed.")
(defvar *frame-hook* '() "Called when a window has been drawn, to draw on top. See REDRAW.")

(defmacro add-hook (hook function)
  "Add FUNCTION, preferably a symbol, to HOOK: (add-hook *frame-hook* 'my-function)."
  `(with-lock (pushnew ,function ,hook)))

(defmacro remove-hook (hook function)
  "Take FUNCTION out of HOOK: (remove-hook *frame-hook* 'my-function)."
  `(with-lock (setf ,hook (remove ,function ,hook))))

(defmacro run-hook (hook &rest arguments)
  "Call each function in HOOK. One that fails is reported and removed, so a
mistake in a frame hook doesn't repeat 60 times a second."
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
  "Call WRAPPER instead of the function NAME. WRAPPER gets the original function,
then the arguments. LABEL names this piece of advice, so you can replace it or
UNADVISE it."
  (with-lock
    (sb-int:encapsulate name label wrapper)
    name))

(defun unadvise (name label)
  "Take the advice called LABEL off the function NAME."
  (with-lock
    (sb-int:unencapsulate name label)
    name))
