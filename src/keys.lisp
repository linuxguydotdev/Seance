;;;; keys.lisp — turning key presses into commands, or into bytes for the shell.
;;;; HANDLE-KEY decides which. The default keys are in bindings.lisp.

(in-package :seance)

(defvar *option-is-meta* t
  "Whether the Option key is Emacs' Meta.

T makes Option-B send M-b, as shells and Emacs expect. NIL types the character that macOS
has on it, such as å. Then keys bound to M- something don't work, and the leader key has to
be another one: see USE-LEADER-KEY. On Linux this is about Alt.")

;;; SDL's number for where the key is, Emacs name, libghostty-vt name
(defparameter *special-keys*
  '((41 "ESC" :escape) (40 "RET" :enter) (43 "TAB" :tab) (42 "DEL" :backspace)
    (73 "<insert>" :insert) (76 "<deletechar>" :delete) (79 "<right>" :arrow-right)
    (80 "<left>" :arrow-left) (81 "<down>" :arrow-down) (82 "<up>" :arrow-up)
    (75 "<prior>" :page-up) (78 "<next>" :page-down) (74 "<home>" :home) (77 "<end>" :end)
    (58 "<f1>" :f1) (59 "<f2>" :f2) (60 "<f3>" :f3) (61 "<f4>" :f4) (62 "<f5>" :f5)
    (63 "<f6>" :f6) (64 "<f7>" :f7) (65 "<f8>" :f8) (66 "<f9>" :f9) (67 "<f10>" :f10)
    (68 "<f11>" :f11) (69 "<f12>" :f12) (88 "RET" :numpad-enter))
  "The keys that don't type a character, as a list of (code name library-name).

The code is SDL's number for where the key is, the name is how Emacs writes it, such as
\"<up>\", and the last is what libghostty-vt calls it. KEY-CODE and READ-KEY use it to tell
these from keys that type something.")

(defparameter *punctuation-keys*
  '((44 . :space) (52 . :quote) (54 . :comma) (45 . :minus) (55 . :period) (56 . :slash)
    (51 . :semicolon) (46 . :equal) (47 . :bracket-left) (49 . :backslash)
    (48 . :bracket-right) (53 . :backquote))
  "Where the space bar and the punctuation keys are, as a list of (code . library-name).

The code is SDL's number for the place, and the name is what libghostty-vt calls what a US
keyboard has there. PHYSICAL-KEY looks here.")

(defun physical-key (code)
  "What libghostty-vt calls the key at CODE, SDL's number for a place on the keyboard.

It's the key that a US keyboard has there, such as :A or :DIGIT-1, whatever the layout.
That's what the library wants, because some programs ask for the place of a key. One that
isn't known is :UNIDENTIFIED."
  (cond ((third (assoc code *special-keys*)))
        ((cdr (assoc code *punctuation-keys*)))
        ((<= 4 code 29) (intern (string (code-char (+ code 61))) :keyword)) ; A to Z
        ((<= 30 code 39) (intern (format nil "DIGIT-~D" (mod (- code 29) 10)) :keyword))
        (t :unidentified)))

(defun modifier-bits (modifiers)
  "MODIFIERS, a list such as (:control :shift), as the number that libghostty-vt has for them.

MODIFIERS-IN makes such a list from SDL's number."
  (loop for (name . bit) in `((:control . ,vt:+mod-ctrl+) (:meta . ,vt:+mod-alt+)
                              (:shift . ,vt:+mod-shift+) (:super . ,vt:+mod-super+))
        when (member name modifiers) sum bit))

(defun key-description (name modifiers)
  "How Emacs writes the key NAME with MODIFIERS, such as \"C-M-x\".

NAME is a character or a name from *SPECIAL-KEYS*, and MODIFIERS is a list of :CONTROL,
:META, :SHIFT and :SUPER. They come out in the order that CANONICAL-KEY uses, so the result
can be looked up in a keymap."
  (format nil "~:[~;C-~]~:[~;M-~]~:[~;S-~]~:[~;s-~]~A"
          (member :control modifiers) (member :meta modifiers)
          (member :shift modifiers) (member :super modifiers) name))

;;; ---------------------------------------------------------------------------
;;; Reading the keyboard

(define-window-variable *typed-key* nil
  "The key whose text comes next, as (code modifiers action), or :DONE, or NIL.

SDL says that a key went down and then, apart from that, what it typed. READ-KEY sets this
and READ-TEXT uses it. It's :DONE if the key was already handled, so that text which still
comes for it doesn't count.")

(defun read-key (code modifiers action)
  "Take in that the key at CODE went down.

MODIFIERS is a list such as (:control), and ACTION is :PRESS or :REPEAT. A special key, or
one with Ctrl, Option or Cmd, goes to HANDLE-KEY now. One that only types something is left
for READ-TEXT, which gets the text right after this. HANDLE-WINDOW-EVENT calls this."
  (let ((special (second (assoc code *special-keys*)))
        (chord (intersection modifiers (if *option-is-meta*
                                           '(:control :meta :super)
                                           '(:control :super)))))
    (setf *typed-key* (if (or special chord) :done (list code modifiers action)))
    (cond (special
           (handle-key (key-description special modifiers)
                       :code code :modifiers modifiers :action action))
          (chord
           (let ((character (key-character code (member :shift modifiers))))
             (when character
               (handle-key (key-description (if (char= character #\Space) "SPC" character)
                                            (remove :shift modifiers))
                           :code code :modifiers modifiers :action action
                           :text (string character))))))))

(defun read-text (text)
  "Take in TEXT that was typed, a character at a time, with HANDLE-KEY.

It comes from the last key, or from an input method or a dead key, which can give several
characters at once. It's ignored if READ-KEY has handled the key already."
  (unless (eq *typed-key* :done)
    (destructuring-bind (&optional code modifiers (action :press)) (shiftf *typed-key* nil)
      (loop for character across text
            do (handle-key (if (char= character #\Space) "SPC" (string character))
                           :code code :modifiers (intersection modifiers '(:shift))
                           :action action :text (string character))))))

(defun release-key ()
  "Take in that a key went up, so no more text comes for it.

READ-KEY sets *TYPED-KEY*, and this clears it."
  (setf *typed-key* nil))

;;; ---------------------------------------------------------------------------
;;; Deciding what a key does

(define-window-variable *pending-keymap* nil
  "The keymap for the next key, after the first keys of a sequence, or NIL.

After the leader key, for example, it's *LEADER-MAP*. The which-key plugin shows what's in
it. HANDLE-KEY sets it, and the next key clears it, whether or not it's bound.")

(define-window-variable *pending-keys* ""
  "The keys of the sequence so far, such as \"M-SPC b\", or \"\" if there's none.

It goes with *PENDING-KEYMAP*.")

(define-window-variable *read-key-function* nil
  "A function to call with the next key sequence instead of running it, or NIL.

It gets the keys as a string, and what they're bound to or NIL. It's only for one sequence,
so HANDLE-KEY sets this back to NIL before it calls the function. DESCRIBE-KEY works with
it.")

(defvar *system-keys* '()
  "Keys such as \"s-h\" that the system acts on while Seance has no use for them.

On a Mac, FIND-MENU-KEYS fills it with the keys of the menu bar. As long as such a key isn't
bound here, pressing it does what macOS has for it, and Seance says nothing about it.")

(defun key-in-use-p (key)
  "Whether KEY, such as \"s-h\", does something in the current window right now.

It's true if it's bound in *GLOBAL-MAP*, in the help that's open or after the keys pressed
so far, or if DESCRIBE-KEY waits for a key. FOLLOW-KEY-BINDINGS asks this, to leave the
other keys to macOS."
  (and (or *read-key-function*          ; it's about to be described
           (lookup-key *global-map* key)
           (and *help* (lookup-key *help-map* key))
           (and *pending-keymap* (lookup-key *pending-keymap* key)))
       t))

(defun handle-key (key &key code modifiers (action :press) text)
  "Do what KEY is for: every key you press goes through here.

KEY is how Emacs writes it, such as \"s-c\" or \"a\". A prompt gets it if there's one open. Then
the keymaps are looked at: *HELP-MAP* while help is open, and *GLOBAL-MAP*, or what follows
the keys before it. If KEY isn't bound, SEND-KEY sends it to the shell, except for one with
Cmd.

CODE is the key's place on the keyboard, MODIFIERS a list such as (:control), ACTION is
:PRESS or :REPEAT, and TEXT what the key types. They're for the shell, so to press a key
from Lisp you often only need (handle-key \"s-t\")."
  (setf *last-activity* (now))
  (if *minibuffer*
      (minibuffer-key key (unless (intersection modifiers '(:control :meta :super)) text))
      (let ((binding (or (and *help* (null *pending-keymap*) (lookup-key *help-map* key))
                         (lookup-key (or *pending-keymap* *global-map*) key)))
            (keys (string-left-trim " " (concatenate 'string *pending-keys* " " key)))
            (pending *pending-keymap*))
        (setf *pending-keymap* nil *pending-keys* "")
        (when pending (clear-message))  ; the one about the first key
        (cond ((hash-table-p binding)
               (setf *pending-keymap* binding *pending-keys* keys)
               (message "~A-" keys))
              (*read-key-function*
               (funcall (shiftf *read-key-function* nil) keys binding))
              (binding
               ;; Don't let a command act on a terminal that help is covering.
               (unless (or (member binding *help-commands*) (where-is binding *help-map*)
                           (where-is binding *help-keys*))
                 (setf *help* nil))
               (let ((*this-key* keys)) (call-command binding)))
              ((and (null pending) (member key *system-keys* :test #'string=))) ; it has acted
              ((or pending (member :super modifiers))
               (message "~A isn't bound to anything" keys))
              (*help* (message "Close help with q to type in the terminal"))
              ((terminal-ended *terminal*)
               (message "The shell in this buffer has ended~@[. ~A forgets it~]"
                        (where-is 'kill-buffer)))
              (t (send-key key :code code :modifiers modifiers :action action :text text))))))

(defvar *key-encoder* nil
  "libghostty-vt's object that turns keys into bytes, or NIL before the first key.

SEND-KEY makes it and uses it for every terminal.")

(defvar *key-event* nil
  "libghostty-vt's object for the key that's being sent, or NIL before the first key.

SEND-KEY fills it in again for each key.")

(defun send-key (key &key code modifiers (action :press) text)
  "Send KEY to the current terminal's shell, which is what happens to a key that isn't bound.

libghostty-vt picks the bytes, because they depend on what the running program has asked
for. It goes by CODE, MODIFIERS, ACTION and TEXT, as HANDLE-KEY has them. KEY itself is only
for advice on this function to look at. Afterwards nothing is selected, and the view is at
the bottom.

To type text from Lisp, use SEND-STRING."
  (declare (ignorable key))
  (unless *key-encoder*
    (setf *key-encoder* (vt:key-encoder-new) *key-event* (vt:key-event-new)))
  (vt:key-encoder-set-from-terminal *key-encoder* (terminal-handle *terminal*))
  (cffi:with-foreign-object (option-as-alt :int)
    (setf (cffi:mem-ref option-as-alt :int) (if *option-is-meta* 1 0))
    (cffi:foreign-funcall "ghostty_key_encoder_set" :pointer *key-encoder* :int 7
                                                    :pointer option-as-alt :int))
  (let ((character (and code (not (assoc code *special-keys*)) (key-character code))))
    (vt:key-event-set-action *key-event* action)
    (vt:key-event-set-key *key-event* (if code (physical-key code) :unidentified))
    (vt:key-event-set-mods *key-event* (modifier-bits modifiers))
    (vt:key-event-set-codepoint *key-event* (if character (char-code character) 0))
    (vt:key-event-set-text *key-event* text))
  (send-bytes (vt:encode-key *key-encoder* *key-event*))
  (setf (terminal-selection *terminal*) nil)
  (scroll-view-to-bottom))
