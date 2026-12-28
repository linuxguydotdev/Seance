;;;; keys.lisp — turning key presses into commands, or into bytes for the shell.
;;;; HANDLE-KEY decides which. The default keys are in bindings.lisp.

(in-package :seance)

(defvar *option-is-meta* t
  "T makes Option-B send M-b, as shells and Emacs expect. NIL types the special
character that macOS puts on it.")

;;; SDL's number for where the key is, Emacs name, libghostty-vt name
(defparameter *special-keys*
  '((41 "ESC" :escape) (40 "RET" :enter) (43 "TAB" :tab) (42 "DEL" :backspace)
    (73 "<insert>" :insert) (76 "<deletechar>" :delete) (79 "<right>" :arrow-right)
    (80 "<left>" :arrow-left) (81 "<down>" :arrow-down) (82 "<up>" :arrow-up)
    (75 "<prior>" :page-up) (78 "<next>" :page-down) (74 "<home>" :home) (77 "<end>" :end)
    (58 "<f1>" :f1) (59 "<f2>" :f2) (60 "<f3>" :f3) (61 "<f4>" :f4) (62 "<f5>" :f5)
    (63 "<f6>" :f6) (64 "<f7>" :f7) (65 "<f8>" :f8) (66 "<f9>" :f9) (67 "<f10>" :f10)
    (68 "<f11>" :f11) (69 "<f12>" :f12) (88 "RET" :numpad-enter)))

(defparameter *punctuation-keys*
  '((44 . :space) (52 . :quote) (54 . :comma) (45 . :minus) (55 . :period) (56 . :slash)
    (51 . :semicolon) (46 . :equal) (47 . :bracket-left) (49 . :backslash)
    (48 . :bracket-right) (53 . :backquote)))

(defun physical-key (code)
  "The libghostty-vt name for the key at CODE."
  (cond ((third (assoc code *special-keys*)))
        ((cdr (assoc code *punctuation-keys*)))
        ((<= 4 code 29) (intern (string (code-char (+ code 61))) :keyword)) ; A to Z
        ((<= 30 code 39) (intern (format nil "DIGIT-~D" (mod (- code 29) 10)) :keyword))
        (t :unidentified)))

(defun modifier-bits (modifiers)
  (loop for (name . bit) in `((:control . ,vt:+mod-ctrl+) (:meta . ,vt:+mod-alt+)
                              (:shift . ,vt:+mod-shift+) (:super . ,vt:+mod-super+))
        when (member name modifiers) sum bit))

(defun key-description (name modifiers)
  "The Emacs spelling, such as \"C-M-x\"."
  (format nil "~:[~;C-~]~:[~;M-~]~:[~;S-~]~:[~;s-~]~A"
          (member :control modifiers) (member :meta modifiers)
          (member :shift modifiers) (member :super modifiers) name))

;;; ---------------------------------------------------------------------------
;;; Reading the keyboard

(define-window-variable *typed-key* nil
  "The key whose text comes next, as (code modifiers action), or :DONE if it was a command
and any text that still comes for it doesn't count.")

(defun read-key (code modifiers action)
  "A key went down. If it only types something, READ-TEXT gets that right after this."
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
  "TEXT was typed: with the last key, or with an input method or a dead key."
  (unless (eq *typed-key* :done)
    (destructuring-bind (&optional code modifiers (action :press)) (shiftf *typed-key* nil)
      (loop for character across text
            do (handle-key (if (char= character #\Space) "SPC" (string character))
                           :code code :modifiers (intersection modifiers '(:shift))
                           :action action :text (string character))))))

(defun release-key ()
  "A key went up, so no more text comes for it."
  (setf *typed-key* nil))

;;; ---------------------------------------------------------------------------
;;; Deciding what a key does

(define-window-variable *pending-keymap* nil "Set after the first key of a sequence such as s-j w.")
(define-window-variable *pending-keys* "" "Those keys, as text.")
(define-window-variable *read-key-function* nil "If set, it gets the next key sequence instead of running it.")

(defvar *system-keys* '()
  "Keys such as s-h that the system acts on while Seance has no use for them.")

(defun key-in-use-p (key)
  "T if KEY does something in the current window now, so the system should leave it alone."
  (and (or *read-key-function*          ; it's about to be described
           (lookup-key *global-map* key)
           (and *help* (lookup-key *help-map* key))
           (and *pending-keymap* (lookup-key *pending-keymap* key)))
       t))

(defun handle-key (key &key code modifiers (action :press) text)
  "Every key goes through here. KEY is its Emacs spelling. TEXT is what it types."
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

(defvar *key-encoder* nil)
(defvar *key-event* nil)

(defun send-key (key &key code modifiers (action :press) text)
  "What keys do unless they're bound: go to the shell. libghostty-vt picks the
bytes, because they depend on modes the running program has set."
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
