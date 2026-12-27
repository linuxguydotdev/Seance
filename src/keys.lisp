;;;; keys.lisp — turning key presses into commands, or into bytes for the shell.
;;;; HANDLE-KEY decides which. The default keys are in bindings.lisp.

(in-package :seance)

(defvar *option-is-meta* t
  "T makes Option-B send M-b, as shells and Emacs expect. NIL types the special
character that macOS puts on it.")

;;; raylib key code, Emacs name, libghostty-vt name
(defparameter *special-keys*
  '((256 "ESC" :escape) (257 "RET" :enter) (258 "TAB" :tab) (259 "DEL" :backspace)
    (260 "<insert>" :insert) (261 "<deletechar>" :delete) (262 "<right>" :arrow-right)
    (263 "<left>" :arrow-left) (264 "<down>" :arrow-down) (265 "<up>" :arrow-up)
    (266 "<prior>" :page-up) (267 "<next>" :page-down) (268 "<home>" :home) (269 "<end>" :end)
    (290 "<f1>" :f1) (291 "<f2>" :f2) (292 "<f3>" :f3) (293 "<f4>" :f4) (294 "<f5>" :f5)
    (295 "<f6>" :f6) (296 "<f7>" :f7) (297 "<f8>" :f8) (298 "<f9>" :f9) (299 "<f10>" :f10)
    (300 "<f11>" :f11) (301 "<f12>" :f12) (335 "RET" :numpad-enter)))

(defparameter *punctuation-keys*
  '((32 . :space) (39 . :quote) (44 . :comma) (45 . :minus) (46 . :period) (47 . :slash)
    (59 . :semicolon) (61 . :equal) (91 . :bracket-left) (92 . :backslash)
    (93 . :bracket-right) (96 . :backquote)))

(defparameter *shifted* "`~1!2@3#4$5%6^7&8*9(0)-_=+[{]}\\|;:'\",<.>/?"
  "Each character followed by the one Shift makes of it.")

(defun shift-character (character)
  (let ((position (position character *shifted*)))
    (if (and position (evenp position))
        (char *shifted* (1+ position))
        (char-upcase character))))

(defun physical-key (code)
  "The libghostty-vt name for a raylib key CODE."
  (cond ((third (assoc code *special-keys*)))
        ((cdr (assoc code *punctuation-keys*)))
        ((<= 65 code 90) (intern (string (code-char code)) :keyword))
        ((<= 48 code 57) (intern (format nil "DIGIT-~D" (- code 48)) :keyword))
        (t :unidentified)))

(defun base-character (code)
  "What a printable key types without Shift, on the current keyboard layout."
  (let ((name (rl-key-name code)))
    (cond ((and name (= (length name) 1)) (char-downcase (char name 0)))
          ((<= 32 code 126) (char-downcase (code-char code))))))

(defun modifiers-down ()
  "A list of :control, :meta, :shift and :super."
  (flet ((down (left right) (or (rl-key-down-p left) (rl-key-down-p right))))
    (append (when (down 341 345) '(:control)) (when (down 342 346) '(:meta))
            (when (down 340 344) '(:shift)) (when (down 343 347) '(:super)))))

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

(defvar *held-keys* '() "Codes of the keys being held down, for auto-repeat.")

(defun next-text ()
  "The next character macOS says was typed, as a string, or NIL."
  (let ((code (rl-char-pressed)))
    (when (plusp code) (string (code-char code)))))

(defun read-keyboard ()
  (let ((modifiers (modifiers-down)))
    (loop for code = (rl-key-pressed)
          until (zerop code)
          unless (<= 340 code 348)      ; a modifier by itself
            do (pushnew code *held-keys*)
               (read-key code modifiers :press))
    (setf *held-keys* (remove-if-not #'rl-key-down-p *held-keys*))
    (dolist (code *held-keys*)
      (when (rl-key-repeat-p code) (read-key code modifiers :repeat)))
    ;; Text without a key of its own, from an input method or a dead key.
    (loop for text = (next-text)
          while text do (handle-key text :text text))))

(defun read-key (code modifiers action)
  (let ((special (second (assoc code *special-keys*)))
        (chord (intersection modifiers (if *option-is-meta*
                                           '(:control :meta :super)
                                           '(:control :super)))))
    (cond (special
           (handle-key (key-description special modifiers)
                       :code code :modifiers modifiers :action action))
          (chord
           (loop while (next-text))     ; the character Option would have typed
           (let ((character (base-character code)))
             (when character
               (when (member :shift modifiers)
                 (setf character (shift-character character)))
               (handle-key (key-description (if (char= character #\Space) "SPC" character)
                                            (remove :shift modifiers))
                           :code code :modifiers modifiers :action action
                           :text (string character)))))
          (t
           (let ((text (next-text)))
             (when text
               (handle-key (if (string= text " ") "SPC" text)
                           :code code :modifiers (intersection modifiers '(:shift))
                           :action action :text text)))))))

;;; ---------------------------------------------------------------------------
;;; Deciding what a key does

(defvar *pending-keymap* nil "Set after the first key of a sequence such as s-j w.")
(defvar *pending-keys* "")
(defvar *read-key-function* nil "If set, it gets the next key sequence instead of running it.")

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
               (unless (or (member binding *help-commands*) (where-is binding *help-map*))
                 (setf *help* nil))
               (let ((*this-key* keys)) (call-command binding)))
              ((or pending (member :super modifiers))
               (message "~A isn't bound to anything" keys))
              (*help* (message "Close help with q to type in the terminal"))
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
  (let ((character (and code (not (assoc code *special-keys*)) (base-character code))))
    (vt:key-event-set-action *key-event* action)
    (vt:key-event-set-key *key-event* (if code (physical-key code) :unidentified))
    (vt:key-event-set-mods *key-event* (modifier-bits modifiers))
    (vt:key-event-set-codepoint *key-event* (if character (char-code character) 0))
    (vt:key-event-set-text *key-event* text))
  (send-bytes (vt:encode-key *key-encoder* *key-event*))
  (setf (terminal-selection *terminal*) nil)
  (scroll-view-to-bottom))
