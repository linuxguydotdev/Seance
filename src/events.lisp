;;;; events.lisp — what SDL says happened, passed on to keys.lisp and mouse.lisp.

(in-package :seance)

(defun handle-event (event)
  "Pass on what happened to the functions in keys.lisp and mouse.lisp."
  (flet ((mouse (x y buttons &optional (wheel 0))
           (handle-mouse (floor x) (floor y) buttons wheel)))
    (let ((type (sdl:event-type event)))
      (cond ((= type sdl:+key-down+)
             (let ((code (key-code event)))
               (unless (<= 224 code 231) ; a modifier by itself
                 (read-key code (modifiers-in (sdl:event-modifiers event))
                           (if (sdl:event-repeat-p event) :repeat :press)))))
            ((= type sdl:+text-input+) (read-text (sdl:event-text event)))
            ((= type sdl:+key-up+) (release-key))
            ((= type sdl:+mouse-motion+)
             (mouse (sdl:event-motion-x event) (sdl:event-motion-y event) *buttons*))
            ((or (= type sdl:+mouse-button-down+) (= type sdl:+mouse-button-up+))
             (let ((button (nth (1- (sdl:event-button event)) '(:left :middle :right))))
               (when button
                 (mouse (sdl:event-button-x event) (sdl:event-button-y event)
                        (if (= type sdl:+mouse-button-down+)
                            (adjoin button *buttons*)
                            (remove button *buttons*))))))
            ((= type sdl:+mouse-wheel+)
             (mouse (sdl:event-wheel-mouse-x event) (sdl:event-wheel-mouse-y event)
                    *buttons* (sdl:event-wheel-y event)))
            ((or (= type sdl:+window-close-requested+) (= type sdl:+quit+))
             (setf *quit* t))))))

(defun key-code (event)
  "Where the key of EVENT is on the keyboard, as SDL's scancode. If the system makes a key
such as Caps Lock act as Escape, it's where Escape is."
  (let* ((key (sdl:event-key event))
         (code (or (cdr (assoc key '((13 . 40) (27 . 41) (8 . 42) (9 . 43) (127 . 76))))
                   ;; Other keys that don't type anything have this bit and their code.
                   (and (logbitp 30 key) (logandc2 key (ash 1 30))))))
    (if (assoc code *special-keys*) code (sdl:event-scancode event))))

(defun key-character (code &optional shift)
  "What the key at CODE types on the current keyboard layout, or NIL."
  (let ((key (sdl:get-key-from-scancode code (if shift sdl:+shift+ 0) nil)))
    (when (and (<= 32 key) (/= key 127) (< key char-code-limit)) (code-char key))))

(defun modifiers-in (bits)
  "SDL's BITS as a list of :control, :meta, :shift and :super."
  (loop for (name mask) in `((:control ,sdl:+control+) (:meta ,sdl:+alt+)
                             (:shift ,sdl:+shift+) (:super ,sdl:+gui+))
        when (logtest mask bits) collect name))

(defun modifiers-down ()
  "The modifier keys being held down."
  (modifiers-in (sdl:get-mod-state)))

(defvar *option-hint* nil "What FOLLOW-OPTION-SETTING last told SDL.")

(defun follow-option-setting ()
  "Tell SDL whether Option types characters such as å on a Mac, as *OPTION-IS-META* says."
  (let ((hint (if *option-is-meta* "both" "none")))
    (unless (equal hint *option-hint*)
      (setf *option-hint* hint)
      (sdl:set-hint "SDL_MAC_OPTION_AS_ALT" hint))))
