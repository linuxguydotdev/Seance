;;;; events.lisp — what SDL says happened, passed on to keys.lisp and mouse.lisp.

(in-package :seance)

(defun handle-event (event)
  "Take in what happened, in the window it happened in. A key press or a click there makes it
the current one from now on, and so does the system when it gives it the keyboard."
  (let* ((type (sdl:event-type event))
         (id (if (<= sdl:+window-first+ type sdl:+mouse-wheel+) (sdl:event-window event) 0))
         (window (if (zerop id)         ; not about one window
                     *window*
                     (find id (open-windows) :key #'window-id))))
    (when (and window
               (member type (list sdl:+window-focus-gained+ sdl:+window-close-requested+
                                  sdl:+key-down+ sdl:+text-input+
                                  sdl:+mouse-button-down+)))
      (select-window window))
    (when (or window (zerop id))        ; not from one that just closed
      (with-window window
        (run-hook *event-hook* event)
        (handle-window-event type event)))))

(defun handle-window-event (type event)
  "Pass on an EVENT in the current window to the functions in keys.lisp and mouse.lisp."
  (flet ((mouse (x y buttons &optional (wheel 0))
           (handle-mouse (floor x) (floor y) buttons wheel)))
    (cond ((= type sdl:+quit+) (setf *quit* t))
          ((= type sdl:+key-down+)
           (let ((code (key-code event)))
             (unless (<= 224 code 231)  ; a modifier by itself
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
          ((= type sdl:+window-focus-gained+) (setf (window-focused *window*) t))
          ((= type sdl:+window-focus-lost+) (setf (window-focused *window*) nil))
          ((= type sdl:+window-close-requested+) (call-command 'close-window)))))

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
