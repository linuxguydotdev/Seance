;;;; events.lisp — what SDL says happened, passed on to keys.lisp and mouse.lisp.

(in-package :seance)

(defun handle-event (event)
  "Take in EVENT, SDL's pointer to something that happened, in the window where it did.

A key press or a click makes that window the current one from now on, and so does the system
when it gives it the keyboard. Other events, such as the mouse moving over it, only do so
while they're handled. *EVENT-HOOK* gets the event first, and then HANDLE-WINDOW-EVENT does.
One that's about a window that just closed is ignored."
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
  "Pass on EVENT to the functions in keys.lisp and mouse.lisp, in the current window.

TYPE is what SDL:EVENT-TYPE says about it. It also notes when the window gets or loses the
keyboard, and runs CLOSE-WINDOW for its close button. Anything else is ignored: *EVENT-HOOK*
is the place for that."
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
  "Where the key of EVENT is on the keyboard, as SDL's number for that place.

If the system makes one key act as another, such as Caps Lock as Escape, it's the place of
the other one."
  (let* ((key (sdl:event-key event))
         (code (or (cdr (assoc key '((13 . 40) (27 . 41) (8 . 42) (9 . 43) (127 . 76))))
                   ;; Other keys that don't type anything have this bit and their code.
                   (and (logbitp 30 key) (logandc2 key (ash 1 30))))))
    (if (assoc code *special-keys*) code (sdl:event-scancode event))))

(defun key-character (code &optional shift)
  "The character that the key at CODE types on the current keyboard layout, or NIL.

With SHIFT it's the one that you get with that key held. It's NIL for a key that types
nothing, such as an arrow."
  (let ((key (sdl:get-key-from-scancode code (if shift sdl:+shift+ 0) nil)))
    (when (and (<= 32 key) (/= key 127) (< key char-code-limit)) (code-char key))))

(defun modifiers-in (bits)
  "BITS, SDL's number for the modifier keys, as a list of :CONTROL, :META, :SHIFT and :SUPER.

It doesn't say whether it was the left or the right one. Option is :META and Cmd is :SUPER."
  (loop for (name mask) in `((:control ,sdl:+control+) (:meta ,sdl:+alt+)
                             (:shift ,sdl:+shift+) (:super ,sdl:+gui+))
        when (logtest mask bits) collect name))

(defun modifiers-down ()
  "The modifier keys that are held down now, as a list of :CONTROL, :META, :SHIFT and :SUPER.

The mouse uses this. A key press has its own, from when it was pressed."
  (modifiers-in (sdl:get-mod-state)))

(defvar *option-hint* nil
  "What FOLLOW-OPTION-SETTING last told SDL, or NIL before the first time.

It's there so that SDL is only told when *OPTION-IS-META* changes.")

(defun follow-option-setting ()
  "Tell SDL whether Option types characters such as å on a Mac, as *OPTION-IS-META* says.

The frame loop calls this on every frame, so it's enough to set that variable. It does
nothing if it hasn't changed."
  (let ((hint (if *option-is-meta* "both" "none")))
    (unless (equal hint *option-hint*)
      (setf *option-hint* hint)
      (sdl:set-hint "SDL_MAC_OPTION_AS_ALT" hint))))
