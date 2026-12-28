;;;; window.lisp — the API for windows, input, the clipboard and the graphics card. The
;;;; rest of Seance uses these functions. Only this file, events.lisp and fonts.lisp call
;;;; SDL3.
;;;;
;;;; To call SDL yourself, see sdl.lisp. Do it from *FRAME-HOOK*, because only the main
;;;; thread may draw. Drawing here is saved up and sent once a frame, so call DRAW-NOW
;;;; first to land on top of it, and afterwards undo any setting of SDL's you change.

(in-package :seance)

(defun sdl-check (result)
  "RESULT of an SDL function, or an error with SDL's reason if it's false or null."
  (if (or (null result) (and (cffi:pointerp result) (cffi:null-pointer-p result)))
      (error "SDL: ~A" (sdl:get-error))
      result))

;;; ---------------------------------------------------------------------------
;;; What's waiting to be drawn. The functions are under "Drawing" below.

(defvar *quad-room* 0 "How many rectangles fit in *VERTICES*.")
(defvar *quad-count* 0 "How many are waiting to be sent.")
(defvar *quad-texture* nil "The picture they're cut from.")
(defvar *vertices* (cffi:null-pointer) "Four corners each: x y, red green blue alpha, u v.")
(defvar *indices* (cffi:null-pointer) "Which corners make up each rectangle's triangles.")
(declaim (type fixnum *quad-room* *quad-count*)
         (type sb-sys:system-area-pointer *vertices* *indices*))

;;; ---------------------------------------------------------------------------
;;; Windows

(defclass window ()
  ((handle :initform nil :initarg :handle :accessor window-handle
           :documentation "SDL's pointer to the window, for sdl: functions.")
   (renderer :initform nil :initarg :renderer :accessor window-renderer
             :documentation "SDL's pointer to what draws in it, for sdl: functions.")
   (id :initform nil :initarg :id :accessor window-id
       :documentation "SDL's number for it, which is in events.")
   (width :initform 0 :accessor window-points-wide)
   (height :initform 0 :accessor window-points-tall)
   (title :initform nil :accessor window-title)
   (focused :initform nil :accessor window-focused
            :documentation "True while it gets the keys you press.")
   (closing :initform nil :accessor window-closing
            :documentation "True once it's on its way out. See DISCARD-WINDOW.")
   (variables :initform '() :accessor window-variables
              :documentation "(name . value) of each window variable, from when it was last
the current window."))
  (:documentation "A window on the desktop."))

(defvar *windows* '() "Every window, the oldest first.")
(defvar *window* nil
  "The current window, or NIL while there isn't one. That's the one you're using, or the one
being drawn. Change it with SELECT-WINDOW.")

(define-window-variable *scale* 1.0 "Pixels per point: 2 on a Retina screen.")

(defun window-width () "In points." (if *window* (window-points-wide *window*) 0))
(defun window-height () "In points." (if *window* (window-points-tall *window*) 0))

(defun select-window (window)
  "Make WINDOW the current one: put away the window variables of the last one, and bring out
its own. This doesn't bring it to the front. FOCUS-WINDOW does."
  (unless (eq window *window*)
    (draw-now)
    (let ((first (null *window*)))      ; it takes over what's there, such as messages
      (when *window*
        (setf (window-variables *window*)
              (loop for (name) in *window-variables* collect (cons name (symbol-value name)))))
      (setf *window* window)
      (unless (and window first)
        (let ((values (when window (window-variables window))))
          (loop for (name . function) in *window-variables*
                for value = (assoc name values)
                do (setf (symbol-value name)
                         (if value (cdr value) (funcall function))))))))
  window)

(defun window-value (window name)
  "What the window variable NAME holds in WINDOW, such as (window-value window '*tab*)."
  (if (eq window *window*)
      (symbol-value name)
      (cdr (assoc name (window-variables window)))))

(defmacro with-window (window &body body)
  "Run BODY with WINDOW as the current one, and then go back, unless BODY went to another."
  `(call-with-window ,window (lambda () ,@body)))

(defun call-with-window (window function)
  (let ((before *window*))
    (if (eq window before)
        (funcall function)
        (unwind-protect (progn (select-window window) (funcall function))
          (when (and (eq *window* window) (member before *windows*))
            (select-window before))))))

(defun open-windows ()
  "Every window that isn't closing."
  (remove-if #'window-closing *windows*))

(defun other-windows ()
  "Every open window but the current one."
  (remove *window* (open-windows)))

(defmacro in-every-window (&body body)
  "Run BODY in each open window in turn, as the current one."
  `(call-in-every-window (lambda () ,@body)))

(defun call-in-every-window (function)
  (if *windows*
      (dolist (window (open-windows)) (with-window window (funcall function)))
      (funcall function)))              ; before the first one opens

(defvar *frame-loop-work* '() "Functions for the frame loop to call, the last one first.")

(defun run-in-frame-loop (function)
  "Call FUNCTION soon, on the main thread, between frames. Windows can only be opened and
closed there, and commands also run on Sly's thread."
  (with-lock (push function *frame-loop-work*))
  (redraw))

(defun do-frame-loop-work ()
  (loop while *frame-loop-work*
        do (dolist (function (reverse (shiftf *frame-loop-work* '())))
             (reporting-errors ("Window") (funcall function)))
           (redraw)))

(defvar *event* nil "Where SDL writes the next event.")
(defvar *wake-event* nil "The type of the event that WAKE-FRAME-LOOP sends.")

(defun start-sdl ()
  "Get SDL ready for the first window."
  (loop for (name value) in '(("SDL_NO_SIGNAL_HANDLERS" "1") ; Lisp has its own
                              ;; A click in a window that's behind also counts as a click.
                              ("SDL_MOUSE_FOCUS_CLICKTHROUGH" "1")
                              ;; Holding a key repeats it, instead of offering accents.
                              ("SDL_MAC_PRESS_AND_HOLD" "0")
                              ("SDL_MAC_SCROLL_MOMENTUM" "1")
                              ;; *QUIT-WITH-LAST-WINDOW* decides that.
                              ("SDL_QUIT_ON_LAST_WINDOW_CLOSE" "0")
                              ("SDL_APP_NAME" "Seance")
                              ;; The name of its .desktop file on Linux.
                              ("SDL_APP_ID" "seance"))
        do (sdl:set-hint name value))
  (sdl:set-main-ready)
  (sdl-check (sdl:init sdl:+init-video+))
  (sdl-check (sdl:ttf-init))
  ;; Not when this file loads, because C memory isn't saved in the app.
  (unless *event* (setf *event* (cffi:foreign-alloc :uint8 :count 128)))
  (setf *wake-event* (sdl:register-events 1))
  (sdl:add-event-watch (cffi:callback event-watch) (cffi:null-pointer)))

(defun make-window (title width height)
  "Make a window of WIDTH by HEIGHT points, and make it the current one. It stays hidden
until SHOW-WINDOW. OPEN-WINDOW, in windows.lisp, also puts a terminal in it."
  (let* ((handle (sdl-check (sdl:create-window title width height
                                               (logior sdl:+window-resizable+
                                                       sdl:+window-hidden+
                                                       sdl:+window-high-pixel-density+))))
         (renderer (sdl-check (sdl:create-renderer handle (cffi:null-pointer))))
         (window (make-instance 'window :handle handle :renderer renderer
                                        :id (sdl:get-window-id handle))))
    ;; The frame loop keeps the time. Waiting for the screen here would add up when
    ;; there are several windows.
    (sdl:set-render-vsync renderer 0)
    (sdl:start-text-input handle)
    (setf *windows* (append *windows* (list window)))
    (select-window window)
    (measure-window)
    window))

(defun show-window ()
  "Show the current window, once it has its size and place."
  (sdl:show-window (window-handle *window*)))

(defun focus-window (window)
  "Bring WINDOW to the front, and type in it from now on."
  (select-window window)
  (when (window-handle window) (sdl:raise-window (window-handle window))))

(defun window-visible-p ()
  "Whether any of the current window can be seen, as far as SDL knows."
  (not (logtest (sdl:get-window-flags (window-handle *window*))
                (logior sdl:+window-occluded+ sdl:+window-hidden+ sdl:+window-minimized+))))

(defun discard-window (window)
  "Close WINDOW before the next frame, whatever is in it. CLOSE-WINDOW is the polite way.
If it had the keyboard, the window that becomes current gets it."
  (setf (window-closing window) t)
  (run-in-frame-loop
   (lambda ()
     (let ((focused (window-focused window)))
       (destroy-window window)
       ;; macOS doesn't pick another one by itself. Raising a window also brings Seance to
       ;; the front, so not when you're using another program.
       (when (and focused *window*) (focus-window *window*))))))

(defun destroy-window (window)
  "Free WINDOW. Another one becomes current, if there is one. Only the frame loop may."
  (when (member window *windows*)
    (let ((before *window*))
      (select-window window)
      (setf *quad-texture* nil *quad-count* 0
            *windows* (remove window *windows*))
      (close-fonts)
      (select-window (if (eq before window) (first (open-windows)) before))
      (when (window-handle window)
        (sdl:destroy-renderer (window-renderer window)) ; its textures go with it
        (sdl:destroy-window (window-handle window))))))

(defun call-for-two-numbers (function handle)
  "Call one of SDL's functions that say X and Y, or a width and height."
  (cffi:with-foreign-objects ((x :int) (y :int))
    (setf (cffi:mem-ref x :int) 0 (cffi:mem-ref y :int) 0)
    (funcall function handle x y)
    (values (cffi:mem-ref x :int) (cffi:mem-ref y :int))))

(defun measure-window ()
  "Note how big the window is now, and how many pixels a point is."
  (let ((handle (window-handle *window*)))
    (setf (values (window-points-wide *window*) (window-points-tall *window*))
          (call-for-two-numbers 'sdl:get-window-size handle)
          *scale* (max 1.0 (sdl:get-window-pixel-density handle)))
    (sdl:set-render-scale (window-renderer *window*) *scale* *scale*)))

(defun resize-window (width height)
  "Make the window WIDTH by HEIGHT points."
  (sdl:set-window-size (window-handle *window*) width height)
  (measure-window))

(defun window-position ()
  "Where the window's top left corner is on the desktop, as two values, in points."
  (call-for-two-numbers 'sdl:get-window-position (window-handle *window*)))

(defun move-window (x y)
  "Put the window's top left corner at X, Y on the desktop, or at the top of the screen
if it would go off the bottom."
  (let ((handle (window-handle *window*)))
    (cffi:with-foreign-object (screen :int 4) ; x, y, width, height
      (when (sdl:get-display-usable-bounds (sdl:get-display-for-window handle) screen)
        (let ((top (cffi:mem-aref screen :int 1)) (height (cffi:mem-aref screen :int 3)))
          (when (> (+ y (window-height)) (+ top height))
            ;; The position doesn't include the title bar.
            (setf y (+ top 28))))))
    (sdl:set-window-position handle x y)))

(defun set-window-title (title)
  (unless (equal title (window-title *window*))
    (setf (window-title *window*) title)
    (sdl:set-window-title (window-handle *window*) title)))

(defvar *mouse-cursors* (make-hash-table) "SDL's pointers for the shapes used so far.")
(defvar *mouse-cursor* :arrow "The shape it has now, in every window.")

(defun set-mouse-cursor (shape)
  "Change the mouse pointer to :ARROW, :LEFT-RIGHT or :UP-DOWN."
  (unless (eq shape *mouse-cursor*)
    (setf *mouse-cursor* shape)
    (sdl:set-cursor (or (gethash shape *mouse-cursors*)
                        (setf (gethash shape *mouse-cursors*)
                              (sdl:create-system-cursor
                               (ecase shape (:arrow 0) (:left-right 7) (:up-down 8))))))))

;;; ---------------------------------------------------------------------------
;;; The clipboard

(defun clipboard-text ()
  "The text on the clipboard, or \"\"."
  (text-from-sdl (sdl:get-clipboard-text)))

(defun (setf clipboard-text) (text)
  (sdl:set-clipboard-text text)
  text)

(defun primary-selection ()
  "The text that was last selected in any program, or \"\". Linux keeps it apart from the
clipboard, for the middle mouse button to paste."
  (text-from-sdl (sdl:get-primary-selection-text)))

(defun (setf primary-selection) (text)
  (sdl:set-primary-selection-text text)
  text)

(defun text-from-sdl (pointer)
  "The text at POINTER, which SDL wants freed."
  (if (cffi:null-pointer-p pointer)
      ""
      (unwind-protect (cffi:foreign-string-to-lisp pointer :encoding :utf-8)
        (sdl:free pointer))))

;;; ---------------------------------------------------------------------------
;;; Events

(defvar *event-hook* '()
  "Called with SDL's pointer to each event, before Seance looks at it. See the event-
functions in sdl.lisp. The pointer is only good during the call. The window it
happened in is the current one.")

(defun read-events ()
  "Call HANDLE-EVENT, in events.lisp, for everything that happened since the last time.
Returns whether anything did."
  (loop with any = nil
        while (sdl:poll-event *event*)
        do (unless (eql *wake-event* (sdl:event-type *event*))
             (setf any t)
             (handle-event *event*))
        finally (return any)))

(defvar *waiting* nil "True while the frame loop is in WAIT-FOR-EVENT.")

(defun wait-for-event (seconds)
  "Wait until there's an event or WAKE-FRAME-LOOP is called, or for SECONDS at most."
  (when (plusp seconds)
    (setf *waiting* t)
    (if *windows*
        (sdl:wait-event-timeout (cffi:null-pointer) (max 1 (ceiling (* 1000 seconds))))
        ;; SDL looks a thousand times a second when it has no window to wait with.
        (sleep (min seconds 0.1)))
    (setf *waiting* nil)))

(defun wake-frame-loop ()
  "End WAIT-FOR-EVENT now. Any thread may."
  (when (and *wake-event*
             ;; The loop only has to wake itself if the system called us while it waits.
             (or *waiting* (not (eq *frame-thread* sb-thread:*current-thread*))))
    (cffi:with-foreign-object (event :uint64 16) ; 128 bytes, like every event
      (dotimes (i 16) (setf (cffi:mem-aref event :uint64 i) 0))
      (setf (cffi:mem-ref event :uint32) *wake-event*)
      (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :inexact)
        (sdl:push-event event)))))

(cffi:defcallback event-watch sdl:bool ((data :pointer) (event :pointer))
  (declare (ignore data))
  ;; While you drag a window's edge, macOS keeps the main thread to itself, and this is
  ;; the only code that runs. It's always on the main thread for this event.
  (when (and *window*
             (= sdl:+window-exposed+ (sdl:event-type event))
             (= 1 (sdl:event-window-data event)))
    (redraw-while-resizing))
  t)

;;; ---------------------------------------------------------------------------
;;; Drawing. Everything is a rectangle with a piece of a picture in it. They're saved up
;;; and sent in one call, because calls into the graphics library are what's slow.

(defun make-room-for-quads ()
  "Double how many rectangles can wait."
  (let* ((room (max 8192 (* 2 *quad-room*)))
         (indices (cffi:foreign-alloc :int32 :count (* 6 room))))
    (dotimes (quad room)
      (loop for corner in '(0 1 2 0 2 3)
            for i from (* 6 quad)
            do (setf (cffi:mem-aref indices :int32 i) (+ corner (* 4 quad)))))
    (let ((vertices (cffi:foreign-alloc :float :count (* 32 room))))
      (cffi:foreign-funcall "memcpy" :pointer vertices :pointer *vertices*
                                     :size (* 32 4 *quad-count*) :pointer)
      (cffi:foreign-free *vertices*)
      (cffi:foreign-free *indices*)
      (setf *vertices* vertices *indices* indices *quad-room* room))))

(defun add-quad (texture x y width height u v u-width v-height red green blue alpha)
  "Draw a rectangle at X, Y with the part of TEXTURE at U, V, which go from 0 to 1, as do
the colors. Everything is a single float."
  (declare (optimize speed (safety 0))
           (type single-float x y width height u v u-width v-height red green blue alpha))
  (unless (eq texture *quad-texture*)
    (draw-now)
    (setf *quad-texture* texture))
  (when (= *quad-count* *quad-room*) (make-room-for-quads))
  (let ((vertices *vertices*)
        (place (* 128 (the (unsigned-byte 32) *quad-count*))))
    (declare (type (unsigned-byte 40) place))
    (flet ((corner (x y u v)
             (macrolet ((put (&rest values)
                          `(progn
                             ,@(loop for value in values
                                     for i from 0 by 4
                                     collect `(setf (sb-sys:sap-ref-single vertices
                                                                           (+ place ,i))
                                                    ,value)))))
               (put x y red green blue alpha u v))
             (incf place 32)))
      (declare (inline corner))
      (corner x y u v)
      (corner x (+ y height) u (+ v v-height))
      (corner (+ x width) (+ y height) (+ u u-width) (+ v v-height))
      (corner (+ x width) y (+ u u-width) v)))
  (incf *quad-count*)
  nil)

(defun draw-now ()
  "Send what's been drawn so far to the graphics library. Use it before drawing with sdl:
functions, so that yours lands on top."
  (when (plusp *quad-count*)
    (let ((count (shiftf *quad-count* 0)))
      (sdl-check (sdl:render-geometry (window-renderer *window*) *quad-texture*
                                      *vertices* (* 4 count) *indices* (* 6 count))))))

(defun show-drawing ()
  "Put the finished frame on the screen."
  (draw-now)
  (sdl:render-present (window-renderer *window*)))

(defun make-texture (width height)
  "An empty picture of WIDTH by HEIGHT pixels, to draw parts of with ADD-QUAD."
  (let ((texture (sdl-check (sdl:create-texture (window-renderer *window*) sdl:+pixels-rgba+
                                                0 width height))))
    (sdl:set-texture-blend-mode texture sdl:+blend+)
    (sdl:set-texture-scale-mode texture sdl:+nearest+)
    texture))

(defun free-texture (texture)
  (draw-now)                            ; it may be waiting to be used
  (setf *quad-texture* nil)
  (sdl:destroy-texture texture))

(defun update-texture (texture x y width height pixels bytes-per-row)
  "Change part of TEXTURE. PIXELS points to four bytes for each: red, green, blue, alpha."
  (cffi:with-foreign-object (rectangle :int 4)
    (loop for number in (list x y width height)
          for i from 0
          do (setf (cffi:mem-aref rectangle :int i) number))
    (sdl-check (sdl:update-texture texture rectangle pixels bytes-per-row))))

(defun save-picture (file)
  "Save what's been drawn in this frame as FILE, a PNG. Returns the name, which ends in
.bmp instead if this SDL is older than 3.4 and can't write a PNG."
  (draw-now)
  (let ((surface (sdl-check (sdl:render-read-pixels (window-renderer *window*)
                                                    (cffi:null-pointer)))))
    (unwind-protect
         (if (cffi:foreign-symbol-pointer "SDL_SavePNG")
             (sdl-check (cffi:foreign-funcall "SDL_SavePNG" :pointer surface :string file
                                                            sdl:bool))
             (progn (setf file (namestring (make-pathname :type "bmp" :defaults file)))
                    (sdl-check (sdl:save-bmp surface file))))
      (sdl:destroy-surface surface))
    file))
