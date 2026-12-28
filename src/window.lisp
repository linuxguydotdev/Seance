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
  ((handle :initarg :handle :accessor window-handle
           :documentation "SDL's pointer to the window, for sdl: functions.")
   (renderer :initarg :renderer :accessor window-renderer
             :documentation "SDL's pointer to what draws in it, for sdl: functions.")
   (width :initform 0 :accessor window-points-wide)
   (height :initform 0 :accessor window-points-tall)
   (title :initform nil :accessor window-title)
   (cursor :initform :arrow :accessor window-mouse-cursor))
  (:documentation "A window on the desktop."))

(defvar *window* nil "The window, or NIL while there isn't one.")
(defvar *scale* 1.0 "Pixels per point: 2 on a Retina screen.")

(defun window-width () "In points." (if *window* (window-points-wide *window*) 0))
(defun window-height () "In points." (if *window* (window-points-tall *window*) 0))

(defvar *event* nil "Where SDL writes the next event.")

(defun start-sdl ()
  "Get SDL ready for the first window."
  (loop for (name value) in '(("SDL_NO_SIGNAL_HANDLERS" "1") ; Lisp has its own
                              ;; A click in a window that's behind also counts as a click.
                              ("SDL_MOUSE_FOCUS_CLICKTHROUGH" "1")
                              ;; Holding a key repeats it, instead of offering accents.
                              ("SDL_MAC_PRESS_AND_HOLD" "0")
                              ("SDL_MAC_SCROLL_MOMENTUM" "1")
                              ("SDL_APP_NAME" "Seance"))
        do (sdl:set-hint name value))
  (sdl:set-main-ready)
  (sdl-check (sdl:init sdl:+init-video+))
  (sdl-check (sdl:ttf-init))
  ;; Not when this file loads, because C memory isn't saved in the app.
  (unless *event* (setf *event* (cffi:foreign-alloc :uint8 :count 128)))
  (sdl:add-event-watch (cffi:callback event-watch) (cffi:null-pointer)))

(defun open-window (title width height)
  "Open a window of WIDTH by HEIGHT points, and make it *WINDOW*."
  (let* ((handle (sdl-check (sdl:create-window title width height
                                               (logior sdl:+window-resizable+
                                                       sdl:+window-high-pixel-density+))))
         (renderer (sdl-check (sdl:create-renderer handle (cffi:null-pointer)))))
    ;; The frame loop keeps the time. Waiting for the screen here would add up when
    ;; there are several windows.
    (sdl:set-render-vsync renderer 0)
    (sdl:start-text-input handle)
    (setf *window* (make-instance 'window :handle handle :renderer renderer))
    (measure-window)
    *window*))

(defun close-window ()
  "Close *WINDOW*."
  (when *window*
    (sdl:destroy-renderer (window-renderer *window*)) ; its textures go with it
    (sdl:destroy-window (window-handle *window*))
    (setf *window* nil *quad-texture* nil *quad-count* 0)))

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

(defun set-mouse-cursor (shape)
  "Change the mouse pointer to :ARROW, :LEFT-RIGHT or :UP-DOWN."
  (unless (eq shape (window-mouse-cursor *window*))
    (setf (window-mouse-cursor *window*) shape)
    (sdl:set-cursor (or (gethash shape *mouse-cursors*)
                        (setf (gethash shape *mouse-cursors*)
                              (sdl:create-system-cursor
                               (ecase shape (:arrow 0) (:left-right 7) (:up-down 8))))))))

;;; ---------------------------------------------------------------------------
;;; The clipboard

(defun clipboard-text ()
  "The text on the clipboard, or \"\"."
  (let ((pointer (sdl:get-clipboard-text)))
    (if (cffi:null-pointer-p pointer)
        ""
        (unwind-protect (cffi:foreign-string-to-lisp pointer :encoding :utf-8)
          (sdl:free pointer)))))

(defun (setf clipboard-text) (text)
  (sdl:set-clipboard-text text)
  text)

;;; ---------------------------------------------------------------------------
;;; Events

(defvar *event-hook* '()
  "Called with SDL's pointer to each event, before Seance looks at it. See the event-
functions in sdl.lisp. The pointer is only good during the call.")

(defun read-events ()
  "Call HANDLE-EVENT, in events.lisp, for everything that happened since the last time."
  (loop while (sdl:poll-event *event*)
        do (run-hook *event-hook* *event*)
           (handle-event *event*)))

(defun wait-for-event (seconds)
  "Wait until there's an event, or for SECONDS at most."
  (when (plusp seconds)
    (sdl:wait-event-timeout (cffi:null-pointer) (max 1 (round (* 1000 seconds))))))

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
