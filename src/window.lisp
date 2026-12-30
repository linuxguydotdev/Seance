;;;; window.lisp — the API for windows, input, the clipboard and the graphics card. The
;;;; rest of Seance uses these functions. Only this file, events.lisp and fonts.lisp call
;;;; SDL3.
;;;;
;;;; To call SDL yourself, see sdl.lisp. Do it from *FRAME-HOOK*, because only the main
;;;; thread may draw. Drawing here is saved up and sent once a frame, so call DRAW-NOW
;;;; first to land on top of it, and afterwards undo any setting of SDL's you change.

(in-package :seance)

(defun sdl-check (result)
  "Return RESULT, what a function of SDL returned, or signal an error if it means failure.

SDL says that something failed with false or a null pointer, and SDL:GET-ERROR has the
reason, which becomes the error's text. Put it around calls that shouldn't fail:
  (sdl-check (sdl:render-line renderer 0.0 0.0 9.0 9.0))"
  (if (or (null result) (and (cffi:pointerp result) (cffi:null-pointer-p result)))
      (error "SDL: ~A" (sdl:get-error))
      result))

;;; ---------------------------------------------------------------------------
;;; What's waiting to be drawn. The functions are under "Drawing" below.

(defvar *quad-room* 0
  "How many rectangles fit in *VERTICES* and *INDICES* now.

MAKE-ROOM-FOR-QUADS doubles it when a frame needs more. It never shrinks.")

(defvar *quad-count* 0
  "How many rectangles are waiting in *VERTICES* to be sent to the graphics library.

ADD-QUAD adds one, and DRAW-NOW sends them all and sets this back to 0.")

(defvar *quad-texture* nil
  "The picture that the waiting rectangles are cut from, or NIL.

They're sent in one call, which can only use one picture. So ADD-QUAD calls DRAW-NOW first
when it gets a rectangle with another one.")

(defvar *vertices* (cffi:null-pointer)
  "C memory with the corners of the rectangles that are waiting, four for each.

A corner is eight single floats: x and y in points, then red, green, blue and alpha from 0
to 1, and then the place in the picture, u and v, also from 0 to 1. ADD-QUAD writes them.")

(defvar *indices* (cffi:null-pointer)
  "C memory that says which corners make up the triangles of each rectangle in *VERTICES*.

The graphics library draws triangles, so each rectangle has two of them, which is six
numbers. They never change, so MAKE-ROOM-FOR-QUADS fills them in once for all the room there
is.")

(declaim (type fixnum *quad-room* *quad-count*)
         (type sb-sys:system-area-pointer *vertices* *indices*))

;;; ---------------------------------------------------------------------------
;;; Windows

(defclass window ()
  ((handle :initform nil :initarg :handle :accessor window-handle
           :documentation "SDL's pointer to the window, for functions in the package SDL.")
   (renderer :initform nil :initarg :renderer :accessor window-renderer
             :documentation "SDL's pointer to what draws in the window, for functions in the
package SDL.")
   (id :initform nil :initarg :id :accessor window-id
       :documentation "SDL's number for the window, which is in the events that happen in
it.")
   (width :initform 0 :accessor window-points-wide
          :documentation "How wide the window is inside, in points, as MEASURE-WINDOW last
found it.")
   (height :initform 0 :accessor window-points-tall
           :documentation "How tall the window is inside, without its title bar, in points,
as MEASURE-WINDOW last found it.")
   (title :initform nil :accessor window-title
          :documentation "The text in its title bar, or NIL before it has any. Change it
with SET-WINDOW-TITLE.")
   (focused :initform nil :accessor window-focused
            :documentation "True while the window gets the keys you press.")
   (closing :initform nil :accessor window-closing
            :documentation "True once the window is on its way out. DISCARD-WINDOW sets it.")
   (variables :initform '() :accessor window-variables
              :documentation "A list of (name . value) for each window variable, from when
it was last the current window."))
  (:documentation "A window on the desktop.

MAKE-WINDOW makes one, and *WINDOWS* has them all. What's in it, such as its tabs, is in
variables made with DEFINE-WINDOW-VARIABLE. While it isn't the current window,
WINDOW-VARIABLES keeps their values."))

(defvar *windows* '()
  "Every window, the oldest first, also one that's about to close.

OPEN-WINDOWS leaves those out. The list is empty before the first window opens, and Seance
can also keep running without any: see *QUIT-WITH-LAST-WINDOW*.")

(defvar *window* nil
  "The current window, or NIL while there isn't one.

That's the one you're using, and during a frame it's the one that's being drawn. The window
variables, such as *TAB*, *PANE* and *TERMINAL*, hold what belongs to it. Don't set it:
SELECT-WINDOW and WITH-WINDOW change it along with those.")

(define-window-variable *scale* 1.0
  "How many pixels a point is in the current window: 2.0 on a Retina screen, and 1.0 on others.

Everything is placed and measured in points, but fonts are made at the size in pixels.
MEASURE-WINDOW sets it, since it changes when the window moves to another screen. It's never
less than 1.")

(defun window-width ()
  "How wide the current window is inside, in points, or 0 if there's no window.

Divide it by *CELL-WIDTH* to have it in characters. WINDOW-POINTS-WIDE is the same for any
window."
  (if *window* (window-points-wide *window*) 0))

(defun window-height ()
  "How tall the current window is inside, in points, or 0 if there's no window.

It includes the tab bar and the bottom bar, but not the title bar. BAR-Y is where the bottom
bar starts. WINDOW-POINTS-TALL is the same for any window."
  (if *window* (window-points-tall *window*) 0))

(defun select-window (window)
  "Make WINDOW the current one, and return it.

The values of all window variables are put away in the last one, and those of WINDOW are
brought out. A window that's new gets fresh ones, except that the first window takes over
what's there, such as messages from init.lisp. WINDOW can be NIL, for no window.

This doesn't bring it to the front, which is what FOCUS-WINDOW does. To go to a window only
for a moment, use WITH-WINDOW."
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
  "The value that the window variable NAME has in WINDOW: (window-value window '*tab*).

NAME is quoted. It's NIL if WINDOW hasn't been the current one since the variable was
defined. To read several, or to change one, use WITH-WINDOW."
  (if (eq window *window*)
      (symbol-value name)
      (cdr (assoc name (window-variables window)))))

(defmacro with-window (window &body body)
  "Run BODY with WINDOW as the current one, then go back, and return what BODY returned.

Inside, *TAB*, *PANE*, *TERMINAL* and the other window variables are WINDOW's. It goes back
even if BODY fails, but not if BODY itself went to another window, or if the old one was
closed.

Don't use it inside a LET of a window variable, or the wrong value is put away."
  `(call-with-window ,window (lambda () ,@body)))

(defun call-with-window (window function)
  "Call FUNCTION, which takes no arguments, with WINDOW as the current one, and then go back.

It returns what FUNCTION does. This is the function that WITH-WINDOW expands to, which says
more."
  (let ((before *window*))
    (if (eq window before)
        (funcall function)
        (unwind-protect (progn (select-window window) (funcall function))
          (when (and (eq *window* window) (member before *windows*))
            (select-window before))))))

(defun open-windows ()
  "Every window that isn't about to close, the oldest first, as a list.

*WINDOWS* also has the ones that DISCARD-WINDOW was called for, until the next frame."
  (remove-if #'window-closing *windows*))

(defun other-windows ()
  "Every open window except the current one, as a list.

It's empty if this is the only window, which is how commands check for that."
  (remove *window* (open-windows)))

(defmacro in-every-window (&body body)
  "Run BODY in each open window in turn, as the current one.

The window you were in is the current one again afterwards. Before the first window opens,
BODY runs once, for what will be in it. It returns nothing of use. As with WITH-WINDOW,
don't use it inside a LET of a window variable."
  `(call-in-every-window (lambda () ,@body)))

(defun call-in-every-window (function)
  "Call FUNCTION, which takes no arguments, in each open window in turn, as the current one.

If there are no windows, it's called once. This is the function that IN-EVERY-WINDOW expands
to."
  (if *windows*
      (dolist (window (open-windows)) (with-window window (funcall function)))
      (funcall function)))              ; before the first one opens

(defvar *frame-loop-work* '()
  "Functions that are waiting for the frame loop to call them, the last one first.

RUN-IN-FRAME-LOOP adds to it, and DO-FRAME-LOOP-WORK calls and empties it once a frame.")

(defun run-in-frame-loop (function)
  "Have FUNCTION called soon on the main thread, before the next frame is drawn.

FUNCTION takes no arguments. Windows can only be opened, closed and raised there, and
commands also run on Sly's thread, so what does any of that goes through this. It returns
right away, so what FUNCTION returns is lost, and an error in it is reported in the bottom
bar."
  (with-lock (push function *frame-loop-work*))
  (redraw))

(defun do-frame-loop-work ()
  "Call the functions that RUN-IN-FRAME-LOOP was given, in the order they came.

Only the frame loop calls this, once a frame. A function that asks for more work gets it
done in the same frame. One that fails is reported, and the others still run."
  (loop while *frame-loop-work*
        do (dolist (function (reverse (shiftf *frame-loop-work* '())))
             (reporting-errors ("Window") (funcall function)))
           (redraw)))

(defvar *event* nil
  "C memory where SDL writes the next event, 128 bytes, or NIL before START-SDL.

READ-EVENTS passes it to HANDLE-EVENT. Each event overwrites the last one.")

(defvar *wake-event* nil
  "The type of the event that WAKE-FRAME-LOOP sends, a number, or NIL before START-SDL.

SDL gave it to us when it started, so no other event has it. READ-EVENTS ignores these:
waking up is all they're for.")

(defun start-sdl ()
  "Get SDL ready for the first window: its settings, its fonts and its events.

START calls this once, on the main thread, after init.lisp is loaded. It's an error if SDL
can't start, for instance because there's no screen."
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
  "Make a window of WIDTH by HEIGHT points, make it the current one, and return it.

TITLE is the text in its title bar, and the size is what's inside. The window stays hidden
until SHOW-WINDOW, so it can get its size and place first. There's nothing in it:
OPEN-WINDOW, in windows.lisp, also puts a terminal in it, and that's the one you want most
of the time. Only the frame loop may call this."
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
  "Put the current window on the screen, once it has its size and place.

MAKE-WINDOW makes it hidden. OPEN-WINDOW calls this at the end, so you don't see it move."
  (sdl:show-window (window-handle *window*)))

(defun focus-window (window)
  "Bring WINDOW to the front, make it the current one, and type in it from now on.

If you're in another program, this brings Seance to the front too. Only the frame loop may,
so from elsewhere:
  (run-in-frame-loop (lambda () (focus-window window)))"
  (select-window window)
  (when (window-handle window) (sdl:raise-window (window-handle window))))

(defun window-visible-p ()
  "Whether any of the current window can be seen, as far as SDL knows.

It's false if the window is minimized, hidden, or completely behind others. DRAW-WINDOWS
skips such a window. SDL only knows what the system tells it, so a covered window can still
count as visible."
  (not (logtest (sdl:get-window-flags (window-handle *window*))
                (logior sdl:+window-occluded+ sdl:+window-hidden+ sdl:+window-minimized+))))

(defun discard-window (window)
  "Close WINDOW before the next frame, whatever is in it.

It doesn't ask, and it leaves the shells that WINDOW showed alone. CLOSE-WINDOW is the
command that looks after both. If the window had the keyboard, the one that becomes current
gets it. Any thread may call this."
  (setf (window-closing window) t)
  (run-in-frame-loop
   (lambda ()
     (let ((focused (window-focused window)))
       (destroy-window window)
       ;; macOS doesn't pick another one by itself. Raising a window also brings Seance to
       ;; the front, so not when you're using another program.
       (when (and focused *window*) (focus-window *window*))))))

(defun destroy-window (window)
  "Free WINDOW and everything SDL has for it, right now.

Another window becomes current if this was, or none if it was the last. It does nothing if
WINDOW is gone already. Only the frame loop may call this. Everything else uses
DISCARD-WINDOW."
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
  "Call FUNCTION, one of SDL's that write two whole numbers to memory, and return them.

HANDLE is what FUNCTION is asked about, usually a window. Such functions return an X and a
Y, or a width and a height, and here they're two values. They're both 0 if FUNCTION fails."
  (cffi:with-foreign-objects ((x :int) (y :int))
    (setf (cffi:mem-ref x :int) 0 (cffi:mem-ref y :int) 0)
    (funcall function handle x y)
    (values (cffi:mem-ref x :int) (cffi:mem-ref y :int))))

(defun measure-window ()
  "Note how big the current window is now, and how many pixels a point is.

It sets what WINDOW-WIDTH and WINDOW-HEIGHT return, and *SCALE*. Every frame starts with
this, since you can resize a window or move it to another screen at any time."
  (let ((handle (window-handle *window*)))
    (setf (values (window-points-wide *window*) (window-points-tall *window*))
          (call-for-two-numbers 'sdl:get-window-size handle)
          *scale* (max 1.0 (sdl:get-window-pixel-density handle)))
    (sdl:set-render-scale (window-renderer *window*) *scale* *scale*)))

(defun resize-window (width height)
  "Make the current window WIDTH by HEIGHT points inside.

The terminals in it get as many columns and lines as fit at the next frame. The system may
not allow every size, and then it stays as close as it can. OPEN-WINDOW uses this for
*COLUMNS* by *LINES*."
  (sdl:set-window-size (window-handle *window*) width height)
  (measure-window))

(defun window-position ()
  "Where the top left corner of the current window is on the desktop, as two values, in points.

That's the corner of what's inside, below the title bar. MOVE-WINDOW takes the same two
numbers. Wayland doesn't tell programs where their windows are."
  (call-for-two-numbers 'sdl:get-window-position (window-handle *window*)))

(defun move-window (x y)
  "Put the top left corner of the current window at X, Y on the desktop, in points.

If it would then go off the bottom of the screen, it goes to the top of the screen instead,
at the same X. NEW-WINDOW uses it to open a window a little to the side of the last one.
Wayland doesn't let programs move their windows."
  (let ((handle (window-handle *window*)))
    (cffi:with-foreign-object (screen :int 4) ; x, y, width, height
      (when (sdl:get-display-usable-bounds (sdl:get-display-for-window handle) screen)
        (let ((top (cffi:mem-aref screen :int 1)) (height (cffi:mem-aref screen :int 3)))
          (when (> (+ y (window-height)) (+ top height))
            ;; The position doesn't include the title bar.
            (setf y (+ top 28))))))
    (sdl:set-window-position handle x y)))

(defun set-window-title (title)
  "Make TITLE, a string, the text in the current window's title bar.

It does nothing if it's that already, so it can be called on every frame. The frame loop
does so with TERMINAL-LABEL, which means a title you set yourself doesn't last. To change
it, advise that."
  (unless (equal title (window-title *window*))
    (setf (window-title *window*) title)
    (sdl:set-window-title (window-handle *window*) title)))

(defvar *mouse-cursors* (make-hash-table)
  "The mouse pointers that have been used so far, as a table from shape to SDL's pointer.

SET-MOUSE-CURSOR makes each one the first time and keeps it here.")

(defvar *mouse-cursor* :arrow
  "The shape that the mouse pointer has now, in every window: :ARROW, :LEFT-RIGHT or :UP-DOWN.

SET-MOUSE-CURSOR changes it, and compares with it so that nothing happens when it's that
already.")

(defun set-mouse-cursor (shape)
  "Change the mouse pointer to SHAPE: :ARROW, :LEFT-RIGHT or :UP-DOWN.

The last two are arrows for dragging the line between two panes. It does nothing if the
pointer has that shape already. It's an error if SHAPE is something else."
  (unless (eq shape *mouse-cursor*)
    (setf *mouse-cursor* shape)
    (sdl:set-cursor (or (gethash shape *mouse-cursors*)
                        (setf (gethash shape *mouse-cursors*)
                              (sdl:create-system-cursor
                               (ecase shape (:arrow 0) (:left-right 7) (:up-down 8))))))))

;;; ---------------------------------------------------------------------------
;;; The clipboard

(defun clipboard-text ()
  "The text on the system's clipboard, or \"\" if there's none.

To put a string there: (setf (clipboard-text) \"hello\"). The commands COPY and PASTE use
both. On Linux there's also PRIMARY-SELECTION."
  (text-from-sdl (sdl:get-clipboard-text)))

(defun (setf clipboard-text) (text)
  "Put TEXT, a string, on the system's clipboard, in place of what was there."
  (sdl:set-clipboard-text text)
  text)

(defun primary-selection ()
  "The text that was last selected in any program, or \"\" if there's none.

Linux keeps this apart from the clipboard, for the middle mouse button to paste. Seance sets
it when you select something, with (setf (primary-selection) text), if
*MIDDLE-BUTTON-PASTES* is true. On a Mac other programs don't know about it."
  (text-from-sdl (sdl:get-primary-selection-text)))

(defun (setf primary-selection) (text)
  "Make TEXT, a string, what the middle mouse button pastes."
  (sdl:set-primary-selection-text text)
  text)

(defun text-from-sdl (pointer)
  "The text at POINTER as a string, after which that memory is freed.

It's for functions of SDL that return text which the caller has to free, such as the
clipboard's. A null pointer gives \"\"."
  (if (cffi:null-pointer-p pointer)
      ""
      (unwind-protect (cffi:foreign-string-to-lisp pointer :encoding :utf-8)
        (sdl:free pointer))))

;;; ---------------------------------------------------------------------------
;;; Events

(defvar *event-hook* '()
  "Functions to call with SDL's pointer to each event, before Seance looks at it.

The functions in sdl.lisp whose names start with event- read what's in it, such as
SDL:EVENT-TYPE. The pointer is only good during the call, because the next event is written
over it. *WINDOW* is the window where it happened. They can't stop Seance from handling the
event too. This is for what Seance doesn't use, such as files that are dropped on a window.")

(defun read-events ()
  "Call HANDLE-EVENT for everything that happened since the last time.

Returns whether anything did, so the frame loop knows that it should draw. It doesn't wait,
and it doesn't count the event that WAKE-FRAME-LOOP sends."
  (loop with any = nil
        while (sdl:poll-event *event*)
        do (unless (eql *wake-event* (sdl:event-type *event*))
             (setf any t)
             (handle-event *event*))
        finally (return any)))

(defvar *waiting* nil
  "True while the frame loop is in WAIT-FOR-EVENT.

WAKE-FRAME-LOOP looks at it on the main thread: the loop only has to wake itself if the
system called one of our functions while it waits.")

(defun wait-for-event (seconds)
  "Wait until something happens, but for SECONDS at most.

That's an event such as a key, or a call of WAKE-FRAME-LOOP. The event isn't read yet:
READ-EVENTS does that. If SECONDS is 0 or less, it doesn't wait. Without a window it waits
for a tenth of a second at most, because SDL can't wait properly then."
  (when (plusp seconds)
    (setf *waiting* t)
    (if *windows*
        (sdl:wait-event-timeout (cffi:null-pointer) (max 1 (ceiling (* 1000 seconds))))
        ;; SDL looks a thousand times a second when it has no window to wait with.
        (sleep (min seconds 0.1)))
    (setf *waiting* nil)))

(defun wake-frame-loop ()
  "End WAIT-FOR-EVENT now, so that the frame loop goes around once.

Any thread may call this. It doesn't make the loop draw. REDRAW does, and it calls this. It
does nothing before SDL is started, or on the main thread while that isn't waiting."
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
  "Make room for twice as many waiting rectangles, or for 8192 the first time.

What's waiting is copied to the new memory, and the old memory is freed. ADD-QUAD calls this
when it's full."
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
  "Draw a rectangle at X, Y with a part of the picture TEXTURE in it.

The rectangle is WIDTH by HEIGHT points. The part starts at U, V and is U-WIDTH by V-HEIGHT,
where 1.0 is the whole picture. RED, GREEN and BLUE from 0.0 to 1.0 are what the picture is
multiplied with, and ALPHA goes from clear to solid. Everything except TEXTURE has to be a
single float, and that isn't checked.

It's saved up and sent with the others, which makes a frame fast. DRAW-RECTANGLE and
DRAW-TEXT are the ones to use for drawing of your own. Returns NIL."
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
  "Send the rectangles that are waiting to the graphics library.

Drawing here is saved up and sent together. If you draw with functions from the package SDL,
call this first, so that yours lands on top. It does nothing if there's nothing waiting."
  (when (plusp *quad-count*)
    (let ((count (shiftf *quad-count* 0)))
      (sdl-check (sdl:render-geometry (window-renderer *window*) *quad-texture*
                                      *vertices* (* 4 count) *indices* (* 6 count))))))

(defun show-drawing ()
  "Put the finished frame of the current window on the screen.

Nothing that's drawn can be seen before this. DRAW-WINDOW calls it at the end of each frame."
  (draw-now)
  (sdl:render-present (window-renderer *window*)))

(defun make-texture (width height)
  "Make an empty picture of WIDTH by HEIGHT pixels on the graphics card.

Returns SDL's pointer to it. UPDATE-TEXTURE puts pixels in it, ADD-QUAD draws parts of it,
and FREE-TEXTURE frees it. It belongs to the current window and can only be drawn there."
  (let ((texture (sdl-check (sdl:create-texture (window-renderer *window*) sdl:+pixels-rgba+
                                                0 width height))))
    (sdl:set-texture-blend-mode texture sdl:+blend+)
    (sdl:set-texture-scale-mode texture sdl:+nearest+)
    texture))

(defun free-texture (texture)
  "Free TEXTURE, a picture from MAKE-TEXTURE.

What's waiting to be drawn with it is sent first. The pictures of a window that closes are
freed along with it."
  (draw-now)                            ; it may be waiting to be used
  (setf *quad-texture* nil)
  (sdl:destroy-texture texture))

(defun update-texture (texture x y width height pixels bytes-per-row)
  "Change a part of the picture TEXTURE, at X, Y, that's WIDTH by HEIGHT pixels.

PIXELS is a pointer to C memory with four bytes for each pixel: red, green, blue and alpha.
BYTES-PER-ROW is how far apart its rows are, which is 4 * WIDTH if there's nothing between
them."
  (cffi:with-foreign-object (rectangle :int 4)
    (loop for number in (list x y width height)
          for i from 0
          do (setf (cffi:mem-aref rectangle :int i) number))
    (sdl-check (sdl:update-texture texture rectangle pixels bytes-per-row))))

(defun save-picture (file)
  "Save what has been drawn in the current window during this frame as FILE, a PNG.

Returns the name of the file. That ends in .bmp if this SDL is older than 3.4, which can't
write a PNG. It has to be called before SHOW-DRAWING, so the command SCREENSHOT only asks
the frame loop for a picture."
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
