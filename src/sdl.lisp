;;;; sdl.lisp — the functions of SDL3 and SDL3_ttf that Seance uses, and what's in the
;;;; events SDL sends. window.lisp puts a small API in front of them, and nothing else in
;;;; Seance needs to call them.
;;;;
;;;; You can, for what that API doesn't do. (window-renderer *window*) and (window-handle
;;;; *window*) are the pointers SDL wants. To add functions, use sdl:define-functions.
;;;; They're documented at https://wiki.libsdl.org/SDL3.
;;;;
;;;; Only functions that take plain numbers and pointers are used, so drawing never has
;;;; to build a C struct. They return false if they fail, and (sdl:get-error) says why.

(in-package :sdl)

;;; ---------------------------------------------------------------------------
;;; The libraries

(cffi:define-foreign-library libsdl3
  (:darwin (:or "/opt/homebrew/lib/libSDL3.0.dylib" "/usr/local/lib/libSDL3.0.dylib"
                "libSDL3.0.dylib"))
  (t (:or "libSDL3.so.0" (:default "libSDL3"))))

(cffi:define-foreign-library libsdl3-ttf
  (:darwin (:or "/opt/homebrew/lib/libSDL3_ttf.0.dylib" "/usr/local/lib/libSDL3_ttf.0.dylib"
                "libSDL3_ttf.0.dylib"))
  (t (:or "libSDL3_ttf.so.0" (:default "libSDL3_ttf"))))

(cffi:load-foreign-library 'libsdl3)
(cffi:load-foreign-library 'libsdl3-ttf)
(cl-libghostty:load-library)

(in-package :seance)

(defun load-bundled-libraries (folder)
  "Load the C libraries when Seance runs as an app. FOLDER is where the app has them.

On a Mac all of them are in the app: SDL3, SDL3_ttf and libghostty-vt. On Linux only
libghostty-vt is, and the others are the system's. APP-MAIN calls this first. From source,
the libraries are loaded along with sdl.lisp."
  #-darwin
  (mapc #'cffi:load-foreign-library '(cffi::libffi sdl::libsdl3 sdl::libsdl3-ttf))
  #+darwin
  (cffi:load-foreign-library "/usr/lib/libffi.dylib")
  #+darwin
  (dolist (name '("libSDL3.0.dylib" "libSDL3_ttf.0.dylib"))
    (cffi:load-foreign-library (namestring (merge-pathnames name folder))))
  (vt:load-library (namestring (merge-pathnames (vt::library-filename) folder))))

(defun forget-libraries ()
  "Close every C library, for SAVE-APP to call before it saves the app.

Otherwise the app would look for them in the folders where the computer that built it has
them. No C function works after this."
  (dolist (library (cffi:list-foreign-libraries))
    (cffi:close-foreign-library library))
  (setf vt::*library* nil))

(in-package :sdl)

;;; ---------------------------------------------------------------------------
;;; The functions

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(define-functions bool))
  ;; C's bool is one byte. CFFI's :bool is an int, and would read three bytes of junk.
  (cffi:defctype bool (:boolean :uint8)))

(defmacro define-functions (&rest functions)
  "Make C functions callable from Lisp, and export their names from the package SDL.

Each entry is (c-name name return-type (argument type)...), with CFFI's types:
  (sdl:define-functions
    (\"SDL_RenderLine\" sdl::render-line sdl:bool (renderer :pointer)
     (x1 :float) (y1 :float) (x2 :float) (y2 :float)))

After that, (sdl:render-line ...) calls it. Use it in init.lisp for a function of SDL that
Seance doesn't use itself. They're documented at https://wiki.libsdl.org/SDL3. A Lisp name
should start with sdl:: the first time, because it isn't exported yet."
  `(progn
     ,@(loop for (c lisp return . arguments) in functions
             collect `(eval-when (:compile-toplevel :load-toplevel :execute)
                        (export ',lisp :sdl))
             collect `(cffi:defcfun (,c ,lisp) ,return ,@arguments))))

(define-functions
  ;; starting and stopping
  ("SDL_SetMainReady" set-main-ready :void)
  ("SDL_Init" init bool (flags :uint32))
  ("SDL_Quit" quit :void)
  ("SDL_GetError" get-error :string)
  ("SDL_SetHint" set-hint bool (name :string) (value :string))
  ("SDL_free" free :void (memory :pointer))
  ;; windows
  ("SDL_CreateWindow" create-window :pointer
   (title :string) (width :int) (height :int) (flags :uint64))
  ("SDL_DestroyWindow" destroy-window :void (window :pointer))
  ("SDL_ShowWindow" show-window bool (window :pointer))
  ("SDL_RaiseWindow" raise-window bool (window :pointer))
  ("SDL_GetWindowFlags" get-window-flags :uint64 (window :pointer))
  ("SDL_GetWindowID" get-window-id :uint32 (window :pointer))
  ("SDL_GetWindowProperties" get-window-properties :uint32 (window :pointer))
  ("SDL_GetPointerProperty" get-pointer-property :pointer
   (properties :uint32) (name :string) (default :pointer))
  ("SDL_GetWindowSize" get-window-size bool
   (window :pointer) (width :pointer) (height :pointer))
  ("SDL_SetWindowSize" set-window-size bool (window :pointer) (width :int) (height :int))
  ("SDL_GetWindowPosition" get-window-position bool
   (window :pointer) (x :pointer) (y :pointer))
  ("SDL_SetWindowPosition" set-window-position bool (window :pointer) (x :int) (y :int))
  ("SDL_GetWindowPixelDensity" get-window-pixel-density :float (window :pointer))
  ("SDL_SetWindowTitle" set-window-title bool (window :pointer) (title :string))
  ("SDL_GetDisplayForWindow" get-display-for-window :uint32 (window :pointer))
  ("SDL_GetDisplayUsableBounds" get-display-usable-bounds bool
   (display :uint32) (rectangle :pointer))
  ;; input
  ("SDL_StartTextInput" start-text-input bool (window :pointer))
  ("SDL_PollEvent" poll-event bool (event :pointer))
  ("SDL_WaitEventTimeout" wait-event-timeout bool (event :pointer) (milliseconds :int32))
  ("SDL_RegisterEvents" register-events :uint32 (count :int))
  ("SDL_PushEvent" push-event bool (event :pointer)) ; from any thread
  ("SDL_AddEventWatch" add-event-watch bool (function :pointer) (data :pointer))
  ("SDL_GetModState" get-mod-state :uint16)
  ("SDL_GetKeyFromScancode" get-key-from-scancode :uint32
   (scancode :int) (modifiers :uint16) (as-in-events bool))
  ("SDL_CreateSystemCursor" create-system-cursor :pointer (id :int))
  ("SDL_SetCursor" set-cursor bool (cursor :pointer))
  ("SDL_GetClipboardText" get-clipboard-text :pointer) ; to SDL_free
  ("SDL_SetClipboardText" set-clipboard-text bool (text :string))
  ("SDL_GetPrimarySelectionText" get-primary-selection-text :pointer) ; to SDL_free
  ("SDL_SetPrimarySelectionText" set-primary-selection-text bool (text :string))
  ;; drawing
  ("SDL_CreateRenderer" create-renderer :pointer (window :pointer) (name :pointer))
  ("SDL_DestroyRenderer" destroy-renderer :void (renderer :pointer))
  ("SDL_SetRenderVSync" set-render-vsync bool (renderer :pointer) (interval :int))
  ("SDL_SetRenderScale" set-render-scale bool (renderer :pointer) (x :float) (y :float))
  ("SDL_RenderGeometry" render-geometry bool
   (renderer :pointer) (texture :pointer) (vertices :pointer) (vertex-count :int)
   (indices :pointer) (index-count :int))
  ("SDL_RenderPresent" render-present bool (renderer :pointer))
  ("SDL_RenderReadPixels" render-read-pixels :pointer
   (renderer :pointer) (rectangle :pointer))
  ("SDL_CreateTexture" create-texture :pointer
   (renderer :pointer) (format :uint32) (access :int) (width :int) (height :int))
  ("SDL_DestroyTexture" destroy-texture :void (texture :pointer))
  ("SDL_SetTextureBlendMode" set-texture-blend-mode bool (texture :pointer) (mode :uint32))
  ("SDL_SetTextureScaleMode" set-texture-scale-mode bool (texture :pointer) (mode :int))
  ("SDL_UpdateTexture" update-texture bool
   (texture :pointer) (rectangle :pointer) (pixels :pointer) (pitch :int))
  ("SDL_ConvertSurface" convert-surface :pointer (surface :pointer) (format :uint32))
  ("SDL_DestroySurface" destroy-surface :void (surface :pointer))
  ("SDL_SaveBMP" save-bmp bool (surface :pointer) (file :string))
  ;; fonts
  ("TTF_Init" ttf-init bool)
  ("SDL_CreateProperties" create-properties :uint32)
  ("SDL_DestroyProperties" destroy-properties :void (properties :uint32))
  ("SDL_SetStringProperty" set-string-property bool
   (properties :uint32) (name :string) (value :string))
  ("SDL_SetNumberProperty" set-number-property bool
   (properties :uint32) (name :string) (value :int64))
  ("SDL_SetFloatProperty" set-float-property bool
   (properties :uint32) (name :string) (value :float))
  ("TTF_OpenFontWithProperties" ttf-open-font-with-properties :pointer (properties :uint32))
  ("TTF_GetNumFontFaces" ttf-get-num-font-faces :int (font :pointer))
  ("TTF_GetFontFamilyName" ttf-get-font-family-name :string (font :pointer))
  ("TTF_GetFontStyleName" ttf-get-font-style-name :string (font :pointer))
  ("TTF_CloseFont" ttf-close-font :void (font :pointer))
  ("TTF_SetFontSize" ttf-set-font-size bool (font :pointer) (size :float))
  ("TTF_SetFontHinting" ttf-set-font-hinting :void (font :pointer) (hinting :int))
  ("TTF_GetFontAscent" ttf-get-font-ascent :int (font :pointer))
  ("TTF_GetFontDescent" ttf-get-font-descent :int (font :pointer)) ; below 0
  ("TTF_FontHasGlyph" ttf-font-has-glyph bool (font :pointer) (character :uint32))
  ("TTF_GetGlyphMetrics" ttf-get-glyph-metrics bool
   (font :pointer) (character :uint32) (left :pointer) (right :pointer)
   (bottom :pointer) (top :pointer) (advance :pointer))
  ("TTF_GetGlyphImage" ttf-get-glyph-image :pointer
   (font :pointer) (character :uint32) (type :pointer)))

;;; ---------------------------------------------------------------------------
;;; Numbers from SDL's header files

(defmacro define-numbers (&rest pairs)
  "Define and export constants from SDL's header files. PAIRS are a name and its value in turn.

SDL's functions and events use these numbers, such as SDL:+KEY-DOWN+ for the type of an
event."
  `(progn ,@(loop for (name value) on pairs by #'cddr
                  collect `(eval-when (:compile-toplevel :load-toplevel :execute)
                             (export ',name))
                  collect `(defconstant ,name ,value))))

(define-numbers
  +init-video+ #x20
  +window-resizable+ #x20
  +window-high-pixel-density+ #x2000
  +window-occluded+ #x4
  +window-hidden+ #x8
  +window-minimized+ #x40
  +pixels-rgba+ #x16762004              ; bytes in the order red, green, blue, alpha
  +blend+ 1
  +nearest+ 0
  +hinting-none+ 3
  ;; what happened, in an event
  +quit+ #x100
  +window-first+ #x202                  ; about a window, from here to +mouse-wheel+
  +window-exposed+ #x204
  +window-focus-gained+ #x20e
  +window-focus-lost+ #x20f
  +window-close-requested+ #x210
  +key-down+ #x300
  +key-up+ #x301
  +text-input+ #x303
  +mouse-motion+ #x400
  +mouse-button-down+ #x401
  +mouse-button-up+ #x402
  +mouse-wheel+ #x403
  ;; modifier keys, left and right
  +shift+ #x3
  +control+ #xc0
  +alt+ #x300
  +gui+ #xc00)

;;; ---------------------------------------------------------------------------
;;; Events. SDL writes each one into the same 128 bytes. What's where after the first 24
;;; depends on its type.

(defmacro define-parts (&rest parts)
  "Define and export functions that each read one part of a C struct through a pointer.

Each entry in PARTS is (name type byte documentation). TYPE is CFFI's, and BYTE is where the
part starts in the struct. The function takes the pointer and returns the part. SDL's own
header files say where everything is."
  `(progn ,@(loop for (name type byte documentation) in parts
                  collect `(eval-when (:compile-toplevel :load-toplevel :execute)
                             (export ',name))
                  collect `(defun ,name (pointer)
                             ,documentation
                             (cffi:mem-ref pointer ',type ,byte)))))

(define-parts
  (event-type :uint32 0 "What happened, such as sdl:+key-down+.")
  (event-window :uint32 16 "The number of the window it happened in.")
  (event-window-data :int32 20 "For a window event: a number that depends on its type.")
  (event-scancode :int32 24 "For a key: where it is on the keyboard.")
  (event-key :uint32 28 "For a key: what's printed on it, in the current layout.")
  (event-modifiers :uint16 32 "For a key: the modifier keys that were down.")
  (event-repeat-p bool 37 "For a key: whether it's repeating because it's held down.")
  (event-text :string 24 "For text input: what was typed.")
  (event-button :uint8 24 "For a mouse button: 1 left, 2 middle, 3 right.")
  (event-motion-x :float 28 "For mouse motion: points from the left.")
  (event-motion-y :float 32 "For mouse motion: points from the top.")
  (event-button-x :float 28 "For a mouse button: points from the left.")
  (event-button-y :float 32 "For a mouse button: points from the top.")
  (event-wheel-y :float 28 "For the wheel: notches away from you.")
  (event-wheel-mouse-x :float 36 "For the wheel: the mouse's points from the left.")
  (event-wheel-mouse-y :float 40 "For the wheel: the mouse's points from the top."))

;;; A surface is a picture in ordinary memory.
(define-parts
  (surface-width :int 8 "How many pixels wide a surface is.")
  (surface-height :int 12 "How many pixels tall a surface is.")
  (surface-pitch :int 16 "Bytes from one row of a surface to the next.")
  (surface-pixels :pointer 24 "Where a surface's pixels are."))
