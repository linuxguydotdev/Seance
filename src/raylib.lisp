;;;; raylib.lisp — the few raylib 6 functions the terminal needs.
;;;; Only functions that take plain numbers and pointers are used, so drawing
;;;; a cell never has to build a C struct.

(in-package :seance)

(cffi:define-foreign-library libraylib
  (:darwin (:or "/opt/homebrew/lib/libraylib.dylib" "/usr/local/lib/libraylib.dylib"
                "libraylib.dylib"))
  (t (:default "libraylib")))

(defun load-libraries (&optional folder)
  "Load raylib and libghostty-vt, from FOLDER if they're bundled in the app."
  (flet ((bundled (name) (namestring (merge-pathnames name folder))))
    (if folder
        (progn (cffi:load-foreign-library "/usr/lib/libffi.dylib")
               (cffi:load-foreign-library (bundled "libraylib.dylib"))
               (vt:load-library (bundled "libghostty-vt.1.dylib")))
        (progn (cffi:load-foreign-library 'libraylib)
               (vt:load-library)))))

(defun forget-libraries ()
  "Close every C library before saving the app, or it would look for them in the
folders this Mac has them in."
  (dolist (library (cffi:list-foreign-libraries))
    (cffi:close-foreign-library library))
  (setf vt::*library* nil))

(load-libraries)

(defmacro defraylib (&rest functions)
  "Each entry is (c-name lisp-name return-type (arg type)...)."
  `(progn
     (declaim (inline ,@(mapcar #'second functions)))
     ,@(loop for (c lisp return . args) in functions
             collect `(cffi:defcfun (,c ,lisp) ,return ,@args))))

(defraylib
  ;; window
  ("SetTraceLogLevel" rl-set-trace-log-level :void (level :int))
  ("SetConfigFlags" rl-set-config-flags :void (flags :uint))
  ("InitWindow" rl-init-window :void (w :int) (h :int) (title :string))
  ("CloseWindow" rl-close-window :void)
  ("WindowShouldClose" rl-window-should-close :bool)
  ("SetExitKey" rl-set-exit-key :void (key :int))
  ("SetTargetFPS" rl-set-target-fps :void (fps :int))
  ("SetWindowSize" rl-set-window-size :void (w :int) (h :int))
  ("SetWindowTitle" rl-set-window-title :void (title :string))
  ("GetWindowHandle" rl-window-handle :pointer) ; the NSWindow
  ("GetScreenWidth" rl-screen-width :int)
  ("GetScreenHeight" rl-screen-height :int)
  ("GetRenderWidth" rl-render-width :int)
  ("GetTime" rl-time :double)
  ("BeginDrawing" rl-begin-drawing :void)
  ("EndDrawing" rl-end-drawing :void)
  ("TakeScreenshot" rl-take-screenshot :void (file :string))
  ;; input
  ("GetKeyPressed" rl-key-pressed :int)
  ("GetKeyName" rl-key-name :string (key :int))
  ("GetCharPressed" rl-char-pressed :int)
  ("IsKeyDown" rl-key-down-p :bool (key :int))
  ("IsKeyPressedRepeat" rl-key-repeat-p :bool (key :int))
  ("GetMouseX" rl-mouse-x :int)
  ("GetMouseY" rl-mouse-y :int)
  ("IsMouseButtonDown" rl-mouse-down-p :bool (button :int))
  ("GetMouseWheelMove" rl-mouse-wheel :float)
  ("SetMouseCursor" rl-set-mouse-cursor :void (cursor :int))
  ("GetClipboardText" rl-clipboard-text :string)
  ("SetClipboardText" rl-set-clipboard-text :void (text :string))
  ;; fonts
  ("LoadFontData" rl-load-font-data :pointer
   (data :pointer) (size :int) (font-size :int) (codepoints :pointer) (count :int)
   (type :int) (glyph-count :pointer))
  ("UnloadFontData" rl-unload-font-data :void (glyphs :pointer) (count :int))
  ;; quads
  ("rlLoadTexture" rl-load-texture :uint
   (data :pointer) (w :int) (h :int) (format :int) (mipmaps :int))
  ("rlUnloadTexture" rl-unload-texture :void (id :uint))
  ("rlUpdateTexture" rl-update-texture :void
   (id :uint) (x :int) (y :int) (w :int) (h :int) (format :int) (data :pointer))
  ("rlDrawRenderBatchActive" rl-draw-now :void)
  ("rlSetTexture" rl-set-texture :void (id :uint))
  ("rlBegin" rl-begin :void (mode :int))
  ("rlEnd" rl-end :void)
  ("rlColor4ub" rl-color :void (r :uint8) (g :uint8) (b :uint8) (a :uint8))
  ("rlTexCoord2f" rl-tex-coord :void (x :float) (y :float))
  ("rlVertex2f" rl-vertex :void (x :float) (y :float)))

;; struct Image and struct GlyphInfo, read through a pointer.
(cffi:defcstruct rl-image
  (data :pointer) (width :int) (height :int) (mipmaps :int) (format :int))
(cffi:defcstruct rl-glyph
  (value :int) (offset-x :int) (offset-y :int) (advance-x :int)
  (image (:struct rl-image)))
