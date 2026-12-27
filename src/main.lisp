;;;; main.lisp — opening the window and running the frame loop. raylib can only have one
;;;; window, so each window is a Seance of its own, and NEW-WINDOW starts another.

(in-package :seance)

(defvar *frames-per-second* 60 "How often to draw while something is happening.")
(defvar *idle-frames-per-second* 30 "Used after two seconds without keys or output.")

(defun start ()
  "Open the terminal. Returns when the window closes or the shell exits."
  (setf *quit* nil)
  (find-shell)
  (find-fonts)
  (find-init-file)
  ;; Before the window opens, so that it can set anything, *SLYNK-PORT* included.
  (with-lock (reporting-errors ("init.lisp") (load-quietly *init-file*)))
  (start-editor-server)
  ;; C graphics code expects floating-point traps to be off.
  (sb-int:with-float-traps-masked (:invalid :divide-by-zero :overflow :underflow :inexact)
    (rl-set-trace-log-level 5)
    (rl-set-config-flags (logior #x4 #x40 #x2000)) ; resizable, vsync, high DPI
    (rl-init-window 900 600 "Seance")
    (rl-set-exit-key 0)                 ; Escape belongs to the shell
    (reporting-errors ("Menu") (free-menu-key "h"))
    (unwind-protect
         (progn
           (with-lock
             (update-font)
             (rl-set-window-size (ceiling (+ (* 2 *padding*) (* *columns* *cell-width*)))
                                 (ceiling (+ (* 2 *padding*) (* *lines* *cell-height*)
                                             *cell-height* 4)))
             (reporting-errors ("Window") (place-window))
             (open-terminal)
             (show-current-terminal)
             (fit-to-window)
             (run-hook *startup-hook*))
           (loop until (or *quit* (rl-window-should-close))
                 do (frame)))
      (mapc #'close-terminal *terminals*)
      (rl-close-window))))

(defmacro objc-send (type object selector &rest arguments)
  "What [object selector: argument] does in Objective-C, returning a TYPE."
  `(cffi:foreign-funcall
    "objc_msgSend" :pointer ,object
    :pointer (cffi:foreign-funcall "sel_registerName" :string ,selector :pointer)
    ,@arguments ,type))

(defun free-menu-key (letter)
  "Keep the menu bar from taking Cmd-LETTER, so it arrives here as a key press. The
menu item stays: Hide Seance still works from the menu."
  (flet ((class-named (name) (cffi:foreign-funcall "objc_getClass" :string name :pointer))
         (items (menu)
           ;; Sending to a null pointer returns 0, so an item without a menu is fine.
           (loop for i below (objc-send :long menu "numberOfItems")
                 collect (objc-send :pointer menu "itemAtIndex:" :long i))))
    (let ((application (objc-send :pointer (class-named "NSApplication") "sharedApplication"))
          (nothing (objc-send :pointer (class-named "NSString") "string")))
      (dolist (menu (items (objc-send :pointer application "mainMenu")))
        (dolist (item (items (objc-send :pointer menu "submenu")))
          (when (and (string= letter (objc-send :string
                                                (objc-send :pointer item "keyEquivalent")
                                                "UTF8String"))
                     (= (ash 1 20)      ; Cmd and nothing else
                        (objc-send :unsigned-long item "keyEquivalentModifierMask")))
            (objc-send :void item "setKeyEquivalent:" :pointer nothing)))))))

;;; ---------------------------------------------------------------------------
;;; More windows

(defvar *window-offset* 28 "Points right and down from this window that a new one opens.")

(defun integers-in (text)
  "The numbers in TEXT, which has spaces between them, without their decimals."
  (mapcar (lambda (word) (parse-integer word :junk-allowed t)) (split-words text)))

(defun next-window-place ()
  "Where a new window's top left corner goes, as \"X Y\". Cocoa measures Y upward."
  ;; The frame is \"x y width height\" and then the screen's. As text, because we don't
  ;; have a way to get a struct.
  (destructuring-bind (x y width height &rest screen)
      (integers-in (objc-send :string
                              (objc-send :pointer (rl-window-handle) "stringWithSavedFrame")
                              "UTF8String"))
    (declare (ignore width screen))
    (format nil "~D ~D" (+ x *window-offset*) (- (+ y height) *window-offset*))))

(defun place-window ()
  "Move this window to where the one that opened it said, if one did."
  (let ((place (integers-in (or (sb-posix:getenv "SEANCE_WINDOW_PLACE") ""))))
    (sb-posix:unsetenv "SEANCE_WINDOW_PLACE") ; so programs in the shell don't get it
    (when (= 2 (length place))
      ;; An NSPoint is passed as two doubles. Unlike setFrameTopLeftPoint, this keeps the
      ;; window on the screen: past the bottom, it starts again at the top.
      (objc-send :void (rl-window-handle) "cascadeTopLeftFromPoint:"
                 :double (float (first place) 1d0) :double (float (second place) 1d0)))))

(defun new-window-command (place)
  "The program and arguments that start another Seance, with its window at PLACE."
  (let ((settings (list (format nil "SEANCE_WINDOW_PLACE=~A" place)))
        (config (sb-posix:getenv "XDG_CONFIG_HOME")))
    (if *in-app*
        (progn
          ;; An app that macOS opens doesn't get our environment.
          (when config (push (format nil "XDG_CONFIG_HOME=~A" config) settings))
          `("/usr/bin/open" "-n" ,@(loop for setting in settings
                                         append (list "--env" setting))
                            ,(namestring (merge-pathnames "../../" *seance-directory*))))
        `("/usr/bin/env" ,@settings
                         ,(namestring (merge-pathnames "seance" *seance-directory*))))))

(defcommand new-window ()
  "Open another window. It's a Seance of its own, with its own buffers."
  (destructuring-bind (program . arguments) (new-window-command (next-window-place))
    (sb-ext:run-program program arguments
                        :wait nil
                        :status-hook
                        (lambda (process)
                          (when (and (eq (sb-ext:process-status process) :exited)
                                     (plusp (sb-ext:process-exit-code process)))
                            (message "A window opened from here ended with an error"))))))

;;; ---------------------------------------------------------------------------
;;; The frame loop

(defun frame ()
  "One turn of the loop: take input, update, draw."
  (rl-begin-drawing)
  (unwind-protect
       (with-lock
         (reporting-errors ("Input") (read-keyboard) (read-mouse))
         (dolist (*terminal* *terminals*) (update-colors))
         (serve-shells)
         (reporting-errors ("Panes") (show-current-terminal))
         (reporting-errors ("Font") (update-font))
         (reporting-errors ("Resize") (fit-to-window))
         (when *terminal*
           (reporting-errors ("Screen")
             (dolist (pane (tab-panes))
               (let ((*terminal* (pane-terminal pane))) (update-screen))))
           (reporting-errors ("Drawing") (draw-frame))
           (run-hook *frame-hook*)
           (update-window-title))
         (rl-set-target-fps (if (< (- (now) *last-activity*) 2)
                                *frames-per-second*
                                *idle-frames-per-second*))
         (when *screenshot-wanted*
           (setf *screenshot-wanted* nil)
           (reporting-errors ("Screenshot") (save-screenshot
                                             (user-file "seance-screenshot.png")))))
    (rl-end-drawing)))                  ; waits for the next frame, without the lock

(defun serve-shells ()
  "Exchange bytes with every shell, shown or not. Quit when the last one exits."
  (dolist (terminal *terminals*)
    (when (and (terminal-shell terminal)
               (eq :eof (let ((*terminal* terminal))
                          (flush-shell (terminal-shell terminal))
                          (read-shell-output))))
      (close-terminal terminal)))
  (unless *terminals* (setf *quit* t)))

(defun save-screenshot (file)
  (rl-draw-now)
  (rl-take-screenshot file)
  ;; On a Retina screen raylib 6 saves a picture that's twice too big, with the
  ;; window in the bottom left corner, so cut that out.
  (when (> *scale* 1)
    (let ((width (round (* (window-width) *scale*)))
          (height (round (* (window-height) *scale*))))
      ;; sips ignores an offset of 0, so start one pixel in.
      (sb-ext:run-program "/usr/bin/sips"
                          (list "-c" (princ-to-string height) (princ-to-string (1- width))
                                "--cropOffset" (princ-to-string (round (* height (1- *scale*))))
                                "1" file))))
  (message "Saved ~A" file))

(defun fit-to-window ()
  "Divide the window among the current tab's panes, and make every terminal in it as
many cells wide and tall as its pane has room for. The others wait until they're shown."
  (arrange-panes)
  (dolist (*terminal* (remove-duplicates (mapcar #'pane-terminal (tab-panes))))
    ;; One that's in two panes has to fit in both.
    (let* ((panes (remove *terminal* (tab-panes) :key #'pane-terminal :test-not #'eq))
           (columns (reduce #'min (mapcar #'pane-columns panes)))
           (lines (reduce #'min (mapcar #'pane-lines panes)))
           (width (round (* *cell-width* *scale*)))
           (height (round (* *cell-height* *scale*))))
      (unless (and (= columns (terminal-columns *terminal*))
                   (= lines (terminal-lines *terminal*)))
        (resize-terminal columns lines width height)))))

(defvar *shown-title* nil)

(defun update-window-title ()
  (let ((title (terminal-label)))
    (unless (equal title *shown-title*)
      (setf *shown-title* title)
      (rl-set-window-title title))))
