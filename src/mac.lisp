;;;; mac.lisp — what only macOS has: asking about programs, opening things, calling
;;;; Objective-C, the menu bar, the Dock and updating the app. linux.lisp has the first of
;;;; these for Linux.

(in-package :seance)

(defun process-name (pid)
  "The name of the program that process PID runs, or \"\"."
  (cffi:with-foreign-object (name :char 256)
    (let ((length (cffi:foreign-funcall "proc_name" :int pid :pointer name :uint32 256 :int)))
      (if (plusp length) (cffi:foreign-string-to-lisp name :count length) ""))))

(defun process-folder (pid)
  "The folder that process PID is in, or \"\"."
  ;; 9 is PROC_PIDVNODEPATHINFO. The path comes after 152 bytes about the folder.
  (cffi:with-foreign-object (info :char 2352)
    (if (= 2352 (cffi:foreign-funcall "proc_pidinfo" :int pid :int 9 :uint64 0 :pointer info
                                                     :int 2352 :int))
        (cffi:foreign-string-to-lisp info :offset 152)
        "")))

(defun open-with-system (what)
  "Open WHAT, a file or a web address, with the program that macOS has for it."
  (sb-ext:run-program "/usr/bin/open" (list what) :wait nil))

;;; ---------------------------------------------------------------------------
;;; Objective-C

(defmacro objc-send (type object selector &rest arguments)
  "What [object selector: argument] does in Objective-C, returning a TYPE."
  `(cffi:foreign-funcall
    "objc_msgSend" :pointer ,object
    :pointer (cffi:foreign-funcall "sel_registerName" :string ,selector :pointer)
    ,@arguments ,type))

(defun class-named (name)
  (cffi:foreign-funcall "objc_getClass" :string name :pointer))

(defun shared-application ()
  (objc-send :pointer (class-named "NSApplication") "sharedApplication"))

;;; The menu bar has keys, such as Cmd-H for Hide. An item keeps its key only while Seance
;;; has no use for it, so unbinding a key gives it back to macOS.

(defstruct menu-key
  name                     ; the key as DEFINE-KEY has it, such as "s-h"
  item                     ; the NSMenuItem
  letter                   ; what the item calls its key, an NSString
  taken-p)                 ; whether Seance has it now

(defvar *menu-keys* '() "The keys that the menu bar came with.")

(defun find-menu-keys ()
  "Look up the keys in the menu bar, before FOLLOW-KEY-BINDINGS takes any."
  (flet ((items (menu)
           ;; Sending to a null pointer returns 0, so an item without a menu is fine.
           (loop for i below (objc-send :long menu "numberOfItems")
                 collect (objc-send :pointer menu "itemAtIndex:" :long i))))
    (unless *menu-keys*
      (dolist (menu (items (objc-send :pointer (shared-application) "mainMenu")))
        (dolist (item (items (objc-send :pointer menu "submenu")))
          (let ((name (menu-item-key item)))
            (when name
              (push (make-menu-key
                     :name name
                     :item (objc-send :pointer item "retain")
                     :letter (objc-send :pointer (objc-send :pointer item "keyEquivalent")
                                        "copy"))
                    *menu-keys*))))))
    ;; macOS goes to the next window with Cmd-` by itself, without a menu item.
    (setf *system-keys* (cons "s-`" (mapcar #'menu-key-name *menu-keys*)))))

(defun menu-item-key (item)
  "The key of a menu ITEM the way DEFINE-KEY has it, or NIL if it has none with Cmd."
  (let ((letter (objc-send :string (objc-send :pointer item "keyEquivalent") "UTF8String"))
        (bits (objc-send :unsigned-long item "keyEquivalentModifierMask")))
    (when (and (= 1 (length letter)) (char< #\Space (char letter 0) #\Rubout)
               (logbitp 20 bits)        ; Cmd
               (not (logbitp 23 bits))) ; the Globe key, which Seance doesn't see
      (key-description (if (logbitp 17 bits) (string-upcase letter) letter)
                       (loop for (name . bit) in '((:control . 18) (:meta . 19) (:super . 20))
                             when (logbitp bit bits) collect name)))))

(defun follow-key-bindings ()
  "Take the keys that Seance uses now from the menu bar, so they only arrive here as key
presses, and give back the others. The items stay: Hide Seance always works from the menu."
  (dolist (key *menu-keys*)
    (let ((used (key-in-use-p (menu-key-name key))))
      (unless (eq used (menu-key-taken-p key))
        (setf (menu-key-taken-p key) used)
        (objc-send :void (menu-key-item key) "setKeyEquivalent:"
                   :pointer (if used
                                (objc-send :pointer (class-named "NSString") "string")
                                (menu-key-letter key)))))))

;;; Clicking the icon in the Dock when there's no window

(cffi:defcallback dock-icon-clicked sdl:bool
    ((self :pointer) (selector :pointer) (application :pointer) (windows sdl:bool))
  (declare (ignore self selector application windows))
  (unless (open-windows) (run-in-frame-loop 'open-window))
  t)

(defun open-window-from-dock ()
  "Teach SDL's application delegate what to do when the Dock icon is clicked."
  (let ((delegate (objc-send :pointer (shared-application) "delegate")))
    (cffi:foreign-funcall
     "class_addMethod"
     :pointer (cffi:foreign-funcall "object_getClass" :pointer delegate :pointer)
     :pointer (cffi:foreign-funcall
               "sel_registerName" :string "applicationShouldHandleReopen:hasVisibleWindows:"
               :pointer)
     :pointer (cffi:callback dock-icon-clicked) :string "B@:@B" sdl:bool)))

;;; ---------------------------------------------------------------------------
;;; Updating the app, for update.lisp

(defun app-folder ()
  "Seance.app itself, wherever it is and whatever it's called."
  (uiop:pathname-parent-directory-pathname  ; from Contents/Resources
   (uiop:pathname-parent-directory-pathname *seance-directory*)))

(defun update-problem ()
  "Why this Seance can't be updated, or NIL if it can."
  (cond ((not *in-app*) "This Seance runs from source, so update it with git pull")
        ;; macOS runs an app that was only downloaded from a hidden copy that can't change.
        ((search "/AppTranslocation/" (namestring *seance-directory*))
         "Move Seance to the Applications folder and open it from there to update it")))

(defun unpack-update (archive folder build)
  "Unpack ARCHIVE in FOLDER, and check that it's BUILD and from whoever signed this app."
  (run-tool "/usr/bin/ditto" "-x" "-k" (namestring archive) (namestring folder))
  (let* ((app (format nil "~ASeance.app" (namestring folder)))
         ;; What macOS itself uses to tell whether two apps are the same one: "designated =>"
         ;; and then the bundle identifier and the team that signed it.
         (signature (run-tool "/usr/bin/codesign" "-d" "-r-" (folder-name (app-folder))))
         (start (search "=> " signature)))
    (unless start (error "This Seance isn't signed, so it can't tell if the new one is real"))
    (run-tool "/usr/bin/codesign" "--verify" "--deep" "--strict"
              "-R" (format nil "=~A" (subseq signature (+ start 3))) app)
    (unless (equal build (run-tool "/usr/bin/plutil" "-extract" "CFBundleVersion" "raw" "-o" "-"
                                   (format nil "~A/Contents/Info.plist" app)))
      (error "The download isn't build ~A" build))))

(defun command-to-open-seance ()
  (list "/usr/bin/open" (folder-name (app-folder))))
