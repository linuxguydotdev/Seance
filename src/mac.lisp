;;;; mac.lisp — what only macOS has: asking about programs, opening things, calling
;;;; Objective-C, the menu bar, the Dock and updating the app. linux.lisp has the first of
;;;; these for Linux.

(in-package :seance)

(defun process-name (pid)
  "The name of the program that process number PID runs, as a string, or \"\".

It's \"\" if there's no such process. SHELL-PROGRAM uses it to say what a shell is running."
  (cffi:with-foreign-object (name :char 256)
    (let ((length (cffi:foreign-funcall "proc_name" :int pid :pointer name :uint32 256 :int)))
      (if (plusp length) (cffi:foreign-string-to-lisp name :count length) ""))))

(defun process-folder (pid)
  "The folder that process number PID is in, as a string, or \"\".

It's \"\" if there's no such process, or if it belongs to someone else. SHELL-FOLDER uses it."
  ;; 9 is PROC_PIDVNODEPATHINFO. The path comes after 152 bytes about the folder.
  (cffi:with-foreign-object (info :char 2352)
    (if (= 2352 (cffi:foreign-funcall "proc_pidinfo" :int pid :int 9 :uint64 0 :pointer info
                                                     :int 2352 :int))
        (cffi:foreign-string-to-lisp info :offset 152)
        "")))

(defun open-with-system (what)
  "Open WHAT, a file or a web address, with the program that macOS has for it.

WHAT is a string. It returns right away, and doesn't say whether it worked:
  (open-with-system \"https://example.com\")"
  (sb-ext:run-program "/usr/bin/open" (list what) :wait nil))

;;; ---------------------------------------------------------------------------
;;; Objective-C

(defmacro objc-send (type object selector &rest arguments)
  "Send a message to an Objective-C OBJECT, and return the answer, which is a TYPE of CFFI's.

It's what [object selector: argument] does there. SELECTOR is a string, and ARGUMENTS are
types and values in turn:
  (objc-send :void window \"setAlphaValue:\" :double 0.9d0)

If OBJECT is a null pointer, nothing happens, and the answer is 0 or a null pointer. What's
about windows and menus may only be called in the frame loop."
  `(cffi:foreign-funcall
    "objc_msgSend" :pointer ,object
    :pointer (cffi:foreign-funcall "sel_registerName" :string ,selector :pointer)
    ,@arguments ,type))

(defun class-named (name)
  "The Objective-C class called NAME, a string such as \"NSString\", as a pointer.

It's a null pointer if there's none. Send it messages with OBJC-SEND."
  (cffi:foreign-funcall "objc_getClass" :string name :pointer))

(defun shared-application ()
  "The object that stands for this program in macOS, an NSApplication, as a pointer.

The menu bar and the icon in the Dock belong to it."
  (objc-send :pointer (class-named "NSApplication") "sharedApplication"))

;;; The menu bar has keys, such as Cmd-H for Hide. An item keeps its key only while Seance
;;; has no use for it, so unbinding a key gives it back to macOS.

(defstruct menu-key
  "A key that something in the menu bar has, such as Cmd-H for Hide.

An item keeps its key only while Seance has no use for it, and this remembers what to give
back. FIND-MENU-KEYS makes them."
  name item letter taken-p)

(document-slots menu-key
  name "The key as DEFINE-KEY has it, such as \"s-h\"."
  item "The item in the menu, an NSMenuItem, as a pointer."
  letter "What the item calls its key, an NSString, as a pointer."
  taken-p "Whether Seance has the key now.")

(defvar *menu-keys* '()
  "The keys that the menu bar came with, as a list of MENU-KEYs.

FIND-MENU-KEYS fills it once, and FOLLOW-KEY-BINDINGS goes through it on every frame.")

(defun find-menu-keys ()
  "Look up which keys the menu bar has, for *MENU-KEYS* and *SYSTEM-KEYS*.

START calls this once there's a window, before FOLLOW-KEY-BINDINGS takes any key from the
menu. Calling it again changes nothing."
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
  "The key of ITEM, an NSMenuItem, the way DEFINE-KEY has it, or NIL.

It's NIL if the item has no key, or one without Cmd, or one that never gets to Seance."
  (let ((letter (objc-send :string (objc-send :pointer item "keyEquivalent") "UTF8String"))
        (bits (objc-send :unsigned-long item "keyEquivalentModifierMask")))
    (when (and (= 1 (length letter)) (char< #\Space (char letter 0) #\Rubout)
               (logbitp 20 bits)        ; Cmd
               (not (logbitp 23 bits))) ; the Globe key, which Seance doesn't see
      (key-description (if (logbitp 17 bits) (string-upcase letter) letter)
                       (loop for (name . bit) in '((:control . 18) (:meta . 19) (:super . 20))
                             when (logbitp bit bits) collect name)))))

(defun follow-key-bindings ()
  "Take the keys that Seance uses now from the menu bar, and give back the others.

A key that's in the menu never arrives here as a key press. So this is what makes
(define-key *global-map* \"s-h\" ...) work, and unbinding it gives Cmd-H back to macOS. The
items themselves stay in the menu. The frame loop calls this on every frame."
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
  "Have a click on the icon in the Dock open a window if there's none.

START calls this once. It adds what's missing to SDL's own code for that, by teaching its
object another message."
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
  "Seance.app itself, as a pathname, wherever it is and whatever it's called.

It only makes sense while Seance runs as an app. An update takes the place of this folder."
  (uiop:pathname-parent-directory-pathname  ; from Contents/Resources
   (uiop:pathname-parent-directory-pathname *seance-directory*)))

(defun update-problem ()
  "Why this Seance can't be updated, as a sentence to show, or NIL if it can.

It can't if it runs from source, or if macOS runs it from a hidden copy, as it does with an
app that's still in the Downloads folder."
  (cond ((not *in-app*) "This Seance runs from source, so update it with git pull")
        ;; macOS runs an app that was only downloaded from a hidden copy that can't change.
        ((search "/AppTranslocation/" (namestring *seance-directory*))
         "Move Seance to the Applications folder and open it from there to update it")))

(defun unpack-update (archive folder build)
  "Unpack ARCHIVE, a downloaded Seance.zip, in FOLDER, and check that it's the right one.

It has to be signed by whoever signed this app, and to be BUILD. If not, it's an error, and
the update doesn't happen. FETCH-UPDATE calls this."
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
  "The command that opens this app, as a list with a program and its arguments.

OPEN-AGAIN-AFTER-EXIT runs it when Seance restarts."
  (list "/usr/bin/open" (folder-name (app-folder))))
