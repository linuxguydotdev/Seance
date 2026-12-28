;;;; mac.lisp — what only macOS has: calling Objective-C, and the menu bar.

(in-package :seance)

(defmacro objc-send (type object selector &rest arguments)
  "What [object selector: argument] does in Objective-C, returning a TYPE."
  `(cffi:foreign-funcall
    "objc_msgSend" :pointer ,object
    :pointer (cffi:foreign-funcall "sel_registerName" :string ,selector :pointer)
    ,@arguments ,type))

;;; SDL makes the menu bar, and gives its items keys that Seance has other uses for.

(defvar *freed-menu-keys* '("h" "w" ",") "Letters that Seance takes back with Cmd.")

(defun free-menu-keys ()
  (mapc 'free-menu-key *freed-menu-keys*))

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
