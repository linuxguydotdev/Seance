;;;; tests.lisp — checks that don't need a window. Run them with scripts/test.sh.
;;;; They start real shells, but never read your init.lisp.
;;;;
;;;; Add one with CHECK: a description, then a form that should be true.

(in-package :seance)

(defvar *failures* 0)

(defmacro check (description form)
  `(let ((value (handler-case ,form
                  (error (condition) (format t "~&  ~A~%" condition) nil))))
     (format t "~&~:[FAIL~;ok  ~] ~A~%" value ,description)
     (unless value (incf *failures*))))

(defun run-shells-until (predicate &optional (seconds 5))
  "Do the frame loop's work with the shells until PREDICATE is true."
  (loop with deadline = (+ (now) seconds)
        do (serve-shells)
           (when *terminal* (update-screen))
           (when (funcall predicate) (return t))
           (when (> (now) deadline) (return nil))
           (sleep 0.01)))

(defun press (keys)
  "Press KEYS, such as \"M-SPC b b\"."
  (dolist (key (split-words keys))
    (handle-key key :modifiers (loop for (prefix modifier) in '(("s-" :super) ("M-" :meta)
                                                                ("C-" :control))
                                     when (search prefix key) collect modifier))))

(defun on-screen-p (text) (search text (screen-text)))

(defmacro sent-by (&body body)
  "The bytes BODY sends to the shell, as a list, without sending them."
  `(let ((sent '()))
     (advise 'send-bytes 'test (lambda (original bytes)
                                 (declare (ignore original))
                                 (setf sent (append sent (coerce bytes 'list)))))
     (unwind-protect (progn ,@body) (unadvise 'send-bytes 'test))
     sent))

;;; When to draw

(let ((*redraw-at* nil) (*frame-start* (now)) (*idle-frames-per-second* 1))
  (check "nothing is drawn while nothing happens" (> (time-to-draw) (+ (now) 0.5)))
  (redraw 0.3)
  (redraw 60)
  (check "the earliest frame that's asked for counts" (< (now) (time-to-draw) (+ (now) 0.4)))
  (redraw)
  (check "redraw asks for one at once" (<= (time-to-draw) (now)))
  (setf *redraw-at* nil)
  (let ((*frame-loop-work* (list (lambda ()))))
    (do-frame-loop-work)
    (check "work for the frame loop is drawn" (<= (time-to-draw) (now))))
  (setf *redraw-at* nil)
  (let ((*idle-frames-per-second* 0))
    (check "an idle rate of 0 waits" (> (time-to-draw) (+ (now) 60))))
  (let ((*frame-thread* sb-thread:*current-thread*))
    (with-lock)
    (check "the frame loop's own locking draws nothing" (null *redraw-at*))))

;; Other threads don't see what LET binds in this one.
(setf *frame-thread* sb-thread:*current-thread* *redraw-at* nil)
(sb-thread:join-thread (sb-thread:make-thread (lambda () (with-lock))))
(check "a change from another thread is drawn" (and *redraw-at* (<= *redraw-at* (now))))
(setf *frame-thread* nil)

(let ((shells (progn (setf *shell* "/bin/cat" *shell-directory* "/tmp")
                     (list (start-shell 80 24) (start-shell 80 24))))
      (woken 0))
  (flet ((woken-p (count) (loop repeat 200 until (>= woken count) do (sleep 0.01)
                                finally (sleep 0.05) (return (= woken count))))
         (type-in (shell) (write-shell shell #(104 105 10)) (flush-shell shell)))
    (advise 'wake-frame-loop 'test (lambda (original) (declare (ignore original))
                                     (incf woken)))
    (watch-shells shells)
    (check "a quiet shell wakes nobody" (woken-p 0))
    (type-in (second shells))
    (check "output wakes the frame loop, once" (woken-p 1))
    (loop while (wait-for-output (second shells) 50) do (read-shell (second shells)))
    (watch-shells (list (first shells)))
    (type-in (second shells))
    (check "a shell that's no longer watched doesn't" (woken-p 1))
    (type-in (first shells))
    (check "and the other one still does" (woken-p 2))
    (watch-shells '())
    (unadvise 'wake-frame-loop 'test)
    (mapc #'stop-shell shells)))

;;; Keymaps and commands

(defcommand test-command ()
  (:label "Run a test")
  "A test.

It says so."
  (message "ran it"))
(defcommand test-bare-command () (message "ran it bare"))

(let ((map (make-keymap)))
  (define-key map "s-C-x" 'one)
  (define-key map "s-j l" 'two)
  (check "modifiers can be in any order" (eq 'one (lookup-key map "C-s-x")))
  (check "sequences nest" (eq 'two (lookup-key (lookup-key map "s-j") "l")))
  (check "where-is finds a sequence" (equal "s-j l" (where-is 'two map)))
  (define-key map "s-j l" nil)
  (check "NIL unbinds" (null (where-is 'two map))))

(let ((map (make-keymap)))
  (define-keys map "a" 'one "b c" 'two)
  (check "define-keys binds each key"
         (and (eq 'one (key-binding map "a")) (eq 'two (key-binding map "b c")))))

(defvar *test-runs* '() "What the keys below have done.")

(let ((map (make-keymap)) (group (make-keymap)) (amount 2))
  (define-keys map
    "a" (push (* amount 10) *test-runs*)
    "b" (push "b" *test-runs*) :description "Push a letter"
    "c" (lambda () (push :lambda *test-runs*)) :description "A function"
    "d" #'test-command
    "e" 'test-command
    "f" (error "oh dear")
    "g" group :description "Group"
    "h" 'test-command
    "h" nil)
  (flet ((line (key) (binding-line (cons key (key-binding map key)) :keymap map))
         (help (key)
           (show-binding-help key (key-binding map key))
           (prog1 (help-page-text *help*) (setf *help* nil))))
    (check "an expression waits for its key" (null *test-runs*))
    (define-key *global-map* "s-<f12>" map)
    (loop for key in '("a" "a" "b" "c")
          do (handle-key "s-<f12>" :modifiers '(:super))
             (handle-key key :text key))
    (define-key *global-map* "s-<f12>" nil)
    (check "and runs each time it's pressed" (equal '(:lambda "b" 20 20) *test-runs*))
    (check "commands, functions and NIL are bound as they are"
           (and (eq #'test-command (key-binding map "d")) (eq 'test-command (key-binding map "e"))
                (eq group (key-binding map "g")) (null (key-binding map "h"))))
    (check "a failing expression is reported"
           (progn (call-command (key-binding map "f")) (search "oh dear" (first *messages*))))
    (check "a list of keys has only the description, or else the expression"
           (and (string= "Push a letter" (binding-text (key-binding map "b")))
                (string= "A function" (binding-text (key-binding map "c")))
                (search "Group" (line "g"))
                (search "(push (* amount 10) *test-runs*)" (line "a"))
                (search "test-command" (line "d"))
                (search "Run a test" (line "e")) (search "test-command" (line "e"))))
    (check "help has both"
           (and (search "Push a letter" (help "b"))
                (search "(push \"b\" *test-runs*)" (help "b"))
                (search "Not documented" (help "a")) (search "It says so." (help "e"))))))
(check "a key needs something to run"
       (null (ignore-errors (macroexpand-1 '(define-keys (make-keymap) "a")))))

;;; Labels, which people write

(check "a command has its label, docstring and body, in either order"
       (and (equal '("L" "D" (1 2)) (multiple-value-list
                                     (split-command-body '((:label "L") "D" 1 2))))
            (equal '("L" "D" (1)) (multiple-value-list (split-command-body '("D" (:label "L") 1))))
            (equal '("L" nil ("D")) (multiple-value-list (split-command-body '((:label "L") "D"))))
            (equal '(nil nil ("D")) (multiple-value-list (split-command-body '("D"))))
            (string= "ran it" (test-command))
            (equal "Run a test" (command-label 'test-command))
            (null (command-label 'test-bare-command))))
(let ((map (make-keymap)))
  (define-keys map
    "a" 'test-command
    "b c" 'test-command :description "Only here"
    "d" 'test-bare-command
    "e" (message "hi") :description "Say hi"
    "f" (message "hi"))
  (define-key map "g" 'test-command (format nil "Tab ~D" 3))
  (define-prefix map "b" "Group")
  (flet ((label (keys) (key-label map keys))
         (text (key) (multiple-value-list (binding-text (key-binding map key) (key-label map key)))))
    (check "a key has its command's label, or one of its own"
           (and (equal "Run a test" (label "a")) (equal "Only here" (label "b c"))
                (equal "Tab 3" (label "g")) (equal "+Group" (label "b"))
                (equal "Say hi" (label "e")) (null (label "d")) (null (label "x")) (null (label "x y"))
                (eq 'test-command (key-binding map "b c")) (where-is 'test-command map)))
    (check "without a label there's the name, and that nobody wrote it"
           (and (equal '("Run a test" t) (text "a")) (equal '("test-bare-command" nil) (text "d"))
                (equal '("+Group" t) (text "b"))
                (equal '("(message \"hi\")" nil) (text "f"))))
    (define-key map "b c" 'test-bare-command)
    (check "a key with another command loses the old one's label" (null (label "b c")))
    (setf (command-label 'test-bare-command) "Mine")
    (check "a label can be changed, until the command is defined again"
           (and (equal "Mine" (label "d"))
                (progn (eval '(defcommand test-bare-command () (message "ran it bare")))
                       (null (label "d")))))))

(let ((map (make-keymap)))
  (define-prefix map "g" "Test group")
  (define-key map "g a" 'test-command)
  (define-key map "z a" 'test-command)
  (define-prefix map "z" "Another")
  (check "a prefix can be described before or after its keys"
         (and (equal "Test group" (keymap-description (key-binding map "g")))
              (equal "Another" (keymap-description (key-binding map "z")))
              (eq 'test-command (key-binding map "g a"))
              (eq 'test-command (key-binding map "z a"))))
  (check "bindings list prefixes only when asked"
         (and (equal '("g a" "z a") (mapcar #'car (keymap-bindings map)))
              (equal '("g" "g a" "z" "z a") (mapcar #'car (keymap-bindings map "" t)))))
  (check "help shows what a prefix is for"
         (and (search "+Test group" (binding-line (cons "g" (key-binding map "g")) :keymap map))
              (search "Run a test" (progn (show-prefix-help "g" (key-binding map "g"))
                                          (prog1 (help-page-text *help*) (setf *help* nil)))))))

(check "every default prefix has a description"
       (loop for (nil . binding) in (keymap-bindings *global-map* "" t)
             always (or (not (hash-table-p binding)) (keymap-description binding))))

(check "every default key runs a real command"
       (labels ((all-good (map)
                  (loop for binding being the hash-values of map
                        always (if (hash-table-p binding)
                                   (all-good binding)
                                   (member binding *commands*)))))
         (all-good *global-map*)))
(check "commands are found by part of their name"
       (member 'scroll-up (matching-commands "up scr")))
(check "listing every command doesn't lose any"
       (let ((before (copy-list *commands*)))
         (and (= (length before) (length (matching-commands "")))
              (equal before *commands*))))
(check "Cmd-X is free, and Option-X runs a command by name"
       (and (null (key-binding *global-map* "s-x"))
            (eq 'execute-command (key-binding *global-map* "M-x"))))
(check "a failing command is reported, not signaled"
       (progn (defcommand test-failure () (error "oh no"))
              (call-command 'test-failure)
              (search "oh no" (first *messages*))))
(setf *commands* (remove 'test-failure *commands*))

;;; Hooks and advice

(let ((*frame-hook* (list 'no-such-function)))
  (run-hook *frame-hook*)
  (check "a failing hook function is removed" (null *frame-hook*)))
(check "advice wraps, and comes off"
       (and (progn (advise 'command-summary 'test (lambda (original name)
                                                    (string-upcase (funcall original name))))
                   (string= "A TEST." (command-summary 'test-command)))
            (progn (unadvise 'command-summary 'test)
                   (string= "A test." (command-summary 'test-command)))))

;;; Looking up help. What a person or a plugin defines is found like the rest.

(defvar *test-setting* '(1 2) "A setting for the tests.")
(defvar *test-undocumented* nil)
(defun test-helper (one &optional two) "Help the tests juggle." (list one two))
(defmacro test-macro (&body body) `(progn ,@body))
(defclass test-thing () ((part :accessor test-thing-part :documentation "Which part.")))

(check "help finds names by kind"
       (and (equal '(:command) (help-kinds 'test-command))
            (equal '(:function) (help-kinds 'test-helper))
            (equal '(:macro) (help-kinds 'test-macro))
            (equal '(:variable) (help-kinds '*test-setting*))
            (equal '(:type) (help-kinds 'test-thing))
            (null (help-kinds 'nothing-has-this-name))))
(check "help lists new definitions, and only of the kinds asked for"
       (and (equal '(*test-setting*) (matching-help "setting test" :kinds '(:variable)))
            (null (matching-help "test-setting" :kinds '(:function)))))
(check "an exact name comes first" (eq 'copy (first (matching-help "copy"))))
(check "search-help looks in the documentation"
       (and (null (matching-help "tests juggle"))
            (equal '(test-helper) (matching-help "tests juggle" :documentation t))))
(check "help covers libghostty-vt and Common Lisp too"
       (and (member 'vt:cell-text (matching-help "cell-text")) (matching-help "mapcar")))
(check "help shows how to call a function, and its documentation"
       (let ((text (help-text 'test-helper)))
         (and (search "(test-helper one &optional two)" text) (search "Help the tests juggle." text))))
(check "help shows a variable's value now"
       (let ((*test-setting* '(3 4))) (search (format nil "Value~%  (3 4)") (help-text '*test-setting*))))
(check "help says so when there's no documentation"
       (search "Not documented" (help-text '*test-undocumented*)))
(check "help shows keys" (search (format nil "Keys~%  ~A" #+darwin "s-c" #-darwin "C-C")
                                 (help-text 'copy)))
(check "help shows an accessor's slot documentation"
       (search "Which part." (help-text 'test-thing-part)))
(check "help says where things are defined"
       (and (search "src/fonts.lisp" (help-text '*font-size*))
            (search "src/terminal.lisp" (help-text 'terminal-cursor))
            (search "src/terminal.lisp" (help-text 'terminal))
            (search "src/commands.lisp" (help-text 'copy))))
(check "describe-key starts with the key, and names the others"
       (let ((text (help-text 'test-command "M-SPC z t")) (copy (help-text 'copy "M-x")))
         (and (eql 0 (search "M-SPC z t" text))
              (search "M-SPC z t runs the command test-command, defined in" text)
              (search "It is bound to" copy)
              (string= "a" (words-list '("a"))) (string= "a and b" (words-list '("a" "b")))
              (string= "a, b and c" (words-list '("a" "b" "c"))))))
(defvar *test-map* (make-keymap))
(check "help lists keys from a plugin's keymap, with its name"
       (let ((*help-keymaps* (append *help-keymaps* '(("test" . *test-map*)))))
         (define-key *test-map* "t" 'test-command)
         (and (search "<test> t" (help-text 'test-command))
              (search "<help> q" (help-text 'close-help)))))
(defvar *test-code* ";; one
(in-package :seance)
#+no-such-system (defun a () 1)
#| two |#
(defun b () ; here
  2) (defvar c)")
(check "forms are found as they're written"
       (equal (list "(in-package :seance)" (format nil "(defun b () ; here~%  2)") "(defvar c)")
              (loop for (nil start end) in (source-forms *test-code*)
                    collect (subseq *test-code* start end))))
(check "help shows the source, with its comments"
       (and (search "(defcommand screenshot ()" (help-text 'screenshot))
            (search ";; The terminal keeps working" (help-text 'update-seance))
            (search "(defmacro with-lock" (help-text 'with-lock))
            (search "(defvar *font-size*" (help-text '*font-size*))
            (search "(defclass terminal" (help-text 'terminal-cursor))
            (search "(defstruct cell" (help-text 'cell))))
(check "but the docstring only once"
       (and (search (format nil "\"Close this pane, and keep what's in it running. ...\"~%")
                    (help-text 'close-pane))
            (search "sees.  ...\" (b))" (shorten-docstring
                                      (format nil "(a \"He \\\"sees. ~%~%More.\" (b))")
                                      (format nil "He \"sees. ~%~%More.")))))
(let ((*load-pathname* nil) (*load-truename* nil))
  (check "also of what was evaluated without a file"
         (search "(defun test-evaluated (x) \"Doc.\" (* x 2))"
                 (progn (eval '(defun test-evaluated (x) "Doc." (* x 2)))
                        (evaluated-source-text 'test-evaluated)))))

;;; Everything has docs

(defun label-problem (name)
  "What's wrong with the label of the command NAME, or NIL."
  (let ((label (command-label name)))
    (cond ((null label) "no label")
          ((or (> (length label) 28) (not (upper-case-p (char label 0)))
               (char= #\. (char label (1- (length label)))))
           "a label that isn't a few words with a capital and no period"))))

(defun doc-problem (name kind)
  "What's wrong with how NAME is documented as a KIND, one of its HELP-KINDS, or NIL."
  (let* ((slot (and (eq kind :function)
                    (let ((made (sb-int:info :function :source-transform name)))
                      (or (consp made) (slot-documentation name)))))
         (lines (uiop:split-string (or (help-documentation name kind) "")
                                   :separator '(#\Newline)))
         (summary (first lines)))
    (cond ((missing-help name kind) (format nil "no ~{~A~^ and no ~}" (missing-help name kind)))
          ((and (eq kind :command) (label-problem name)))
          ((string= summary "") nil)    ; MISSING-HELP says it doesn't need any
          ((find-if (lambda (line) (> (length line) 95)) lines) "lines that are too long")
          (slot nil)                    ; a phrase is enough for a slot
          ((not (find (char summary (1- (length summary))) ".:"))
           "a first line that isn't a sentence")
          ((or (null (rest lines)) (string/= "" (second lines)) (null (third lines)))
           "no more than a summary"))))

(check "every name in Seance has a summary and more"
       (let ((problems (loop for name in (let ((*help-packages* '(:seance))) (help-symbols))
                             append (loop for kind in (help-kinds name)
                                          for problem = (doc-problem name kind)
                                          when (and problem
                                                    ;; Not what these tests define.
                                                    (search "/src/" (namestring
                                                                     (or (definition-place name kind)
                                                                         ""))))
                                            collect (format nil "~(~A ~A~) has ~A" kind name
                                                            problem)))))
         (format t "~{  ~A~%~}" problems)
         (null problems)))
(check "a structure's slots have docs, in its page and on what reads them"
       (and (search "text: What's in the cell" (help-text 'cell))
            (search "What's in the cell" (help-text 'cell-text))
            (handler-case (progn (slot-reader 'cell 'no-such-slot) nil) (error () t))))
(check "find-undocumented knows what's missing"
       (and (equal '(test-bare-command :command "label" "docstring")
                   (assoc 'test-bare-command (undocumented '(:command))))
            (null (assoc 'test-command (undocumented)))
            (null (assoc 'make-cell (undocumented)))
            (assoc '*test-undocumented* (undocumented '(:variable)))
            (progn (find-undocumented)
                   (prog1 (search "test-bare-command"
                                  (undocumented-line (first (current-candidates))))
                     (cancel-minibuffer)))))
(check "help can be written for every name"
       (every (lambda (symbol) (plusp (length (help-text symbol)))) (help-symbols)))
(check "long lines wrap at spaces and stay indented"
       (equal '("  one two" "  three") (wrap-line "  one two three" 9)))
(check "a word that's too long for the line is cut"
       (equal '("  abcdefg" "  hij") (wrap-line "  abcdefghij" 9)))

;;; A terminal

(setf *shell* "/bin/sh" *shell-directory* "/tmp")
(open-terminal :columns 40 :lines 10)

(check "the shell runs and we see its output"
       (progn (send-string (format nil "echo $((6*7))-ok~%"))
              (run-shells-until (lambda () (on-screen-p "42-ok")))))
(check "the shell knows its size, and Ctrl-C works"
       (progn (send-string (format nil "stty size; sleep 60~%"))
              (run-shells-until (lambda () (on-screen-p "10 40")))
              (send-bytes #(3))
              (send-string (format nil "echo sta''tus $?~%"))
              (run-shells-until (lambda () (on-screen-p "status 130")))))
(check "resizing reaches the shell"
       (progn (resize-terminal 50 12 9 20)
              (send-string (format nil "stty size~%"))
              (run-shells-until (lambda () (on-screen-p "12 50")))))

(flet ((show (text)
         (feed-terminal (sb-ext:string-to-octets text :external-format :utf-8))
         (update-screen)))
  (let ((escape (string #\Escape)))
    (show (format nil "~A[2J~:*~A[H~:*~A[1;31mred~:*~A[0m 漢é~%" escape))
    (let ((cell (aref (aref (terminal-screen *terminal*) 0) 0)))
      (check "colors and styles arrive"
             (and (cell-foreground cell) (logtest vt:+style-bold+ (cell-flags cell)))))
    (flet ((style (codes)
             (show (format nil "~A[2J~:*~A[H~:*~A[~Amx~2:*~A[0m" escape codes))
             (let ((cell (aref (aref (terminal-screen *terminal*) 0) 0)))
               (list (cell-flags cell) (underline-color cell)))))
      (check "every SGR style arrives"
             (loop for (codes . flags) in `(("1" . ,vt:+style-bold+) ("2" . ,vt:+style-faint+)
                                            ("3" . ,vt:+style-italic+) ("1;3" . 3)
                                            ("1;3;22" . 2) ("1;3;23" . 1)
                                            ("5" . ,vt:+style-blink+)
                                            ("7" . ,vt:+style-inverse+)
                                            ("8" . ,vt:+style-invisible+)
                                            ("9" . ,vt:+style-strikethrough+)
                                            ("53" . ,vt:+style-overline+)
                                            ("4" . #x100) ("21" . #x200) ("4:3" . #x300)
                                            ("4:4" . #x400) ("4:5" . #x500) ("4;24" . 0))
                   always (eql flags (first (style codes)))))
      (check "an underline can have its own color"
             (and (equal '(10 20 30) (second (style "4;58;2;10;20;30")))
                  (equal (aref *palette* 9) (second (style "4;58;5;9")))
                  (null (second (style "4;58;5;9;59")))))
      (check "text that blinks is drawn again when it changes"
             (progn (style "5")
                    (let ((*redraw-at* nil))
                      (redraw-blinking-text)
                      (and *redraw-at* (<= *redraw-at* (+ (now) *blink-seconds*))))))
      (check "nothing is drawn again if no text blinks, or it isn't allowed to"
             (let ((*redraw-at* nil))
               (let ((*blink-seconds* nil)) (redraw-blinking-text))
               (style "1")
               (redraw-blinking-text)
               (null *redraw-at*)))
      (show (format nil "~A[2J~:*~A[H~:*~A[1;31mred~:*~A[0m 漢é~%" escape)))
    (check "wide characters read back once" (string= "red 漢é" (row-text 0)))
    (setf (terminal-selection *terminal*) '((0 2) (0 0)))
    (check "selecting backwards works" (string= "red" (selected-text)))
    (show (format nil "~A[?1049h" escape))
    (check "full-screen programs are noticed" (full-screen-program-p))
    (show (format nil "~A[?1049l" escape))))

(check "keys become the right bytes"
       (equal '(3 27 98 27 91 65 13)
              (sent-by (handle-key "C-c" :code 6 :modifiers '(:control) :text "c")
                       (handle-key "M-b" :code 5 :modifiers '(:meta) :text "b")
                       (handle-key "<up>" :code 82)
                       (handle-key "RET" :code 40))))
(check "bound keys don't reach the shell"
       (progn (define-key *global-map* "s-<f12>" 'test-command)
              (and (null (sent-by (handle-key "s-<f12>" :modifiers '(:super))))
                   (string= "ran it" (first *messages*)))))
(define-key *global-map* "s-<f12>" nil)
(check "eval-expression evaluates"
       (progn (eval-expression)
              (loop for character across "(+ 1 2)"
                    do (handle-key (string character) :text (string character)))
              (handle-key "RET")
              (string= "3" (first *messages*))))

;;; Scrollback

(let ((*terminal* nil) (*scrollback-lines* 10000)
      (lines (format nil "~{line ~D~C~%~}" (loop for i below 1000 append (list i #\Return)))))
  (flet ((feed-lines (thousands)
           (loop repeat thousands do (feed-terminal (sb-ext:string-to-octets lines))))
         (rows () (nth-value 1 (vt:terminal-scrollbar (terminal-handle *terminal*)))))
    (open-terminal :shell nil :columns 120 :lines 40)
    (feed-lines 12)
    ;; It drops lines a few hundred at a time.
    (check "a terminal keeps about as many lines as the setting says" (< 9000 (rows) 11000))
    (setf *scrollback-lines* 20000)
    (update-scrollback)
    (feed-lines 12)
    (check "a higher setting counts for an open terminal" (< 19000 (rows) 21000))
    (setf *scrollback-lines* 2000)
    (update-scrollback)
    (check "a lower one drops the oldest lines" (< 1000 (rows) 3000))
    (setf *scrollback-lines* "many")
    (update-scrollback)
    (check "a wrong one is reported, once"
           (and (search "Scrollback" (first *messages*))
                (let ((before *messages*)) (update-scrollback) (eq before *messages*))))
    (close-terminal)))

;;; Input from SDL

(defmacro sent-by-events (&body events)
  "What the shell gets from EVENTS, each (type (accessor-type byte value)...), as text."
  `(map 'string #'code-char
        (sent-by (cffi:with-foreign-object (event :uint8 128)
                   (dolist (parts (list ,@events))
                     (dotimes (i 128) (setf (cffi:mem-aref event :uint8 i) 0))
                     (loop for (type byte value) in (cons (list :uint32 0 (first parts))
                                                          (rest parts))
                           do (setf (cffi:mem-ref event type byte) value))
                     (handle-event event))))))

(defun key-event (scancode key &optional (modifiers 0))
  (list sdl:+key-down+ (list :int32 24 scancode) (list :uint32 28 key)
        (list :uint16 32 modifiers)))

(cffi:with-foreign-string (typed "é")
  (let ((text (list sdl:+text-input+ (list :pointer 24 typed)))
        (key-up (list sdl:+key-up+)))
    (check "a key that types something waits for its text"
           (equal (list "" (map 'string #'code-char '(195 169)))
                  (list (sent-by-events (key-event 8 101))
                        (sent-by-events (key-event 8 101) text))))
    (check "text after a Ctrl key doesn't count, until the key is let go"
           (equal (map 'string #'code-char '(5 195 169))
                  (sent-by-events (key-event 8 101 sdl:+control+) text key-up text)))
    (check "Caps Lock works as Escape if the system says so"
           (equal (string (code-char 27)) (sent-by-events (key-event 57 27))))
    (check "a modifier by itself sends nothing"
           (equal "" (sent-by-events (key-event 224 (logior (ash 1 30) 224)))))))
(release-key)

;;; The leader key

(flet ((press (&rest keys)
         (dolist (key keys)
           (handle-key key :modifiers (when (eql 0 (search "M-" key)) '(:meta))
                           :text (string (char key (1- (length key))))))))
  (define-key *leader-map* "z t" 'test-command)
  (check "keys after the leader key run a command, and don't reach the shell"
         (and (null (sent-by (press "M-SPC" "z" "t")))
              (string= "ran it" (first *messages*)) (null *pending-keymap*)))
  (check "one that isn't bound says so, and doesn't reach the shell either"
         (and (null (sent-by (press "M-SPC" "z" "x")))
              (search "M-SPC z x isn't bound" (first *messages*))))
  (check "help lists leader keys, and works after the leader key"
         (and (search "M-SPC z t" (help-text 'test-command))
              (progn (press "M-SPC" "h" "?") *help*)
              (progn (press "q") (null *help*))))
  (use-leader-key "M-m")
  (check "the leader key can be another one, and gives back the first"
         (and (equal '(27 32) (sent-by (handle-key "M-SPC" :code 44 :modifiers '(:meta)
                                                           :text " ")))
              (null (sent-by (press "M-m" "z" "t")))))
  (define-key *global-map* "M-m" 'test-command)
  (use-leader-key "M-SPC")
  (check "changing it leaves a key alone that has another use by now"
         (eq 'test-command (key-binding *global-map* "M-m")))
  (define-key *global-map* "M-m" nil)
  (define-key *leader-map* "z t" nil)
  (define-key *leader-map* "z" nil))

;;; Reading help

(check "Option-H F asks for a function and shows it"
       (progn (handle-key "M-h" :modifiers '(:meta))
              (handle-key "f" :text "f")
              (loop for character across "test-helper"
                    do (handle-key (string character) :text (string character)))
              (handle-key "RET")
              (and *help* (eq 'test-helper (help-page-symbol *help*))
                   (null (current-message)))))  ; so the bar says how to close it
(check "typing doesn't reach the shell while help covers it"
       (and (null (sent-by (handle-key "x" :code 27 :text "x"))) *help*))
(check "Option-H K shows the next key's command, also from help"
       (progn (handle-key "M-h" :modifiers '(:meta))
              (handle-key "k" :text "k")
              (press (where-is 'help-copy *help-map*))
              (eq 'help-copy (help-page-symbol *help*))))
(check "Option-H B finds a prefix by its description, and lists its keys"
       (progn (handle-key "M-h" :modifiers '(:meta))
              (handle-key "b" :text "b")
              (loop for character across "+buffers"
                    do (handle-key (if (char= character #\Space) "SPC" (string character))
                                   :text (string character)))
              (handle-key "RET")
              (and *help* (search "Buffers" (help-page-text *help*))
                   (search "M-SPC b k" (help-page-text *help*)))))
(check "a command for the terminal closes help first"
       (progn (define-key *global-map* "s-<f12>" 'test-command)
              (handle-key "s-<f12>" :modifiers '(:super))
              (define-key *global-map* "s-<f12>" nil)
              (null *help*)))
(check "the other help pages open, and Q closes them"
       (loop for command in '(help-for-help view-messages)
             always (progn (call-command command)
                           (and *help* (progn (handle-key "q" :text "q") (null *help*))))))

;;; Keys that the system also has a use for

(let ((*system-keys* '("s-h" "s-m")))
  (check "a key is Seance's while it's bound, and the system's after that"
         (and (not (key-in-use-p "s-h")) ; help is on Option-H
              (progn (define-key *global-map* "s-h" 'test-command)
                     (eq t (key-in-use-p "s-h")))
              (progn (define-key *global-map* "s-h" nil)
                     (not (key-in-use-p "s-h")))))
  (check "Seance says nothing about a key that the system acts on"
         (progn (clear-message)
                (handle-key "s-m" :modifiers '(:super))
                (null (current-message))))
  (check "but does about one that nobody does"
         (progn (handle-key "s-u" :modifiers '(:super))
                (search "isn't bound" (current-message))))
  (check "help says which key it follows, and more help leaves it open"
         (progn (handle-key "M-h" :modifiers '(:meta))
                (handle-key "?" :text "?")
                (and *help* (search "Press M-h," (help-page-text *help*))
                     (not (key-in-use-p "s-h"))
                     (progn (handle-key "M-h" :modifiers '(:meta))
                            (handle-key "k" :text "k")
                            (and *help* (key-in-use-p "s-h"))))))
  (check "describing a system key says whose it is"
         (progn (handle-key "s-h" :modifiers '(:super))
                (search "the system" (current-message))))
  (call-command 'close-help))

;;; Themes

(flet ((show (text)
         (feed-terminal (sb-ext:string-to-octets
                         (substitute #\Escape #\^ text) :external-format :utf-8))
         (update-screen))
       (top-cells () (coerce (aref (terminal-screen *terminal*) 0) 'list)))
  (check "Seance starts with xterm's colors"
         (and (eq :xterm *theme*)
              (equal '((255 255 255) (0 0 0) (0 0 0))
                     (list *background* *foreground* *cursor-color*))
              (equal '((205 0 0) (0 0 238) (92 92 255) (0 0 95) (238 238 238))
                     (mapcar (lambda (number) (aref *palette* number)) '(1 4 12 17 255)))))
  (check "next-theme goes to the dark ones and back"
         (and (progn (call-command 'next-theme) (eq :xterm-dark *theme*))
              (equal '((0 0 0) (229 229 229) (205 0 0))
                     (list *background* *foreground* (aref *palette* 1)))
              (progn (call-command 'next-theme) (eq :xterm *theme*))))
  (check "a theme that doesn't exist is reported, not signaled, and changes nothing"
         (and (null (use-theme :test-missing)) (eq :xterm *theme*)
              (search "no theme called :test-missing" (first *messages*))
              (equal '(255 255 255) *background*)))
  (define-theme :test :background "#010203" :foreground '(4 5 6) :cursor "#070809"
    :red "#FF0102" :bright-white "#fafbfc" :bold "#101112" :palette '(208 "#0a0b0c"))
  (use-theme :test)
  (show "^[2J^[H^[31ma^[97mb^[38;5;208mc^[38;5;21md^[48;5;1me^[0;1mf^[31mg^[0m")
  (update-colors)
  (update-screen)
  (check "what's on screen gets a new theme's colors"
         (equal '((255 1 2) (250 251 252) (10 11 12) (0 0 255) (0 0 255) (16 17 18) (255 1 2))
                (mapcar #'cell-colors (subseq (top-cells) 0 7))))
  (check "backgrounds too"
         (equal '(255 1 2) (nth-value 1 (cell-colors (fifth (top-cells))))))
  (define-theme :test :background "#010203" :red "#030201")
  (update-colors)
  (update-screen)
  (check "redefining the current theme shows at once, and forgets its other colors"
         (and (equal '(3 2 1) (cell-foreground (first (top-cells))))
              (null *bold-color*) (equal *foreground* *cursor-color*)))
  (setf (aref *palette* 1) '(9 9 9))
  (update-colors)
  (update-screen)
  (check "one color can be changed on its own"
         (equal '(9 9 9) (cell-foreground (first (top-cells)))))
  (check "programs that ask are told the colors"
         (search "rgb:0101/0202/0303"
                 (map 'string #'code-char
                      (sent-by (show (format nil "^]11;?~A" (code-char 7)))))))
  (flet ((program-colors ()
           (list (terminal-foreground *terminal*) (terminal-background *terminal*)
                 (terminal-cursor-color *terminal*)))
         (osc (text) (show (format nil "^]~A~A" text (code-char 7)))))
    (check "a program that sets no colors gets the theme's"
           (equal '(nil nil nil) (program-colors)))
    (osc "10;#111213") (osc "11;#212223") (osc "12;#313233") (osc "4;1;#414243")
    (check "a program can set its text, background, cursor and palette colors"
           (and (equal '((17 18 19) (33 34 35) (49 50 51)) (program-colors))
                (equal '(65 66 67) (cell-foreground (first (top-cells))))))
    (check "and is told them when it asks"
           (search "rgb:2121/2222/2323"
                   (map 'string #'code-char (sent-by (osc "11;?")))))
    (define-theme :test-other :background "#101e18" :foreground "#cde0c8")
    (call-command 'next-theme)
    (check "next-theme goes to the next one" (eq :test-other *theme*))
    (update-colors)
    (update-screen)
    (check "they outlast a change of theme"
           (and (equal '((17 18 19) (33 34 35) (49 50 51)) (program-colors))
                (equal '(65 66 67) (cell-foreground (first (top-cells))))))
    (osc "110") (osc "111") (osc "112") (osc "104")
    (check "resetting them brings back the theme's"
           (and (equal '(nil nil nil) (program-colors))
                (equal (aref *palette* 1) (cell-foreground (first (top-cells))))))
    (use-theme :test)
    (update-colors))
  (let ((current *background*))
    (check "a theme with a mistake is refused, and changes nothing"
           (and (loop for colors in '((:red "red") (:read "#ff0000") (:blue (1 2 256))
                                      (:palette (256 "#ff0000")))
                      always (handler-case (progn (apply 'define-theme :test colors) nil)
                               (error () t)))
                (eq current *background*)
                (equal "#030201" (getf (theme-colors :test) :red)))))
  (apply 'define-theme :test-child :red "#ff5544" (theme-colors :test-other))
  (use-theme :test-child)
  (check "a theme can be another one with one color changed"
         (and (equal '(255 85 68) (aref *palette* 1)) (equal '(16 30 24) *background*)))
  (setf (terminal-selection *terminal*) '((1 2) (0 5)))
  (check "cells know if they're selected"
         (and (not (cell-selected-p 4 0)) (cell-selected-p 5 0) (cell-selected-p 0 1)
              (cell-selected-p 2 1) (not (cell-selected-p 3 1))))
  (setf (terminal-selection *terminal*) nil
        *themes* (remove-if (lambda (theme)
                              (member (first theme) '(:test :test-other :test-child)))
                            *themes*))
  (use-theme :xterm)
  (update-colors))

;;; Several terminals

(let ((first *terminal*)
      (second (open-terminal :columns 40 :lines 10)))
  (send-string (format nil "echo sec''ond~%"))
  (check "a second terminal has its own shell and screen"
         (and (run-shells-until (lambda () (on-screen-p "second")))
              (let ((*terminal* first)) (update-screen) (not (on-screen-p "second")))))
  (send-string (format nil "exit~%"))
  (check "when its shell exits, the first is current again"
         (and (run-shells-until (lambda () (not (member second *terminals*))))
              (eq *terminal* first) (not *quit*)))
  (send-string (format nil "exit~%"))
  (check "when the last one exits, Seance quits" (run-shells-until (lambda () *quit*))))

;;; Buffers, panes and tabs, in a window of 1000 by 624 points with cells of 10 by 20

(setf *quit* nil *cell-width* 10 *cell-height* 20)
(advise 'window-width 'test (lambda (original) (declare (ignore original)) 1000))
(advise 'window-height 'test (lambda (original) (declare (ignore original)) 624))
(advise 'show-mouse-cursor 'test (lambda (original divider) (declare (ignore original divider))))

(flet ((places () (mapcar (lambda (pane) (list (area-x pane) (area-y pane)
                                               (area-width pane) (area-height pane)))
                          (tab-panes)))
       (type-and-submit (text) (minibuffer-insert text) (minibuffer-submit))
       (run (command) (call-command command) (fit-to-window)))
  (let ((first (open-terminal)) second third)
    (show-current-terminal)
    (fit-to-window)
    (check "the first terminal gets a tab with one pane, as big as the window"
           (and (eq first (pane-terminal *pane*)) (equal '((0 0 1000 600)) (places))
                (= 98 (terminal-columns first)) (= 29 (terminal-lines first))))
    (run 'split-right)
    (setf second *terminal*)
    (check "splitting starts a shell in the new pane and goes there"
           (and (not (eq first second)) (eq second (pane-terminal *pane*))
                (equal '((0 0 500 600) (501 0 499 600)) (places))
                (= 48 (terminal-columns first) (terminal-columns second))))
    (check "buffers get different names"
           (equal '("sh" "sh<2>") (mapcar #'terminal-name *terminals*)))
    (run 'split-down)
    (setf third *terminal*)
    (check "splits nest"
           (equal '((0 0 500 600) (501 0 499 300) (501 301 499 299)) (places)))
    (check "panes are found by direction"
           (and (progn (run 'pane-up) (eq second *terminal*))
                (progn (run 'pane-left) (eq first *terminal*))
                (progn (run 'pane-left) (eq first *terminal*))
                (progn (run 'next-pane) (eq second *terminal*))))
    (let ((window-text (progn (send-string (format nil "stty size~%"))
                              (run-shells-until (lambda () (on-screen-p "14 48"))))))
      (check "the shell in a pane knows the pane's size" window-text))

    (handle-mouse 500 100 '(:left) 0)
    (handle-mouse 300 100 '(:left) 0)
    (handle-mouse 300 100 '() 0)
    (fit-to-window)
    (check "dragging the line between panes resizes them"
           (equal '((0 0 300 600) (301 0 699 300) (301 301 699 299)) (places)))
    (handle-mouse 340 400 '(:left) 0)
    (check "a click selects a pane" (eq third *terminal*))
    (handle-mouse 390 420 '(:left) 0)
    (handle-mouse 100 420 '(:left) 0)
    (handle-mouse 100 420 '() 0)
    (check "a drag selects cells of the pane it began in, even outside it"
           (equal '((4 3) (5 0)) (terminal-selection third)))
    (check "and doesn't leave that pane" (eq third *terminal*))
    (run 'balance-panes)
    (check "balance-panes evens them out" (equal '(0 0 500 600) (first (places))))

    (run 'close-pane)
    (check "closing a pane keeps its shell"
           (and (member third *terminals*) (eq second *terminal*) (= 2 (length (tab-panes)))))
    (run 'switch-buffer)
    (check "switch-buffer offers the last one used first"
           (eq third (first (current-candidates))))
    (minibuffer-submit)
    (check "and shows it in this pane, leaving the other running"
           (and (eq third (pane-terminal *pane*)) (member second *terminals*)))
    (run 'next-buffer)
    (check "next-buffer skips what's in the other panes" (eq second *terminal*))
    (run 'rename-buffer)
    (type-and-submit "logs")
    (check "a renamed buffer is found by name"
           (and (eq second (buffer-named "logs")) (string= "logs" (terminal-label second))))
    (run 'rename-buffer)
    (type-and-submit "")
    (check "an empty name undoes a rename"
           (and (string= "sh<2>" (terminal-name second)) (null (buffer-named "logs"))
                (string= "sh<2>" (terminal-label second))))
    (run 'rename-buffer)
    (type-and-submit "")
    (check "and leaves a buffer that wasn't renamed alone"
           (string= "sh<2>" (terminal-name second)))
    (run 'switch-buffer)
    (type-and-submit "sh<3>")
    (check "typing part of a name switches to it" (eq third *terminal*))
    (setf *terminal* second)
    (show-current-terminal)
    (check "setting *terminal* shows it in the pane" (eq second (pane-terminal *pane*)))

    (show-terminal first)
    (fit-to-window)
    (check "one buffer can be in two panes, sized to fit both"
           (and (= 2 (count first (tab-panes) :key #'pane-terminal))
                (= 48 (terminal-columns first))))
    (show-terminal second)

    (run 'new-tab)
    (let ((fourth *terminal*))
      (check "a new tab has a shell of its own, below the tab bar"
             (and (= 2 (length *tabs*)) (equal '((0 24 1000 576)) (places))
                  (not (member fourth (list first second third)))))
      (press "M-SPC TAB 1")
      (check "the leader key, Tab and 1 goes to the first tab, and its pane" (eq second *terminal*))
      (handle-mouse 300 10 '(:left) 0)
      (handle-mouse 300 10 '() 0)
      (check "a click on the bar goes to a tab" (eq fourth *terminal*))
      (run 'previous-tab)
      (check "previous-tab goes around" (eq second *terminal*))
      (run 'next-tab)
      (send-string (format nil "sleep 60~%"))
      (check "a running program is noticed"
             (run-shells-until (lambda () (shell-busy-p (terminal-shell fourth)))))
      (check "a buffer's program and folder are listed"
             (and (string= "sleep" (shell-program (terminal-shell fourth)))
                  (search "/tmp" (shell-folder (terminal-shell fourth)))
                  (equal (list fourth) (matching-buffers "sleep tmp"))))
      (run 'kill-buffer)
      (type-and-submit "n")
      (check "kill-buffer asks before ending it" (member fourth *terminals*))
      (send-bytes #(3))
      (run-shells-until (lambda () (not (shell-busy-p (terminal-shell fourth)))))
      (send-string (format nil "exit~%"))
      (check "when its shell exits, the tab closes and the one before it is shown"
             (and (run-shells-until (lambda () (null (rest *tabs*))))
                  (eq second *terminal*) (eq *pane* (tab-pane *tab*)))))

    (run 'split-down)
    (let ((fifth *terminal*) (pane *pane*))
      (handle-key "M-h" :modifiers '(:meta))
      (handle-key "?" :text "?")
      (check "help can be opened from a pane"
             (and *help* (= 29 (help-rows)) (search "help-top" (help-page-text *help*))))
      (handle-mouse 10 10 '(:left) 0)
      (handle-mouse 10 10 '() -1)
      (check "the mouse scrolls help, and can't click what's under it"
             (and (eq pane *pane*) (plusp (help-page-scroll *help*))))
      (press #+darwin "s-w" #-darwin "C-W")
      (check "Cmd-W closes help, not the shell under it"
             (and (null *help*) (null *minibuffer*) (member fifth *terminals*)))
      (handle-key "M-h" :modifiers '(:meta))
      (handle-key "?" :text "?")
      (press "M-SPC w W")
      (check "a pane key closes help and goes to the pane"
             (and (null *help*) (not (eq pane *pane*))))
      (close-terminal fifth))
    (run 'only-pane)
    (check "only-pane closes the others and keeps their shells"
           (and (equal (list *pane*) (tab-panes)) (= 3 (length *terminals*))))
    (run 'kill-buffer)
    (check "killing the buffer in the last pane shows another"
           (and (not (member second *terminals*)) (member *terminal* (list first third))
                (eq *terminal* (pane-terminal *pane*))))
    (let ((text (open-terminal :shell nil :name "notes")))
      (show-current-terminal)
      (fit-to-window)
      (feed-terminal (sb-ext:string-to-octets "only text"))
      (send-string "ignored")
      (serve-shells)
      (update-screen)
      (check "a buffer can hold text without a shell"
             (and (eq text (buffer-named "notes")) (string= "only text" (row-text 0))))
      (close-terminal text))
    (let ((*smallest-pane* '(60 3)))
      (run 'split-right)
      (check "a pane that's too small isn't split"
             (and (null (rest (tab-panes))) (search "too small" (first *messages*)))))
    (mapc #'close-terminal *terminals*)
    (serve-shells)
    (check "closing the last buffer leaves no tabs, and quits"
           (and (null *tabs*) (null *pane*) (null *terminal*) *quit*))))
(dolist (name '(window-width window-height show-mouse-cursor)) (unadvise name 'test))

;;; Several windows. These aren't on the desktop, so they only have their variables.

(defvar *test-count* 0)
(define-window-variable *test-variable* (incf *test-count*) "Different in each window.")

(advise 'window-width 'test (lambda (original) (declare (ignore original)) 1000))
(advise 'window-height 'test (lambda (original) (declare (ignore original))
                               (if (eq *window* (first *windows*)) 624 424)))
(setf *quit* nil)

(let ((one (make-instance 'window :id 1)) (two (make-instance 'window :id 2)))
  (flet ((open-test-window (window &optional terminal)
           (setf *windows* (append *windows* (list window)))
           (select-window window)
           (setf *cell-width* 10 *cell-height* 20)
           (if terminal (setf *terminal* terminal) (open-terminal))
           (show-current-terminal)
           (fit-to-window)
           *terminal*)
         (settle () (do-frame-loop-work) (serve-shells) (do-frame-loop-work)))
    (message "Before the first window")
    (let* ((a (open-test-window one))
           (value *test-variable*)
           (b (open-test-window two)))
      (check "each window has its own tabs, pane, terminal and variables"
             (and (eq b *terminal*) (equal (list *tab*) *tabs*) (/= value *test-variable*)
                  (eq a (window-value one '*terminal*))
                  (with-window one (and (eq a *terminal*) (eql value *test-variable*)
                                        (eq a (pane-terminal *pane*))))
                  (eq two *window*)))
      (check "windows share their buffers" (equal (list a b) *terminals*))
      (check "a message shows only in the window it's for"
             (progn (message "In two")
                    (and (string= "In two" (current-message))
                         (with-window one
                           (string= "Before the first window" (current-message))))))
      (call-command 'switch-buffer)
      (check "a prompt opens in one window"
             (and *minibuffer* (with-window one (null *minibuffer*))))
      (handle-key "ESC")
      (cffi:with-foreign-object (event :uint8 128)
        (flet ((send (type window)
                 (dotimes (i 128) (setf (cffi:mem-aref event :uint8 i) 0))
                 (setf (cffi:mem-ref event :uint32 0) type
                       (cffi:mem-ref event :uint32 16) window)
                 (handle-event event)))
          (send sdl:+mouse-motion+ 1)
          (check "moving the mouse over a window doesn't make it the current one"
                 (eq two *window*))
          (send sdl:+window-focus-gained+ 1)
          (check "a window that gets the keyboard does" (and (eq one *window*)
                                                             (window-focused one)))
          (send sdl:+window-focus-gained+ 99)
          (check "events of a window that's gone are ignored" (eq one *window*))
          (send sdl:+window-focus-gained+ 2)))
      (show-terminal a)
      (fit-to-window)
      (check "a buffer in two windows fits both"
             (and (= 98 (terminal-columns a)) (= 19 (terminal-lines a)) (terminal-shown-p a)))
      (check "closing a window leaves a shell that another one shows"
             (progn (call-command 'close-window)
                    (settle)
                    (and (eq one *window*) (equal (list one) *windows*) (terminal-shell a)
                         (terminal-shell b)))))
    (let* ((two (make-instance 'window :id 3))
           (c (open-test-window two)))
      (feed-terminal (sb-ext:string-to-octets "remember"))
      (update-screen)
      (call-command 'close-window)
      (settle)
      (check "closing a window ends its shells and keeps their text"
             (and (null (terminal-shell c)) (terminal-ended c) (member c *terminals*)
                  (let ((*terminal* c)) (on-screen-p "remember")) (not *quit*)))
      (check "an ended buffer is listed after the running ones"
             (let ((listed (matching-buffers "")))
               (and (eq c (nth (- (length listed) 2) listed))
                    (search "ended" (buffer-line c))))))
    (let ((*close-window-ends-shells* nil)
          (d (open-test-window (make-instance 'window :id 4))))
      (call-command 'close-window)
      (settle)
      (check "a setting keeps the shells running" (terminal-shell d)))
    (let ((e (open-test-window (make-instance 'window :id 5))))
      (send-string (format nil "sleep 60~%"))
      (run-shells-until (lambda () (shell-busy-p (terminal-shell e))))
      (call-command 'close-window)
      (check "closing a window asks first if a program is running"
             (and *minibuffer* (search "1 shell here is" (minibuffer-prompt *minibuffer*))
                  (terminal-shell e)))
      (minibuffer-insert "y")
      (minibuffer-submit)
      (settle)
      (check "and ends it if you say yes"
             (and (null (terminal-shell e)) (equal (list one) *windows*))))
    (let ((f (open-test-window (make-instance 'window :id 6))))
      (close-terminal f)
      (settle)
      (check "a window closes when its last shell exits" (equal (list one) *windows*)))
    (let ((raised '()))
      (advise 'focus-window 'test (lambda (original window)
                                    (push window raised)
                                    (funcall original window)))
      (loop for focused in '(nil t)
            for id from 7
            do (let ((window (make-instance 'window :id id)))
                 (open-test-window window)
                 (setf (window-focused window) focused)
                 (call-command 'close-window)
                 (settle)
                 (check (format nil "closing a window ~:[without~;with~] the keyboard ~
                                     ~:*~:[leaves it alone~;passes it on~]" focused)
                        (equal raised (when focused (list one))))))
      (unadvise 'focus-window 'test))
    (let* ((*ended-buffers* 1) (running (running-terminals)) (last (open-terminal)))
      (end-terminal last)
      (check "only so many ended buffers are kept, the last to end"
             (equal (list last) (remove-if-not #'terminal-ended *terminals*)))
      (check "and every running one"
             (equal running (running-terminals))))
    (setf *terminal* (first (running-terminals)))
    (show-current-terminal)
    (let ((*quit-with-last-window* nil))
      (call-command 'close-window)
      (settle)
      (check "Seance can stay open without a window"
             (and (null *windows*) (null *window*) (null *terminal*) (not *quit*)))
      (open-test-window one))
    (mapc #'close-terminal (running-terminals))
    (settle)
    (check "when only ended buffers are left, Seance quits" *quit*)
    (select-window nil)
    (setf *windows* '())
    (mapc #'close-terminal *terminals*)))
(dolist (name '(window-width window-height)) (unadvise name 'test))

;;; Fonts

(flet ((face (family style weight &rest more)
         (apply 'make-font-face :family family :style style :weight weight
                                :file (format nil "/~A.ttc" family) more)))
  (let* ((*installed-fonts* (list (face "Plain" "Regular" 400)
                                  (face "Test Mono" "Bold Italic" 700 :italic t :fixed-width t)
                                  (face "Test Mono" "Italic" 400 :italic t :fixed-width t)
                                  (face "Test Mono" "Light" 300 :fixed-width t)
                                  (face "Test Mono" "Condensed" 400 :width -1/4 :fixed-width t)
                                  (face "Test Mono" "Medium" 450 :fixed-width t)
                                  (face "Test Mono" "Semi" 600 :fixed-width t)
                                  (face "Test Mono" "Bold" 700 :fixed-width t)))
         (fonts *installed-fonts*)
         (*font* "test mono") (*bold-font* nil) (*italic-font* nil)
         (*fallback-fonts* '("Plain"))
         (*font-weight* nil) (*bold-weight* nil) (*italic-weight* nil) (*faces* nil))
    (flet ((styles ()
             (open-fonts)
             (map 'list (lambda (faces) (font-face-style (first faces))) *faces*)))
      ;; None of these are real files.
      (advise 'opened 'test (lambda (original face) (declare (ignore original)) face))
      (advise 'read-installed-fonts 'test
              (lambda (original) (declare (ignore original)) fonts))
      (unwind-protect
           (progn
             (check "a family means its most regular style, in any case, and has the others"
                    (equal '("Medium" "Bold" "Italic" "Bold Italic") (styles)))
             (check "characters the font lacks come from the fallbacks"
                    (equal "Plain" (font-face-family (second (aref *faces* 3)))))
             (let ((*font-weight* :light) (*bold-weight* 600) (*italic-weight* :bold))
               (check "each has its own weight, or the closest there is"
                      (equal '("Light" "Semi" "Bold Italic" "Bold Italic") (styles))))
             (let ((*font* "Test Mono Light"))
               (check "a style can follow the family"
                      (equal '("Light" "Bold" "Italic" "Bold Italic") (styles))))
             (let ((*installed-fonts*
                     (list* (face "Long Name Mono" "Regular" 400 :full-name "LN Mono")
                            (face "Long Name Mono" "Bold" 700 :full-name "LN Mono Bold")
                            (face "Long Name Mono" "Light" 300 :full-name "LN Mono Light")
                            fonts)))
               (let ((*font* "ln mono"))
                 (check "a font's full name will do for its family"
                        (equal '("Regular" "Bold") (subseq (styles) 0 2))))
               (let ((*font* "LN Mono Light"))
                 (check "or for one style" (equal '("Light" "Bold") (subseq (styles) 0 2))))
               (check "a style can follow the short name, the regular one too"
                      (loop for style in '("Regular" "Bold" "Light")
                            always (multiple-value-bind (face styled)
                                       (installed-face (format nil "ln mono ~A" style))
                                     (and styled (equal style (font-face-style face))))))
               (check "but not one it doesn't have" (null (installed-face "LN Mono Heavy")))
               (let ((*bold-font* "LN Mono"))
                 (check "and without a style, bold is still bold"
                        (equal "Bold" (second (styles))))))
             (let ((*font* "Plain"))
               (check "a family without bold or italic uses what it has"
                      (equal '("Regular" "Regular" "Regular" "Regular") (styles))))
             (let ((*font* "Plain") (*bold-font* "Test Mono") (*italic-font* "Test Mono"))
               (check "bold and italic can come from another family"
                      (equal '("Regular" "Bold" "Italic" "Bold Italic") (styles))))
             (let ((*bold-font* "Test Mono Semi"))
               (check "and name a style" (equal "Semi" (second (styles)))))
             (let ((*font* "Test") (*bold-weight* :heavyish))
               (advise 'default-font 'test
                       (lambda (original) (declare (ignore original)) "Plain"))
               (unwind-protect
                    (check "a font or weight that isn't there is reported, not signaled"
                           (equal "Regular" (first (styles))))
                 (unadvise 'default-font 'test))))
        (unadvise 'opened 'test)
        (unadvise 'read-installed-fonts 'test)))
    (check "families with a fixed width are listed first"
           (equal '("Test Mono" "Plain") (mapcar #'first (font-families))))))

(check "the systems' own weights become ours"
       (equal '(100 400 500 680 700 900)
              (mapcar (lambda (weight)
                        (convert-weight weight '(0 40 50 80 100 180 200 205 210)))
                      '(0 80 100 196 200 215))))
(flet ((weights (file &rest weights)
         (mapcar #'font-face-weight
                 (convert-core-text-weights
                  (loop for weight in weights
                        collect (make-font-face :family "F" :file file :weight weight))))))
  (check "macOS's weights for Apple's fonts and for others become ours"
         (and (equal '(200 300 400 500 700 900)
                     (weights "/Users/me/F.otf" -0.4d0 -0.23d0 0d0 0.2d0 0.4d0 0.8d0))
              (equal '(300 400) (weights "/System/F.ttc" -0.4d0 0d0))
              (equal '(300 500) (weights "/Library/Fonts/F.otf" -0.4d0 0.23d0)))))
(check "font files are told from families"
       (and (every #'font-file-p '("/a/b" "~/x.ttf" "x.OTF" #p"x"))
            (notany #'font-file-p '("Menlo" "Fira Code" "M+ 1.0"))))
(check "a missing font is an error that says how to find one"
       (handler-case (progn (named-face "No such font") nil)
         (error (condition) (search "search-fonts" (princ-to-string condition)))))
(check "the system says which fonts there are"
       (every (lambda (face)
                (and (font-face-family face) (full-font-file (font-face-file face))))
              (or (installed-fonts :again t) '(nil))))

;;; The files

(check "restore-functions loads every file, and undoes changes"
       (progn (setf (fdefinition 'mix) (lambda (&rest arguments) arguments))
              (restore-functions)
              (equal '(5 5 5) (mix '(0 0 0) '(10 10 10) 1/2))))
(check "init.lisp loads"
       (progn (load-quietly (merge-pathnames "init.lisp" *seance-directory*)) t))

;;; Plugins, in a configuration folder of their own

(let* ((folder (merge-pathnames (format nil "seance-test-~D/" (sb-posix:getpid))
                                (uiop:temporary-directory)))
       (*init-file* (merge-pathnames "init.lisp" folder))
       (*plugins* '()))
  (flet ((put (name text)
           (let ((file (merge-pathnames name folder)))
             (ensure-directories-exist file)
             (with-open-file (out file :direction :output :if-exists :supersede)
               (format out "(in-package :seance)~%~A~%" text))))
         (value (name) (funcall (find-symbol name :seance))))
    (advise 'config-directory 'test (lambda (original) (declare (ignore original)) folder))
    (unwind-protect
         (progn
           (put "plugins/test-one.lisp" "(defun test-one () \"From a plugin.\" 1)
                                         (defvar *test-one-setting* 5 \"Its setting.\")")
           (check "a plugin can be one file"
                  (and (eq :test-one (use-plugin :test-one)) (eql 1 (value "TEST-ONE"))))
           (check "help picks up what a plugin defines, and its file"
                  (let ((names (matching-help "test-one")))
                    (and (= 2 (length names))
                         (every (lambda (name)
                                  (search "plugins/test-one.lisp" (help-text name)))
                                names))))
           (put "plugins/test-many/test-many.asd"
                "(asdf:defsystem \"test-many\" :serial t
                   :components ((:file \"first\") (:file \"second\")))")
           (put "plugins/test-many/first.lisp" "(defmacro test-many-value () 1)")
           (put "plugins/test-many/second.lisp" "(defun test-many () (test-many-value))")
           (check "a plugin can be several files"
                  (and (use-plugin :test-many) (eql 1 (value "TEST-MANY"))))
           (put "plugins/test-many/first.lisp" "(defmacro test-many-value () 2)")
           (check "reload-plugin picks up an edit, also in files that use it"
                  (progn (reload-plugin)
                         (minibuffer-insert "many")
                         (minibuffer-submit)
                         (and (eql 2 (value "TEST-MANY"))
                              (string= "Loaded test-many" (first *messages*)))))
           (put "plugins/test-broken.lisp" "(error \"oh no\")")
           (check "a broken plugin is reported, not signaled"
                  (and (null (use-plugin :test-broken))
                       (string= "Plugin test-broken: oh no" (first *messages*))))
           (check "a missing plugin is too"
                  (and (null (use-plugin :test-missing))
                       (search "Plugin test-missing: " (first *messages*))))
           (put "init.lisp" "(use-plugin :test-broken) (defun test-rest () :loaded)")
           (check "init.lisp carries on after a broken plugin, and the error stays in view"
                  (progn (reload-init)
                         (and (eq :loaded (value "TEST-REST"))
                              (search "oh no" (first *messages*)))))
           (put "init.lisp" "(use-plugin :test-one)")
           (check "reload-init says so when all is well"
                  (progn (reload-init) (string= "Loaded init.lisp" (first *messages*)))))
      (unadvise 'config-directory 'test)
      (uiop:delete-directory-tree folder :validate t :if-does-not-exist :ignore))))

;;; Opening files in an editor. These editors are stand-ins, so no window opens.

(let* ((folder (uiop:ensure-directory-pathname
                (format nil "~Aseance-editor-~D" (uiop:temporary-directory) (sb-posix:getpid))))
       (log (namestring (merge-pathnames "log" folder)))
       (client (namestring (merge-pathnames "emacsclient" folder)))
       (*fallback-editor* '("/usr/bin/false")))
  (flet ((fake-emacs (window)
           ;; Answers the question about windows, and writes down anything else.
           (with-open-file (out client :direction :output :if-exists :supersede)
             (format out "#!/bin/sh~%case \"$*\" in '-s x -e '*) echo ~A;; " window)
             (format out "*) echo \"$@\" >'~A';; esac~%" log))
           (sb-posix:chmod client #o755)
           (list client "-s" "x" "-n"))
         (logged () (string-trim '(#\Newline) (uiop:read-file-string log))))
    (unwind-protect
         (progn
           (ensure-directories-exist folder)
           (let ((*editor* (fake-emacs "nil")))
             (check "a file opens in a new window when Emacs has none"
                    (and (string= "Opened /x.lisp" (open-in-editor "/x.lisp" 7))
                         (string= "-c -s x -n +7 /x.lisp" (logged)))))
           (let ((*editor* (fake-emacs "t")))
             (check "and in the window it has otherwise"
                    (and (string= "Opened /x.lisp" (open-in-editor "/x.lisp" 7))
                         (string= "-s x -n +7 /x.lisp" (logged)))))
           (let ((*editor* (append (fake-emacs "nil") '("+{line}:1" "{file}"))))
             (check "a command that places the file itself also gets a window"
                    (and (open-in-editor "/x.lisp" 7)
                         (string= "-c -s x -n +7:1 /x.lisp" (logged)))))
           (let ((*editor* '("/usr/local/bin/code" "-g" "{file}:{line}")))
             (check "the file and line go where the command wants them"
                    (equal '("/usr/local/bin/code" "-g" "/a {line}.lisp:7")
                           (editor-command "/a {line}.lisp" 7))))
           (let ((*editor* '("/bin/sh" "-c" "echo no server >&2; exit 1")))
             (check "it says why a file didn't open"
                    (string= "Couldn't open /x.lisp: no server" (open-in-editor "/x.lisp" 1)))
             (let ((*fallback-editor* '("/usr/bin/true")))
               (check "and when it opened in the other editor"
                      (string= "Opened /x.lisp without sh: no server"
                               (open-in-editor "/x.lisp" 1)))))
           (let ((*editor* '("/no/such/editor")))
             (check "a missing editor is reported, not signaled"
                    (search "Couldn't open /x.lisp: " (open-in-editor "/x.lisp" 1))))
           (let ((old (merge-pathnames "old.lisp" folder))
                 (new (merge-pathnames "new.lisp" folder)))
             (with-open-file (out old :direction :output) (format out "a~%(defun b ()~%"))
             (with-open-file (out new :direction :output) (format out "a~%~%c~%(defun b ()~%"))
             (check "a definition is found in a file that changed since the build"
                    (and (= 4 (matching-line 2 old new)) (= 1 (matching-line 1 old new))))))
      (uiop:delete-directory-tree folder :validate t :if-does-not-exist :ignore))))

;;; Updating the app

(check "a release says which build it is"
       (equal '("0.1.0" "20261229.113541")
              (multiple-value-list (parse-release "0.1.0 20261229.113541"))))
(check "and what isn't one is refused"
       (notany (lambda (text) (ignore-errors (parse-release text)))
               '("" "0.1.0" "0.1.0 ../../else" "<html> not found")))
(let ((*build* "20261229.113541"))
  (check "only a later build is newer"
         (and (newer-build-p "20261229.113542") (newer-build-p "20270101.000000")
              (not (newer-build-p "20261229.113541")) (not (newer-build-p "20261228.235959")))))
(check "a tool that fails says why"
       (search "sh failed: no luck"
               (handler-case (run-tool "/bin/sh" "-c" "echo no luck >&2; exit 1")
                 (error (condition) (princ-to-string condition)))))
(check "a Seance that runs from source isn't updated"
       (search "from source" (progn (update-seance) (first *messages*))))

(let* ((folder (uiop:ensure-directory-pathname
                (format nil "/tmp/seance-update-test-~D" (sb-posix:getpid))))
       (app (merge-pathnames "Mine.app/" folder))
       (latest "0.2.0 20270101.000000")
       (*build* "20261229.113541") (*update* nil))
  (flet ((put (file text)
           (ensure-directories-exist file)
           (with-open-file (out file :direction :output) (write-string text out)))
         (which () (uiop:read-file-line (merge-pathnames "which" app))))
    (unwind-protect
         (progn
           (put (merge-pathnames "which" app) "old")
           (advise 'app-folder 'test (lambda (original) (declare (ignore original)) app))
           (advise 'download 'test
                   (lambda (original address &optional option file)
                     (declare (ignore original option))
                     (cond (file (put file address)) (t latest))))
           (advise 'unpack-update 'test
                   (lambda (original archive folder build)
                     (declare (ignore original build))
                     (put (merge-pathnames "Seance.app/which" folder)
                          (uiop:read-file-line archive))))
           (check "an update is downloaded, and this app is left alone until it quits"
                  (and (search "ready" (fetch-update)) (equal *update* "20270101.000000")
                       (equal "old" (which))))
           (check "asking again doesn't download it again"
                  (progn (put (merge-pathnames ".seance-update/mark" folder) "")
                         (and (search "ready" (fetch-update))
                              (probe-file (merge-pathnames ".seance-update/mark" folder)))))
           (finish-update)
           (check "then it takes the app's place, under the app's own name"
                  (search "/download/v0.2.0/Seance.zip" (which)))
           (check "and leaves nothing behind"
                  (and (null *update*)
                       (not (probe-file (merge-pathnames ".seance-update/" folder)))))
           (let ((*update* "20270101.000000"))
             (check "an update that went missing leaves the app where it was"
                    (progn (ensure-directories-exist
                            (merge-pathnames ".seance-update/" folder))
                           (null (ignore-errors (finish-update) t))
                           (which))))
           (let ((*build* "20270101.000000"))
             (check "the latest build says so" (search "You have the latest" (fetch-update)))))
      (unadvise 'app-folder 'test)
      (unadvise 'download 'test)
      (unadvise 'unpack-update 'test)
      (uiop:delete-directory-tree folder :validate t :if-does-not-exist :ignore))))

(setf *quit* nil)
(quit-on-signal)
(sb-posix:kill (sb-posix:getpid) sb-posix:sigterm)
(check "Seance quits when the system asks" (loop repeat 100 until *quit* do (sleep 0.01)
                                                 finally (return *quit*)))

(format t "~&~:[~D failed~;All passed~]~%" (zerop *failures*) *failures*)
(sb-ext:exit :code (if (zerop *failures*) 0 1) :abort t)
