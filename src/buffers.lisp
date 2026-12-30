;;;; buffers.lisp — naming, switching and ending buffers. A buffer is a terminal, with
;;;; its shell. It keeps running whether or not a pane shows it.

(in-package :seance)

(defun buffer-named (name)
  "The terminal called NAME, or NIL if there's none.

Capitals don't matter. A buffer has the name of its shell at first, and RENAME-BUFFER gives
it another. Show it with:
  (show-terminal (buffer-named \"logs\"))"
  (find name *terminals* :key #'terminal-name :test #'string-equal))

(defun short-folder (folder)
  "FOLDER, a string, with ~ in place of your home folder.

A folder that isn't in there comes back as it is."
  (let ((home (string-right-trim "/" (user-file ""))))
    (if (and (eql 0 (search home folder))
             (char= #\/ (char (concatenate 'string folder "/") (length home))))
        (concatenate 'string "~" (subseq folder (length home)))
        folder)))

(defun buffer-details (terminal)
  "What the shell of TERMINAL is running, in which folder, and the title that set, as one line.

It starts with \"ended\" if its shell was ended. SWITCH-BUFFER shows this and also searches in
it, so you can find a buffer by any of these."
  (let ((shell (terminal-shell terminal)))
    (format nil "~:[~;ended  ~]~@[~A  ~]~@[~A  ~]~A" (terminal-ended terminal)
            (when shell (shell-program shell))
            (when shell (short-folder (shell-folder shell)))
            (terminal-title terminal))))

(defun buffer-line (terminal)
  "How SWITCH-BUFFER lists TERMINAL, as a string.

It has the name, whether it's here or shown in another pane or window, and the
BUFFER-DETAILS."
  (format nil "~16A ~6A ~A" (terminal-name terminal)
          (cond ((eq terminal *terminal*) "here")
                ((terminal-shown-p terminal) "shown")
                (t ""))
          (buffer-details terminal)))

(defun matching-buffers (text)
  "The buffers that have every word of TEXT in their name, program, folder or title.

The one you used last is first. Those whose shell was ended are near the end, and the
current one is last. With \"\" it's all of them."
  (let ((words (split-words text)))
    (remove-if-not (lambda (terminal)
                     (contains-words-p words (format nil "~A ~A" (terminal-name terminal)
                                                     (buffer-details terminal))))
                   (append (remove-if #'terminal-ended (other-terminals))
                           (remove-if-not #'terminal-ended (other-terminals))
                           (list *terminal*)))))

(defcommand switch-buffer ()
  (:label "Switch buffer")
  "Choose which buffer this pane shows.

A buffer is a terminal with its shell. Type parts of its name, the program that's running, its
folder or its title. The one you used last is first, so Return alone goes back and forth
between two. Buffers whose shell has ended come near the end.

The buffer that was here keeps running. Choosing one that another pane also shows is fine: both
show it, at the size that fits in both.

From Lisp: (show-terminal (buffer-named \"logs\")). MATCHING-BUFFERS makes the list."
  (ask "Buffer: " 'show-terminal
       :candidates 'matching-buffers :describe 'buffer-line))

(defcommand new-buffer ()
  (:label "New buffer")
  "Start a new shell in this pane.

The buffer that was here keeps running, and SWITCH-BUFFER brings it back. To see both at once,
use SPLIT-RIGHT or NEW-TAB instead.

It runs *SHELL*. From Lisp, OPEN-TERMINAL makes a buffer with a name or a size of your choice,
or one without a shell, and SHOW-TERMINAL puts it in a pane."
  (show-terminal (open-terminal :columns (terminal-columns *terminal*)
                                :lines (terminal-lines *terminal*))))

(defun step-buffer (amount)
  "Show the buffer that's AMOUNT places further in this pane. Negative goes back.

The order is that of *TERMINALS*, and it goes around at the ends. It skips buffers in the
tab's other panes, and those whose shell was ended. If that leaves none, it says so.
NEXT-BUFFER and PREVIOUS-BUFFER call this."
  (let ((choices (remove-if (lambda (terminal)
                              (and (not (eq terminal *terminal*))
                                   (or (terminal-ended terminal)
                                       (find terminal (tab-panes) :key #'pane-terminal))))
                            *terminals*)))
    (if (rest choices)
        (show-terminal (step-through *terminal* choices amount))
        (message "There's no other buffer to show"))))

(defcommand next-buffer ()
  (:label "Next buffer")
  "Show the next buffer in this pane.

It goes through *TERMINALS* in the order they were opened, and starts again after the last one.
It skips buffers that the tab's other panes show, and those whose shell has ended. If that
leaves none, it says so. STEP-BUFFER goes any number of places."
  (step-buffer 1))

(defcommand previous-buffer ()
  (:label "Previous buffer")
  "Show the previous buffer in this pane.

It goes back through *TERMINALS*, in the order they were opened, and on to the last one after
the first. It skips buffers that the tab's other panes show, and those whose shell has ended.
To go back to the one you used last, SWITCH-BUFFER and Return is quicker."
  (step-buffer -1))

(defcommand kill-buffer ()
  (:label "End this shell")
  "End this shell and close its pane.

If it's still running a program, it asks first, and only \"y\" or \"yes\" goes ahead. Every
pane that shows the buffer closes, in all windows, and a window without panes closes too. The
last pane of the last window shows another buffer instead. When no shell is left, Seance
quits, unless *QUIT-WITH-LAST-WINDOW* is NIL.

CLOSE-TERMINAL does the work. It hangs up the shell, takes the buffer out of *TERMINALS* and
calls *CLOSE-HOOK* with it. From Lisp, (close-terminal terminal) ends any buffer without
asking. To close a pane and keep its shell, use CLOSE-PANE."
  (let ((terminal *terminal*))
    (if (and (terminal-shell terminal) (shell-busy-p (terminal-shell terminal)))
        (ask (format nil "~A is still running something. End it? (y or n) "
                     (terminal-label terminal))
             (lambda (answer)
               (when (member answer '("y" "yes") :test #'string-equal)
                 (close-terminal terminal))))
        (close-terminal terminal))))

(defcommand rename-buffer ()
  (:label "Rename buffer")
  "Give this buffer a name.

The name shows in the bottom bar and in the tab, in place of the title that programs set, and
finds the buffer in SWITCH-BUFFER and BUFFER-NAMED. No two buffers can have the same one, not
even with other capitals. An empty name goes back to the one it had at first.

From Lisp, set TERMINAL-NAME, and TERMINAL-RENAMED to T so that it shows instead of the title."
  (let ((terminal *terminal*))
    (ask (format nil "Name for ~A: " (terminal-name terminal))
         (lambda (name)
           (cond ((string= name "")
                  (setf (terminal-name terminal)
                        (unique-terminal-name (terminal-first-name terminal) terminal)
                        (terminal-renamed terminal) nil))
                 ((not (member (buffer-named name) (list nil terminal)))
                  (error "There's already a buffer called ~A" name))
                 (t (setf (terminal-name terminal) name
                          (terminal-renamed terminal) t)))))))
