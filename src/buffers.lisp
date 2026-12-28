;;;; buffers.lisp — naming, switching and ending buffers. A buffer is a terminal, with
;;;; its shell. It keeps running whether or not a pane shows it.

(in-package :seance)

(defun buffer-named (name)
  "The terminal called NAME, or NIL: (show-terminal (buffer-named \"logs\"))"
  (find name *terminals* :key #'terminal-name :test #'string-equal))

(defun short-folder (folder)
  "FOLDER with ~ for your home folder."
  (let ((home (string-right-trim "/" (user-file ""))))
    (if (and (eql 0 (search home folder))
             (char= #\/ (char (concatenate 'string folder "/") (length home))))
        (concatenate 'string "~" (subseq folder (length home)))
        folder)))

(defun buffer-details (terminal)
  "What a buffer's shell is running, and where, and the title that set."
  (let ((shell (terminal-shell terminal)))
    (format nil "~:[~;ended  ~]~@[~A  ~]~@[~A  ~]~A" (terminal-ended terminal)
            (when shell (shell-program shell))
            (when shell (short-folder (shell-folder shell)))
            (terminal-title terminal))))

(defun buffer-line (terminal)
  "How a buffer is listed when you switch."
  (format nil "~16A ~6A ~A" (terminal-name terminal)
          (cond ((eq terminal *terminal*) "here")
                ((terminal-shown-p terminal) "shown")
                (t ""))
          (buffer-details terminal)))

(defun matching-buffers (text)
  "Buffers with every word of TEXT in their name, program, folder or title. The last
one you used is first. Those whose shell ended are near the end, and the current one is last."
  (let ((words (split-words text)))
    (remove-if-not (lambda (terminal)
                     (contains-words-p words (format nil "~A ~A" (terminal-name terminal)
                                                     (buffer-details terminal))))
                   (append (remove-if #'terminal-ended (other-terminals))
                           (remove-if-not #'terminal-ended (other-terminals))
                           (list *terminal*)))))

(defcommand switch-buffer ()
  "Choose which buffer this pane shows."
  (ask "Buffer: " 'show-terminal
       :candidates 'matching-buffers :describe 'buffer-line))

(defcommand new-buffer ()
  "Start a new shell in this pane. The one that was here keeps running."
  (show-terminal (open-terminal :columns (terminal-columns *terminal*)
                                :lines (terminal-lines *terminal*))))

(defun step-buffer (amount)
  "Show the buffer AMOUNT places further, skipping those in the tab's other panes and those
whose shell ended."
  (let ((choices (remove-if (lambda (terminal)
                              (and (not (eq terminal *terminal*))
                                   (or (terminal-ended terminal)
                                       (find terminal (tab-panes) :key #'pane-terminal))))
                            *terminals*)))
    (if (rest choices)
        (show-terminal (step-through *terminal* choices amount))
        (message "There's no other buffer to show"))))

(defcommand next-buffer ()
  "Show the next buffer in this pane."
  (step-buffer 1))

(defcommand previous-buffer ()
  "Show the previous buffer in this pane."
  (step-buffer -1))

(defcommand kill-buffer ()
  "End this shell and close its pane. Asks first if a program is running in it."
  (let ((terminal *terminal*))
    (if (and (terminal-shell terminal) (shell-busy-p (terminal-shell terminal)))
        (ask (format nil "~A is still running something. End it? (y or n) "
                     (terminal-label terminal))
             (lambda (answer)
               (when (member answer '("y" "yes") :test #'string-equal)
                 (close-terminal terminal))))
        (close-terminal terminal))))

(defcommand rename-buffer ()
  "Give this buffer a name. An empty one undoes that."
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
