;;;; pty.lisp — start a shell on a pseudoterminal and move bytes to and from it.
;;;; It knows nothing about screens or windows.

(in-package :seance)

(defvar *shell* nil
  "The program to run. It's started as a login shell.")

(defvar *shell-directory* nil
  "The folder the shell starts in.")

(defvar *shell-environment*
  '(("TERM" . "xterm-256color") ("COLORTERM" . "truecolor") ("TERM_PROGRAM" . "Seance"))
  "Environment variables to set for the shell, on top of the ones we inherited.")

(defclass shell ()
  ((fd :initarg :fd :accessor shell-fd
       :documentation "Our end of the pseudoterminal, or NIL once it's closed.")
   (pid :initarg :pid :accessor shell-pid)
   (unsent :initform '() :accessor shell-unsent
           :documentation "Byte vectors waiting to be written, oldest first."))
  (:documentation "A running program and our connection to it."))

(defun find-shell ()
  (setf *shell* (or (sb-posix:getenv "SHELL") "/bin/zsh")
        *shell-directory* (user-file ""))
  ;; Apps opened from Finder have no locale, and shells then mangle accents.
  (unless (or (sb-posix:getenv "LANG") (sb-posix:getenv "LC_ALL"))
    (push '("LANG" . "en_US.UTF-8") *shell-environment*)))

(defun shell-environment ()
  (append (loop for (name . value) in *shell-environment*
                collect (format nil "~A=~A" name value))
          (remove-if (lambda (entry)
                       (let ((name (subseq entry 0 (position #\= entry))))
                         (or (assoc name *shell-environment* :test #'string=)
                             ;; These describe the terminal we were started from.
                             (member name '("TERM_PROGRAM_VERSION" "TERM_SESSION_ID" "TERMINFO"
                                            "COLUMNS" "LINES" "SBCL_HOME")
                                     :test #'string=)
                             (eql 0 (search "GHOSTTY_" name)))))
                     (sb-ext:posix-environ))))

(defun foreign-string-array (strings)
  "A malloced, NULL-terminated char*[]."
  (let ((array (cffi:foreign-alloc :pointer :count (1+ (length strings)))))
    (loop for string in strings
          for i from 0
          do (setf (cffi:mem-aref array :pointer i) (cffi:foreign-string-alloc string)))
    (setf (cffi:mem-aref array :pointer (length strings)) (cffi:null-pointer))
    array))

(defun free-foreign-string-array (array)
  (loop for i from 0
        for string = (cffi:mem-aref array :pointer i)
        until (cffi:null-pointer-p string)
        do (cffi:foreign-free string))
  (cffi:foreign-free array))

(defun set-winsize (winsize columns rows width height)
  (setf (cffi:mem-aref winsize :uint16 0) rows
        (cffi:mem-aref winsize :uint16 1) columns
        (cffi:mem-aref winsize :uint16 2) width
        (cffi:mem-aref winsize :uint16 3) height))

(defun start-shell (columns rows)
  "Run *SHELL* on a new pseudoterminal of COLUMNS by ROWS, and return the SHELL."
  (let* ((name (subseq *shell* (1+ (or (position #\/ *shell* :from-end t) -1))))
         (path (cffi:foreign-string-alloc *shell*))
         (directory (cffi:foreign-string-alloc *shell-directory*))
         ;; A leading dash is how a shell learns that it's a login shell.
         (argv (foreign-string-array (list (format nil "-~A" name))))
         (envp (foreign-string-array (shell-environment))))
    (cffi:with-foreign-objects ((master :int) (winsize :uint16 4) (signals :uint32 32))
      (dotimes (i 32) (setf (cffi:mem-aref signals :uint32 i) 0))
      (set-winsize winsize columns rows 0 0)
      (let ((pid (fork-and-exec master winsize signals path directory argv envp)))
        (cffi:foreign-free path)
        (cffi:foreign-free directory)
        (free-foreign-string-array argv)
        (free-foreign-string-array envp)
        (when (minusp pid) (error "Could not start ~A." *shell*))
        (let ((fd (cffi:mem-ref master :int)))
          (sb-posix:fcntl fd sb-posix:f-setfl
                          (logior sb-posix:o-nonblock
                                  (sb-posix:fcntl fd sb-posix:f-getfl)))
          ;; Close-on-exec, so programs started from Lisp don't hold it open.
          (sb-posix:fcntl fd sb-posix:f-setfd 1)
          (make-instance 'shell :fd fd :pid pid))))))

(defun fork-and-exec (master winsize signals path directory argv envp)
  "Between fork and exec the child may only make system calls: other threads,
and so the garbage collector, don't exist there. Every argument is ready C data."
  (declare (optimize speed (safety 0))
           (type sb-sys:system-area-pointer master winsize signals path directory argv envp))
  (sb-sys:without-gcing
    (let ((pid (cffi:foreign-funcall "forkpty" :pointer master :pointer (cffi:null-pointer)
                                     :pointer (cffi:null-pointer) :pointer winsize :int)))
      (declare (type (signed-byte 32) pid))
      (when (zerop pid)
        (cffi:foreign-funcall "sigprocmask" :int 3 :pointer signals
                              :pointer (cffi:null-pointer) :int)
        (loop for fd of-type (integer 0 1024) from 3 below 1024
              do (cffi:foreign-funcall "close" :int fd :int))
        (cffi:foreign-funcall "chdir" :pointer directory :int)
        (cffi:foreign-funcall "execve" :pointer path :pointer argv :pointer envp :int)
        (cffi:foreign-funcall "_exit" :int 127 :void))
      pid)))

(defun resize-shell (shell columns rows width height)
  "Tell the shell its new size. Programs like vim redraw when they hear it."
  (when (shell-fd shell)
    (cffi:with-foreign-object (winsize :uint16 4)
      (set-winsize winsize columns rows width height)
      (cffi:foreign-funcall-varargs "ioctl" (:int (shell-fd shell)
                                             :unsigned-long #x80087467) ; TIOCSWINSZ
                                    :pointer winsize :int))))

(defvar *read-buffer* (make-array 65536 :element-type '(unsigned-byte 8)))

(defun read-shell (shell)
  "Return a fresh vector of bytes from the shell, NIL if there are none right
now, or :EOF once it has exited."
  (cffi:with-pointer-to-vector-data (pointer *read-buffer*)
    (let ((count (cffi:foreign-funcall "read" :int (shell-fd shell) :pointer pointer
                                              :size (length *read-buffer*) :long)))
      (cond ((plusp count) (subseq *read-buffer* 0 count))
            ((zerop count) :eof)
            ((member (sb-alien:get-errno) (list sb-posix:eagain sb-posix:eintr)) nil)
            (t :eof)))))

(defun wait-for-output (shell milliseconds)
  "Wait until the shell has printed something. Return NIL if it doesn't in time."
  (cffi:with-foreign-object (pollfd :int32 2) ; int fd; short events, revents
    (setf (cffi:mem-aref pollfd :int32 0) (shell-fd shell)
          (cffi:mem-aref pollfd :int32 1) 1)  ; POLLIN
    (plusp (cffi:foreign-funcall "poll" :pointer pollfd :uint 1 :int milliseconds :int))))

;;; The frame loop waits for keys and for every shell at once. SDL only waits for keys, so
;;; a thread waits for the shells, and wakes the loop when one has something to read.

(defvar *watch-lock* (sb-thread:make-mutex :name "watched shells"))
(defvar *watched-shells* '() "The shells that thread is waiting for. Hold *WATCH-LOCK*.")
(defvar *watch-pipe* nil "Where to write a byte when *WATCHED-SHELLS* changed.")

(defun watch-shells (shells)
  "Call WAKE-FRAME-LOOP once, when one of SHELLS has printed something or exited. This
returns right away, and replaces what the last call asked for."
  (unless *watch-pipe* (start-watching))
  (sb-thread:with-mutex (*watch-lock*)
    (unless (equal shells *watched-shells*)
      (setf *watched-shells* (copy-list shells))
      (write-byte-to *watch-pipe*))))

(defun write-byte-to (fd)
  (cffi:with-foreign-object (byte :uint8)
    (setf (cffi:mem-ref byte :uint8) 0)
    (cffi:foreign-funcall "write" :int fd :pointer byte :size 1 :long)))

(defun start-watching ()
  (multiple-value-bind (changed pipe) (sb-posix:pipe)
    ;; Close-on-exec, as for the shells. Reading must not wait once it's empty.
    (dolist (fd (list changed pipe)) (sb-posix:fcntl fd sb-posix:f-setfd 1))
    (sb-posix:fcntl changed sb-posix:f-setfl sb-posix:o-nonblock)
    (setf *watch-pipe* pipe)
    (sb-thread:make-thread (lambda () (loop (watch-once changed))) :name "shell watcher")))

(defun watch-once (changed)
  "Wait for the watched shells, or for a byte from CHANGED that says there are others."
  (let* ((shells (sb-thread:with-mutex (*watch-lock*) *watched-shells*))
         (fds (remove nil (mapcar #'shell-fd shells))))
    (when (prog1 (wait-for-any (cons changed fds))
            (cffi:with-foreign-object (bytes :uint8 64)
              (loop while (plusp (cffi:foreign-funcall "read" :int changed :pointer bytes
                                                              :size 64 :long)))))
      (sb-thread:with-mutex (*watch-lock*)
        ;; Not again until the loop has read what's there and asks for more.
        (when (eq shells *watched-shells*) (setf *watched-shells* '())))
      (wake-frame-loop))))

(defun wait-for-any (fds)
  "Wait until one of FDS has something to read. The first is WATCH-SHELLS's pipe: NIL if
that's the only one."
  (cffi:with-foreign-object (pollfds :int32 (* 2 (length fds)))
    (loop for fd in fds
          for i from 0 by 2
          do (setf (cffi:mem-aref pollfds :int32 i) fd
                   (cffi:mem-aref pollfds :int32 (1+ i)) 1)) ; POLLIN, and no answer yet
    (and (plusp (cffi:foreign-funcall "poll" :pointer pollfds :uint (length fds)
                                             :int -1 :int))
         (loop for i from 3 below (* 2 (length fds)) by 2
                 thereis (/= 1 (cffi:mem-aref pollfds :int32 i))))))

(defun write-shell (shell bytes)
  "Queue BYTES for the shell. FLUSH-SHELL sends them."
  (when (plusp (length bytes))
    (setf (shell-unsent shell)
          (append (shell-unsent shell)
                  (list (coerce bytes '(simple-array (unsigned-byte 8) (*))))))))

(defun flush-shell (shell)
  "Write as much of the queue as the shell will take without making us wait."
  (loop while (and (shell-fd shell) (shell-unsent shell))
        do (let* ((bytes (first (shell-unsent shell)))
                  (count (cffi:with-pointer-to-vector-data (pointer bytes)
                           (cffi:foreign-funcall "write" :int (shell-fd shell) :pointer pointer
                                                         :size (length bytes) :long))))
             (cond ((not (plusp count)) (return))
                   ((= count (length bytes)) (pop (shell-unsent shell)))
                   (t (setf (first (shell-unsent shell)) (subseq bytes count)))))))

(defun shell-program-pid (shell)
  "The process that has the shell's terminal: the shell itself, or what it's running."
  (when (shell-fd shell)
    (let ((group (cffi:foreign-funcall "tcgetpgrp" :int (shell-fd shell) :int)))
      (when (plusp group) group))))

(defun shell-busy-p (shell)
  "True while the shell is running a program, rather than waiting at its prompt."
  (let ((pid (shell-program-pid shell)))
    (and pid (/= pid (shell-pid shell)))))

(defun shell-program (shell)
  "The name of the program that's running, such as \"vim\", or \"\" if macOS won't say."
  (cffi:with-foreign-object (name :char 256)
    (let ((length (cffi:foreign-funcall "proc_name" :int (or (shell-program-pid shell) 0)
                                                    :pointer name :uint32 256 :int)))
      (if (plusp length) (cffi:foreign-string-to-lisp name :count length) ""))))

(defun shell-folder (shell)
  "The folder that program is in, or \"\" if macOS won't say."
  ;; 9 is PROC_PIDVNODEPATHINFO. The path comes after 152 bytes about the folder.
  (cffi:with-foreign-object (info :char 2352)
    (if (= 2352 (cffi:foreign-funcall "proc_pidinfo" :int (or (shell-program-pid shell) 0)
                                                     :int 9 :uint64 0 :pointer info
                                                     :int 2352 :int))
        (cffi:foreign-string-to-lisp info :offset 152)
        "")))

(defun stop-shell (shell)
  "Hang up, as closing a window does."
  (when (shell-fd shell)
    (ignore-errors (sb-posix:close (shell-fd shell)))
    (ignore-errors (sb-posix:waitpid (shell-pid shell) sb-posix:wnohang))
    (setf (shell-fd shell) nil)))
