;;;; pty.lisp — start a shell on a pseudoterminal and move bytes to and from it.
;;;; It knows nothing about screens or windows.

(in-package :seance)

(defvar *shell* nil
  "The program that a new terminal runs, as a full file name such as \"/bin/zsh\".

FIND-SHELL sets it at startup from the SHELL environment variable, before init.lisp is
loaded, so init.lisp can change it. It's started as a login shell. A change counts for the
terminals you open afterwards.")

(defvar *shell-directory* nil
  "The folder that a new shell starts in, as a string.

FIND-SHELL sets it to your home folder. NEW-TAB and SPLIT-PANE don't change it: every new
shell starts here.")

(defvar *shell-environment*
  '(("TERM" . "xterm-256color") ("COLORTERM" . "truecolor") ("TERM_PROGRAM" . "Seance"))
  "Environment variables for the shell, on top of the ones that Seance itself has.

It's a list of (name . value), both strings. One in this list takes the place of an
inherited one with the same name. FIND-SHELL adds LANG if there's no locale.
SHELL-ENVIRONMENT puts it all together, and leaves out a few inherited ones that are about
another terminal.")

(defclass shell ()
  ((fd :initarg :fd :accessor shell-fd
       :documentation "Our end of the pseudoterminal, a file descriptor, or NIL once it's
closed.")
   (pid :initarg :pid :accessor shell-pid
        :documentation "The number of the process that START-SHELL started.")
   (unsent :initform '() :accessor shell-unsent
           :documentation "Byte vectors that are waiting to be written, the oldest first."))
  (:documentation "A running program and Seance's connection to it.

It's what's on the other end of a terminal, usually your login shell. START-SHELL makes one,
READ-SHELL and WRITE-SHELL talk to it, and STOP-SHELL hangs up. TERMINAL-SHELL is the one
that belongs to a terminal."))

(defun find-shell ()
  "Set *SHELL* and *SHELL-DIRECTORY* for this person and this computer.

The shell is the one in the SHELL environment variable, or the system's usual one, and the
folder is the home folder. If there's no locale in the environment, as when an app is opened
from the Finder, this also adds a LANG to *SHELL-ENVIRONMENT*, because shells mangle accents
without one. It runs at startup, before init.lisp."
  (setf *shell* (or (sb-posix:getenv "SHELL")
                    #+darwin "/bin/zsh" #-darwin "/bin/sh")
        *shell-directory* (user-file ""))
  ;; Apps opened from Finder have no locale, and shells then mangle accents.
  (unless (or (sb-posix:getenv "LANG") (sb-posix:getenv "LC_ALL"))
    (push '("LANG" . #+darwin "en_US.UTF-8" #-darwin "C.UTF-8") *shell-environment*)))

(defun shell-environment ()
  "The environment for a new shell, as a list of strings such as \"TERM=xterm-256color\".

It has everything in *SHELL-ENVIRONMENT*, and then what Seance inherited, except for names
that are already in there and for variables that describe the terminal Seance was started
from."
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
  "Copy STRINGS, a list, to C memory as the kind of array that execve wants.

Returns a pointer to it: a pointer for each string, and a null pointer at the end. It isn't
freed by itself, so give it to FREE-FOREIGN-STRING-ARRAY."
  (let ((array (cffi:foreign-alloc :pointer :count (1+ (length strings)))))
    (loop for string in strings
          for i from 0
          do (setf (cffi:mem-aref array :pointer i) (cffi:foreign-string-alloc string)))
    (setf (cffi:mem-aref array :pointer (length strings)) (cffi:null-pointer))
    array))

(defun free-foreign-string-array (array)
  "Free ARRAY, from FOREIGN-STRING-ARRAY, and every string in it.

It goes on until the null pointer at the end. Don't use ARRAY afterwards."
  (loop for i from 0
        for string = (cffi:mem-aref array :pointer i)
        until (cffi:null-pointer-p string)
        do (cffi:foreign-free string))
  (cffi:foreign-free array))

(defun set-winsize (winsize columns rows width height)
  "Write a terminal's size into WINSIZE, a pointer to C's struct winsize.

COLUMNS and ROWS count characters. WIDTH and HEIGHT are the same size in pixels, and can be
0 if that isn't known. START-SHELL and RESIZE-SHELL pass the struct on to the system."
  (setf (cffi:mem-aref winsize :uint16 0) rows
        (cffi:mem-aref winsize :uint16 1) columns
        (cffi:mem-aref winsize :uint16 2) width
        (cffi:mem-aref winsize :uint16 3) height))

(defun start-shell (columns rows)
  "Run *SHELL* on a new pseudoterminal of COLUMNS by ROWS, and return the SHELL.

It starts as a login shell, in *SHELL-DIRECTORY*, with the environment from
SHELL-ENVIRONMENT. Its output can be read at once, and reading never waits. It's an error if
the system can't start another process. If *SHELL* itself can't be run, the new process ends
right away and READ-SHELL says :EOF.

OPEN-TERMINAL calls this, and that's the function to use for a terminal with a screen."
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
  "Start a process on a new pseudoterminal, and return its number, or -1 if that failed.

Every argument is a pointer to C data that's ready to use. MASTER is where our end of the
pseudoterminal is written, WINSIZE is its size, SIGNALS is the set of signals to block,
which is none, PATH is the program, DIRECTORY is where it starts, and ARGV and ENVP are its
arguments and environment.

Between fork and exec the child may only make system calls: the other threads don't exist
there, and so the garbage collector can't run. That's why this is compiled without checks
and doesn't make any Lisp objects. START-SHELL prepares the arguments."
  (declare (optimize speed (safety 0))
           (type sb-sys:system-area-pointer master winsize signals path directory argv envp))
  (sb-sys:without-gcing
    (let ((pid (cffi:foreign-funcall "forkpty" :pointer master :pointer (cffi:null-pointer)
                                     :pointer (cffi:null-pointer) :pointer winsize :int)))
      (declare (type (signed-byte 32) pid))
      (when (zerop pid)
        (cffi:foreign-funcall "sigprocmask" :int #+darwin 3 #-darwin 2 ; SIG_SETMASK
                              :pointer signals
                              :pointer (cffi:null-pointer) :int)
        (loop for fd of-type (integer 0 1024) from 3 below 1024
              do (cffi:foreign-funcall "close" :int fd :int))
        (cffi:foreign-funcall "chdir" :pointer directory :int)
        (cffi:foreign-funcall "execve" :pointer path :pointer argv :pointer envp :int)
        (cffi:foreign-funcall "_exit" :int 127 :void))
      pid)))

(defun resize-shell (shell columns rows width height)
  "Tell SHELL that its terminal is now COLUMNS by ROWS, and WIDTH by HEIGHT pixels.

The system passes that on to the program that's running, and programs such as vim then draw
themselves again. It does nothing if SHELL is closed. RESIZE-TERMINAL calls this along with
changing the screen."
  (when (shell-fd shell)
    (cffi:with-foreign-object (winsize :uint16 4)
      (set-winsize winsize columns rows width height)
      (cffi:foreign-funcall-varargs "ioctl" (:int (shell-fd shell)
                                             :unsigned-long ; TIOCSWINSZ
                                             #+darwin #x80087467 #-darwin #x5414)
                                    :pointer winsize :int))))

(defvar *read-buffer* (make-array 65536 :element-type '(unsigned-byte 8))
  "Where READ-SHELL has the system put what a shell printed, 64 KB at most.

Every shell shares it, because READ-SHELL copies the bytes out before it returns. Only the
thread that holds *LOCK* should be reading.")

(defun read-shell (shell)
  "Read what SHELL has printed, without waiting for it.

Returns a fresh vector of bytes, or NIL if there are none right now, or :EOF once the shell
has exited. One call returns 64 KB at most, so there may be more. READ-SHELL-OUTPUT calls
this until there isn't, and shows it on the screen."
  (cffi:with-pointer-to-vector-data (pointer *read-buffer*)
    (let ((count (cffi:foreign-funcall "read" :int (shell-fd shell) :pointer pointer
                                              :size (length *read-buffer*) :long)))
      (cond ((plusp count) (subseq *read-buffer* 0 count))
            ((zerop count) :eof)
            ((member (sb-alien:get-errno) (list sb-posix:eagain sb-posix:eintr)) nil)
            (t :eof)))))

(defun wait-for-output (shell milliseconds)
  "Wait until SHELL has printed something, for MILLISECONDS at most.

Returns true if there's something to read, or if the shell exited, and NIL if the time ran
out. This makes the whole window wait, so it's only for a moment in the middle of a lot of
output. WATCH-SHELLS is the way to wait without that."
  (cffi:with-foreign-object (pollfd :int32 2) ; int fd; short events, revents
    (setf (cffi:mem-aref pollfd :int32 0) (shell-fd shell)
          (cffi:mem-aref pollfd :int32 1) 1)  ; POLLIN
    (plusp (cffi:foreign-funcall "poll" :pointer pollfd :uint 1 :int milliseconds :int))))

;;; The frame loop waits for keys and for every shell at once. SDL only waits for keys, so
;;; a thread waits for the shells, and wakes the loop when one has something to read.

(defvar *watch-lock* (sb-thread:make-mutex :name "watched shells")
  "Held by whoever looks at or changes *WATCHED-SHELLS*.

The frame loop and the thread that waits for the shells both use that list. It's apart from
*LOCK*, because that thread shouldn't have to wait for a frame.")

(defvar *watched-shells* '()
  "The shells that the watching thread is waiting for, or an empty list.

WATCH-SHELLS sets it, and WATCH-ONCE empties it once one of them has something to read. Hold
*WATCH-LOCK* to use it.")

(defvar *watch-pipe* nil
  "The end of a pipe to write to when *WATCHED-SHELLS* changed, or NIL before there's a thread.

A byte in it ends the wait in WAIT-FOR-ANY, so the thread looks at the list again.
START-WATCHING makes it.")

(defun watch-shells (shells)
  "Wake the frame loop once, when one of SHELLS has printed something or exited.

This returns right away: a thread of its own does the waiting, and START-WATCHING makes it
the first time. SHELLS is a list, and it replaces what the last call asked for. After
WAKE-FRAME-LOOP has been called, nothing is watched until the next call, which the frame
loop makes after every frame."
  (unless *watch-pipe* (start-watching))
  (sb-thread:with-mutex (*watch-lock*)
    (unless (equal shells *watched-shells*)
      (setf *watched-shells* (copy-list shells))
      (write-byte-to *watch-pipe*))))

(defun write-byte-to (fd)
  "Write one byte, a zero, to the file descriptor FD.

What it is doesn't matter. It's a sign to whoever waits at the other end of a pipe that
there's something to do. Returns what C's write does, 1 if it worked."
  (cffi:with-foreign-object (byte :uint8)
    (setf (cffi:mem-ref byte :uint8) 0)
    (cffi:foreign-funcall "write" :int fd :pointer byte :size 1 :long)))

(defun start-watching ()
  "Start the thread that waits for the shells, and make the pipe that wakes it.

The thread calls WATCH-ONCE again and again until Seance quits. WATCH-SHELLS calls this when
*WATCH-PIPE* is NIL, so there's one such thread."
  (multiple-value-bind (changed pipe) (sb-posix:pipe)
    ;; Close-on-exec, as for the shells. Reading must not wait once it's empty.
    (dolist (fd (list changed pipe)) (sb-posix:fcntl fd sb-posix:f-setfd 1))
    (sb-posix:fcntl changed sb-posix:f-setfl sb-posix:o-nonblock)
    (setf *watch-pipe* pipe)
    (sb-thread:make-thread (lambda () (loop (watch-once changed))) :name "shell watcher")))

(defun watch-once (changed)
  "Wait for the watched shells, and call WAKE-FRAME-LOOP when one has something to read.

CHANGED is the end of the pipe to read from. A byte in it means that *WATCHED-SHELLS* is
another list now, so then this returns without waking the loop, and START-WATCHING's thread
calls it again. When a shell did print something, the list is emptied, so the loop isn't
woken again before it has read that."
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
  "Wait until one of FDS, a list of file descriptors, has something to read.

The first one is WATCH-SHELLS's pipe, and the others are shells. Returns true if a shell
printed something, exited or was closed, and NIL if there's only something in the pipe.
There's no time limit, so don't call it from the frame loop."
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
  "Queue BYTES, a vector, to be sent to SHELL.

Nothing is written yet. FLUSH-SHELL sends what's queued, and the frame loop calls that on
every frame. So a program that isn't reading can't make the window hang. SEND-STRING and
SEND-BYTES are the ones to use for the current terminal."
  (when (plusp (length bytes))
    (setf (shell-unsent shell)
          (append (shell-unsent shell)
                  (list (coerce bytes '(simple-array (unsigned-byte 8) (*))))))))

(defun flush-shell (shell)
  "Write as much of what's queued for SHELL as it will take without making us wait.

What's left stays in SHELL-UNSENT for the next call. The frame loop calls this for every
terminal. It does nothing if SHELL is closed."
  (loop while (and (shell-fd shell) (shell-unsent shell))
        do (let* ((bytes (first (shell-unsent shell)))
                  (count (cffi:with-pointer-to-vector-data (pointer bytes)
                           (cffi:foreign-funcall "write" :int (shell-fd shell) :pointer pointer
                                                         :size (length bytes) :long))))
             (cond ((not (plusp count)) (return))
                   ((= count (length bytes)) (pop (shell-unsent shell)))
                   (t (setf (first (shell-unsent shell)) (subseq bytes count)))))))

(defun shell-program-pid (shell)
  "The number of the process that has SHELL's terminal, or NIL if the system won't say.

That's the shell itself while it's at its prompt, and otherwise the program that it's
running. For several programs in a pipe it's the first of them. It's also NIL if SHELL is
closed."
  (when (shell-fd shell)
    (let ((group (cffi:foreign-funcall "tcgetpgrp" :int (shell-fd shell) :int)))
      (when (plusp group) group))))

(defun shell-busy-p (shell)
  "Whether SHELL is running a program, rather than waiting at its prompt.

A program in the background doesn't count. Closing a terminal asks first if this is true.
It's NIL if the shell is closed."
  (let ((pid (shell-program-pid shell)))
    (and pid (/= pid (shell-pid shell)))))

(defun shell-program (shell)
  "The name of the program that SHELL is running, such as \"vim\", as a string.

At the prompt that's the shell's own name. It's \"\" if the system won't say. PROCESS-NAME
asks it, in a way that's different on each system."
  (process-name (or (shell-program-pid shell) 0))) ; in mac.lisp or linux.lisp

(defun shell-folder (shell)
  "The folder that the program SHELL is running is in, as a string.

At the prompt that's the folder you went to with cd. It's \"\" if the system won't say, as for
a program that belongs to another user. PROCESS-FOLDER asks it."
  (process-folder (or (shell-program-pid shell) 0)))

(defun stop-shell (shell)
  "Hang up on SHELL, as closing a window does.

That tells the shell and what it's running that their terminal is gone, and most programs
then quit. It does nothing if SHELL is closed already. CLOSE-TERMINAL and END-TERMINAL call
this, and also look after the screen."
  (when (shell-fd shell)
    (ignore-errors (sb-posix:close (shell-fd shell)))
    (ignore-errors (sb-posix:waitpid (shell-pid shell) sb-posix:wnohang))
    (setf (shell-fd shell) nil)))
