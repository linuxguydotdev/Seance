;;;; linux.lisp — what only Linux has: asking about programs, opening things, and
;;;; getting a window from the Seance that's already running. mac.lisp has the same
;;;; functions for macOS, and it can update the app.

(in-package :seance)

(defun process-name (pid)
  "The name of the program that process number PID runs, as a string, or \"\".

It's \"\" if there's no such process, and Linux cuts it at 15 characters. SHELL-PROGRAM uses
it to say what a shell is running."
  (or (ignore-errors (first (uiop:read-file-lines (format nil "/proc/~D/comm" pid)))) ""))

(defun process-folder (pid)
  "The folder that process number PID is in, as a string, or \"\".

It's \"\" if there's no such process, or if it belongs to someone else. SHELL-FOLDER uses it."
  (or (ignore-errors (sb-posix:readlink (format nil "/proc/~D/cwd" pid))) ""))

(defun open-with-system (what)
  "Open WHAT, a file or a web address, with the program that Linux has for it.

WHAT is a string. It returns right away, and doesn't say whether it worked:
  (open-with-system \"https://example.com\")

It's an error if xdg-open isn't installed."
  (sb-ext:run-program "xdg-open" (list what) :search t :wait nil))

;;; ---------------------------------------------------------------------------
;;; Starting the app again asks the one that's running for a window, like emacsclient -c.
;;; That's also the way back in when it has none: see *QUIT-WITH-LAST-WINDOW*.

(defun window-socket-file ()
  "Where the running Seance listens for others that want a window, as a file name, or NIL.

It's in the private folder that the system makes for you while you're logged in, which
XDG_RUNTIME_DIR names. It's NIL if there's none."
  (let ((folder (sb-posix:getenv "XDG_RUNTIME_DIR")))
    (when (and folder (string/= folder ""))
      (namestring (merge-pathnames "seance.sock" (uiop:ensure-directory-pathname folder))))))

(defun ask-running-seance (&optional (file (window-socket-file)))
  "Ask the Seance that's running to open a window, and return whether it did.

FILE is where it listens. It's NIL if there's no Seance there that answers within a few
seconds. APP-MAIN calls this first, so starting the app again gives you a window of the one
you have."
  (when (and file (probe-file file))
    (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
      (unwind-protect
           (ignore-errors
            (sb-bsd-sockets:socket-connect socket file)
            (let ((stream (sb-bsd-sockets:socket-make-stream socket :input t :output t
                                                                    :timeout 3)))
              (write-line "window" stream)
              (finish-output stream)
              (equal "ok" (read-line stream nil))))
        (sb-bsd-sockets:socket-close socket :abort t)))))

(defun listen-for-windows (&optional (file (window-socket-file)))
  "Open a window whenever ASK-RUNNING-SEANCE asks for one, from now on.

FILE is where to listen. A thread does that until Seance quits. START calls this for the app
only. It does nothing if FILE is NIL."
  (when file
    (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
      (ignore-errors (sb-posix:unlink file)) ; from one that didn't get to clean up
      (sb-bsd-sockets:socket-bind socket file)
      (sb-bsd-sockets:socket-listen socket 5)
      (sb-thread:make-thread (lambda () (loop (answer-window-request socket)))
                             :name "window requests"))))

(defun answer-window-request (socket)
  "Wait for one program to connect to SOCKET, and open a window if that's what it asks for.

It says \"ok\" back. The thread of LISTEN-FOR-WINDOWS calls this again and again."
  (let ((connection (sb-bsd-sockets:socket-accept socket)))
    (when connection                    ; NIL if a signal interrupted it
      (unwind-protect
           (ignore-errors
            (let ((stream (sb-bsd-sockets:socket-make-stream connection :input t :output t
                                                                        :timeout 3)))
              (when (equal "window" (read-line stream nil))
                (new-window)
                (write-line "ok" stream)
                (finish-output stream))))
        (sb-bsd-sockets:socket-close connection :abort t)))))

(defun stop-listening-for-windows (&optional (file (window-socket-file)))
  "Remove FILE, where LISTEN-FOR-WINDOWS listens, so that nobody asks any more.

APP-MAIN calls this as Seance exits."
  (when file (ignore-errors (sb-posix:unlink file))))

;;; ---------------------------------------------------------------------------
;;; Updating the app, for update.lisp. GitHub only builds it for the Mac.

(defun app-folder ()
  "The folder that the app is in, as a pathname.

It's here because update.lisp calls it. On Linux nothing is updated that way."
  *seance-directory*)

(defun update-problem ()
  "Why this Seance can't be updated from inside, as a sentence that says what to do instead.

On Linux it never can, because GitHub only builds the app for the Mac. UPDATE-SEANCE shows
this."
  (if *in-app*
      "Updates are only for the Mac. Here, git pull and scripts/build-linux.sh --install"
      "This Seance runs from source, so update it with git pull"))

(defun unpack-update (archive folder build)
  "Signal an error, because updates are only for the Mac.

It takes the same arguments as the one in mac.lisp, so update.lisp can be the same on both.
UPDATE-SEANCE stops before it gets here."
  (declare (ignore archive folder build))
  (error "~A" (update-problem)))

(defun command-to-open-seance ()
  "The command that opens this app, as a list with a program and its arguments.

OPEN-AGAIN-AFTER-EXIT runs it when Seance restarts."
  (list (namestring (truename sb-ext:*runtime-pathname*))))
