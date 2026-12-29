;;;; linux.lisp — what only Linux has: asking about programs, opening things, and
;;;; getting a window from the Seance that's already running. mac.lisp has the same
;;;; functions for macOS, and it can update the app.

(in-package :seance)

(defun process-name (pid)
  "The name of the program that process PID runs, or \"\"."
  (or (ignore-errors (first (uiop:read-file-lines (format nil "/proc/~D/comm" pid)))) ""))

(defun process-folder (pid)
  "The folder that process PID is in, or \"\"."
  (or (ignore-errors (sb-posix:readlink (format nil "/proc/~D/cwd" pid))) ""))

(defun open-with-system (what)
  "Open WHAT, a file or a web address, with the program that Linux has for it."
  (sb-ext:run-program "xdg-open" (list what) :search t :wait nil))

;;; ---------------------------------------------------------------------------
;;; Starting the app again asks the one that's running for a window, like emacsclient -c.
;;; That's also the way back in when it has none: see *QUIT-WITH-LAST-WINDOW*.

(defun window-socket-file ()
  "Where the running Seance listens, or NIL if the system has no private place for it."
  (let ((folder (sb-posix:getenv "XDG_RUNTIME_DIR")))
    (when (and folder (string/= folder ""))
      (namestring (merge-pathnames "seance.sock" (uiop:ensure-directory-pathname folder))))))

(defun ask-running-seance (&optional (file (window-socket-file)))
  "Ask the Seance that's running to open a window. NIL if there isn't one that answers."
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
  "Open a window whenever ASK-RUNNING-SEANCE asks for one."
  (when file
    (let ((socket (make-instance 'sb-bsd-sockets:local-socket :type :stream)))
      (ignore-errors (sb-posix:unlink file)) ; from one that didn't get to clean up
      (sb-bsd-sockets:socket-bind socket file)
      (sb-bsd-sockets:socket-listen socket 5)
      (sb-thread:make-thread (lambda () (loop (answer-window-request socket)))
                             :name "window requests"))))

(defun answer-window-request (socket)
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
  (when file (ignore-errors (sb-posix:unlink file))))

;;; ---------------------------------------------------------------------------
;;; Updating the app, for update.lisp. GitHub only builds it for the Mac.

(defun app-folder () *seance-directory*)

(defun update-problem ()
  "Why this Seance can't be updated."
  (if *in-app*
      "Updates are only for the Mac. Here, git pull and scripts/build-linux.sh --install"
      "This Seance runs from source, so update it with git pull"))

(defun unpack-update (archive folder build)
  (declare (ignore archive folder build))
  (error "~A" (update-problem)))

(defun command-to-open-seance ()
  (list (namestring (truename sb-ext:*runtime-pathname*))))
