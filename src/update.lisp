;;;; update.lisp — getting a newer Seance, when you ask for it. New versions are published as
;;;; releases at GitHub (.github/workflows/app.yml and scripts/publish.sh).
;;;; UPDATE-SEANCE downloads the latest one, and it takes this one's place when you quit.
;;;; Nothing here runs by itself. What depends on the system is in mac.lisp and linux.lisp.

(in-package :seance)

(defvar *releases* "https://github.com/linuxguydotdev/Seance/releases"
  "The web address where UPDATE-SEANCE looks for builds of the app.

It's the page with the releases at GitHub.")

(defvar *build* nil
  "The date and time of the commit that this app was built from, or NIL if it isn't known.

It's a string such as \"20261229.113541\", in UTC, so a later one is a newer Seance.
scripts/build.sh sets it.")

(defvar *update* nil
  "The build that replaces this one when Seance quits, written like *BUILD*, or NIL.

FETCH-UPDATE sets it once everything is downloaded and checked.")

(defvar *updating* nil
  "True while UPDATE-SEANCE is at work, so that it doesn't start twice.

It's back to NIL when that's done, also if it failed.")

(defvar *restart* nil
  "Whether Seance opens again after quitting.

RESTART-SEANCE sets it together with *QUIT*. It only counts for the app.")

(defun run-tool (program &rest arguments)
  "Run PROGRAM with ARGUMENTS, wait for it, and return what it printed.

PROGRAM is a full file name. ARGUMENTS can be strings or numbers. Spaces and newlines at
both ends of the output are left out. If the program fails, it's an error with what it said
about that."
  (let* ((output (make-string-output-stream))
         (problem (make-string-output-stream))
         (process (sb-ext:run-program program (mapcar #'princ-to-string arguments)
                                      :output output :error problem)))
    (unless (eql 0 (sb-ext:process-exit-code process))
      (error "~A failed: ~A" (file-namestring program)
             (string-trim '(#\Space #\Newline) (get-output-stream-string problem))))
    (string-trim '(#\Space #\Newline) (get-output-stream-string output))))

(defun download (address &rest arguments)
  "Return what's at a web ADDRESS, as a string.

ARGUMENTS are more of curl's, such as \"--output\" and the file to save it in. Only https is
allowed, also if the address sends it on to another. It's an error if that fails."
  (apply 'run-tool "/usr/bin/curl" "--fail" "--silent" "--show-error" "--location"
         "--proto" "=https" "--connect-timeout" "20" (append arguments (list address))))

(defun parse-release (text)
  "The version and the build in TEXT, as two values.

TEXT is the latest.txt of a release, such as \"0.1.0 20261229.113541\". It's an error if it
looks different, because these become part of a web address."
  (let ((words (split-words text)))
    ;; They become part of a web address.
    (unless (and (= 2 (length words))
                 (every (lambda (word) (every (lambda (c) (find c "0123456789.")) word)) words))
      (error "The latest release doesn't say which build it is"))
    (values (first words) (second words))))

(defun latest-release ()
  "The version and the build of the newest release, as two values.

It asks GitHub, so it takes a moment, and it's an error if that can't be reached."
  (parse-release (download (format nil "~A/latest/download/latest.txt" *releases*))))

(defun release-address (version)
  "The web address of the app in the release of VERSION, a string such as \"0.3.0\".

It doesn't check whether there's such a release."
  (format nil "~A/download/v~A/Seance.zip" *releases* version))

(defun newer-build-p (build)
  "Whether BUILD, written like *BUILD*, is newer than this app.

It's always true if *BUILD* isn't known."
  (or (null *build*) (and (string> build *build*) t)))

(defun update-folder ()
  "The folder where an update waits until Seance quits.

It's hidden, next to the app, so that the new app only has to be renamed to take the old
one's place."
  (merge-pathnames ".seance-update/" (uiop:pathname-parent-directory-pathname (app-folder))))

(defun fetch-update ()
  "Download the latest build if it's newer than this one, and return what to say about it.

It's checked before it counts: see UNPACK-UPDATE. Then *UPDATE* is set, and FINISH-UPDATE
does the rest when Seance quits. If the same one is waiting already, it isn't downloaded
again. It's an error if something fails. UPDATE-SEANCE calls this in a thread of its own,
since it can take a while."
  (multiple-value-bind (version build) (latest-release)
    (cond ((not (newer-build-p build))
           (format nil "You have the latest Seance, ~A build ~A" version *build*))
          ((equal build *update*) (update-ready-text version))
          (t
           (let* ((folder (update-folder))
                  (archive (merge-pathnames "Seance.zip" folder)))
             (with-lock
               (setf *update* nil)      ; its files are about to go
               (message "Downloading Seance ~A" version))
             (run-tool "/bin/rm" "-rf" (namestring folder))
             (ensure-directories-exist folder)
             (download (release-address version) "--output" (namestring archive))
             (unpack-update archive folder build)
             (delete-file archive)
             (setf *update* build)
             (update-ready-text version))))))

(defun update-ready-text (version)
  "What to say when the update to VERSION is waiting for Seance to quit.

FETCH-UPDATE returns this."
  (format nil "Seance ~A is ready. You get it when you quit, or now with restart-seance"
          version))

(defcommand update-seance ()
  (:label "Update Seance")
  "Download the latest Seance, if there's a newer one.

You get it when you quit, or right away with RESTART-SEANCE. The terminal keeps working in the
meantime, and the bottom bar says how it goes. The download only counts if it's signed by
whoever signed this app.

It's only for the app on a Mac. For one that runs from source, or on Linux, it says what to do
instead. *RELEASES* is where it looks. Nothing looks for updates by itself."
  (let ((problem (update-problem)))
    (cond (problem (message "~A" problem))
          (*updating* (message "Already looking for an update"))
          (t
           (message "Looking for an update")
           (setf *updating* t)
           ;; The terminal keeps working while this goes on.
           (sb-thread:make-thread
            (lambda ()
              (unwind-protect
                   (let ((result (handler-case (fetch-update)
                                   (error (condition) (format nil "Update: ~A" condition)))))
                     (with-lock (message "~A" result)))
                (setf *updating* nil)))
            :name "update")))))

(defun folder-name (folder)
  "FOLDER, a pathname or a string, as a string without the slash at the end.

Renaming a folder needs it that way."
  (string-right-trim "/" (namestring folder)))

(defun finish-update ()
  "Put the update that's waiting, if there is one, in the place of this app.

It renames the old app out of the way, and back again if the new one can't take its place.
APP-MAIN calls this only as Seance exits, because a running app shouldn't have its files
changed."
  (when *update*
    (let* ((app (folder-name (app-folder)))
           (folder (folder-name (update-folder)))
           (new (format nil "~A/Seance.app" folder))
           (old (format nil "~A/old.app" folder)))
      (sb-posix:rename app old)
      (handler-bind ((error (lambda (condition)
                              (declare (ignore condition))
                              (sb-posix:rename old app))))
        (sb-posix:rename new app))
      (setf *update* nil)
      (run-tool "/bin/rm" "-rf" folder))))

(defcommand restart-seance ()
  (:label "Restart Seance")
  "Quit and open Seance again, with the update if there is one.

If a program is still running in any buffer, it asks first, and only \"y\" or \"yes\" goes
ahead. All shells end, and buffers, tabs and panes aren't opened again.

It's only for the app. A Seance that runs from source says to start it again yourself."
  (flet ((restart-now () (setf *restart* t *quit* t)))
    (cond ((not *in-app*) (message "This Seance runs from source, so start it again yourself"))
          ((find-if (lambda (terminal) (shell-busy-p (terminal-shell terminal)))
                    (running-terminals))
           (ask "Programs are still running. End them and restart? (y or n) "
                (lambda (answer)
                  (when (member answer '("y" "yes") :test #'string-equal) (restart-now)))))
          (t (restart-now)))))

(defun open-again-after-exit ()
  "Have Seance opened again as soon as this process is gone.

A small shell script waits for that. APP-MAIN calls this last, if *RESTART* is true."
  (sb-ext:run-program "/bin/sh"
                      (list* "-c" "while kill -0 $0 2>/dev/null; do sleep 0.1; done; exec \"$@\""
                             (princ-to-string (sb-posix:getpid)) (command-to-open-seance))
                      :wait nil :input nil :output nil :error nil))
