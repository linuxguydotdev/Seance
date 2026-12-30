;;;; tabs.lisp — tab commands, and the bar at the top that shows the tabs. What a tab
;;;; is, and the panes in it, is in panes.lisp.

(in-package :seance)

(defvar *tab-bar* :several
  "When to show the bar with the tabs: T always, NIL never, :SEVERAL if there's more than one.")
(defvar *tab-columns* 28 "How many characters wide a tab is, if there's room.")

(defun tab-label (tab)
  "What a tab is called: the name you gave it, or what's in its selected pane."
  (or (tab-name tab) (terminal-label (pane-terminal (tab-pane tab)))))

(defun tab-bar-height ()
  (if (if (eq *tab-bar* :several) (rest *tabs*) *tab-bar*)
      (ceiling (+ *cell-height* 4))
      0))

(defun tab-width ()
  "Points across each tab in the bar."
  (min (* *tab-columns* *cell-width*) (floor (window-width) (max 1 (length *tabs*)))))

(defun draw-tab-bar ()
  (let ((height (tab-bar-height)) (width (tab-width)))
    (when (plusp height)
      (draw-rectangle 0 0 (window-width) height *bar-background*)
      (loop for tab in *tabs*
            for number from 1
            for x from 0 by width
            for current = (eq tab *tab*)
            do (when current (draw-rectangle x 0 width height *background*))
               (draw-text (shorten (format nil "~D ~A" number (tab-label tab))
                                   (floor (- width (* 2 *padding*)) *cell-width*))
                          (+ x *padding*) 2
                          (if current
                              *foreground*
                              (mix *bar-foreground* *bar-background* 0.35)))))))

(defun shorten (text length)
  "TEXT, cut to LENGTH characters with dots at the end if it's longer."
  (if (<= (length text) length)
      text
      (concatenate 'string (subseq text 0 (max 0 (- length 2))) "..")))

(defun click-tab-bar (x)
  (let ((tab (nth (floor x (tab-width)) *tabs*)))
    (when tab (select-pane (tab-pane tab)))))

(defun open-tab (&optional terminal)
  "Make a tab after this one that shows TERMINAL, or a new shell, and go to it."
  (let* ((pane (make-instance 'pane :terminal *terminal*))
         (new (make-instance 'tab :root pane :pane pane)))
    (setf *tabs* (loop for tab in *tabs* collect tab when (eq tab *tab*) collect new))
    (select-pane pane)
    (arrange-panes)
    (show-terminal (or terminal (open-terminal :columns (pane-columns pane)
                                               :lines (pane-lines pane))))
    new))

(defcommand new-tab ()
  (:label "New tab")
  "Open a tab with a new shell, after this one.

The bar with the tabs shows at the top once there are two, which *TAB-BAR* changes.

OPEN-TAB is the function underneath. It takes a buffer to show instead of starting a shell:
  (open-tab (buffer-named \"logs\"))"
  (open-tab))

(defcommand close-tab ()
  (:label "Close tab")
  "Close this tab, with all of its panes.

What's in them keeps running, and SWITCH-BUFFER brings it back. The tab before it becomes the
current one. The only tab of a window doesn't close: use CLOSE-WINDOW for that."
  (cond ((rest *tabs*)
         (mapc #'remove-pane (tab-panes))
         (message "Its shells are still running. Get them back with switch-buffer~@[ (~A)~]."
                  (where-is 'switch-buffer)))
        (t (message "This is the only tab"))))

(defcommand next-tab ()
  (:label "Next tab")
  "Go to the next tab in this window.

It starts again after the last one. You're back in the pane where you were when you left that
tab. SELECT-PANE goes to a given pane, and *TABS* has the tabs."
  (select-pane (tab-pane (step-through *tab* *tabs* 1))))

(defcommand previous-tab ()
  (:label "Previous tab")
  "Go to the previous tab in this window.

After the first one it goes on to the last. You're back in the pane where you were when you
left that tab."
  (select-pane (tab-pane (step-through *tab* *tabs* -1))))

(defun matching-tabs (text)
  (remove-if-not (lambda (tab) (search text (tab-label tab) :test #'char-equal)) *tabs*))

(defcommand select-tab ()
  (:label "Go to tab")
  "Go to a tab: the one with the number on the key, or one you choose.

The number is the last character of *THIS-KEY*, so Cmd-3 goes to the third tab. Any key that
ends in a digit from 1 to 9 can be bound to this. If there's no such tab, it says so. From
another key, or by name, it asks for the tab.

From Lisp, (select-pane (tab-pane tab)) goes to TAB, one of *TABS*."
  (let ((number (and *this-key*
                     (digit-char-p (char *this-key* (1- (length *this-key*)))))))
    (if number
        (let ((tab (when (plusp number) (nth (1- number) *tabs*))))
          (if tab
              (select-pane (tab-pane tab))
              (message "There's no tab ~D" number)))
        (ask "Tab: " (lambda (tab) (select-pane (tab-pane tab)))
             :candidates 'matching-tabs :describe 'tab-label))))

(defcommand rename-tab ()
  (:label "Rename tab")
  "Give this tab a name, for the bar at the top.

An empty name goes back to showing what's in the tab: the name or title of the buffer in the
pane you last used. The buffer keeps its own name, which RENAME-BUFFER changes.

TAB-NAME has the name, and TAB-LABEL returns what the bar shows."
  (let ((tab *tab*))
    (ask "Name for this tab: "
         (lambda (name) (setf (tab-name tab) (unless (string= name "") name))))))
