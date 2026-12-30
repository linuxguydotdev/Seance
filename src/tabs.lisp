;;;; tabs.lisp — tab commands, and the bar at the top that shows the tabs. What a tab
;;;; is, and the panes in it, is in panes.lisp.

(in-package :seance)

(defvar *tab-bar* :several
  "When to show the bar with the tabs: T for always, NIL for never.

:SEVERAL shows it in a window that has more than one tab. A change shows at once, and the
panes get more or less room.")

(defvar *tab-columns* 28
  "How many characters wide a tab is in the bar at the top, if there's room.

With many tabs, they share the width of the window instead. See TAB-WIDTH.")

(defun tab-label (tab)
  "What TAB is called in the bar at the top, without its number.

It's the name that RENAME-TAB gave it, or else the TERMINAL-LABEL of what's in its selected
pane."
  (or (tab-name tab) (terminal-label (pane-terminal (tab-pane tab)))))

(defun tab-bar-height ()
  "How tall the bar with the tabs is, in points, or 0 if it isn't shown.

The panes start below it. *TAB-BAR* says when it's shown."
  (if (if (eq *tab-bar* :several) (rest *tabs*) *tab-bar*)
      (ceiling (+ *cell-height* 4))
      0))

(defun tab-width ()
  "How wide each tab is in the bar, in points.

It's *TAB-COLUMNS* characters, or less if the tabs don't fit in the window that way."
  (min (* *tab-columns* *cell-width*) (floor (window-width) (max 1 (length *tabs*)))))

(defun draw-tab-bar ()
  "Draw the bar with the tabs at the top of the current window, if it's shown.

Each has its number, which is the one SELECT-TAB goes by, and its TAB-LABEL. The one you're
in has the color of the window."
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
  "TEXT, or if it's longer than LENGTH characters, its start with two dots at the end.

With the dots, it's LENGTH characters long."
  (if (<= (length text) length)
      text
      (concatenate 'string (subseq text 0 (max 0 (- length 2))) "..")))

(defun click-tab-bar (x)
  "Go to the tab at X, in points from the left of the window.

HANDLE-MOUSE calls this for a click in the bar. A click to the right of the last tab does
nothing."
  (let ((tab (nth (floor x (tab-width)) *tabs*)))
    (when tab (select-pane (tab-pane tab)))))

(defun open-tab (&optional terminal)
  "Make a tab after the current one, go to it, and return it.

It has one pane, which shows TERMINAL, or a new shell if you leave that out. This is for the
current window. NEW-TAB is the command for it."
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
  "The tabs of the current window that have TEXT in their label, in any case, as a list.

SELECT-TAB uses it when it asks for a tab."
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
