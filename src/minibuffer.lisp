;;;; minibuffer.lisp — asking for a line of text in the bottom bar.

(in-package :seance)

(defstruct minibuffer
  "A prompt in the bottom bar, with what you've typed so far. ASK opens one.

It's named after the one in Emacs. *MINIBUFFER* is the prompt that's open in the current
window. Its slots, except for the text and which choice is selected, are what you can give
to ASK."
  prompt
  (text "")
  on-submit
  candidates
  (describe #'princ-to-string)
  (selected 0)
  history
  (history-index -1)
  on-select
  on-cancel)

(document-slots minibuffer
  prompt "The text in front of what you type."
  text "What's been typed so far."
  on-submit "The function to call with the answer: the text, or the choice from the list."
  candidates "NIL, or a function from the text to the list of what there is to choose from."
  describe "A function from a choice to the text that shows it in the list."
  selected "Which choice is selected, counting from 0."
  history "NIL, or a symbol whose value is a list of earlier answers, the newest first."
  history-index "Which earlier answer is shown, counting from 0, or -1 for none."
  on-select "NIL, or a function to call with each choice you move to."
  on-cancel "NIL, or a function to call if the prompt closes without an answer.")

(defvar *candidate-rows* 12
  "How many choices a prompt shows at once, above the bottom bar.

If there are more, the list scrolls as you move through it.")

(defun ask (prompt on-submit &rest options)
  "Ask for a line of text in the bottom bar, and call ON-SUBMIT with it.

It returns right away, before there's an answer. PROMPT is the text in front. With Escape,
ON-SUBMIT isn't called. If another prompt is open, that one is canceled.

OPTIONS make it a choice from a list, or do more:
  :candidates  a function from the text to the list of what fits, of any kind of object
  :describe    a function from a choice to the line that shows it
  :history     a quoted variable that keeps earlier answers, for the up arrow
  :on-select   a function to call with each choice as you move to it
  :on-cancel   a function to call if there's no answer

With :CANDIDATES, ON-SUBMIT gets the choice itself, and not its text:
  (ask \"Go to: \" 'show-terminal :candidates 'matching-buffers :describe 'buffer-line)"
  (cancel-minibuffer)
  (setf *minibuffer* (apply #'make-minibuffer :prompt prompt :on-submit on-submit options))
  nil)

(defun current-candidates ()
  "What there is to choose from for the text that's typed now, as a list.

It asks the prompt's :CANDIDATES function each time, so that should be quick: it's called on
every frame. It's NIL if the prompt is one for plain text. There has to be a prompt open."
  (when (minibuffer-candidates *minibuffer*)
    (funcall (minibuffer-candidates *minibuffer*) (minibuffer-text *minibuffer*))))

(defun selected-candidate ()
  "The choice that Return would take now, or NIL if nothing fits the text.

It's the one that's drawn in the selection's color."
  (nth (minibuffer-selected *minibuffer*) (current-candidates)))

(defun cancel-minibuffer ()
  "Close the prompt of the current window without an answer.

Its :ON-CANCEL function is called, if it has one. It does nothing if no prompt is open."
  (let ((prompt *minibuffer*))
    (setf *minibuffer* nil)
    (when (and prompt (minibuffer-on-cancel prompt))
      (reporting-errors ("Error") (funcall (minibuffer-on-cancel prompt))))))

(defun minibuffer-insert (text)
  "Add TEXT to the end of what's typed in the prompt.

A newline becomes a space, since there's only one line. The first choice is selected again,
because the list changes."
  (setf (minibuffer-text *minibuffer*)
        (concatenate 'string (minibuffer-text *minibuffer*) (substitute #\Space #\Newline text))
        (minibuffer-selected *minibuffer*) 0))

(defun minibuffer-submit ()
  "Answer the prompt with what's typed or selected, as Return does.

The prompt closes first, so that the function that gets the answer can ask something else.
If there's a list and nothing fits, it closes without an answer and says so."
  (let* ((prompt *minibuffer*)
         (text (minibuffer-text prompt))
         (answer (if (minibuffer-candidates prompt) (selected-candidate) text)))
    (when (minibuffer-history prompt)
      (pushnew text (symbol-value (minibuffer-history prompt)) :test #'string=))
    (cond (answer
           (setf *minibuffer* nil)      ; first, because ON-SUBMIT may ask something else
           (reporting-errors ("Error") (funcall (minibuffer-on-submit prompt) answer)))
          (t (cancel-minibuffer)
             (message "No match")))))

(defun minibuffer-move (amount)
  "Move AMOUNT choices down in the list of the open prompt. Negative goes up.

It stops at both ends. A prompt without a list, but with a :HISTORY, goes through earlier
answers instead, and then up is to an older one."
  (let ((prompt *minibuffer*))
    (cond ((minibuffer-candidates prompt)
           (setf (minibuffer-selected prompt)
                 (max 0 (min (1- (length (current-candidates)))
                             (+ (minibuffer-selected prompt) amount)))))
          ((minibuffer-history prompt)
           (let ((history (symbol-value (minibuffer-history prompt))))
             (setf (minibuffer-history-index prompt)
                   (max -1 (min (1- (length history))
                                (- (minibuffer-history-index prompt) amount)))
                   (minibuffer-text prompt)
                   (if (minusp (minibuffer-history-index prompt))
                       ""
                       (nth (minibuffer-history-index prompt) history))))))))

(defun minibuffer-key (key text)
  "Handle KEY while a prompt is open.

TEXT is what the key types, or NIL. Return answers, Escape and Ctrl-G cancel, Backspace
takes away a character and Ctrl-U all of them. The arrows, Ctrl-P, Ctrl-N and Tab move
through the list. The key for PASTE pastes here. Any other key adds its text, if it has any.
HANDLE-KEY sends every key here, so none of the usual keys work until the prompt closes."
  (let* ((prompt *minibuffer*)
         (old (minibuffer-text *minibuffer*))
         (on-select (minibuffer-on-select prompt))
         (before (when on-select (selected-candidate))))
    (cond ((member key '("ESC" "C-g") :test #'string=) (cancel-minibuffer))
          ((string= key "RET") (minibuffer-submit))
          ((string= key "DEL")
           (setf (minibuffer-text *minibuffer*) (subseq old 0 (max 0 (1- (length old))))
                 (minibuffer-selected *minibuffer*) 0))
          ((member key '("C-u" "s-DEL") :test #'string=)
           (setf (minibuffer-text *minibuffer*) ""))
          ((member key '("<up>" "C-p") :test #'string=) (minibuffer-move -1))
          ((member key '("<down>" "C-n" "TAB") :test #'string=) (minibuffer-move 1))
          ((eq 'paste (lookup-key *global-map* key)) (minibuffer-insert (clipboard-text)))
          (text (minibuffer-insert text)))
    (when (and on-select (eq prompt *minibuffer*))
      (let ((choice (selected-candidate)))
        (unless (or (null choice) (eql choice before))
          (reporting-errors ("Error") (funcall on-select choice)))))))

(defun draw-minibuffer ()
  "Draw the open prompt in the bottom bar, and its list above that.

If the line is too long for the window, you see the end of it. DRAW-BAR calls this."
  (let* ((prompt *minibuffer*)
         (line (concatenate 'string (minibuffer-prompt prompt) (minibuffer-text prompt)))
         ;; Keep the end of a long line in view.
         (room (max 1 (- (floor (- (window-width) (* 2 *padding*)) *cell-width*) 1)))
         (shown (subseq line (max 0 (- (length line) room))))
         (y (+ (bar-y) 2)))
    (draw-text shown *padding* y *foreground*)
    (draw-rectangle (+ *padding* (* (length shown) *cell-width*)) y
                    *cell-width* *cell-height* *cursor-color*)
    (draw-candidates)))

(defun draw-candidates ()
  "Draw the choices of the open prompt above the bottom bar, *CANDIDATE-ROWS* at most.

The selected one is always among them. Each is drawn as the prompt's :DESCRIBE function says
it. It draws nothing if there are none."
  (let* ((choices (current-candidates))
         (selected (minibuffer-selected *minibuffer*))
         (first (max 0 (- selected (1- *candidate-rows*))))
         (visible (subseq choices (min first (length choices))
                          (min (length choices) (+ first *candidate-rows*))))
         (top (- (bar-y) (* (length visible) *cell-height*))))
    (loop for choice in visible
          for i from first
          for y from top by *cell-height*
          do (draw-rectangle 0 y (window-width) *cell-height*
                             (if (= i selected)
                                 *selection-color*
                                 (mix *bar-background* *background* 0.4)))
             (draw-text (funcall (minibuffer-describe *minibuffer*) choice)
                        *padding* y (or (and (= i selected) *selection-text-color*)
                                        *bar-foreground*)))))
