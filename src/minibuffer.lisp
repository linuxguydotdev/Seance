;;;; minibuffer.lisp — asking for a line of text in the bottom bar.

(in-package :seance)

(defstruct minibuffer
  prompt
  (text "")
  on-submit        ; called with the text, or with the chosen candidate
  candidates       ; NIL, or a function from the text to a list of choices
  (describe #'princ-to-string)          ; how to show a choice
  (selected 0)
  history          ; a symbol whose value is a list of earlier answers
  (history-index -1)
  on-select        ; NIL, or called with each choice you move to
  on-cancel)       ; NIL, or called if the prompt closes without an answer

(defvar *candidate-rows* 12 "How many choices to show at once.")

(defun ask (prompt on-submit &rest options)
  "Ask for a line of text, then call ON-SUBMIT with it. It returns right away.
OPTIONS are the other slots of a MINIBUFFER: :candidates, :describe, :history."
  (cancel-minibuffer)
  (setf *minibuffer* (apply #'make-minibuffer :prompt prompt :on-submit on-submit options))
  nil)

(defun current-candidates ()
  (when (minibuffer-candidates *minibuffer*)
    (funcall (minibuffer-candidates *minibuffer*) (minibuffer-text *minibuffer*))))

(defun selected-candidate ()
  (nth (minibuffer-selected *minibuffer*) (current-candidates)))

(defun cancel-minibuffer ()
  "Close the prompt, if there is one, without an answer."
  (let ((prompt *minibuffer*))
    (setf *minibuffer* nil)
    (when (and prompt (minibuffer-on-cancel prompt))
      (reporting-errors ("Error") (funcall (minibuffer-on-cancel prompt))))))

(defun minibuffer-insert (text)
  (setf (minibuffer-text *minibuffer*)
        (concatenate 'string (minibuffer-text *minibuffer*) (substitute #\Space #\Newline text))
        (minibuffer-selected *minibuffer*) 0))

(defun minibuffer-submit ()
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
  "Move through the choices, or through earlier answers."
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
  "Handle a key while a prompt is open."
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
