;;; A typed prompt line and a message window: the two halves of StumpWM's
;;; input bar, as workbench instruments.
;;;
;;; The prompt reads one line with completion and hands it to a continuation
;;; once its modal surface has closed; it never blocks a thread waiting for
;;; input.  Messages are passive text that time out.  Both are retained
;;; analytic GPU media drawn by the host's own final pass, like M-x.

(in-package #:mcluv)

(defconstant +prompt-width+ 720)
(defconstant +prompt-margin+ 14)
(defconstant +prompt-field-height+ 46)
(defconstant +prompt-row-height+ 28)
(defconstant +prompt-row-limit+ 8)
(defconstant +prompt-text-limit+ 400)
(defconstant +prompt-top+ 44
  "Where the prompt panel sits below the status line.")

(defgeneric prompt-top (frame)
  (:documentation "Where FRAME's prompt and messages sit, below its status line.")
  (:method ((frame t))
    (declare (ignore frame))
    +prompt-top+))

(defconstant +message-margin+ 14)
(defconstant +message-line-height+ 22)
(defconstant +message-min-width+ 200)
(defconstant +message-max-width+ 900)
(defconstant +message-line-limit+ 24)
(defconstant +message-history-limit+ 64)

(defparameter *prompt-text-style* (make-text-style :fix nil 16))
(defparameter *message-text-style* (make-text-style :fix nil 15))

(defclass prompt-pane (transparent-gpu-application-pane) ())

(define-ui-themed-pane prompt-pane)
(defclass message-pane (transparent-gpu-application-pane) ())

(define-ui-themed-pane message-pane)

;;; ---------------------------------------------------------------------
;;; Prompt state.  Slots are prefixed: every instrument's state mixes into
;;; one workbench frame.

(defclass prompt-state ()
  ((prompt-label :initform "" :accessor prompt-label)
   (prompt-action :initform nil :accessor prompt-action)
   (prompt-swatches :initform nil :accessor prompt-swatches)
   (prompt-limit :initform +prompt-text-limit+ :accessor prompt-limit)
   (prompt-text :initform "" :accessor prompt-text)
   (prompt-completer :initform nil :accessor prompt-completer
                     :documentation "A function of the text returning candidate strings.")
   (prompt-candidates :initform nil :accessor prompt-candidates)
   (prompt-selected :initform nil :accessor prompt-selected
                    :documentation "The index of the chosen candidate, or NIL.")
   (prompt-continuation :initform nil :accessor prompt-continuation)
   (prompt-history :initform (make-hash-table :test #'equal)
                   :reader prompt-histories
                   :documentation "Earlier submissions by label, newest first.")
   (prompt-history-position :initform nil :accessor prompt-history-position)
   (prompt-dirty-p :initform t :accessor prompt-dirty-p)))

(defun prompt-history (frame)
  (gethash (prompt-label frame) (prompt-histories frame)))

(defun prompt-height (frame)
  (+ (if (prompt-action frame) 116 (* 2 +prompt-margin+)) +prompt-field-height+
     (let ((rows (min +prompt-row-limit+ (length (prompt-candidates frame)))))
       (if (plusp rows) (+ 8 (* rows +prompt-row-height+)) 0))))

(defun prompt-placement (frame width height)
  "The prompt's LEFT, TOP, WIDTH, and HEIGHT in a WIDTH by HEIGHT shell."
  (let ((pane-width (min +prompt-width+ (max 1 (- width 32)))))
    (when (prompt-action frame) (setf pane-width (min pane-width 520)))
    (values (max 0 (floor (- width pane-width) 2))
            (if (prompt-action frame) (max 0 (floor (- height (prompt-height frame)) 2)) (prompt-top frame))
            pane-width (prompt-height frame))))

(defun update-prompt-candidates (frame)
  (let ((completer (prompt-completer frame)))
    (setf (prompt-candidates frame)
          (and completer
               (handler-case (funcall completer (prompt-text frame))
                 (error () nil)))
          (prompt-selected frame) (when (and (prompt-action frame) (prompt-candidates frame)) 0)
          (prompt-dirty-p frame) t)))

(defun open-prompt (frame &key (label "") (initial "") completer continuation
                               select-first-p action swatches (limit +prompt-text-limit+))
  "Begin reading a line into FRAME's prompt.  CONTINUATION is called with the
submitted text after the prompt has closed.  SELECT-FIRST-P starts with the
first candidate chosen, for a menu that is answered without typing."
  (setf (prompt-label frame) label
        (prompt-action frame) action
        (prompt-swatches frame) swatches
        (prompt-limit frame) limit
        (prompt-text frame) initial
        (prompt-completer frame) completer
        (prompt-continuation frame) continuation
        (prompt-history-position frame) nil)
  (update-prompt-candidates frame)
  (when (and select-first-p (prompt-candidates frame))
    (setf (prompt-selected frame) 0))
  frame)

(defun set-prompt-text (frame text)
  (setf (prompt-text frame) (subseq text 0 (min (length text) (prompt-limit frame))))
  (update-prompt-candidates frame))

(defun prompt-common-prefix (strings)
  (if (null strings)
      ""
      (reduce (lambda (a b) (subseq a 0 (or (mismatch a b :test #'char-equal)
                                            (min (length a) (length b)))))
              strings)))

(defun complete-prompt (frame)
  "Tab: extend the text to the candidates' common prefix, or cycle them."
  (let* ((candidates (prompt-candidates frame))
         (prefix (prompt-common-prefix candidates)))
    (cond
      ((null candidates))
      ((null (rest candidates))
       (set-prompt-text frame (first candidates)))
      ((> (length prefix) (length (prompt-text frame)))
       (set-prompt-text frame prefix))
      (t
       (setf (prompt-selected frame)
             (mod (1+ (or (prompt-selected frame) -1)) (length candidates))
             (prompt-dirty-p frame) t)))))

(defun move-prompt-selection (frame delta)
  (let ((candidates (prompt-candidates frame)))
    (if candidates
        (setf (prompt-selected frame)
              (mod (+ (or (prompt-selected frame) (if (plusp delta) -1 0)) delta)
                   (length candidates))
              (prompt-dirty-p frame) t)
        ;; With nothing to choose from, the arrows walk this label's history.
        (let* ((history (prompt-history frame))
               (position (prompt-history-position frame))
               (next (if (minusp delta)
                         (min (1- (length history)) (if position (1+ position) 0))
                         (and position (plusp position) (1- position)))))
          (when history
            (setf (prompt-history-position frame) next)
            (set-prompt-text frame (if next (nth next history) "")))))))

(defun prompt-submission (frame)
  (let ((selected (prompt-selected frame)))
    (if selected
        (nth selected (prompt-candidates frame))
        (prompt-text frame))))

(defun remember-prompt-submission (frame text)
  (unless (alexandria:emptyp text)
    (push text (gethash (prompt-label frame) (prompt-histories frame)))))

(defun prompt-ready-p (frame)
  (or (not (prompt-action frame))
      (if (prompt-completer frame) (prompt-selected frame)
          (plusp (length (string-trim " " (prompt-text frame)))))))

(defun submit-prompt (frame)
  (if (prompt-ready-p frame)
      (let ((text (prompt-submission frame)))
        (remember-prompt-submission frame text)
        (values :submit text))
      :continue))

(defun handle-prompt-key-event (frame event)
  "Edit FRAME's prompt for one key press.  Return :CONTINUE, :DISMISS, or
:SUBMIT and the text.  Held keys repeat, unlike M-x, so Backspace can be held."
  (check-type event luv:canvas-key-press-event)
  (let ((key (luv:canvas-key-event-key-name event))
        (character (luv:canvas-key-event-character event))
        (unshifted (luv:canvas-key-event-unshifted-character event))
        (modifiers (luv:canvas-key-event-modifiers event)))
    (cond
      ((or (eq key :escape)
           (and (member :control modifiers) (eql unshifted #\g)))
       (values :dismiss nil))
      ((member key '(:return :keypad-enter)) (submit-prompt frame))
      ((eq key :tab) (complete-prompt frame) (values :continue nil))
      ((eq key :up) (move-prompt-selection frame -1) (values :continue nil))
      ((eq key :down) (move-prompt-selection frame 1) (values :continue nil))
      ((eq key :backspace)
       (let ((text (prompt-text frame)))
         (when (plusp (length text))
           (set-prompt-text frame (subseq text 0 (1- (length text))))))
       (values :continue nil))
      ((and (member :control modifiers) (eql unshifted #\u))
       (set-prompt-text frame "")
       (values :continue nil))
      ((and character (graphic-char-p character)
            (null (intersection '(:control :meta :super) modifiers)))
       (set-prompt-text frame (concatenate 'string (prompt-text frame)
                                           (string character)))
       (values :continue nil))
      (t (values :continue nil)))))

(defun prompt-first-row (frame)
  (max 0 (- (or (prompt-selected frame) 0) (1- +prompt-row-limit+))))

(defun handle-action-prompt-press (frame width x y)
  (let* ((right (- width +prompt-margin+)) (bottom (- (prompt-height frame) 16))
         (row (floor (- y 102) +prompt-row-height+))
         (index (+ row (prompt-first-row frame))))
    (cond ((and (<= +prompt-margin+ x right) (<= 0 row (1- +prompt-row-limit+))
                (< index (length (prompt-candidates frame))))
           (setf (prompt-selected frame) index)
           (submit-prompt frame))
          ((<= (- bottom 38) y bottom)
           (cond ((<= (- right 264) x (- right 146)) :dismiss)
                 ((<= (- right 138) x right) (submit-prompt frame)))))))

(defun draw-action-prompt (pane frame width height)
  (let* ((left +prompt-margin+) (right (- width left)) (bottom (- height 16))
         (style (make-text-style :sans-serif :roman (ui-text-size :body)))
         (text (field-text-tail pane (prompt-text frame) style (- right left 28)))
         (caret (+ left 12 (text-size pane text :text-style style)))
         (start (prompt-first-row frame)))
    (draw-ui-panel pane 0 0 width height)
    (draw-text* pane (prompt-label frame) (+ left 4) 26 :align-y :center
                :text-size (ui-text-size :heading) :text-face :bold :ink (ui-ink :forest))
    (draw-ui-surface pane left 48 right 94 :fill :raised :edge :focus :rim 2 :radius 10)
    (if (and (prompt-completer frame) (zerop (length text)))
        (draw-text* pane "Type to filter…" (+ left 19) 71 :align-y :center :text-style style :ink (ui-ink :muted))
        (draw-text* pane text (+ left 12) 71 :align-y :center :text-style style :ink (ui-ink :text)))
    (draw-rectangle* pane caret 61 (+ caret 2) 81 :ink (ui-ink :accent))
    (loop for name in (nthcdr start (prompt-candidates frame)) for index from start
          for y from 116 by +prompt-row-height+
          for ink = (cdr (assoc name (prompt-swatches frame) :test #'equal))
          repeat +prompt-row-limit+ do
      (when (eql index (prompt-selected frame))
        (draw-analytic-rounded-rectangle* pane left (- y 13) right (+ y 13) :radius 7 :ink (ui-ink :selection-soft)))
      (when ink
        (draw-analytic-rounded-rectangle* pane (+ left 10) (- y 9) (+ left 38) (+ y 9) :radius 5 :ink ink))
      (draw-text* pane (field-text-tail pane name style (- right left 56)) (+ left (if ink 46 12)) y
                  :align-y :center :text-style style :ink (ui-ink :text)))
    (when (> width 400)
      (draw-text* pane (if (prompt-completer frame)
                           (if (prompt-candidates frame) "Click or use arrow keys" "No matches")
                           (format nil "~D / ~D" (length (prompt-text frame)) (prompt-limit frame)))
                  (+ left 4) (- bottom 19) :align-y :center :text-size (ui-text-size :caption) :ink (ui-ink :muted)))
    (draw-ui-action pane (- right 264) (- bottom 38) (- right 146) bottom "Cancel" "Esc" :inset)
    (draw-ui-action pane (- right 138) (- bottom 38) right bottom (prompt-action frame) "Enter"
                    (if (prompt-ready-p frame) :forest :inset))))

(defmethod handle-repaint ((pane prompt-pane) region)
  (declare (ignore region))
  (let ((frame (pane-frame pane)))
    (with-bounding-rectangle* (left top right bottom) pane
      (with-sheet-medium (medium pane)
        (ensure-command-menu-gpu-medium medium))
      (when (prompt-action frame)
        (return-from handle-repaint (draw-action-prompt pane frame (- right left) (- bottom top))))
      (let* ((width (- right left))
             (height (- bottom top))
             (field-y (+ +prompt-margin+ (/ +prompt-field-height+ 2)))
             (label (prompt-label frame))
             (label-width (if (alexandria:emptyp label)
                              0
                              (+ 12 (text-size pane label :text-style *prompt-text-style*))))
             (text (prompt-text frame))
             (text-x (+ +prompt-margin+ 12 label-width))
             (text-width (text-size pane text :text-style *prompt-text-style*)))
        (draw-ui-panel pane 0 0 width height)
        (draw-text* pane label (+ +prompt-margin+ 12) field-y
                    :align-y :center :text-style *prompt-text-style*
                    :ink (ui-ink :accent))
        (draw-text* pane text text-x field-y
                    :align-y :center :text-style *prompt-text-style*
                    :ink (ui-ink :text))
        (draw-rectangle* pane (+ text-x text-width 1) (- field-y 10)
                         (+ text-x text-width 3) (+ field-y 10)
                         :ink (ui-ink :accent))
        (let* ((candidates (prompt-candidates frame))
               (selected (prompt-selected frame))
               (count (length candidates))
               (start (if selected
                          (min (max 0 (- selected (1- +prompt-row-limit+)))
                               (max 0 (- count +prompt-row-limit+)))
                          0)))
          (loop for candidate in (subseq candidates start
                                         (min count (+ start +prompt-row-limit+)))
                for index from start
                for y from (+ +prompt-margin+ +prompt-field-height+ 8)
                  by +prompt-row-height+
                for chosen = (eql index selected)
                do (draw-analytic-rounded-rectangle*
                    pane +prompt-margin+ (+ y 1) (- width +prompt-margin+)
                    (- (+ y +prompt-row-height+) 1)
                    :radius 6
                    :ink (if chosen (ui-ink :selection-soft) (ui-ink :raised)))
                   (draw-text* pane candidate (+ +prompt-margin+ 10)
                               (+ y (/ +prompt-row-height+ 2))
                               :align-y :center :text-style *prompt-text-style*
                               :ink (ui-ink :text))))))))

(defun prepare-prompt (frame)
  "Ensure FRAME's prompt has a complete retained revision for this frame."
  (let ((mirror (command-menu-mirror frame)))
    (if (or (ui-theme-changed-p frame)
            (prompt-dirty-p frame)
            (null (gpu-mirror-prepared-commands mirror)))
        (progn (repaint-gpu-mirror mirror)
               (setf (prompt-dirty-p frame) nil))
        (prepare-gpu-mirror-compositor mirror)))
  frame)

;;; ---------------------------------------------------------------------
;;; Messages.

(defclass message-state ()
  ((message-lines :initform nil :accessor message-lines)
   (message-error-p :initform nil :accessor message-error-p)
   (message-deadline :initform nil :accessor message-deadline
                     :documentation "Internal real time at which it hides, or NIL.")
   (message-width :initform +message-min-width+ :accessor message-width)
   (message-history :initform nil :accessor message-history)))

(defun message-height (frame)
  (+ (* 2 +message-margin+)
     (* +message-line-height+ (max 1 (length (message-lines frame))))))

(defun message-placement (frame width height)
  "Top right, below the status line, as StumpWM's message window."
  (declare (ignore height))
  (let ((pane-width (min (message-width frame) (max 1 (- width 32)))))
    (values (max 0 (- width pane-width 16)) (prompt-top frame)
            pane-width (message-height frame))))

(defun set-message (frame pane lines &key error-p (seconds 5))
  "Show LINES, a string or list of strings, in FRAME's message PANE.  With
SECONDS NIL it stays until replaced or cleared."
  (let* ((lines (if (stringp lines)
                    (uiop:split-string lines :separator '(#\Newline))
                    lines))
         (lines (subseq lines 0 (min (length lines) +message-line-limit+))))
    (setf (message-lines frame) lines
          (message-error-p frame) error-p
          (message-deadline frame)
          (and seconds (+ (get-internal-real-time)
                          (round (* seconds internal-time-units-per-second))))
          (message-width frame)
          (max +message-min-width+
               (min +message-max-width+
                    (+ (* 2 +message-margin+) 16
                       (reduce #'max lines
                               :key (lambda (line)
                                      (text-size pane line
                                                 :text-style *message-text-style*))
                               :initial-value 0)))))
    (push lines (message-history frame))
    (when (> (length (message-history frame)) +message-history-limit+)
      (setf (message-history frame)
            (subseq (message-history frame) 0 +message-history-limit+)))
    lines))

(defun message-expired-p (frame)
  (let ((deadline (message-deadline frame)))
    (and deadline (>= (get-internal-real-time) deadline))))

(defmethod handle-repaint ((pane message-pane) region)
  (declare (ignore region))
  (let ((frame (pane-frame pane)))
    (when (message-lines frame)
      (with-sheet-medium (medium pane)
        (ensure-command-menu-gpu-medium medium))
      (with-bounding-rectangle* (left top right bottom) pane
        (draw-ui-panel pane 0 0 (- right left) (- bottom top))
        (loop for line in (message-lines frame)
              for y from (+ +message-margin+ (/ +message-line-height+ 2))
                by +message-line-height+
              do (draw-text* pane line (+ +message-margin+ 8) y
                             :align-y :center :text-style *message-text-style*
                             :ink (if (message-error-p frame)
                                      (ui-ink :danger)
                                      (ui-ink :text))))))))
