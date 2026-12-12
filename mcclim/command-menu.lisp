(in-package #:mcluv)

;;; M-x is an application instrument, not a game feature.  It reads an
;;; application's existing command tables, retains one searchable snapshot,
;;; and executes the selected command on the frame which owns that vocabulary.
;;; Nothing in this file knows about a luvcraft session or a LUFT viewer.

(defconstant +command-menu-width+ 620)
(defconstant +command-menu-height+ 420)
(defconstant +command-menu-margin+ 18)
(defconstant +command-menu-row-height+ 36)
(defconstant +command-menu-result-limit+ 6)
(defconstant +command-menu-field-top+ 54)
(defconstant +command-menu-field-bottom+ 98)
(defconstant +command-menu-results-top+ 142)
(defconstant +command-menu-query-limit+ 80)
(defconstant +command-menu-viewport-margin+ 24)

(defun field-text-tail (pane text style width)
  (if (<= (text-size pane text :text-style style) width) text
      (loop with lo = 0 with hi = (length text)
            while (< lo hi) for mid = (floor (+ lo hi) 2)
            do (if (> (text-size pane text :start mid :text-style style) width)
                   (setf lo (1+ mid)) (setf hi mid))
            finally (return (subseq text lo)))))

(define-condition command-menu-requires-direct-gpu (error)
  ((object :initarg :object :reader command-menu-non-gpu-object))
  (:report
   (lambda (condition stream)
     (format stream
             "M-x requires retained direct GPU McCLIM media, not ~S."
             (command-menu-non-gpu-object condition)))))

(define-condition command-menu-direct-presentation-violation (error)
  ((reason :initarg :reason :reader command-menu-presentation-violation-reason))
  (:report
   (lambda (condition stream)
     (format stream "M-x violated its direct presentation contract: ~A."
             (command-menu-presentation-violation-reason condition)))))

(defclass command-menu-entry ()
  ((label :initarg :label :reader command-menu-entry-label)
   (command-name :initarg :command-name :reader command-menu-entry-command-name)
   (table :initarg :table :reader command-menu-entry-table)
   (group :initform "More" :accessor entry-group)
   (hint :initform nil :accessor entry-hint)
   (unavailable :initform nil :accessor entry-unavailable)
   (shortcut :initform nil :accessor entry-shortcut))
  (:documentation
   "One cached, executable command-table entry displayed by M-x."))

(defmethod print-object ((entry command-menu-entry) stream)
  (print-unreadable-object (entry stream :type t)
    (format stream "~A -> ~S"
            (command-menu-entry-label entry)
            (command-menu-entry-command-name entry))))

(defgeneric command-menu-tables-for (owner-frame)
  (:documentation
   "Return the command tables whose executable vocabulary M-x shows.

The default is OWNER-FRAME's complete table.  Applications may either pass an
explicit list to MAKE-EMBEDDED-COMMAND-MENU or specialize this protocol when
their semantic layers should remain separately inspectable."))

(defmethod command-menu-tables-for ((owner-frame standard-application-frame))
  (list (frame-command-table owner-frame)))

(defmethod command-menu-tables-for ((owner-frame t))
  (declare (ignore owner-frame))
  nil)

(defgeneric command-menu-groups-for (owner)
  (:documentation "Ordered (title (command &optional hint unavailable-reason) ...) groups.
Only commands in the current vocabulary appear. Unlisted commands go under More.")
  (:method (owner) (declare (ignore owner)) nil))

(defun command-menu-entries-for-tables
    (tables &key owner-frame (inherited nil))
  "Return cached M-x entries read from TABLES.

Each command appears once even when command-table inheritance exposes it in
several layers.  OWNER-FRAME, when supplied, excludes commands which that
application currently disables.  Required arguments are read after selection."
  (let ((entries nil)
        (seen (make-hash-table :test #'eq)))
    (dolist (table tables)
      (map-over-command-table-commands
       (lambda (name)
         (unless (gethash name seen)
           (setf (gethash name seen) t)
           (alexandria:when-let
               ((label
                  (command-line-name-for-command name table :errorp nil)))
             (when (or (null owner-frame)
                       (command-enabled name owner-frame))
               (push (make-instance 'command-menu-entry
                                    :label label
                                    :command-name name
                                    :table table)
                     entries)))))
       table :inherited inherited))
    (sort entries #'string-lessp :key #'command-menu-entry-label)))

(defun matching-command-menu-entries
    (entries query &key (key #'command-menu-entry-label))
  "Return ENTRIES whose labels contain every whitespace-separated query word."
  (let ((words (remove-if #'alexandria:emptyp
                          (uiop:split-string query
                                             :separator '(#\Space #\Tab)))))
    (if (null words)
        entries
        (remove-if-not
         (lambda (entry)
           (let ((label (funcall key entry)))
             (every (lambda (word)
                      (search word label :test #'char-equal))
                    words)))
         entries))))

(defclass mx-command-menu-pane (transparent-gpu-application-pane) ())

(define-ui-themed-pane mx-command-menu-pane)

(defclass command-menu-state ()
  ((owner-frame :initarg :owner-frame :initform nil
                :reader command-menu-owner-frame)
   (command-tables :initarg :command-tables :initform nil
                   :accessor command-menu-command-tables)
   (inherited-p :initarg :inherited :initform nil
                :accessor command-menu-inherited-p)
   ;; Command discovery happens explicitly at construction or refresh time.
   ;; Repaint reads only these cached rows and never invokes application code.
   (entries :initform nil :accessor command-menu-entries)
   (groups :initform nil :accessor command-menu-groups)
   (group-index :initform 0 :accessor command-menu-group-index)
   (results :initform nil :accessor command-menu-results)
   (query :initform "" :accessor command-menu-query)
   (selected :initform 0 :accessor command-menu-selected)
   (window-start :initform 0 :accessor menu-window-start)
   (hover :initform nil :accessor menu-hover)
   (pending-command :initform nil :accessor command-menu-pending-command)
   (argument-values :initform nil :accessor command-menu-argument-values)
   (argument-type :initform nil :accessor command-menu-argument-type)
   (argument-options :initform nil :accessor command-menu-argument-options)
   (argument-error :initform nil :accessor command-menu-argument-error)
   (dirty-p :initform t :accessor command-menu-dirty-p)))

(define-application-frame command-menu
    (standard-application-frame command-menu-state)
  ()
  (:menu-bar nil)
  (:panes
   (sheet (make-pane 'mx-command-menu-pane
                     :background +transparent-ink+
                     :width +command-menu-width+
                     :height +command-menu-height+
                     :min-width +command-menu-width+
                     :min-height +command-menu-height+
                     :max-width +command-menu-width+
                     :max-height +command-menu-height+)))
  ;; A one-pane overlay has no layout job.  Making SHEET the layout also keeps
  ;; an HRACK-PANE (and its opaque McCLIM background) out of the retained GPU
  ;; stream, including the rounded panel's transparent corner samples.
  (:layouts (default sheet)))

(defun update-command-menu-results (frame &key reset-selection-p)
  "Synchronously filter FRAME's cached entries without repainting it."
  (let* ((group (nth (command-menu-group-index frame) (command-menu-groups frame)))
         (entries (if (zerop (command-menu-group-index frame))
                      (command-menu-entries frame)
                      (remove-if-not (lambda (entry) (equal group (entry-group entry))) (command-menu-entries frame))))
         (query (command-menu-query frame))
         (direct (matching-command-menu-entries entries query)))
    (setf (command-menu-results frame)
          (if (or (null (command-menu-groups frame)) (eq direct entries)) direct
              (append direct
                      (matching-command-menu-entries
                       (remove-if (lambda (entry) (member entry direct)) entries) query
                       :key (lambda (entry)
                              (format nil "~A ~A ~A" (command-menu-entry-label entry)
                                      (entry-group entry) (or (entry-hint entry) ""))))))))
  (when reset-selection-p
    (setf (command-menu-selected frame) 0 (menu-window-start frame) 0 (menu-hover frame) nil))
  frame)

(defun refresh-command-menu-entries (frame)
  "Re-read FRAME's application vocabulary outside its repaint method."
  (setf (command-menu-pending-command frame) nil
        (command-menu-argument-values frame) nil
        (command-menu-argument-error frame) nil
        (command-menu-query frame) "")
  (setf (command-menu-entries frame)
        (command-menu-entries-for-tables
         (command-menu-command-tables frame)
         :owner-frame (command-menu-owner-frame frame)
         :inherited (command-menu-inherited-p frame))
        (command-menu-dirty-p frame) t)
  (let ((groups (command-menu-groups-for (command-menu-owner-frame frame)))
        (remaining (command-menu-entries frame)) (ordered nil) (bound nil))
    (dolist (table (command-menu-command-tables frame))
      (map-over-command-table-keystrokes
       (lambda (label gesture item)
         (declare (ignore label))
         (when (eq :command (command-menu-item-type item))
           (let* ((command (command-menu-item-value item))
                  (entry (find (command-name command) remaining :key #'command-menu-entry-command-name))
                  (key (format-gesture gesture)))
             ;; A window binding shadows the same gesture in a gameplay table.
             (when (and entry (null (command-arguments command)) (not (member key bound :test #'equal)))
               (setf (entry-shortcut entry) key))
             (push key bound))))
       table :inherited (command-menu-inherited-p frame)))
    (loop for (title . specs) in groups do
      (loop for (name hint unavailable) in specs
            for entry = (find name remaining :key #'command-menu-entry-command-name)
            when entry do
              (setf (entry-group entry) title (entry-hint entry) hint
                    (entry-unavailable entry) unavailable
                    remaining (remove entry remaining))
              (push entry ordered)))
    (setf (command-menu-entries frame) (nreconc ordered remaining)
          (command-menu-group-index frame) 0
          (command-menu-groups frame)
          (when groups (append '("All") (mapcar #'first groups) (when remaining '("More"))))))
  (update-command-menu-results frame :reset-selection-p t))

(defmethod initialize-instance :after ((frame command-menu-state) &key)
  (unless (command-menu-command-tables frame)
    (setf (command-menu-command-tables frame)
          (command-menu-tables-for (command-menu-owner-frame frame))
          (command-menu-inherited-p frame) t))
  (refresh-command-menu-entries frame))

(defun command-menu-visible-results (frame)
  "Return FRAME's visible result window and its zero-based start index."
  (let* ((results (command-menu-results frame))
         (count (length results))
         (selected (if (plusp count)
                       (mod (command-menu-selected frame) count)
                       0))
         (start (max 0 (- selected (1- +command-menu-result-limit+))
                     (min selected (menu-window-start frame) (- count +command-menu-result-limit+)))))
    (values (subseq results start
                    (min count (+ start +command-menu-result-limit+)))
            start)))

(defun command-menu-selected-command (frame)
  "Return FRAME's selected command name as a command form, or NIL."
  (let ((results (command-menu-results frame)))
    (when results
      (let ((entry (nth (mod (command-menu-selected frame) (length results)) results)))
        (unless (entry-unavailable entry)
          (list (command-menu-entry-command-name entry)))))))

;; A noninteractive ACCEPT stream lets the presentation method own parsing.
;; For Tab, ask that same method's COMPLETE-INPUT function for possibilities;
;; no knowledge of member types, block kinds, pathnames, etc. belongs in M-x.
(defclass command-menu-accept-stream (climi::string-input-stream)
  ((completion-p :initarg :completion-p :initform nil :reader menu-completion-p)
   (text :initarg :string :reader menu-accept-text)))

(defmethod complete-input ((stream command-menu-accept-stream) function
                           &rest options &key &allow-other-keys)
  (declare (ignore options))
  (if (menu-completion-p stream)
      (multiple-value-bind (text success object count possibilities)
          (funcall function (menu-accept-text stream) :possibilities)
        (declare (ignore text success object count))
        (throw 'command-menu-completions (mapcar #'car possibilities)))
      (call-next-method)))

(defun accept-command-menu-argument (frame &key completion-p)
  (let* ((*application-frame* (command-menu-owner-frame frame))
         (text (command-menu-query frame))
         (stream (make-instance 'command-menu-accept-stream :string text
                               :start 0 :end (length text)
                               :completion-p completion-p)))
    (apply #'accept (command-menu-argument-type frame) :stream stream
           :prompt nil
           (alexandria:remove-from-plist
            (command-menu-argument-options frame) :prompt :query-identifier))))

(defun advance-command-menu-arguments (frame)
  "Replay McCLIM's generated parser to the next required ACCEPT.
Earlier typed values are replayed, not reparsed.  The generated LET* therefore
also evaluates dependent presentation types in the proper argument scope.
Named options retain the command's defaults; M-x asks for required arguments."
  (let ((remaining (copy-list (command-menu-argument-values frame)))
        (*application-frame* (command-menu-owner-frame frame)))
    (catch 'command-menu-argument
      (climi::parse-command
       (command-menu-pending-command frame)
       (lambda (stream type &rest options &key &allow-other-keys)
         (declare (ignore stream))
         (if remaining
             (pop remaining)
             (progn
               (setf (command-menu-argument-type frame) type
                     (command-menu-argument-options frame) options
                     (command-menu-query frame) ""
                     (command-menu-results frame) nil
                     (command-menu-argument-error frame) nil)
               (invalidate-command-menu frame)
               (throw 'command-menu-argument (values :continue nil)))))
       (lambda (stream delimiter)
         (declare (ignore stream))
         (when (member delimiter '(:opt :end))
           (throw 'command-menu-argument
             (values :execute
                     (cons (command-menu-pending-command frame)
                           (command-menu-argument-values frame))))))
       nil)
      ;; A command without arguments has a parser with no delimiter calls.
      (values :execute (list (command-menu-pending-command frame))))))

(defun submit-command-menu (frame)
  (if (command-menu-pending-command frame)
      (handler-case
          (let ((value (accept-command-menu-argument frame)))
            (setf (command-menu-argument-values frame)
                  (append (command-menu-argument-values frame) (list value)))
            (advance-command-menu-arguments frame))
        (parse-error (condition)
          (setf (command-menu-argument-error frame) (princ-to-string condition))
          (invalidate-command-menu frame)
          (values :continue nil)))
      (alexandria:if-let ((command (command-menu-selected-command frame)))
        (progn
          (setf (command-menu-pending-command frame) (car command)
                (command-menu-argument-values frame) nil)
          (advance-command-menu-arguments frame))
        (values :continue nil))))

(defun complete-command-menu-argument (frame)
  (handler-case
      (let ((possibilities
              (catch 'command-menu-completions
                (accept-command-menu-argument frame :completion-p t)
                nil)))
        (when possibilities
          (edit-command-menu-query frame (first possibilities))))
    (parse-error () nil)))

(defun menu-tab-width (frame)
  (/ (- +command-menu-width+ (* 2 +command-menu-margin+)) (length (command-menu-groups frame))))

(defun draw-command-menu-row (pane entry top selected-p hovered)
  (let* ((left +command-menu-margin+) (right (- +command-menu-width+ left))
         (y (+ top (/ +command-menu-row-height+ 2)))
         (shortcut (entry-shortcut entry)) (reason (entry-unavailable entry))
         (hint (or (and (or selected-p hovered) reason) (entry-hint entry))))
    (when (or selected-p hovered)
      (draw-analytic-rounded-rectangle* pane left (+ top 1) right (+ top +command-menu-row-height+ -1)
                                        :radius 8 :ink (ui-ink (if selected-p :selection-soft :hover))))
    (draw-text* pane (command-menu-entry-label entry) (+ left 12) y
                :align-y :center :text-size (ui-text-size :body)
                :text-face (if selected-p :bold :roman) :ink (ui-ink (if reason :muted :text)))
    (when reason
      (draw-text* pane "–" (- right 20) y :align-y :center :ink (ui-ink :muted)))
    (when hint
      (draw-text* pane hint 225 y :align-y :center :text-size (ui-text-size :caption)
                  :ink (ui-ink (if (eq hint reason) :decline :muted))))
    (when shortcut
      (let ((width (max 26 (+ 12 (text-size pane shortcut :text-style (make-text-style :sans-serif :roman 12))))))
        (draw-ui-keycap pane shortcut (- right width 10) (- y 10) :width width :height 20)))))

(defun ensure-command-menu-gpu-medium (medium)
  (unless (typep medium 'luv-gpu-medium)
    (error 'command-menu-requires-direct-gpu :object medium))
  medium)

(defmethod handle-repaint ((pane mx-command-menu-pane) region)
  (declare (ignore region))
  (let* ((frame (pane-frame pane))
         (query (command-menu-query frame))
         (results (command-menu-results frame))
         (selected (command-menu-selected frame))
         (margin +command-menu-margin+)
         (right (- +command-menu-width+ margin)))
    (with-bounding-rectangle* (left top right-edge bottom) pane
      (with-sheet-medium (medium pane)
        (ensure-command-menu-gpu-medium medium)
        (draw-ui-panel medium left top right-edge bottom)
        (draw-ui-keycap pane "M-x" margin 17 :width 42 :height 26)
        (draw-text* pane (if (command-menu-pending-command frame)
                             (command-menu-entry-label
                              (find (command-menu-pending-command frame) (command-menu-entries frame)
                                    :key #'command-menu-entry-command-name))
                             "Commands") 72 30
                    :align-y :center :text-size (ui-text-size :heading) :text-face :bold
                    :ink (ui-ink :text))
        (when results
          (draw-text* pane (format nil "~D of ~D" (1+ selected) (length results)) right 30
                      :align-x :right :align-y :center :text-size (ui-text-size :caption)
                      :ink (ui-ink :muted)))
        (draw-ui-surface pane margin +command-menu-field-top+ right +command-menu-field-bottom+
                         :radius 10 :rim 2 :edge :focus :fill :raised)
        (let* ((prompt (if (command-menu-pending-command frame)
                           (format nil "~A: "
                                   (getf (command-menu-argument-options frame)
                                         :prompt))
                           ""))
               (style (make-text-style :sans-serif :roman (ui-text-size :body)))
               (text (field-text-tail pane (concatenate 'string prompt query) style (- right margin 28)))
               (text-x (+ margin 12))
               (text-y (/ (+ +command-menu-field-top+
                              +command-menu-field-bottom+)
                           2))
               (width (text-size pane text :text-style style)))
          (draw-text* pane (if (zerop width) "Search commands…" text) (if (zerop width) (+ text-x 9) text-x) text-y
                      :align-y :center :text-style style :ink (ui-ink (if (zerop width) :muted :text)))
          (draw-rectangle* pane (+ text-x width 2) (- text-y 11)
                           (+ text-x width 4) (+ text-y 11)
                           :ink (ui-ink :focus)))
        (unless (command-menu-pending-command frame)
          (loop for title in (command-menu-groups frame) for i from 0
                for w = (menu-tab-width frame) for x = (+ margin (* i w))
                for active = (= i (command-menu-group-index frame)) do
            (when active
              (draw-analytic-rounded-rectangle* pane x 106 (+ x w) 136 :radius 8 :ink (ui-ink :forest)))
            (draw-text* pane title (+ x (/ w 2)) 121 :align-x :center :align-y :center
                        :text-size (ui-text-size :caption) :text-face :bold
                        :ink (ui-ink (if active :on-accent :muted)))))
        (multiple-value-bind (visible start)
            (command-menu-visible-results frame)
          (loop for entry in visible
                for index from start
                for y from +command-menu-results-top+
                      by +command-menu-row-height+
                do (draw-command-menu-row pane entry y (= index selected) (eql index (menu-hover frame)))))
        (when (null results)
          (draw-text* pane
                      (or (command-menu-argument-error frame)
                          (when (command-menu-pending-command frame)
                            (format nil "~A  ·  Tab completes"
                                    (describe-presentation-type
                                     (command-menu-argument-type frame) nil)))
                          "No matching command") margin
                      (+ +command-menu-results-top+ 20)
                      :align-y :center :text-size (ui-text-size :body)
                      :ink (ui-ink :muted)))
        (unless (command-menu-pending-command frame)
          (draw-text* pane (if (command-menu-groups frame) "Tab to switch groups" "Use arrow keys to choose")
                      margin 385 :align-y :center :text-size (ui-text-size :caption) :ink (ui-ink :muted)))
        (draw-ui-action pane 340 366 461 404 "Cancel" "Esc" :inset)
        (draw-ui-action pane 469 366 right 404 (if (command-menu-pending-command frame) "Accept" "Run")
                        "Enter" (if (or (command-menu-pending-command frame) (command-menu-selected-command frame))
                                    :forest :inset))))))

(defun command-menu-mirror (frame &key (errorp t))
  "Return FRAME's embedded direct-GPU mirror."
  (let* ((sheet (frame-top-level-sheet frame))
         (mirror (and sheet (sheet-direct-mirror sheet))))
    (cond ((typep mirror 'luv-gpu-mirror) mirror)
          (errorp
           (error 'command-menu-requires-direct-gpu :object mirror))
          (t nil))))

(defun validate-command-menu-direct-presentation (frame)
  "Assert FRAME contains analytic/text GPU media and no rasterized image path."
  (let* ((mirror (command-menu-mirror frame))
         (sheet (mirror-sheet mirror)))
    (when (mirror-texture mirror)
      (error 'command-menu-direct-presentation-violation
             :reason "the embedded mirror acquired a backing texture"))
    (dolist (painted-sheet (gpu-sheet-paint-order sheet))
      (let ((medium (gpu-sheet-presentation-medium painted-sheet)))
        (when (and (typep medium 'luv-gpu-medium)
                   (gpu-medium-fallback-report medium))
          (error 'command-menu-direct-presentation-violation
                 :reason
                 (format nil "~S used decomposed primitive fallbacks"
                         painted-sheet)))))
    (when (find-if (lambda (command)
                     (typep command 'gpu-prepared-image-command))
                   (gpu-mirror-prepared-commands mirror))
      (error 'command-menu-direct-presentation-violation
             :reason "a rasterized image command reached the prepared stream"))
    frame))

(defun repaint-command-menu (frame)
  "Synchronously rebuild and publish FRAME's retained semantic GPU stream.

An embedded GPU mirror performs no drawable acquisition, command submission,
readback, or GPU wait here.  It snapshots and uploads the complete semantic
revision for replay by the owning application's next presentation pass."
  (alexandria:when-let ((mirror (command-menu-mirror frame :errorp nil)))
    (unless (mirror-embedded-p mirror)
      (error 'command-menu-requires-direct-gpu :object mirror))
    (repaint-gpu-mirror mirror)
    (validate-command-menu-direct-presentation frame)
    (setf (command-menu-dirty-p frame) nil))
  frame)

(defun invalidate-command-menu (frame)
  "Mark FRAME changed and synchronously repaint it when it is realized."
  (setf (command-menu-dirty-p frame) t)
  (repaint-command-menu frame))

(defun prepare-command-menu (frame)
  "Ensure FRAME has a complete retained revision for direct composition."
  (let ((mirror (command-menu-mirror frame)))
    (if (or (ui-theme-changed-p frame)
            (command-menu-dirty-p frame)
            (null (gpu-mirror-prepared-commands mirror)))
        (repaint-command-menu frame)
        ;; Static semantic media must still observe live shader revisions.
        (prepare-gpu-mirror-compositor mirror)))
  frame)

(defun command-menu-panel-scale (viewport-extent)
  (destructuring-bind (viewport-width viewport-height) viewport-extent
    (min 1.0
         (/ (max 1.0 (- viewport-width
                        (* 2 +command-menu-viewport-margin+)))
            +command-menu-width+)
         (/ (max 1.0 (- viewport-height
                        (* 2 +command-menu-viewport-margin+)))
            +command-menu-height+))))

(defun command-menu-screen-state (frame viewport-logical-extent)
  "Return a centered affine state measured in destination logical pixels.

At scale one, one command-menu coordinate occupies one logical pixel in the
game viewport.  The final direct render therefore receives the destination's
native pixel density automatically: a 2x drawable evaluates every analytic
edge and Slug glyph at twice the samples without a raster upscale."
  (declare (ignore frame))
  (destructuring-bind (viewport-width viewport-height)
      viewport-logical-extent
    (let* ((scale (command-menu-panel-scale viewport-logical-extent))
           (half-width (/ (* +command-menu-width+ scale) viewport-width))
           (half-height (/ (* +command-menu-height+ scale) viewport-height)))
      (make-array
       12 :element-type 'single-float
       :initial-contents
       (mapcar (lambda (value) (coerce value 'single-float))
               (list 0.0 0.0 0.0 1.0
                     half-width 0.0 0.0 0.0
                     0.0 half-height 0.0 0.0))))))

(defun command-menu-local-coordinate
    (frame pointer-x pointer-y viewport-logical-extent)
  "Map a destination-logical pointer to FRAME coordinates, or return NIL."
  (declare (ignore frame))
  (destructuring-bind (viewport-width viewport-height)
      viewport-logical-extent
    (let* ((scale (command-menu-panel-scale viewport-logical-extent))
           (display-width (* +command-menu-width+ scale))
           (display-height (* +command-menu-height+ scale))
           (left (* 0.5 (- viewport-width display-width)))
           (top (* 0.5 (- viewport-height display-height))))
      (when (and (<= left pointer-x (+ left display-width))
                 (<= top pointer-y (+ top display-height)))
        (values (/ (- pointer-x left) scale)
                (/ (- pointer-y top) scale))))))

(defun move-command-menu-selection (frame delta)
  (let ((count (length (command-menu-results frame))))
    (when (plusp count)
      (setf (menu-hover frame) nil
            (command-menu-selected frame)
            (mod (+ (command-menu-selected frame) delta) count)
            (menu-window-start frame) (nth-value 1 (command-menu-visible-results frame)))
      (invalidate-command-menu frame)))
  frame)

(defun edit-command-menu-query (frame query)
  (setf (command-menu-query frame) query)
  (unless (command-menu-pending-command frame)
    (update-command-menu-results frame :reset-selection-p t))
  (setf (command-menu-argument-error frame) nil)
  (invalidate-command-menu frame))

(defun select-command-group (frame index)
  (setf (command-menu-group-index frame) index)
  (edit-command-menu-query frame ""))

(defun handle-command-menu-key-event (frame event)
  "Handle one portable key press and return ACTION and optional COMMAND.

ACTION is :CONTINUE, :DISMISS, or :EXECUTE.  This function never calls the
application command while it is updating or repainting M-x; the host dismisses
its modal surface first and passes COMMAND to EXECUTE-COMMAND-MENU-COMMAND."
  (check-type event luv:canvas-key-press-event)
  (when (and (luv:canvas-key-event-repeat-p event)
             (not (member (luv:canvas-key-event-key-name event) '(:up :down :backspace))))
    (return-from handle-command-menu-key-event (values :continue nil)))
  (let ((key (luv:canvas-key-event-key-name event))
        (character (luv:canvas-key-event-character event)))
    (case key
      (:escape (values :dismiss nil))
      ((:return :keypad-enter)
       (submit-command-menu frame))
      (:tab
       (cond ((command-menu-pending-command frame) (complete-command-menu-argument frame))
             ((command-menu-groups frame)
              (select-command-group frame (mod (+ (command-menu-group-index frame)
                                                  (if (member :shift (luv:canvas-key-event-modifiers event)) -1 1))
                                               (length (command-menu-groups frame))))))
       (values :continue nil))
      (:up
       (move-command-menu-selection frame -1)
       (values :continue nil))
      (:down
       (move-command-menu-selection frame 1)
       (values :continue nil))
      (:backspace
       (let ((query (command-menu-query frame)))
         (when (plusp (length query))
           (edit-command-menu-query
            frame (subseq query 0 (1- (length query))))))
       (values :continue nil))
      (t
       (when (and character (graphic-char-p character)
                  (null (intersection
                         '(:control :meta :super)
                         (luv:canvas-key-event-modifiers event)))
                  (< (length (command-menu-query frame))
                     +command-menu-query-limit+))
         (edit-command-menu-query
          frame
          (concatenate 'string (command-menu-query frame)
                       (string character))))
       (values :continue nil)))))

(defun command-menu-row-at (frame x y)
  (when (and (<= +command-menu-margin+ x (- +command-menu-width+ +command-menu-margin+))
             (>= y +command-menu-results-top+))
    (let ((row (floor (- y +command-menu-results-top+)
                      +command-menu-row-height+)))
      (multiple-value-bind (visible start)
          (command-menu-visible-results frame)
        (when (< row (length visible)) (+ start row))))))

(defun handle-command-menu-pointer-press (frame x y button)
  "Select the result row at local X,Y and return ACTION and COMMAND."
  (when (eq button :left)
    (let ((index (command-menu-row-at frame x y)))
      (cond ((and (<= 366 y 404) (<= 340 x 461)) (return-from handle-command-menu-pointer-press :dismiss))
            ((or index (and (<= 366 y 404) (<= 469 x 602)))
             (when index (move-command-menu-selection frame (- index (command-menu-selected frame))))
             (return-from handle-command-menu-pointer-press (submit-command-menu frame)))
            ((and (command-menu-groups frame) (not (command-menu-pending-command frame))
                  (<= 106 y 136) (<= +command-menu-margin+ x) (< x 602))
             (select-command-group frame (floor (- x +command-menu-margin+) (menu-tab-width frame)))))))
  (values :continue nil))

(defun execute-command-menu-command
    (frame command &key before-execute)
  "Execute COMMAND on FRAME's owner, after optional BEFORE-EXECUTE.

The owner is captured first so BEFORE-EXECUTE may destroy FRAME while removing
the modal surface.  Application commands therefore never run underneath M-x."
  (when command
    (let ((owner (command-menu-owner-frame frame)))
      (when before-execute (funcall before-execute))
      (execute-frame-command owner command))))

(defun make-embedded-command-menu
    (owner-frame canvas context device
     &key command-tables (inherited (null command-tables)) (title "M-x"))
  "Create OWNER-FRAME's retained direct-GPU M-x surface on CANVAS.

The returned frame owns no native window and no raster backing texture.  Its
prepared semantic commands are replayed by the host application's existing
GPU pass."
  (let* ((port (find-port :server-path '(:luv-gpu)))
         (manager (or (first (climi::frame-managers port))
                      (make-instance 'luv-frame-manager :port port)))
         (frame
           (let ((*embedded-mirror-target* canvas)
                 (*embedded-mirror-context* context)
                 (*embedded-mirror-device* device))
             (make-application-frame
              'command-menu :frame-manager manager :enable t
              :owner-frame owner-frame
              :command-tables command-tables
              :inherited inherited))))
    (setf (frame-pretty-name frame) title)
    (make-gpu-frame-background-transparent frame)
    (handler-case
        (let ((mirror (command-menu-mirror frame)))
          (unless (and (mirror-embedded-p mirror)
                       (null (mirror-texture mirror)))
            (error 'command-menu-requires-direct-gpu :object mirror))
          ;; Publish one complete initial revision before the host attaches its
          ;; compositor.  This is an embedded upload only, never a drawable or
          ;; queue wait.
          (repaint-command-menu frame)
          frame)
      (error (condition)
        (unless (eq :disowned (frame-state frame))
          (destroy-frame frame))
        (error condition)))))

(defun destroy-command-menu (frame)
  "Release FRAME's mirror, retained buffers, and McCLIM frame ownership."
  (check-type frame command-menu)
  (unless (eq :disowned (frame-state frame))
    (destroy-frame frame))
  nil)
