(defpackage #:luv.workbench.tests
  (:use #:cl)
  (:import-from #:parachute
                #:define-test #:true #:false #:is #:fail)
  (:local-nicknames (#:workbench #:luv.workbench)
                    (#:mcluv #:mcluv)
                    (#:luv #:luv)))

(in-package #:luv.workbench.tests)

(defclass test-application (workbench:workbench-application)
  ((suspensions :initform nil :accessor test-suspensions)
   (resumptions :initform nil :accessor test-resumptions)))

(defmethod workbench:suspend-workbench-application-input
    ((application test-application))
  (let ((token (list :suspension)))
    (push token (test-suspensions application))
    token))

(defmethod workbench:resume-workbench-application-input
    ((application test-application) token)
  (push token (test-resumptions application)))

(defclass test-mirror (mcluv:luv-mirror)
  ((event-action :initform nil :accessor test-mirror-event-action)))

(defmethod luv:handle-canvas-event
    ((mirror test-mirror) canvas event)
  (declare (ignore canvas))
  (alexandria:when-let ((action (test-mirror-event-action mirror)))
    (funcall action event))
  nil)

(defclass test-workbench (workbench:workbench)
  ((hit-kind :initform nil :accessor test-hit-kind)))

(defmethod workbench::workbench-event-hits-layer-p
    ((shell test-workbench) layer event target)
  (declare (ignore event target))
  (eq (test-hit-kind shell) (workbench:workbench-layer-kind layer)))

(defun make-test-workbench ()
  (let* ((application (make-instance 'test-application))
         (canvas (make-instance 'luv:canvas))
         (events nil)
         (mirror (make-instance 'test-mirror :sheet nil :target canvas
                                             :embedded-p t))
         (layers
           (mapcar
            (lambda (kind)
              (make-instance 'workbench::workbench-layer
                             :kind kind
                             :pane (make-instance 'clim:basic-pane)))
            '(:passive :modeless :transient :modal)))
         (shell
           (make-instance
            'test-workbench :application application :frame nil :mirror mirror
            :compositor nil :layers layers
            :downstream-handler
            (lambda (ignored-canvas event)
              (declare (ignore ignored-canvas))
              (push event events)))))
    (values shell application canvas (lambda () events) mirror)))

(defun key-event (class key)
  (make-instance class :timestamp 0 :key-name key))

(defun button-event (class button)
  (make-instance class :timestamp 0 :x 12 :y 14 :button button))

(defun set-layer-visible (shell kind visible-p)
  (setf (workbench:workbench-layer-visible-p
         (workbench:workbench-layer shell kind))
        visible-p))

(define-test fixed-passive-layer-owns-status-layout
  (let* ((application (make-instance 'test-application))
         (mcluv::*status-bar-construction-width* 900)
         (frame
           (clim:make-application-frame
            'workbench::workbench-frame
            :application application :owner application
            :logical-width 900 :worktree nil))
         (bar (make-instance 'mcluv::status-bar-pane))
         (passive
           (make-instance 'workbench::workbench-layer-pane
                          :kind :passive :contents (list bar)))
         (layers
           (list passive
                 (make-instance 'workbench::workbench-layer-pane
                                :kind :modeless)
                 (make-instance 'workbench::workbench-layer-pane
                                :kind :transient)
                 (make-instance 'workbench::workbench-layer-pane
                                :kind :modal)))
         (layout (make-instance 'workbench::workbench-layout-pane
                                :contents layers)))
    (declare (ignore layout))
    (true (typep frame 'mcluv:status-bar))
    (true (typep frame 'mcluv::command-menu-state))
    (true (typep frame 'mcluv::source-update-state))
    (true (typep frame 'mcluv::metabar-state))
    (true (typep frame 'luv.lobby.mcclim::lobby-hud-state))
    (is eq passive (clim:sheet-parent bar))
    (true (equal '(:passive :modeless :transient :modal)
                 (mapcar #'workbench::workbench-layer-pane-kind
                         layers)))
    (clim:allocate-space passive 900 600)
    (multiple-value-bind (x1 y1 x2 y2)
        (clim:bounding-rectangle* (clim:sheet-region bar))
      (true (equal '(0 0 900 28) (list x1 y1 x2 y2))))))

(define-test fixed-modal-layer-owns-command-and-source-panes
  (let* ((command (make-instance 'mcluv::mx-command-menu-pane))
         (source (make-instance 'mcluv::source-update-pane))
         (modal
           (make-instance 'workbench::workbench-layer-pane
                          :kind :modal :contents (list command source))))
    (clim:allocate-space modal 900 700)
    (is eq modal (clim:sheet-parent command))
    (is eq modal (clim:sheet-parent source))
    (multiple-value-bind (x1 y1 x2 y2)
        (clim:bounding-rectangle* (clim:sheet-region command))
      (true (equal '(0 0 620 420) (list x1 y1 x2 y2))))
    (multiple-value-bind (x y)
        (clim:transform-position
         (clim:sheet-delta-transformation command modal) 0 0)
      (true (equal '(140 140) (list x y))))
    (multiple-value-bind (x y)
        (clim:transform-position
         (clim:sheet-delta-transformation source modal) 0 0)
      (true (equal '(70 40) (list x y))))))

(define-test fixed-modeless-and-transient-layers-own-lobby-and-metabar
  (let* ((lobby (make-instance 'luv.lobby.mcclim::lobby-hud-pane))
         (metabar
           (make-instance
            'mcluv::metabar-pane
            :region (clim:make-bounding-rectangle 0 0 460 480)))
         (modeless
           (make-instance 'workbench::workbench-layer-pane
                          :kind :modeless :contents (list lobby)))
         (transient
           (make-instance 'workbench::workbench-layer-pane
                          :kind :transient :contents (list metabar))))
    (clim:allocate-space modeless 900 700)
    (clim:allocate-space transient 900 700)
    (is eq modeless (clim:sheet-parent lobby))
    (is eq transient (clim:sheet-parent metabar))
    (multiple-value-bind (x y)
        (clim:transform-position
         (clim:sheet-delta-transformation lobby modeless) 0 0)
      ;; Bottom-left, with room above the card for a join list.
      (true (equal '(16 488) (list x y))))
    (multiple-value-bind (x y)
        (clim:transform-position
         (clim:sheet-delta-transformation metabar transient) 0 0)
      (true (equal '(-460 124) (list x y))))))

(define-test tall-metabar-fits-the-transient-layer-at-native-density
  (let* ((metabar (make-instance 'mcluv::metabar-pane
                                :region (clim:make-bounding-rectangle 0 0 460 1152)))
         (layer (make-instance 'workbench::workbench-layer-pane
                              :kind :transient :contents (list metabar))))
    (dolist (height '(600 700 1400))
      (clim:allocate-space layer 1000 height)
      (let ((transform (clim:sheet-delta-transformation metabar layer)))
        (multiple-value-bind (x1 y1 x2 y2)
            (clim:bounding-rectangle*
             (clim:transform-region transform (clim:sheet-region metabar)))
          ;; Even while slid offscreen, every row fits vertically. Scaling
          ;; is a sheet transform, not a smaller/rasterized logical panel.
          (true (<= mcluv::+status-bar-height+ y1 y2 height))
          (true (<= (- x2 x1) 460))
          (is = 1152 (clim:bounding-rectangle-height (clim:sheet-region metabar))))
        (multiple-value-bind (x y) (clim:transform-position transform 230 576)
          (multiple-value-bind (u v) (clim:untransform-position transform x y)
            (true (< (abs (- u 230)) 1e-3))
            (true (< (abs (- v 576)) 1e-3))))))))

(define-test layer-state-is-semantic-not-numeric-priority
  (multiple-value-bind (shell application canvas events) (make-test-workbench)
    (declare (ignore application canvas events))
    (set-layer-visible shell :passive t)
    (false (workbench:workbench-active-layer shell))
    (set-layer-visible shell :modeless t)
    (is eq :modeless
        (workbench:workbench-layer-kind
         (workbench:workbench-active-layer shell)))
    (set-layer-visible shell :transient t)
    (is eq :transient
        (workbench:workbench-layer-kind
         (workbench:workbench-active-layer shell)))
    (set-layer-visible shell :modal t)
    (is eq :modal
        (workbench:workbench-layer-kind
         (workbench:workbench-active-layer shell)))))

(define-test transparent-layer-root-is-not-an-authored-hit
  (let* ((root (make-instance 'workbench::workbench-layout-pane))
         (child (make-instance 'clim:basic-pane))
         (layer (make-instance 'workbench::workbench-layer
                               :kind :modeless :pane root))
         (shell (make-instance 'workbench:workbench
                               :application nil :frame nil :mirror nil
                               :compositor nil :layers (list layer)
                               :downstream-handler nil)))
    (clim:sheet-adopt-child root child)
    (false (workbench::workbench-event-hits-layer-p shell layer nil root))
    (true (workbench::workbench-event-hits-layer-p shell layer nil child))))

(define-test shell-first-routing-obeys-layer-behavior
  (multiple-value-bind (shell application canvas events) (make-test-workbench)
    (let ((press (button-event 'luv:canvas-pointer-button-press-event :left)))
      ;; Passive never stops application input.
      (set-layer-visible shell :passive t)
      (luv:handle-canvas-event shell canvas press)
      (true (= 1 (length (funcall events))))
      (false (workbench:workbench-input-suspended-p shell))
      (false (test-suspensions application))
      ;; Modeless consumes only McCLIM hits in its own sheet tree.
      (set-layer-visible shell :modeless t)
      (setf (test-hit-kind shell) nil)
      (luv:handle-canvas-event shell canvas press)
      (true (= 2 (length (funcall events))))
      (setf (test-hit-kind shell) :modeless)
      (luv:handle-canvas-event shell canvas press)
      (true (= 2 (length (funcall events))))
      ;; Modal captures independently of hit result.
      (set-layer-visible shell :modal t)
      (setf (test-hit-kind shell) nil)
      (luv:handle-canvas-event shell canvas press)
      (true (= 2 (length (funcall events)))))))

(define-test transient-outside-press-dismisses-and-swallows-release
  (multiple-value-bind (shell application canvas events) (make-test-workbench)
    (declare (ignore application))
    (set-layer-visible shell :transient t)
    (setf (test-hit-kind shell) nil)
    (luv:handle-canvas-event
     shell canvas
     (button-event 'luv:canvas-pointer-button-press-event :left))
    (false (workbench:workbench-layer-visible-p
            (workbench:workbench-layer shell :transient)))
    (luv:handle-canvas-event
     shell canvas
     (button-event 'luv:canvas-pointer-button-release-event :left))
    (false (funcall events))))

(define-test opening-interactive-ui-clears-held-input-and-swallows-release
  (multiple-value-bind (shell application canvas events) (make-test-workbench)
    (let ((press (key-event 'luv:canvas-key-press-event :w))
          (release (key-event 'luv:canvas-key-release-event :w)))
      (luv:handle-canvas-event shell canvas press)
      (workbench:show-workbench-layer shell :modeless)
      (true (workbench:workbench-input-suspended-p shell))
      (true (= 1 (length (test-suspensions application))))
      ;; Higher interactive state takes focus without acquiring a second
      ;; application token; hiding it restores the next semantic layer.
      (workbench:show-workbench-layer shell :modal)
      (true (= 1 (length (test-suspensions application))))
      (workbench:hide-workbench-layer shell :modal)
      (is eq :modeless
          (workbench:workbench-layer-kind
           (workbench:workbench-active-layer shell)))
      (true (workbench:workbench-input-suspended-p shell))
      (workbench:hide-workbench-layer shell :modeless)
      (luv:handle-canvas-event shell canvas release)
      (true (= 1 (length (funcall events))))
      (true (= 1 (length (test-resumptions application)))))))

(define-test shell-consumed-press-cannot-orphan-release-after-layer-closes
  (multiple-value-bind (shell application canvas events mirror)
      (make-test-workbench)
    (declare (ignore application))
    (workbench:show-workbench-layer shell :modal)
    ;; Model the authored action in the real synchronous mirror dispatch: it
    ;; closes its own final interactive layer while handling the press.
    (setf (test-mirror-event-action mirror)
          (lambda (event)
            (when (typep event 'luv:canvas-key-press-event)
              (workbench:hide-workbench-layer shell :modal))))
    (luv:handle-canvas-event
     shell canvas (key-event 'luv:canvas-key-press-event :escape))
    (false (workbench:workbench-active-layer shell))
    (luv:handle-canvas-event
     shell canvas (key-event 'luv:canvas-key-release-event :escape))
    (false (funcall events))
    (true (zerop (hash-table-count
                  (workbench::workbench-shell-held-input shell))))))

(define-test closing-transient-can-finish-visually-without-owning-input
  (multiple-value-bind (shell application canvas events) (make-test-workbench)
    (declare (ignore application))
    (workbench:show-workbench-layer shell :transient)
    (luv:handle-canvas-event
     shell canvas (key-event 'luv:canvas-key-press-event :escape))
    (setf (workbench::workbench-metabar-open-p shell) t
          (workbench::workbench-metabar-slide shell) 0.5d0)
    (workbench::%close-workbench-metabar shell)
    (true (workbench:workbench-layer-visible-p
           (workbench:workbench-layer shell :transient)))
    (false (workbench:workbench-active-layer shell))
    (false (workbench:workbench-input-suspended-p shell))
    (luv:handle-canvas-event
     shell canvas (key-event 'luv:canvas-key-release-event :escape))
    (false (funcall events))))

(define-test stop-controller-closes-workbench-admission-atomically
  (let ((controller (luv:make-stop-controller :name "workbench admission"))
        (published-p nil)
        (attachment (list :workbench)))
    (luv:call-with-stop-controller controller (lambda () :stopped))
    (fail
     (luv:call-with-running-stop-controller
      controller (lambda () (setf published-p t))
      :attachment attachment)
     'luv:application-attachment-closed)
    (false published-p)))

(defclass lifecycle-canvas (luv:canvas)
  ((events :initarg :events :reader lifecycle-events)))

(defmethod luv:request-canvas-frame ((canvas lifecycle-canvas) function)
  (push :fence (car (lifecycle-events canvas)))
  (funcall function 0))

(defclass lifecycle-application (test-application)
  ((canvas :initarg :canvas :reader lifecycle-application-canvas)
   (context :initform (make-instance 'luv:canvas-context)
            :reader lifecycle-application-context)
   (controller :initform (luv:make-stop-controller :name "lifecycle fixture")
               :reader lifecycle-application-controller)))

(defmethod workbench:workbench-application-canvas
    ((application lifecycle-application))
  (lifecycle-application-canvas application))

(defmethod workbench:workbench-application-context
    ((application lifecycle-application))
  (lifecycle-application-context application))

(defmethod workbench:workbench-application-stop-controller
    ((application lifecycle-application))
  (lifecycle-application-controller application))

(defclass lifecycle-workbench (workbench:workbench)
  ((events :initarg :events :reader lifecycle-workbench-events)))

(defmethod workbench:quiesce-workbench ((shell lifecycle-workbench))
  (push :quiesce (car (lifecycle-workbench-events shell)))
  shell)

(defmethod workbench::release-workbench-resources
    ((shell lifecycle-workbench))
  (push :release (car (lifecycle-workbench-events shell)))
  shell)

(define-test quiescence-precedes-fence-and-resources-release-before-device-owner
  (let* ((events (list nil))
         (canvas (make-instance 'lifecycle-canvas :events events))
         (application (make-instance 'lifecycle-application :canvas canvas))
         (shell
           (make-instance
            'lifecycle-workbench :application application :frame nil
            :mirror nil :compositor nil :layers nil :downstream-handler
            :application :events events)))
    (setf (luv:canvas-event-handler canvas) shell)
    (sb-thread:with-mutex (workbench::*application-workbenches-lock*)
      (setf (gethash application workbench::*application-workbenches*) shell))
    (workbench:stop-workbench shell)
    (true (equal '(:quiesce :fence :release) (nreverse (car events))))
    (is eq :application (luv:canvas-event-handler canvas))
    (false (workbench:application-workbench application))))

(define-test starting-an-attached-application-does-not-construct-a-second-shell
  (let* ((events (list nil))
         (canvas (make-instance 'lifecycle-canvas :events events))
         (application (make-instance 'lifecycle-application :canvas canvas))
         (shell
           (make-instance
            'lifecycle-workbench :application application :frame nil
            :mirror nil :compositor nil :layers nil :downstream-handler
            :application :events events)))
    (unwind-protect
         (progn
           (sb-thread:with-mutex (workbench::*application-workbenches-lock*)
             (setf (gethash application workbench::*application-workbenches*)
                   shell))
           (is eq shell (workbench:start-workbench application))
           (false (car events)))
      (sb-thread:with-mutex (workbench::*application-workbenches-lock*)
        (remhash application workbench::*application-workbenches*)))))

;;; The prompt reads a line as state fed by key events; nothing here paints.

(defclass test-prompt (mcluv:prompt-state) ())

(defun prompt-key (prompt key-name character &key modifiers (unshifted character))
  (mcluv:handle-prompt-key-event
   prompt (make-instance 'luv:canvas-key-press-event
                         :timestamp 0 :key-name key-name :modifiers modifiers
                         :character character :unshifted-character unshifted
                         :repeat-p nil)))

(defun prompt-type (prompt string)
  (loop for character across string
        do (prompt-key prompt :x character)))

(define-test action-prompts-submit-only-valid-choices-or-bounded-text
  (let ((prompt (make-instance 'test-prompt)))
    (mcluv:open-prompt prompt :action "Wear"
                       :completer (lambda (text)
                                    (remove-if-not (lambda (name) (search text name)) '("rust" "rose" "fern"))))
    (prompt-type prompt "r")
    (is equal '(:submit "rose") (multiple-value-list (mcluv::handle-action-prompt-press prompt 520 40 144)))
    (prompt-type prompt "z")
    (is eq :continue (prompt-key prompt :return nil))
    (mcluv:open-prompt prompt :action "Share" :limit 4)
    (is eq :continue (prompt-key prompt :return nil))
    (prompt-type prompt "Tower")
    (is equal '(:submit "Towe") (multiple-value-list (prompt-key prompt :return nil)))))

(define-test prompt-completes-submits-and-remembers
  (let ((prompt (make-instance 'test-prompt))
        (names '("select" "send-escape" "terminal")))
    (flet ((complete (text)
             (remove-if-not (lambda (name) (uiop:string-prefix-p text name)) names)))
      (mcluv:open-prompt prompt :label ":" :completer #'complete)
      (is equal names (mcluv:prompt-candidates prompt))
      (prompt-type prompt "s")
      (is equal '("select" "send-escape") (mcluv:prompt-candidates prompt))
      ;; Tab extends to what the candidates share, then completes one.
      (prompt-key prompt :tab nil)
      (is string= "se" (mcluv:prompt-text prompt))
      (prompt-type prompt "l")
      (prompt-key prompt :tab nil)
      (is string= "select" (mcluv:prompt-text prompt))
      (prompt-type prompt " 3")
      (prompt-key prompt :backspace nil)
      (prompt-type prompt "4")
      (is equal '(:submit "select 4")
          (multiple-value-list (prompt-key prompt :return nil)))
      ;; Reopened with the same label, Up recalls the line.
      (mcluv:open-prompt prompt :label ":")
      (prompt-key prompt :up nil)
      (is string= "select 4" (mcluv:prompt-text prompt)))))

(define-test prompt-dismisses-on-escape-and-control-g
  (let ((prompt (make-instance 'test-prompt)))
    (mcluv:open-prompt prompt :label "eval:")
    (prompt-type prompt "(+ 1 2)")
    (is eq :dismiss (prompt-key prompt :escape nil))
    (is eq :dismiss (prompt-key prompt :g (code-char 7)
                                :modifiers '(:control) :unshifted #\g))
    ;; Control chords never type into the line.
    (prompt-key prompt :u (code-char 21) :modifiers '(:control) :unshifted #\u)
    (is string= "" (mcluv:prompt-text prompt))))

(defclass bottom-band-application () ())

(defmethod workbench:workbench-bottom-band ((application bottom-band-application) width)
  ;; A 500-wide band reaching 96 above the bottom, as Luvcraft's hotbar does.
  (declare (ignore width))
  (values 500 96))

(define-test the-lobby-card-rises-over-a-bottom-band-it-would-meet
  (let ((application (make-instance 'bottom-band-application)))
    ;; Wide enough that the band starts right of the card: the usual margin.
    (is = 16 (workbench::lobby-bottom-margin application 1400))
    ;; Narrower, the band would run under the card's right edge.
    (is = 104 (workbench::lobby-bottom-margin application 1000))
    ;; An application with no band keeps the margin at any width.
    (is = 16 (workbench::lobby-bottom-margin nil 800))))
