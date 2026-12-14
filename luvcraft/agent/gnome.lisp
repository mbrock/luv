(in-package #:luvcraft.agent)

;;; The gnome: an agent with a body (#5JDNKF), not a block (#V9DHV5).
;;;
;;; A gnome occupies a discrete world cell but is not a block.  The cell is
;;; semantic state -- where this agent stands -- while its animated,
;;; camera-facing figure is an independently rendered scene object.  Focusing
;;; it is how you talk to it: the view leans in the way it does for a wall, the
;;; keys become a prompt line at the bottom of the screen, and RET asks.  The
;;; gnome then thinks, and its thinking shows above its head as a bubble: a
;;; matte rounded cassette standing in the world, drawn through McCLIM as a
;;; world widget (in the scene, with relief).  Each
;;; tool call is the next cassette, and pushes the ones before it upward.
;;; When the gnome talks -- the SAY command, which is a tool like any other --
;;; it is not a cassette but a title at the bottom of the view, the way an NPC
;;; line is subtitled.

(defparameter *gnome-name* "gnome")

;;; The lengths below, like everything in the shader that draws him, are in
;;; figure units: the frame the gnome is laid out in, where his hat reaches
;;; GNOME-HAT-HEIGHT whatever his stature.  GNOME-STATURE is the one place
;;; the world's scale enters, so it multiplies all of them.

(defparameter *gnome-body-centre* 0.85
  "The height above his feet of the centre of the gnome's bounding sphere.

The shader's marcher agrees with this number; moving one moves both.")

(defparameter *gnome-body-margin* 0.05
  "Slack added to the computed bounding radius, for the rim light and for
the fillets that push a weld a little outside the parts it joins.")

(defparameter *gnome-face-height* 0.94
  "The height of the gnome's eyes above his feet.

What looks at a gnome is aimed here.  It is not the top of him: aiming a
conversation at the top of a gnome frames his hat.")

(defun gnome-stature ()
  "How many world cells one figure unit is, from the GNOME-STATURE knob."
  (float luvcraft.shaders::*gnome-stature* 1.0))

(defun gnome-figure-radius ()
  "The radius, in figure units, of a sphere about *GNOME-BODY-CENTRE* that
holds every part of the gnome the knobs are currently asking for.

The billboard is a conservative proxy and nothing outside it is drawn, so
this has to be recomputed rather than assumed: a hat raised past a fixed
radius does not overflow, it comes out sliced flat across the top.  Each
term is the extreme of one part -- how far out it reaches and how high it
sits -- and the sphere is the largest of them."
  (macrolet ((knob (name) `(float (symbol-value ',name) 1.0)))
    (let ((hat-height (knob luvcraft.shaders::*gnome-hat-height*))
          (hat-flare (knob luvcraft.shaders::*gnome-hat-flare*))
          (hat-lean (knob luvcraft.shaders::*gnome-hat-lean*))
          (brim (knob luvcraft.shaders::*gnome-brim-width*))
          (head (knob luvcraft.shaders::*gnome-head-size*))
          (nose (knob luvcraft.shaders::*gnome-nose-size*))
          (beard-width (knob luvcraft.shaders::*gnome-beard-width*))
          (beard-length (knob luvcraft.shaders::*gnome-beard-length*))
          (belly (knob luvcraft.shaders::*gnome-belly*))
          (shoulder (knob luvcraft.shaders::*gnome-shoulder*))
          (mitten (knob luvcraft.shaders::*gnome-mitten-reach*)))
      (flet ((reach (radial height)
               (let ((rise (- height *gnome-body-centre*)))
                 (sqrt (+ (* radial radial) (* rise rise))))))
        (+ *gnome-body-margin*
           (max (reach (abs hat-lean) hat-height)     ; the tip, wherever it leans
                (reach hat-flare 1.04)                ; the cone's skirt
                (reach brim 1.06)                     ; the brim's edge
                (reach (+ (* head 0.90) nose) 0.855)  ; the end of the nose
                (reach head 0.90)                     ; the back of the head
                (reach beard-width 0.605)             ; the whiskers
                (reach 0.115 (- beard-length 0.095))  ; the beard's point
                (reach belly 0.30)                    ; the hem at its widest
                (reach 0.0 (- 0.30 belly))            ; the hem at the ground
                (reach shoulder 0.80)                 ; the shoulders
                (reach (+ mitten 0.09) 0.50)          ; the mittens
                (reach 0.35 0.0)))))))                ; the toes

(defparameter +clear-ink+ (compose-in (make-rgb-color 0 0 0) (make-opacity 0.0))
  "A pane background that paints nothing: colour with zero opacity, which the
GPU medium spells as a fully transparent fill.")

(defclass embodied-agent ()
  ((session :initarg :session :reader gnome-session)
   ;; The cell is the discrete public place; POSITION and VELOCITY are the
   ;; physical realization moving between such places.  Keeping both makes
   ;; the intentional and simulation authorities explicit (#YPGXKI).
   (x :initarg :x :accessor gnome-x)
   (y :initarg :y :accessor gnome-y)
   (z :initarg :z :accessor gnome-z)
   (position :initarg :position :accessor embodied-agent-position)
   (velocity :initform (luvcraft::make-vec3 0d0 0d0 0d0)
             :accessor embodied-agent-velocity)
   (facing-yaw :initarg :facing-yaw :initform 0d0
               :accessor embodied-agent-facing-yaw
               :documentation
               "Retained body heading in radians, with +z as north.")
   (grounded-p :initform t :accessor embodied-agent-grounded-p)
   (movement-action :initform nil :accessor embodied-agent-movement-action)
   (movement-accumulator :initform 0d0
                         :accessor embodied-agent-movement-accumulator)
   (walk-phase :initform 0d0 :accessor companion-walk-phase)
   (walk-blend :initform 0.0 :accessor companion-walk-blend)
   (previous-position :initform nil :accessor companion-previous-position)
   (kinematics :initform nil :accessor companion-kinematics)
   (pending-approval :initform nil :accessor embodied-agent-pending-approval
                     :documentation
                     "The one possible-world tool effect awaiting the player.")
   (agent :initform nil :accessor gnome-agent)
   (agent-lock :initform
               (sb-thread:make-mutex :name "embodied agent provider")
               :reader embodied-agent-agent-lock)
   (agent-ready :initform
                (sb-thread:make-waitqueue :name "embodied agent provider ready")
                :reader embodied-agent-agent-ready)
   (agent-opening-owner :initform nil
                        :accessor embodied-agent-agent-opening-owner)
   (agent-opening-thread :initform nil
                         :accessor embodied-agent-agent-opening-thread)
   (pending-agent-prompts :initform '()
                          :accessor embodied-agent-pending-agent-prompts)
   (agent-released-p :initform nil
                     :accessor embodied-agent-agent-released-p)
   (saved-conversation :initform nil
                       :accessor embodied-agent-saved-conversation
                       :documentation
                       "The provider response a restored agent's conversation
continues from, until its provider opens and takes it over (#9AONMH).")
   (body :initform nil :accessor gnome-body)
   (bubbles :initform '() :accessor gnome-bubbles
            :documentation "Bubble overlays, newest first.")
   (dialogue :initform nil :accessor gnome-dialogue
             :documentation "The HUD line: the prompt being typed, or what was said.")
   (draft :initform "" :accessor gnome-draft)
   (said :initform nil :accessor gnome-said
         :documentation "The gnome's last line, or NIL.")
   (asked :initform nil :accessor gnome-asked
          :documentation "What the player last asked, or NIL.")
   (asked-at :initform 0 :accessor gnome-asked-at)
   (current-turn :initform nil :accessor gnome-current-turn
                 :documentation "The turn the agent is on or last finished.")
   (said-at :initform 0 :accessor gnome-said-at)
   (observer :initform nil :accessor gnome-observer)
   (notes :initform (sb-concurrency:make-mailbox :name "gnome notes")
          :reader gnome-notes
          :documentation "Transcript events waiting for the canvas thread.")
   (turn-finished-at :initform nil :accessor gnome-turn-finished-at))
  (:documentation
   "One embodied agent at a discrete cell: its thread, figure, and voice."))

(defclass gnome (embodied-agent) ()
  (:documentation "A rigged garden gnome carrying a WORLD-AGENT."))

(defmethod embodied-agent-name ((gnome gnome))
  (declare (ignore gnome))
  *gnome-name*)

(defgeneric embodied-agent-body-height (agent)
  (:documentation "AGENT's visible height above its occupied cell, in blocks."))

(defgeneric embodied-agent-head-position (agent &optional lift)
  (:documentation "The world point above AGENT, optionally LIFT blocks higher."))

(defgeneric embodied-agent-face-position (agent &optional lift)
  (:documentation "The world point AGENT looks from, optionally LIFT blocks higher."))

(defgeneric embodied-agent-ray-distance (agent origin direction max-distance)
  (:documentation "Where a ray enters AGENT's conservative body, or NIL."))

(defgeneric embodied-agent-audience-distance (agent)
  (:documentation "How far away the focused camera stands from AGENT."))

(defgeneric ensure-embodied-agent-agent (agent)
  (:documentation
   "Return AGENT's WORLD-AGENT, opening it synchronously when necessary.

This setup operation may perform network I/O and must not run on the canvas
thread.  Gnome interaction uses Gnome-Ask's asynchronous first-contact path."))

(defgeneric open-embodied-agent-agent (agent)
  (:documentation
   "Perform the blocking provider setup for AGENT and return a fresh WORLD-AGENT.

Methods construct candidates only.  The common opening protocol installs one
winner, attaches its observer, and releases candidates that lose to teardown."))

(defgeneric ensure-embodied-agent-body (agent)
  (:documentation "Return AGENT's render body, creating it when necessary."))

(defgeneric embodied-agent-body-sphere (agent)
  (:documentation
   "Return AGENT's interaction sphere as world-space X, Y, Z, RADIUS."))

;;; The visible conversational figures are full block-world bodies.  Their
;;; behavior is destinational, but contact is the same open body protocol the
;;; player and critters use.

(defparameter *embodied-agent-walk-speed* 1d0
  "Figure units per second, scaled to each companion's stature.")
(defparameter *embodied-agent-ground-acceleration* 28d0)
(defparameter *embodied-agent-air-acceleration* 9d0)
(defparameter *embodied-agent-gravity* 24d0)
(defparameter *embodied-agent-jump-speed* 7.2d0)

(defmethod luvcraft:body-position ((agent embodied-agent))
  (embodied-agent-position agent))

(defmethod luvcraft:body-velocity ((agent embodied-agent))
  (embodied-agent-velocity agent))

(defmethod command-subject-bearing ((agent embodied-agent) session)
  (declare (ignore session))
  (values (embodied-agent-facing-yaw agent) 0d0))

(defmethod luvcraft:body-half-width ((agent embodied-agent))
  (declare (ignore agent))
  0.28d0)

(defmethod luvcraft:body-height ((agent embodied-agent))
  (coerce (embodied-agent-body-height agent) 'double-float))

(defmethod luvcraft:body-grounded-p ((agent embodied-agent))
  (embodied-agent-grounded-p agent))

(defmethod (setf luvcraft:body-grounded-p) (grounded-p (agent embodied-agent))
  (setf (embodied-agent-grounded-p agent) grounded-p))

(defmethod luvcraft:body-walk-speed ((agent embodied-agent))
  (companion-walk-speed (embodied-agent-save-kind agent)))

(defmethod luvcraft:body-ground-acceleration ((agent embodied-agent))
  (declare (ignore agent))
  *embodied-agent-ground-acceleration*)

(defmethod luvcraft:body-air-acceleration ((agent embodied-agent))
  (declare (ignore agent))
  *embodied-agent-air-acceleration*)

(defmethod luvcraft:body-gravity ((agent embodied-agent))
  (declare (ignore agent))
  *embodied-agent-gravity*)

(defmethod luvcraft:body-jump-speed ((agent embodied-agent))
  (declare (ignore agent))
  *embodied-agent-jump-speed*)

(defmethod luvcraft:body-movement-action ((agent embodied-agent))
  (embodied-agent-movement-action agent))

(defmethod (setf luvcraft:body-movement-action) (action (agent embodied-agent))
  (setf (embodied-agent-movement-action agent) action))

(defmethod print-object ((gnome embodied-agent) stream)
  (print-unreadable-object (gnome stream :type t)
    (format stream "~D ~D ~D" (gnome-x gnome) (gnome-y gnome) (gnome-z gnome))))

(defvar *agents* '()
  "The embodied agents in live sessions.

These are semantic individuals, not members of the world's critter population
and not readings of its block field.  Releasing their session overlays removes
them from this registry.")

(defun agents-in-session (session)
  "Return SESSION's embodied agents, newest first."
  (remove-if-not (lambda (agent) (eq session (gnome-session agent))) *agents*))

(defun agent-at (session x y z)
  "The embodied agent occupying X,Y,Z in SESSION, or NIL."
  (find-if (lambda (agent)
             (and (eq session (gnome-session agent))
                  (= x (gnome-x agent))
                  (= y (gnome-y agent))
                  (= z (gnome-z agent))))
           *agents*))

(defun make-embodied-agent (class session x y z &key (facing-yaw 0d0))
  "Make one CLASS standing at X,Y,Z of SESSION, not yet in its world."
  (make-instance class :session session :x x :y y :z z
                       :facing-yaw (coerce facing-yaw 'double-float)
                       :position
                       (luvcraft::make-vec3 (+ x 0.5d0)
                                            (coerce y 'double-float)
                                            (+ z 0.5d0))))

(defun install-embodied-agent (agent)
  "Attach AGENT's semantic and render overlays to its session."
  (ensure-embodied-agent-body agent)
  (push agent *agents*)
  (luvcraft:add-luvcraft-overlay (gnome-session agent) agent)
  agent)

(defun attach-embodied-agent (class session x y z &key (facing-yaw 0d0))
  "Make one CLASS at X,Y,Z and attach its semantic and render overlays."
  (install-embodied-agent
   (make-embodied-agent class session x y z :facing-yaw facing-yaw)))

(defun find-agent (session x y z &optional (make-p t))
  "Find the embodied agent occupying integer cell X,Y,Z in SESSION.

When MAKE-P is true, create and attach one if the cell is unoccupied."
  (or (agent-at session x y z)
      (and make-p
           (attach-embodied-agent 'gnome session x y z))))

(defun gnome-body-height ()
  "The Blender mesh's hat-tip height above its feet, in figure units."
  1.56)

(defmethod embodied-agent-body-height ((gnome gnome))
  (declare (ignore gnome))
  (* (gnome-body-height) (gnome-stature)))

(defmethod embodied-agent-head-position ((gnome gnome) &optional (lift 0.0))
  "The point above the gnome's hat, LIFT blocks higher."
  (luvcraft::make-vec3 (luvcraft::body-x gnome)
                       (+ (luvcraft::body-y gnome)
                          (embodied-agent-body-height gnome)
                          lift)
                       (luvcraft::body-z gnome)))

(defun gnome-head-position (gnome &optional (lift 0.0))
  "Compatibility name for EMBODIED-AGENT-HEAD-POSITION."
  (embodied-agent-head-position gnome lift))

(defmethod embodied-agent-face-position ((gnome gnome) &optional (lift 0.0))
  "The point between the gnome's eyes, LIFT blocks higher."
  (luvcraft::make-vec3 (luvcraft::body-x gnome)
                       (+ (luvcraft::body-y gnome)
                          (* *gnome-face-height* (gnome-stature))
                          lift)
                       (luvcraft::body-z gnome)))

(defun gnome-face-position (gnome &optional (lift 0.0))
  "Compatibility name for EMBODIED-AGENT-FACE-POSITION."
  (embodied-agent-face-position gnome lift))

;;; ---------------------------------------------------------------------
;;; The embodied agent as an overlay and a focus

(defmethod luvcraft:luvcraft-overlay-stage ((gnome embodied-agent))
  (declare (ignore gnome))
  :hud)

(defmethod luvcraft:luvcraft-focus-score ((gnome embodied-agent) session)
  "Targetable by TAB when the view ray enters the agent before terrain."
  (let ((camera (luvcraft:luvcraft-session-camera session)))
    (multiple-value-bind (right up forward) (luvcraft:camera-basis camera)
      (declare (ignore right up))
      (let ((distance
              (embodied-agent-ray-distance
               gnome (luvcraft:camera-position camera)
               forward luvcraft::+luvcraft-target-reach+)))
        (when distance
          (let ((hit (luvcraft::luvcraft-session-target
                      session :max-distance luvcraft::+luvcraft-target-reach+)))
            (unless (and hit (< (luvcraft::block-ray-hit-distance hit) distance))
              distance)))))))

(defmethod embodied-agent-ray-distance
    ((gnome gnome) origin direction max-distance)
  "Return where a ray enters GNOME's upright body, or NIL when it misses."
  (let* ((near 0d0)
         (far (coerce max-distance 'double-float))
         (stature (coerce (gnome-stature) 'double-float))
         (half-width (* 0.55d0 stature)))
    (flet ((slab (origin direction minimum maximum)
             (let ((origin (coerce origin 'double-float))
                   (direction (coerce direction 'double-float)))
               (if (zerop direction)
                   (<= minimum origin maximum)
                   (let ((entering (/ (- minimum origin) direction))
                         (leaving (/ (- maximum origin) direction)))
                     (when (> entering leaving)
                       (rotatef entering leaving))
                     (setf near (max near entering)
                           far (min far leaving))
                     (<= near far))))))
      (let ((center-x (luvcraft::body-x gnome))
            (center-z (luvcraft::body-z gnome)))
        (and (slab (luvcraft::vec3-x origin) (luvcraft::vec3-x direction)
                   (- center-x half-width) (+ center-x half-width))
             (slab (luvcraft::vec3-y origin) (luvcraft::vec3-y direction)
                   (luvcraft::body-y gnome)
                   (+ (luvcraft::body-y gnome)
                      (* (coerce (gnome-body-height) 'double-float)
                         stature)))
             (slab (luvcraft::vec3-z origin) (luvcraft::vec3-z direction)
                   (- center-z half-width) (+ center-z half-width))
             near)))))

(defun gnome-ray-distance (gnome origin direction max-distance)
  "Compatibility name for EMBODIED-AGENT-RAY-DISTANCE."
  (embodied-agent-ray-distance gnome origin direction max-distance))

(defparameter *gnome-audience-distance* 3.2
  "How far from the gnome the focused camera stands, in blocks.")

(defmethod embodied-agent-audience-distance ((gnome gnome))
  (declare (ignore gnome))
  *gnome-audience-distance*)

(defparameter *conversation-cloud-room* 0.8
  "How much of the thought cloud's pane height the conversation camera keeps
in view above the hat: a heading and three actions, with the scallops.")

(defparameter *conversation-card-inset* 330
  "How many logical pixels at the bottom of the view the conversation card
may cover, from the viewport's bottom edge to the top of a two-line answer.")

(defmethod luvcraft:luvcraft-focus-entered ((gnome embodied-agent) session)
  (ensure-gnome-dialogue gnome)
  (setf (gnome-draft gnome) "")
  (repaint-gnome-dialogue gnome)
  gnome)

(defmethod luvcraft:luvcraft-focus-left ((gnome embodied-agent) session)
  (setf (gnome-draft gnome) "")
  (when (gnome-dialogue gnome)
    (repaint-gnome-dialogue gnome))
  gnome)

(defgeneric gnome-ask (gnome text))

(defmethod gnome-ask ((gnome embodied-agent) text)
  "Start TEXT now, or queue it behind one asynchronous provider opening.

In particular, first contact never performs DNS, TLS, or a WebSocket handshake
on the canvas thread.  It returns GNOME while opening, and a TURN when the
provider was already installed."
  (check-type text string)
  (setf (gnome-asked gnome) text
        (gnome-asked-at gnome) (get-internal-real-time))
  (multiple-value-bind (agent opening-owner)
      (sb-thread:with-mutex ((embodied-agent-agent-lock gnome))
        (when (embodied-agent-agent-released-p gnome)
          (error "~A has left the world." (embodied-agent-name gnome)))
        (cond ((gnome-agent gnome)
               (values (gnome-agent gnome) nil))
              (t
               (push text (embodied-agent-pending-agent-prompts gnome))
               (if (embodied-agent-agent-opening-owner gnome)
                   (values nil nil)
                   (let ((owner (list :opening gnome)))
                     (setf (embodied-agent-agent-opening-owner gnome) owner)
                     (values nil owner))))))
    (cond (agent (ask text :agent agent))
          (opening-owner
           (start-embodied-agent-opening gnome opening-owner)
           gnome)
          (t gnome))))

(defgeneric dialogue-follow-label (gnome)
  (:method (gnome) nil))

(defgeneric dialogue-portrait (gnome)
  (:method (gnome) nil))

(defgeneric choose-dialogue-follow (gnome))

(defgeneric dialogue-account (gnome)
  (:method (gnome) (openai:account-state)))

(defun dialogue-ready-p (state)
  (member state '(nil :connected :api-key)))

(defun account-action (state)
  (case state
    ((:disconnected :api-key) :login)
    (:login :cancel)
    (:connected :logout)))

(defun submit-dialogue (gnome session)
  (let ((approval (embodied-agent-pending-approval gnome))
        (prompt (string-trim " " (gnome-draft gnome))))
    (unless approval
      (let ((state (first (dialogue-account gnome))))
        (unless (dialogue-ready-p state)
          (when (eq state :disconnected) (openai:change-account :login))
          (return-from submit-dialogue nil))))
    (setf (gnome-draft gnome) "")
    (cond (approval
           (unless (string= prompt "") (steer-tool-approval approval prompt)))
          ((string= prompt "") (luvcraft:unfocus-luvcraft-session session))
          (t
           (handler-case (gnome-ask gnome prompt)
             (error (condition) (gnome-say gnome (format nil "(~A)" condition))))))))

(defmethod luvcraft:handle-luvcraft-focus-event
    ((gnome embodied-agent) session canvas (event luv:canvas-key-press-event))
  (let ((key (luv:canvas-key-event-key-name event))
        (character (luv:canvas-key-event-character event))
        (modifiers (luv:canvas-key-event-modifiers event))
        (approval (embodied-agent-pending-approval gnome))
        (paste-p (and (eq (luv:canvas-key-event-key-name event) :v)
                      (intersection '(:super :control)
                                    (luv:canvas-key-event-modifiers event)))))
    (cond
      ((and approval (member :control modifiers) (eq key :y))
       (approve-tool-approval approval))
      ((and approval (member :control modifiers) (eq key :n))
       (deny-tool-approval approval "The player declined this possible world."))
      ((and (not approval) (not (dialogue-ready-p (first (dialogue-account gnome))))
            (not (member key '(:escape :tab :return :keypad-enter :f2 :f3 :f4))))
       nil)
      (t
       (case key
         ((:escape :tab)
          (luvcraft:unfocus-luvcraft-session session))
         ((:return :keypad-enter)
          (submit-dialogue gnome session))
         ((:f3 :f4)
          (unless (or approval modifiers (luv:canvas-key-event-repeat-p event))
            (let ((state (first (dialogue-account gnome))))
              (cond ((eq key :f3) (openai:change-account (account-action state)))
                    ((eq state :disconnected) (openai:change-account :api-key))))))
         (:f2
          (when (and (null modifiers) (not (luv:canvas-key-event-repeat-p event))
                     (dialogue-follow-label gnome))
            (choose-dialogue-follow gnome)))
         (:backspace
          (let ((draft (gnome-draft gnome)))
            (when (plusp (length draft))
              (setf (gnome-draft gnome)
                    (subseq draft 0 (1- (length draft)))))))
         (t
          (cond
            (paste-p
             (alexandria:when-let ((text (luv:canvas-clipboard-text canvas)))
               (setf (gnome-draft gnome)
                     (concatenate 'string (gnome-draft gnome)
                                  (substitute #\Space #\Newline text)))))
            ((and character (graphic-char-p character)
                  (< (length (gnome-draft gnome)) 400))
             (setf (gnome-draft gnome)
                   (concatenate 'string (gnome-draft gnome)
                                (string character)))))))))
    (when (gnome-dialogue gnome)
      (repaint-gnome-dialogue gnome))
    t))

(defmethod luvcraft:handle-luvcraft-focus-event
    ((gnome embodied-agent) session canvas (event luv:canvas-event))
  (declare (ignore gnome session canvas event))
  t)

;;; ---------------------------------------------------------------------
;;; The agent behind the gnome

(defparameter *gnome-instructions*
  "You are a gnome: a small, cheerful, slightly gruff embodied agent in
luvcraft, a block world running inside a live Common Lisp
image.  A player is talking to you.  Your tools are the game's own commands.
Coordinates are integer block cells: x and z are horizontal, y is up; you
stand at the cell given below.  To talk to the player you MUST use the say
tool -- only what you say is heard; your final message is not shown.  Keep
what you say short and in character.  Results may mention #ABCD handles; pass
one back to describe-handle to read more.")

(defparameter *gnome-tools*
  '(com-say com-where-am-i com-view-surroundings
    com-move-to com-block-at com-place-block-at com-propose-block-box
    com-describe-handle com-eval
    com-describe-symbol com-apropos com-xref com-source))

(defmethod open-embodied-agent-agent ((gnome gnome))
  (make-world-agent
   :session (gnome-session gnome)
   :commands *gnome-tools*
   :instructions (format nil "~A~%~%You stand at x=~D y=~D z=~D."
                         *gnome-instructions*
                         (gnome-x gnome) (gnome-y gnome) (gnome-z gnome))))

(defun ensure-gnome-agent (gnome)
  "Compatibility name for ENSURE-EMBODIED-AGENT-AGENT."
  (ensure-embodied-agent-agent gnome))

(defun make-gnome-observer (gnome)
  (lambda (agent kind object)
    (declare (ignore agent))
    ;; Observers run in the turn's thread; they only queue intentions the
    ;; canvas thread realizes in REFRESH-LUVCRAFT-OVERLAY.
    (case kind
      (:turn-started
       (setf (gnome-turn-finished-at gnome) nil)
       (gnome-note gnome (list :turn object)))
      (:thought (gnome-note gnome (list :thought object)))
      (:call-started
       (unless (eq 'com-say (command-tool-command (tool-call-tool object)))
         (gnome-note gnome (list :call object))))
      (:call-finished (gnome-note gnome (list :call-finished object)))
      (:turn-finished
       (setf (gnome-turn-finished-at gnome) (get-internal-real-time))
       (gnome-note gnome (list :turn-finished object))))))

(defun gnome-note (gnome note)
  (sb-concurrency:send-message (gnome-notes gnome) note))

(defun note-embodied-agent-failure (agent condition &optional (context "Agent"))
  "Publish CONDITION for the next canvas refresh, unless AGENT was released."
  (let ((publish-p
          (sb-thread:with-mutex ((embodied-agent-agent-lock agent))
            (not (embodied-agent-agent-released-p agent)))))
    (when publish-p
      (gnome-note agent
                  (list :agent-failed
                        (format nil "~A: ~A" context condition))))))

(defun release-uninstalled-world-agent (presence agent observer)
  "Release a provider candidate that was never published on PRESENCE."
  (when observer
    (ignore-errors (remove-agent-observer agent observer)))
  (when (eq *agent* agent)
    (setf *agent* (gnome-agent presence)))
  (ignore-errors (release-application-agent agent))
  nil)

(defun finish-embodied-agent-opening-failure (presence owner condition)
  "Relinquish OWNER and queue one canvas-safe failure for its pending prompts."
  (let ((publish-p nil))
    (sb-thread:with-mutex ((embodied-agent-agent-lock presence))
      (when (eq owner (embodied-agent-agent-opening-owner presence))
        (setf publish-p
              (and (embodied-agent-pending-agent-prompts presence)
                   (not (embodied-agent-agent-released-p presence)))
              (embodied-agent-pending-agent-prompts presence) '()
              (embodied-agent-agent-opening-owner presence) nil
              (embodied-agent-agent-opening-thread presence) nil)
        (sb-thread:condition-broadcast
         (embodied-agent-agent-ready presence))))
    (when publish-p
      (note-embodied-agent-failure presence condition "Could not open agent"))))

(defun publish-opened-embodied-agent (presence owner candidate)
  "Install CANDIDATE iff OWNER still owns PRESENCE's opening.

Return the installed provider and the pending prompts in arrival order.  A
candidate that loses to release or another publication is detached and closed."
  (let ((observer nil)
        (installed nil)
        (prompts '()))
    (unwind-protect
         (progn
           ;; Keep validation inside the cleanup extent: a buggy opener can
           ;; still have returned a live provider object of the wrong class.
           (check-type candidate world-agent)
           ;; A restored agent picks its conversation up where it was saved.
           (unless (openai:agent-response-id candidate)
             (openai:restore-conversation candidate (embodied-agent-saved-conversation presence)))
           (setf (world-agent-presence candidate) presence
                 observer (make-gnome-observer presence))
           (add-agent-observer candidate observer)
           (sb-thread:with-mutex ((embodied-agent-agent-lock presence))
             (when (and (eq owner
                            (embodied-agent-agent-opening-owner presence))
                        (not (embodied-agent-agent-released-p presence)))
               (cond ((gnome-agent presence)
                      (setf installed (gnome-agent presence)))
                     (t
                      (setf installed candidate
                            (gnome-agent presence) candidate
                            (gnome-observer presence) observer)))
               (setf prompts
                     (nreverse
                      (embodied-agent-pending-agent-prompts presence))
                     (embodied-agent-pending-agent-prompts presence) '()
                     (embodied-agent-agent-opening-owner presence) nil
                     (embodied-agent-agent-opening-thread presence) nil)
               (sb-thread:condition-broadcast
                (embodied-agent-agent-ready presence))))
           (values installed prompts))
      (unless (eq installed candidate)
        (release-uninstalled-world-agent presence candidate observer)))))

(defun submit-embodied-agent-prompts (presence provider prompts)
  "Submit PROMPTS without letting one worker-creation failure lose the rest."
  (dolist (prompt prompts)
    (handler-case (ask prompt :agent provider)
      (error (condition)
        (note-embodied-agent-failure presence condition
                                     "Could not start agent turn"))))
  provider)

(defun run-embodied-agent-opening (presence owner)
  "Blocking body of the provider-opening worker owned by OWNER."
  (handler-case
      (let ((candidate (open-embodied-agent-agent presence)))
        (unless candidate
          (error "The provider opener returned NIL."))
        (multiple-value-bind (provider prompts)
            (publish-opened-embodied-agent presence owner candidate)
          (when provider
            (submit-embodied-agent-prompts presence provider prompts))))
    (error (condition)
      (finish-embodied-agent-opening-failure presence owner condition))))

(defun embodied-agent-opening-thread-name (presence)
  (format nil "Luvcraft ~:(~A~) agent opening"
          (embodied-agent-name presence)))

(defun start-embodied-agent-opening (presence owner)
  "Start OWNER's named connection worker and return immediately."
  (handler-case
      (let ((thread
              (sb-thread:make-thread
               (lambda () (run-embodied-agent-opening presence owner))
               :name (embodied-agent-opening-thread-name presence))))
        (sb-thread:with-mutex ((embodied-agent-agent-lock presence))
          (when (eq owner (embodied-agent-agent-opening-owner presence))
            (setf (embodied-agent-agent-opening-thread presence) thread)))
        thread)
    (error (condition)
      (finish-embodied-agent-opening-failure presence owner condition)
      nil)))

(defmethod ensure-embodied-agent-agent ((presence embodied-agent))
  ;; This deliberately remains a synchronous setup primitive for SLY and
  ;; explicit callers.  Canvas interaction reaches only GNOME-ASK above.
  (loop
    (let ((owner (list :synchronous-opening presence)))
      (multiple-value-bind (provider open-p)
          (sb-thread:with-mutex ((embodied-agent-agent-lock presence))
            (cond ((embodied-agent-agent-released-p presence)
                   (error "~A has left the world."
                          (embodied-agent-name presence)))
                  ((gnome-agent presence)
                   (values (gnome-agent presence) nil))
                  ((embodied-agent-agent-opening-owner presence)
                   (sb-thread:condition-wait
                    (embodied-agent-agent-ready presence)
                    (embodied-agent-agent-lock presence))
                   (values nil nil))
                  (t
                   (setf (embodied-agent-agent-opening-owner presence) owner
                         (embodied-agent-agent-opening-thread presence)
                         sb-thread:*current-thread*)
                   (values nil t))))
        (when provider
          (return provider))
        (when open-p
          (handler-case
              (let ((candidate (open-embodied-agent-agent presence)))
                (unless candidate
                  (error "The provider opener returned NIL."))
                (multiple-value-bind (installed prompts)
                    (publish-opened-embodied-agent presence owner candidate)
                  (when installed
                    (submit-embodied-agent-prompts
                     presence installed prompts)
                    (return installed))))
            (error (condition)
              (finish-embodied-agent-opening-failure
               presence owner condition)
              (error condition))))))))

(defun release-embodied-agent-harness (presence)
  "Detach PRESENCE from its provider once, without waiting for an opener."
  (multiple-value-bind (provider observer release-p)
      (sb-thread:with-mutex ((embodied-agent-agent-lock presence))
        (if (embodied-agent-agent-released-p presence)
            (values nil nil nil)
            (let ((provider (gnome-agent presence))
                  (observer (gnome-observer presence)))
              (setf (embodied-agent-agent-released-p presence) t
                    (gnome-agent presence) nil
                    (gnome-observer presence) nil
                    (embodied-agent-pending-agent-prompts presence) '()
                    (embodied-agent-agent-opening-owner presence) nil
                    (embodied-agent-agent-opening-thread presence) nil)
              (sb-thread:condition-broadcast
               (embodied-agent-agent-ready presence))
              (values provider observer t))))
    (when release-p
      (when (and provider observer)
        (ignore-errors (remove-agent-observer provider observer)))
      (when provider
        (release-application-agent provider)))
    release-p))

;;; ---------------------------------------------------------------------
;;; Saying

(defun gnome-say (gnome text)
  (setf (gnome-said gnome) text
        (gnome-said-at gnome) (get-internal-real-time))
  (ensure-gnome-dialogue gnome)
  (repaint-gnome-dialogue gnome)
  text)

(define-command (com-say :command-table luvcraft-agent :name "Say")
    ((text 'string :prompt "text"))
  "Say TEXT aloud to the player.  This is the only way the player hears you; keep it to a sentence or two."
  (let ((gnome (and *current-agent* (world-agent-presence *current-agent*))))
    (if gnome
        (gnome-say gnome text)
        (format nil "(nobody is here to hear: ~A)" text)))
  "said")

(defmethod command-ink ((command (eql 'com-say)))
  (make-rgb-color 0.95 0.85 0.55))

;;; ---------------------------------------------------------------------
;;; The dialogue line: a HUD title at the bottom of the view.

;;; The canvas is an sRGB target, so an ink's components are linear light.
;;; The colours below were chosen as display colours, the way a designer
;;; picks them, and are decoded here once.

(defun display-color (red green blue)
  "The ink that shows on screen as the sRGB colour RED GREEN BLUE."
  (flet ((decode (value)
           (if (<= value 0.04045)
               (/ value 12.92)
               (expt (/ (+ value 0.055) 1.055) 2.4))))
    (make-rgb-color (decode red) (decode green) (decode blue))))

;;; The conversation card: what was asked, what the gnome answers, and the
;;; line being typed, at the bottom of the view.  It is a dark warm card so
;;; the world stays the brightest thing on screen; the agent's name hangs off
;;; its upper edge as a tab in the colour of its hat, and the answer is set in
;;; a book face, because it is something said rather than something logged.

(defparameter *dialogue-width* 1100)
(defparameter *dialogue-height* 300)

(defparameter *dialogue-card-ink*
  (compose-in (display-color 0.075 0.068 0.060) (make-opacity 0.92)))
(defparameter *dialogue-field-ink* (display-color 0.155 0.143 0.128))
(defparameter *dialogue-said-ink* (display-color 0.97 0.93 0.84))
(defparameter *dialogue-asked-ink* (display-color 0.66 0.63 0.57))
(defparameter *dialogue-hint-ink* (display-color 0.47 0.45 0.41))
(defparameter *dialogue-proposal-ink* (display-color 0.45 0.90 0.95))

(defparameter *dialogue-said-style* (make-text-style :serif :roman 25))
(defparameter *dialogue-asked-style* (make-text-style :sans-serif :italic 17))
(defparameter *dialogue-draft-style* (make-text-style :sans-serif :roman 20))
(defparameter *dialogue-hint-style* (make-text-style :sans-serif :roman 14))
(defparameter *dialogue-name-style* (make-text-style :sans-serif :bold 16))

(defparameter *dialogue-said-lines* 5
  "The most lines of an answer the card shows; a longer one keeps its end.")

(defparameter *dialogue-linger-seconds* 20
  "How long an unfocused agent's last line stays up.")

(defgeneric embodied-agent-accent-ink (agent)
  (:documentation "The colour AGENT's name tab and thought marks are drawn in.")
  (:method ((agent t)) (display-color 0.80 0.52 0.22)))

(defmethod embodied-agent-accent-ink ((gnome gnome))
  ;; The hat.
  (display-color 0.78 0.15 0.11))

(defclass gnome-dialogue-pane (mcluv:transparent-gpu-application-pane) ()
  (:documentation "A pane that paints nothing but its card: the view shows through."))

(mcluv:define-ui-themed-pane gnome-dialogue-pane)

(define-application-frame gnome-dialogue ()
  ((gnome :initarg :gnome :reader dialogue-gnome)
   (width :initform 800 :accessor dialogue-panel-width)
   (height :initform 126 :accessor dialogue-panel-height)
   (hover :initform nil :accessor dialogue-hover))
  (:menu-bar nil)
  ;; The pane is the whole frame: a layout pane around it would paint its
  ;; own background, and there is nothing to lay out.
  (:panes (sheet (make-pane 'gnome-dialogue-pane :background +clear-ink+
                            :width *dialogue-width* :height *dialogue-height*
                            :min-width *dialogue-width* :min-height *dialogue-height*
                            :max-width *dialogue-width* :max-height *dialogue-height*)))
  (:layouts (default sheet)))

(defun seconds-since (internal-time)
  (/ (- (get-internal-real-time) internal-time)
     (float internal-time-units-per-second 1.0)))

(defun animation-phase (period count)
  "Which of COUNT steps, each PERIOD seconds long, the clock is on."
  (mod (floor (get-internal-real-time)
              (* period internal-time-units-per-second))
       count))

(defun embodied-agent-thinking-p (agent)
  "Whether AGENT is working on something the player asked and has not answered."
  (or (embodied-agent-pending-agent-prompts agent)
      (alexandria:when-let ((turn (gnome-current-turn agent)))
        (and (member (turn-status turn) '(:queued :working :thinking))
             (not (and (gnome-said agent)
                       (> (gnome-said-at agent) (turn-started turn))))))))

(defun dialogue-view (gnome)
  "What the card shows, as a plist that is also its repaint key, or NIL."
  (let* ((session (gnome-session gnome))
         (focused-p (eq gnome (luvcraft:luvcraft-session-modal-focus session)))
         (draft (gnome-draft gnome))
         (said (gnome-said gnome))
         (said-fresh-p (and said (< (seconds-since (gnome-said-at gnome))
                                    *dialogue-linger-seconds*)))
         (thinking-p (embodied-agent-thinking-p gnome))
         (asked (gnome-asked gnome))
         ;; An answer belongs under the question it answers; a line said
         ;; before the latest question is history, not a reply.
         (answer (and said (or (null asked)
                               (>= (gnome-said-at gnome) (gnome-asked-at gnome)))
                      said))
         (proposal-p (and focused-p (embodied-agent-pending-approval gnome) t)))
    (cond
      (focused-p
       (list :focused t
             :name (embodied-agent-name gnome)
             :asked (and asked (or thinking-p answer) asked)
             :said (if thinking-p nil answer)
             :thinking (and thinking-p (animation-phase 0.35 4))
             :proposal proposal-p
             :account (unless proposal-p (dialogue-account gnome))
             :follow (dialogue-follow-label gnome)
             :draft draft
             :caret (animation-phase 0.53 2)))
      ;; Walked away, the player still hears a fresh line as a subtitle;
      ;; thinking shows only in the cloud over the agent's head.
      ((and said-fresh-p (not thinking-p))
       (list :focused nil :name (embodied-agent-name gnome) :said said))
      (t nil))))

(defun dialogue-words (text)
  (remove "" (uiop:split-string (substitute #\Space #\Newline text)
                                :separator '(#\Space))
          :test #'string=))

(defun wrap-to-width (stream text style width)
  "TEXT broken on spaces into lines no wider than WIDTH set in STYLE."
  (let ((lines '()) (line nil))
    (dolist (word (dialogue-words text))
      (let ((candidate (if line (concatenate 'string line " " word) word)))
        (if (or (null line)
                (<= (text-size stream candidate :text-style style) width))
            (setf line candidate)
            (progn (push line lines)
                   (setf line word)))))
    (when line (push line lines))
    (nreverse lines)))

(defun fit-to-width (stream text style width)
  "TEXT on one line, cut with an ellipsis when it is wider than WIDTH."
  (let ((text (substitute #\Space #\Newline text)))
    (if (<= (text-size stream text :text-style style) width)
        text
        (loop for end downfrom (length text) above 0
              for candidate = (concatenate 'string
                                           (string-right-trim " " (subseq text 0 end))
                                           "…")
              when (<= (text-size stream candidate :text-style style) width)
                return candidate
              finally (return "…")))))

(defun draw-styled-text (stream text x y style ink &rest options)
  (multiple-value-bind (family face size) (text-style-components style)
    (apply #'draw-text* stream text x y
           :text-family family :text-face face :text-size size :ink ink
           :align-y :baseline options)))

(defun draw-thinking-dots (stream x y phase ink &key (radius 4.5) (spacing 15))
  "Three dots, the PHASE-th of them raised and bright."
  (dotimes (index 3)
    (let ((lit-p (= index (mod phase 4))))
      (draw-circle* stream (+ x (* index spacing)) (if lit-p (- y 3) y)
                    radius
                    :ink (if lit-p ink (compose-in ink (make-opacity 0.35)))))))

(defparameter *dialogue-margin* 36
  "The card's inner margin, left and right.")

(defun paper-dialogue-p (view)
  (and (getf view :focused) (not (getf view :proposal))))

(defun map-dialogue-actions (frame view function)
  "Paint and hit test against the same logical rectangles."
  (let ((w (dialogue-panel-width frame)) (h (dialogue-panel-height frame))
        (follow (getf view :follow)) (state (first (getf view :account))))
    (when follow
      (funcall function :follow follow "F2" :affirm (- w 264) 14 (- w 114) 54))
    (funcall function :close "Close" "Esc" :inset (- w 106) 14 (- w 14) 54)
    (case state
      (:disconnected
       (funcall function :login "Continue with ChatGPT" "F3" :forest 14 (- h 57) (- w 160) (- h 15))
       (funcall function :api-key "Use API key" "F4" :inset (- w 152) (- h 57) (- w 14) (- h 15)))
      (:login (funcall function :cancel "Cancel" "F3" :inset (- w 128) (- h 57) (- w 14) (- h 15)))
      (:connected (funcall function :logout "Sign out" "F3" :inset (- w 135) 64 (- w 14) 100))
      (:api-key (funcall function :login "Continue with ChatGPT" "F3" :inset (- w 250) 64 (- w 14) 100)))
    (when (dialogue-ready-p state)
      (funcall function :send "Send" "Enter" :discuss (- w 125) (- h 57) (- w 14) (- h 15)))))

(defun draw-paper-dialogue (pane frame view)
  (let* ((gnome (dialogue-gnome frame))
         (width (dialogue-panel-width frame))
         (portrait (dialogue-portrait gnome))
         (body (make-text-style :sans-serif :roman (mcluv:ui-text-size :body)))
         (caption (make-text-style :sans-serif :roman (mcluv:ui-text-size :caption)))
         (account (getf view :account))
         (state (first account))
         (ready (dialogue-ready-p state))
         (asked (getf view :asked)) (said (getf view :said))
         (lines (and said (wrap-to-width pane said body (- width 34))))
         (limit (if account 4 *dialogue-said-lines*))
         (visible (if (> (length lines) limit)
                      (cons "…" (last lines (1- limit))) lines))
         (thinking (getf view :thinking))
         (draft (getf view :draft))
         (y (if account 110 68))
         (height (+ y (if asked 20 0) (if thinking 23 (* 21 (length visible))) 62)))
    (setf (dialogue-panel-height frame) height)
    (mcluv:draw-ui-panel pane 0 0 width height)
    (when portrait (draw-pattern* pane portrait 10 5))
    (draw-text* pane (string-capitalize (getf view :name)) (if portrait 76 16) 33
                :align-y :center :ink (mcluv:ui-ink :text) :text-face :bold :text-size (mcluv:ui-text-size :heading))
    (when account
      (let ((label (case state
                     (:connected (format nil "ChatGPT~@[ · ~A~]" (second account)))
                     (:api-key "API billing")
                     (:login "Finish signing in with ChatGPT in your browser.")
                     (:logout "Signing out…")
                     (:cancelling "Cancelling sign-in…")
                     (:disconnected (or (second account) "Use your ChatGPT plan or a separately billed API key."))
                     (t "Checking ChatGPT…"))))
        (draw-text* pane (fit-to-width pane label caption
                                       (- width (case state (:connected 155) (:api-key 270) (t 32))))
                    16 82 :align-y :center :text-style caption :ink (mcluv:ui-ink :muted))))
    (when asked
      (draw-text* pane (fit-to-width pane (format nil "You: ~A" asked) caption (- width 34))
                  16 y :align-y :top :text-style caption :ink (mcluv:ui-ink :muted))
      (incf y 20))
    (when thinking
      (draw-thinking-dots pane 23 (+ y 10) thinking (mcluv:ui-ink :accent)))
    (dolist (line visible)
      (draw-text* pane (fit-to-width pane line body (- width 34)) 16 y
                  :align-y :top :text-style body :ink (mcluv:ui-ink :text))
      (incf y 21))
    (when ready
     (let* ((center (- height 36))
           (available (- width 177))
           (shown (loop for start from 0 to (length draft) for tail = (subseq draft start)
                        when (<= (text-size pane tail :text-style body) available) return tail)))
      (mcluv:draw-ui-surface pane 14 (- center 21) (- width 133) (+ center 21)
                             :fill :raised :edge :accent :radius (mcluv:ui-metric :control-radius))
      (draw-text* pane (if (zerop (length draft)) "Say something…" shown) 28 center
                  :align-y :center :text-style body :ink (mcluv:ui-ink (if (equal draft "") :muted :text)))
      (when (zerop (getf view :caret))
        (let ((x (+ 26 (text-size pane shown :text-style body))))
          (draw-rectangle* pane x (- center 9) (+ x 2) (+ center 9) :ink (mcluv:ui-ink :accent))))))
    (map-dialogue-actions
     frame view
     (lambda (key label shortcut role left top right bottom)
       (mcluv:draw-ui-action pane left top right bottom label shortcut role :hovered (eq key (dialogue-hover frame)))))))

(defmethod handle-repaint ((pane gnome-dialogue-pane) region)
  (declare (ignore region))
  (let* ((gnome (dialogue-gnome (pane-frame pane)))
         (view (dialogue-view gnome)))
    (when (paper-dialogue-p view)
      (return-from handle-repaint (draw-paper-dialogue pane (pane-frame pane) view)))
    (when view
      (destructuring-bind (&key focused name asked said thinking proposal
                             draft caret &allow-other-keys)
          view
        (let* ((accent (embodied-agent-accent-ink gnome))
               (card-left 30)
               (card-right (- *dialogue-width* 30))
               (text-left (+ card-left *dialogue-margin*))
               (text-width (- card-right card-left (* 2 *dialogue-margin*)))
               (said-lines
                 (and said
                      (let ((lines (wrap-to-width pane said *dialogue-said-style*
                                                  text-width)))
                        (if (> (length lines) *dialogue-said-lines*)
                            (cons "…" (last lines (1- *dialogue-said-lines*)))
                            lines))))
               (said-height (cond (said-lines (* 34 (length said-lines)))
                                  (thinking 34)
                                  (t 0)))
               (asked-height (if asked 30 0))
               (field-height (if focused 54 0))
               (card-height (+ 30 asked-height said-height
                               (if (and focused (plusp said-height)) 18 0)
                               field-height 22))
               (card-bottom (- *dialogue-height* 4))
               (card-top (- card-bottom card-height))
               (y (+ card-top 30)))
          ;; The card, and the name tab on its upper edge.
          (mcluv:draw-analytic-rounded-rectangle*
           pane card-left card-top card-right card-bottom
           :radius 22 :ink *dialogue-card-ink*)
          (let* ((label (if proposal "proposal" name))
                 (label-width (text-size pane label :text-style *dialogue-name-style*))
                 (tab-left (+ card-left 26))
                 (tab-right (+ tab-left label-width 30)))
            (mcluv:draw-analytic-rounded-rectangle*
             pane tab-left (- card-top 15) tab-right (+ card-top 15)
             :radius 15 :ink (if proposal *dialogue-proposal-ink* accent))
            (draw-styled-text pane label (+ tab-left 15) (+ card-top 6)
                              *dialogue-name-style*
                              (if proposal +black+ (display-color 1.0 0.97 0.92))))
          ;; What the player asked, quietly.
          (when asked
            (draw-styled-text pane (fit-to-width pane (format nil "you: ~A" asked)
                                                 *dialogue-asked-style* text-width)
                              text-left (+ y 14) *dialogue-asked-style*
                              *dialogue-asked-ink*)
            (incf y asked-height))
          ;; The answer, or the agent thinking about one.
          (cond (said-lines
                 (dolist (line said-lines)
                   (draw-styled-text pane line text-left (+ y 24)
                                     *dialogue-said-style* *dialogue-said-ink*)
                   (incf y 34)))
                (thinking
                 (draw-thinking-dots pane (+ text-left 6) (+ y 16) thinking accent)
                 (incf y 34)))
          (when (and focused (plusp said-height))
            (incf y 18))
          ;; The line being typed.
          (when focused
            (let* ((field-top y)
                   (field-bottom (+ y 46))
                   (middle (+ field-top 23))
                   (inner-left (+ card-left 18))
                   (inner-right (- card-right 18))
                   (hint (if proposal
                             "ctrl-y approve · ctrl-n deny · enter sends feedback"
                             "enter to ask · esc to leave"))
                   (hint-width (text-size pane hint :text-style *dialogue-hint-style*))
                   (typing-left (+ inner-left 20))
                   (typing-width (- inner-right 20 hint-width 24 typing-left)))
              (mcluv:draw-analytic-rounded-rectangle*
               pane inner-left field-top inner-right field-bottom
               :radius 23 :ink *dialogue-field-ink*)
              (draw-styled-text pane hint (- inner-right 20) (+ middle 5)
                                *dialogue-hint-style* *dialogue-hint-ink*
                                :align-x :right)
              (if (string= draft "")
                  (draw-styled-text pane (if proposal
                                             "or say what to change…"
                                             (format nil "say something to the ~A…" name))
                                    typing-left (+ middle 7)
                                    (make-text-style :sans-serif :italic 20)
                                    *dialogue-hint-ink*)
                  ;; Long drafts scroll: the end, where the caret is, stays.
                  (let* ((shown (loop for start from 0 below (length draft)
                                      for text = (subseq draft start)
                                      when (<= (text-size pane text
                                                          :text-style *dialogue-draft-style*)
                                               typing-width)
                                        return text
                                      finally (return ""))))
                    (draw-styled-text pane shown typing-left (+ middle 7)
                                      *dialogue-draft-style* *dialogue-said-ink*)))
              (when (zerop caret)
                (let ((caret-x (+ typing-left 1
                                  (if (string= draft "")
                                      0
                                      (min typing-width
                                           (text-size pane draft
                                                      :text-style *dialogue-draft-style*))))))
                  (draw-rectangle* pane caret-x (- middle 12) (+ caret-x 2) (+ middle 12)
                                   :ink accent))))))))))

(defclass gnome-dialogue-overlay (mcluv:luvcraft-hud-widget-overlay)
  ((gnome :initarg :gnome :reader dialogue-overlay-gnome)
   (visible-state :initform nil :accessor dialogue-visible-state)))

(defmethod luvcraft:luvcraft-overlay-stage ((overlay gnome-dialogue-overlay))
  (declare (ignore overlay)) :hud)

(defun dialogue-action-at (overlay event)
  (let ((uv (mcluv:luvcraft-widget-texture-coordinate overlay (luv:canvas-pointer-event-x event)
                                                      (luv:canvas-pointer-event-y event))))
    (when uv
      (let* ((frame (mcluv:widget-overlay-frame overlay))
             (x (* (first uv) *dialogue-width*)) (y (* (second uv) *dialogue-height*)))
        (map-dialogue-actions
         frame (dialogue-visible-state overlay)
         (lambda (key label shortcut role left top right bottom)
           (declare (ignore label shortcut role))
           (when (and (<= left x right) (<= top y bottom))
             (return-from dialogue-action-at key)))))))
  nil)

(defmethod luvcraft:handle-luvcraft-focus-event
    ((gnome embodied-agent) session canvas (event luv:canvas-pointer-event))
  (declare (ignore canvas))
  (let ((overlay (gnome-dialogue gnome)))
    (when (and overlay (not (embodied-agent-pending-approval gnome)))
      (let* ((frame (mcluv:widget-overlay-frame overlay)) (key (dialogue-action-at overlay event)))
        (unless (eq key (dialogue-hover frame))
          (setf (dialogue-hover frame) key)
          (repaint-gnome-dialogue gnome))
        (when (and (typep event 'luv:canvas-pointer-button-press-event)
                   (eq :left (luv:canvas-pointer-event-button event)))
          (case key
            (:close (luvcraft:unfocus-luvcraft-session session))
            ((:login :logout :cancel :api-key) (openai:change-account key))
            (:follow (choose-dialogue-follow gnome))
            (:send (when (plusp (length (string-trim " " (gnome-draft gnome))))
                     (submit-dialogue gnome session) (repaint-gnome-dialogue gnome))))))))
  t)

(defmethod luvcraft:luvcraft-focus-score ((overlay gnome-dialogue-overlay) session)
  (declare (ignore overlay session)) nil)

(defmethod luvcraft:handle-luvcraft-overlay-event
    ((overlay gnome-dialogue-overlay) session canvas (event luv:canvas-pointer-event))
  "Let clicks through the dialogue card. The companion itself owns conversation focus."
  (declare (ignore overlay session canvas event))
  nil)

(defun dialogue-focus-inset (gnome)
  (let ((overlay (gnome-dialogue gnome)))
    (if (and overlay (not (embodied-agent-pending-approval gnome)))
        (+ 14 (dialogue-panel-height (mcluv:widget-overlay-frame overlay)))
        *conversation-card-inset*)))

(defmethod luvcraft:luvcraft-overlay-focus-insets
    ((overlay gnome-dialogue-overlay) session)
  ;; The card is up for good once made; it covers the view only while its
  ;; agent is the one being talked to.
  (if (eq (dialogue-overlay-gnome overlay)
          (luvcraft:luvcraft-session-modal-focus session))
      (values 0.0 0.0 0.0 (float (dialogue-focus-inset (dialogue-overlay-gnome overlay))))
      (values 0.0 0.0 0.0 0.0)))

(defun dialogue-screen-state (overlay)
  "Centred at the bottom of the viewport, just above the hotbar."
  (let* ((source-size (mcluv:widget-overlay-logical-size overlay))
         (viewport-size
           (multiple-value-list
            (luv:canvas-logical-size
             (luvcraft:luvcraft-session-canvas
              (mcluv:widget-overlay-session overlay)))))
         (source-width (first source-size))
         (source-height (second source-size))
         (viewport-width (first viewport-size))
         (viewport-height (second viewport-size))
         (scale (min 1.0 (/ (- viewport-width 24.0) source-width)))
         (half-width (/ (* source-width scale) viewport-width))
         (half-height (/ (* source-height scale) viewport-height))
         ;; NDC spans two units over the viewport, so this is half the pixels.
         (bottom-margin (/ 260.0 viewport-height))
         (center-y (- 1.0 bottom-margin half-height)))
    (make-array 12 :element-type 'single-float
                   :initial-contents
                   (mapcar (lambda (v) (coerce v 'single-float))
                           (list 0.0 center-y 0.0 1.0
                                 half-width 0.0 0.0 0.0
                                 0.0 half-height 0.0 0.0)))))

(defmethod luvcraft:encode-luvcraft-overlay
    ((overlay gnome-dialogue-overlay) session pass surface-texture)
  (declare (ignore pass))
  (mcluv:prepare-direct-widget-overlay
   overlay session surface-texture
   (if (paper-dialogue-p (dialogue-visible-state overlay))
       (let ((frame (mcluv:widget-overlay-frame overlay)))
         (mcluv:bottom-hud-screen-state overlay (dialogue-panel-width frame) (dialogue-panel-height frame)))
       (dialogue-screen-state overlay)))
  overlay)

(defun repaint-gnome-dialogue (gnome)
  (alexandria:when-let ((overlay (gnome-dialogue gnome)))
    (let* ((frame (mcluv:widget-overlay-frame overlay))
           (mirror (sheet-direct-mirror (frame-top-level-sheet frame))))
      (mcluv:repaint-gpu-mirror mirror)
      (setf (dialogue-visible-state overlay) (dialogue-view gnome)))))

(defmethod luvcraft:refresh-luvcraft-overlay ((overlay gnome-dialogue-overlay) session)
  (let* ((frame (mcluv:widget-overlay-frame overlay))
         (width (max 410 (min 840 (- (luv:canvas-logical-size (luvcraft:luvcraft-session-canvas session)) 24)))))
    (when (or (mcluv:ui-theme-changed-p frame) (/= width (dialogue-panel-width frame))
              (not (equal (dialogue-view (dialogue-overlay-gnome overlay)) (dialogue-visible-state overlay))))
      (setf (dialogue-panel-width frame) width)
      (repaint-gnome-dialogue (dialogue-overlay-gnome overlay))))
  overlay)

(defun make-embedded-frame (session frame-class &rest initargs)
  "Make an enabled McCLIM frame embedded in SESSION's canvas; return it."
  (let* ((port (find-port :server-path '(:luv-gpu)))
         (manager (or (first (climi::frame-managers port))
                      (make-instance 'mcluv:luv-frame-manager :port port))))
    (let ((mcluv:*embedded-mirror-target* (luvcraft:luvcraft-session-canvas session))
          (mcluv:*embedded-mirror-context* (luvcraft:luvcraft-session-context session))
          (mcluv:*embedded-mirror-device* (luvcraft:luvcraft-session-device session)))
      (let ((frame (apply #'make-application-frame frame-class
                          :frame-manager manager :enable t initargs)))
        ;; Nothing behind the pane either: the top-level sheet would otherwise
        ;; fill the frame's rectangle with its own white.
        (mcluv:make-gpu-frame-background-transparent frame)
        frame))))

;;; ---------------------------------------------------------------------
;;; The visible body: a sphere-traced scene object, not terrain.

(defclass sdf-agent-body-overlay ()
  ((agent :initarg :agent :initarg :gnome :reader body-overlay-gnome)
   (pipeline :initarg :pipeline :accessor gnome-body-pipeline)
   (vertex-buffer :initarg :vertex-buffer :accessor gnome-body-vertex-buffer)
   (instance-buffers :initform (luv:make-canvas-frame-resource-cache)
                     :reader gnome-body-instance-buffers)
   (instance-data :initarg :instance-data :reader gnome-body-instance-data))
  (:documentation
   "The shared conservative billboard and GPU resources for one SDF agent."))

(defclass gnome-body-overlay (sdf-agent-body-overlay) ()
  (:documentation "The gnome's SDF body overlay."))

(defgeneric sdf-agent-pipeline-layout (session)
  (:documentation "The host's scene uniform layout for the existing SDF shaders.")
  (:method (session)
    (luvcraft::live-shader-pipeline-layout
     (luvcraft:luvcraft-session-block-pipeline session))))

(defgeneric sdf-agent-scene-bind-group (session surface-texture)
  (:documentation "The host's frame-local scene uniforms for the SDF body.")
  (:method (session surface-texture)
    (luvcraft::luvcraft-frame-scene-bind-group
     (luvcraft::luvcraft-frame-state session surface-texture))))

(defgeneric sdf-agent-frame-uniform-buffer (session surface-texture)
  (:documentation "The host's frame-local scene uniform buffer behind
SDF-AGENT-SCENE-BIND-GROUP, for bodies that bind it beside resources of their own.")
  (:method (session surface-texture)
    (luvcraft::luvcraft-frame-uniform-buffer
     (luvcraft::luvcraft-frame-state session surface-texture))))

(defmethod luvcraft:luvcraft-focus-score
    ((overlay sdf-agent-body-overlay) session)
  (declare (ignore overlay session))
  nil)

(defmethod luvcraft::luvcraft-overlay-live-shader-pipelines
    ((overlay sdf-agent-body-overlay))
  (list (gnome-body-pipeline overlay)))

(defmethod embodied-agent-body-sphere ((gnome gnome))
  "Interaction bounds for the mesh; no clock-driven SDF bob."
  (let ((stature (gnome-stature)))
    (values (luvcraft::body-x gnome)
            (+ (luvcraft::body-y gnome) (* *gnome-body-centre* stature))
            (luvcraft::body-z gnome)
            (* 1.05 stature))))

(defun place-gnome-body (overlay)
  "Pack OVERLAY's conservative sphere and retained forward direction."
  (let* ((agent (body-overlay-gnome overlay))
         (yaw (embodied-agent-facing-yaw agent))
         (data (gnome-body-instance-data overlay)))
    (multiple-value-bind (x y z radius)
        (embodied-agent-body-sphere agent)
      (setf (aref data 0) (coerce x 'single-float)
            (aref data 1) (coerce y 'single-float)
            (aref data 2) (coerce z 'single-float)
            (aref data 3) (coerce radius 'single-float)
            (aref data 4) (coerce (sin yaw) 'single-float)
            (aref data 5) 0.0
            (aref data 6) (coerce (cos yaw) 'single-float)
            (aref data 7) 0.0))
    data)
  overlay)

(defmethod luvcraft:encode-luvcraft-overlay
    ((overlay sdf-agent-body-overlay) session pass surface-texture)
  (place-gnome-body overlay)
  (let* ((instance-buffer
           (luv:canvas-frame-resource
            (gnome-body-instance-buffers overlay)
            (luvcraft:luvcraft-session-context session) surface-texture
            (lambda (key surface)
              (declare (ignore key surface))
              (luv:create
               (luvcraft:luvcraft-session-device session)
               (luv:make-buffer-descriptor
                :label "agent SDF frame-local instance"
                :size (* 4 (length (gnome-body-instance-data overlay)))
                :usage '(:vertex)))))))
    (luv:write-buffer instance-buffer (gnome-body-instance-data overlay))
    (luv:set-pipeline
     pass
     (luvcraft::live-shader-pipeline-native-pipeline
      (gnome-body-pipeline overlay)))
    (luv:set-vertex-buffer pass 0 (gnome-body-vertex-buffer overlay))
    (luv:set-vertex-buffer pass 1 instance-buffer)
    (luv:set-bind-group pass 0 (sdf-agent-scene-bind-group session surface-texture))
    (luv:draw pass 6 1))
  overlay)

(defmethod luvcraft:release-luvcraft-overlay ((overlay sdf-agent-body-overlay))
  (when (gnome-body-pipeline overlay)
    (luvcraft::release-live-shader-pipeline (gnome-body-pipeline overlay))
    (setf (gnome-body-pipeline overlay) nil))
  (luv:destroy-canvas-frame-resource-cache
   (gnome-body-instance-buffers overlay) #'luv:destroy)
  (dolist (resource (list (gnome-body-vertex-buffer overlay)))
    (when resource (luv:destroy resource)))
  (setf (gnome-body-vertex-buffer overlay) nil)
  (when (eq overlay (gnome-body (body-overlay-gnome overlay)))
    (setf (gnome-body (body-overlay-gnome overlay)) nil))
  (values))

(defun make-sdf-agent-body (agent role label &key (class 'sdf-agent-body-overlay))
  "Make and attach one ROLE pipeline body for AGENT."
  (let* ((session (gnome-session agent))
         (device (luvcraft:luvcraft-session-device session))
         (vertex-data (luvcraft::make-world-text-quad-vertices))
         (instance-data (make-array 8 :element-type 'single-float))
         (vertex-buffer nil)
         (pipeline nil)
         (completed-p nil))
    (unwind-protect
         (progn
           (setf vertex-buffer
                     (luv:create
                      device
                      (luv:make-buffer-descriptor
                       :label (format nil "~A proxy" label)
                       :size (* 4 (length vertex-data))
                       :usage '(:vertex :copy-dst)))
                     pipeline
                     (luvcraft::make-live-shader-pipeline
                      :role role
                      :vertex-role role
                      :label (format nil "~A pipeline" label)
                      :device device
                      :layout (sdf-agent-pipeline-layout session)
                      :vertex-buffers
                      '((:array-stride 12
                         :attributes
                         ((:shader-location 0 :offset 0 :format :float32x3)))
                        (:array-stride 32 :step-mode :instance
                         :attributes
                         ((:shader-location 1 :offset 0 :format :float32x4)
                          (:shader-location 2 :offset 16 :format :float32x4))))
                      :target-format luvcraft::+luvcraft-scene-color-format+
                      :target-blend :premultiplied-alpha
                      :primitive '(:topology :triangle-list)
                      :depth-stencil
                      '(:format :depth32-float
                        :depth-write-enabled nil
                        :depth-compare :greater)))
           (luv:write-buffer vertex-buffer vertex-data)
           (let ((overlay (make-instance class
                                         :agent agent :pipeline pipeline
                                         :vertex-buffer vertex-buffer
                                         :instance-data instance-data)))
             (place-gnome-body overlay)
             (setf (gnome-body agent) overlay
                   completed-p t)
             (luvcraft:add-luvcraft-overlay session overlay)
             overlay))
      (unless completed-p
        (when pipeline
          (ignore-errors
            (luvcraft::release-live-shader-pipeline pipeline)))
        (when vertex-buffer (ignore-errors (luv:destroy vertex-buffer)))))))

(defmethod luvcraft:evict-luvcraft-overlay-frame-key
    ((overlay sdf-agent-body-overlay) frame-key)
  (luv:evict-canvas-frame-resource-key
   (gnome-body-instance-buffers overlay) frame-key #'luv:destroy)
  overlay)

(defun ensure-gnome-body (gnome)
  (or (gnome-body gnome)
      (make-companion-mesh-body gnome)))

(defmethod ensure-embodied-agent-body ((gnome gnome))
  (ensure-gnome-body gnome))

(defun ensure-gnome-dialogue (gnome)
  (or (gnome-dialogue gnome)
      (let* ((session (gnome-session gnome))
             (frame (make-embedded-frame session 'gnome-dialogue :gnome gnome))
             (mirror (sheet-direct-mirror (frame-top-level-sheet frame)))
             (overlay (make-instance 'gnome-dialogue-overlay
                                     :session session :frame frame :mirror mirror
                                     :gnome gnome)))
        (setf (frame-pretty-name frame) "gnome dialogue"
              (mcluv:mirror-compositor mirror) overlay)
        (luvcraft:add-luvcraft-overlay session overlay)
        ;; ADD consumes a rejected overlay.  Publish the semantic handle only
        ;; after the session accepted it, never while it names released state.
        (setf (gnome-dialogue gnome) overlay)
        overlay)))

;;; ---------------------------------------------------------------------
;;; Bubbles: cassettes in the world above the gnome's head.

;;; The thought cloud: one per agent, above its head, while it works.
;;;
;;; It is a cut-paper cloud -- cream, scalloped, with a darker rim below for
;;; the paper's thickness and a trail of puffs down to the hat -- and it says
;;; two things in plain words.  On top, what the agent is thinking about: the
;;; heading of its latest reasoning summary, which the provider writes as a
;;; short title ("Calculating movement toward player").  Below, the last few
;;; things it did, as a sentence each ("checking the block at -677, 8, -581 ·
;;; grass") with a dot for whether that is under way, done, or failed.  The
;;; full record, handles and timings included, stays in the transcript and the
;;; agent HUD; this is what a player standing in the garden should see.

(defparameter *bubble-width* 620)
(defparameter *bubble-height* 330)
(defparameter *bubble-world-width* 1.9
  "How wide the cloud's pane is in blocks.")
(defparameter *bubble-gap* 0.06
  "How far above the hat the bottom of the cloud's pane floats, in blocks.")
(defparameter *bubble-linger-seconds* 8
  "How long after a turn ends its cloud stays.")
(defparameter *bubble-actions* 3
  "How many of the latest actions the cloud lists.")

(defparameter *cloud-paper-ink* (display-color 0.985 0.962 0.905))
(defparameter *cloud-rim-ink* (display-color 0.66 0.57 0.45))
(defparameter *cloud-thought-ink* (display-color 0.30 0.20 0.13))
(defparameter *cloud-action-ink* (display-color 0.24 0.21 0.18))
(defparameter *cloud-muted-ink* (display-color 0.56 0.50 0.43))
(defparameter *cloud-running-ink* (display-color 0.91 0.62 0.16))
(defparameter *cloud-done-ink* (display-color 0.47 0.62 0.38))
(defparameter *cloud-error-ink* (display-color 0.80 0.27 0.21))

(defparameter *cloud-thought-style* (make-text-style :serif :italic 25))
(defparameter *cloud-action-style* (make-text-style :sans-serif :roman 18))

(defparameter *cloud-rim-depth* 5
  "How far below the paper its rim shows, in pane pixels.")

(defparameter *cloud-trail-height* 64
  "Pane pixels below the cloud reserved for the puffs leading to the hat.")

;;; ---------------------------------------------------------------------
;;; What the cloud says

(defun thought-heading (thought)
  "The last **heading** in THOUGHT, else its last sentence, or NIL."
  (let* ((text (string-trim '(#\Space #\Newline) (or thought "")))
         (close (search "**" text :from-end t))
         (open (and close (search "**" text :from-end t :end2 close))))
    (cond ((string= text "") nil)
          ((and open (< (+ open 2) close))
           (string-trim " " (subseq text (+ open 2) close)))
          (t
           (let* ((text (remove #\* text))
                  (end (or (position-if (lambda (c) (find c ".!?")) text
                                        :from-end t :end (max 0 (1- (length text))))
                           -1)))
             (string-trim '(#\Space #\Newline) (subseq text (1+ end))))))))

(defun call-argument (call key)
  (cdr (assoc key (tool-call-arguments call))))

(defun call-place (call)
  "The cell CALL's arguments name, as the player would write it."
  (format nil "~D, ~D, ~D"
          (call-argument call :x) (call-argument call :y) (call-argument call :z)))

(defun strip-handles (text)
  "TEXT without the #ABCD handles that are for the model, not the player."
  (string-trim " "
               (format nil "~{~A~^ ~}"
                       (remove-if (lambda (word)
                                    (and (> (length word) 1)
                                         (char= #\# (char word 0))
                                         (every #'upper-case-p (subseq word 1))))
                                  (dialogue-words text)))))

(defgeneric call-phrase (command call)
  (:documentation
   "What CALL to COMMAND is doing, in words, and a short gist of its result.

Returns the phrase and the gist (or NIL).  The phrase reads with the call's
status: under way while it runs, done once it is.")
  (:method ((command t) call)
    (values (substitute #\Space #\- (tool-call-name call)) nil)))

(defun call-running-p (call)
  (eq :running (tool-call-status call)))

(defmethod call-phrase ((command (eql 'com-where-am-i)) call)
  (let* ((output (tool-call-output call))
         (facing (search "facing " output)))
    (values "getting my bearings"
            (and facing (strip-handles (subseq output facing))))))

(defmethod call-phrase ((command (eql 'com-view-surroundings)) call)
  (values (if (call-running-p call) "having a look around" "had a look around")
          nil))

(defmethod call-phrase ((command (eql 'com-move-to)) call)
  (values (format nil (if (call-running-p call) "walking to ~A" "walked to ~A")
                  (call-place call))
          nil))

(defmethod call-phrase ((command (eql 'com-block-at)) call)
  (let ((output (tool-call-output call)))
    (values (format nil "checking the block at ~A" (call-place call))
            (and (not (call-running-p call))
                 (plusp (length output))
                 (subseq output 0 (position #\Space output))))))

(defmethod call-phrase ((command (eql 'com-place-block-at)) call)
  (values (format nil (if (call-running-p call) "placing ~(~A~) at ~A" "placed ~(~A~) at ~A")
                  (substitute #\Space #\- (princ-to-string (call-argument call :kind)))
                  (call-place call))
          nil))

(defmethod call-phrase ((command (eql 'com-propose-block-box)) call)
  (values (format nil "sketching a ~(~A~) build for you"
                  (substitute #\Space #\- (princ-to-string (call-argument call :kind))))
          nil))

(defmethod call-phrase ((command (eql 'com-describe-handle)) call)
  (declare (ignore call))
  (values "taking a closer look" nil))

(defmethod call-phrase ((command (eql 'com-eval)) call)
  (declare (ignore call))
  (values "muttering some Lisp" nil))

(defun call-line (call)
  "CALL as (STATUS PHRASE GIST)."
  (multiple-value-bind (phrase gist)
      (call-phrase (command-tool-command (tool-call-tool call)) call)
    (list (tool-call-status call)
          phrase
          (if (eq :error (tool-call-status call))
              (let ((output (strip-handles (tool-call-output call))))
                (if (string= output "") "that didn't work" output))
              gist))))

(defun call-command (call)
  (command-tool-command (tool-call-tool call)))

(defun cloud-actions (turn)
  "The cloud's action lines for TURN, oldest first: not SAY, which is heard.

A run of calls to one command is one line, the latest, with its count: four
blocks placed in a row read as one action done four times."
  (let ((runs '()))
    (dolist (call (remove 'com-say (turn-calls-in-order turn) :key #'call-command))
      (if (and runs (eq (call-command call) (call-command (car (first runs)))))
          (push call (first runs))
          (push (list call) runs)))
    (mapcar (lambda (run)
              (destructuring-bind (status phrase gist) (call-line (first run))
                (list (if (find :running run :key #'tool-call-status) :running status)
                      (if (rest run)
                          (format nil "~A ×~D" phrase (length run))
                          phrase)
                      gist)))
            (reverse (subseq runs 0 (min (length runs) *bubble-actions*))))))

;;; ---------------------------------------------------------------------
;;; The frame and its drawing

(defclass gnome-bubble-pane (mcluv:transparent-gpu-application-pane) ())

(define-application-frame gnome-bubble ()
  ((gnome :initarg :gnome :reader bubble-gnome)
   (item :initarg :item :accessor bubble-item
         :documentation "The TURN this cloud thinks about."))
  (:menu-bar nil)
  (:panes (sheet (make-pane 'gnome-bubble-pane :background +clear-ink+
                            :width *bubble-width* :height *bubble-height*
                            :min-width *bubble-width* :min-height *bubble-height*
                            :max-width *bubble-width* :max-height *bubble-height*)))
  (:layouts (default sheet)))

(defun bubble-state (frame)
  "What the cloud shows, as a key: repaint when it changes."
  (let* ((turn (bubble-item frame))
         (heading (thought-heading (turn-thought turn)))
         (actions (cloud-actions turn)))
    (list heading actions
          ;; Dots breathe while there is nothing yet to say, and a running
          ;; action's mark pulses.
          (and (or (null heading) (find :running actions :key #'first))
               (member (turn-status turn) '(:queued :working :thinking))
               (animation-phase 0.35 4)))))

(defparameter *cloud-scallops*
  '((0.00 0.62) (0.17 0.92) (0.36 1.00) (0.55 0.80) (0.73 0.95) (0.90 0.72) (1.00 0.58))
  "Top scallops as (POSITION SIZE): where along the top edge, from 0 at the
left to 1 at the right, and how large, as a fraction of the largest.  An
uneven sequence, so the outline reads as a cloud rather than a crown.")

(defun draw-cloud (pane left top right bottom ink &key (dy 0))
  "A scalloped cloud over LEFT TOP RIGHT BOTTOM, shifted DY down, in INK.

The body is one rounded rectangle; the scallops are circles centred inside
its edges, so every shape is the same opaque ink and the outline is their
union."
  (let* ((top (+ top dy)) (bottom (+ bottom dy))
         (inset 30)
         (span (- right left (* 2 inset)))
         (largest (min 40 (* 0.5 (- bottom top)))))
    (mcluv:draw-analytic-rounded-rectangle* pane left top right bottom
                                            :radius 34 :ink ink)
    (loop for (position size) in *cloud-scallops*
          for radius = (* size largest)
          do (draw-circle* pane (+ left inset (* position span))
                           (+ top (* 0.45 radius)) radius :ink ink))
    ;; Fewer and flatter underneath, between the top ones.
    (loop for (position size) in '((0.12 0.55) (0.40 0.65) (0.68 0.58) (0.92 0.50))
          for radius = (* size largest)
          do (draw-circle* pane (+ left inset (* position span))
                           (- bottom (* 0.45 radius)) radius :ink ink))
    (let ((middle (/ (+ top bottom) 2))
          (radius (min 32 (/ (- bottom top) 2.4))))
      (draw-circle* pane (+ left 8) middle radius :ink ink)
      (draw-circle* pane (- right 8) middle radius :ink ink))))

(defun draw-cloud-trail (pane x top ink &key (dy 0))
  "The puffs from the cloud down to the hat, from TOP."
  (loop for (dx down radius) in '((-10 16 13) (-26 40 8) (-36 57 5))
        do (draw-circle* pane (+ x dx) (+ top down dy) radius :ink ink)))

(defun draw-action-mark (pane x y status phase)
  "A sage dot for a done action, a pulsing amber ring while it runs, red on error."
  (ecase status
    (:ok (draw-circle* pane x y 6 :ink *cloud-done-ink*))
    (:error (draw-circle* pane x y 6 :ink *cloud-error-ink*))
    (:running
     (draw-circle* pane x y (if (and phase (oddp phase)) 8 7) :ink *cloud-running-ink*)
     (draw-circle* pane x y 4 :ink *cloud-paper-ink*))))

(defmethod handle-repaint ((pane gnome-bubble-pane) region)
  (declare (ignore region))
  (let* ((frame (pane-frame pane))
         (turn (bubble-item frame))
         (heading (thought-heading (turn-thought turn)))
         (actions (cloud-actions turn))
         (phase (third (bubble-state frame)))
         (text-width (- *bubble-width* 132))
         (thought-lines
           (and heading
                (let ((lines (wrap-to-width pane (format nil "~A…" heading)
                                            *cloud-thought-style* text-width)))
                  (if (> (length lines) 2)
                      (list (first lines)
                            (fit-to-width pane (format nil "~{~A~^ ~}" (rest lines))
                                          *cloud-thought-style* text-width))
                      lines))))
         ;; The cloud is as wide as what it says, centred over the hat.
         (widest (max 220
                      (reduce #'max thought-lines :initial-value 0
                              :key (lambda (line)
                                     (text-size pane line
                                                :text-style *cloud-thought-style*)))
                      (reduce #'max actions :initial-value 0
                              :key (lambda (action)
                                     (+ 24 (text-size
                                            pane (format nil "~A · ~@[~A~]"
                                                         (second action) (third action))
                                            :text-style *cloud-action-style*))))))
         (cloud-width (+ 88 (min text-width widest)))
         (left (/ (- *bubble-width* cloud-width) 2))
         (right (+ left cloud-width))
         (text-left (+ left 44))
         (content-height (+ (* 32 (max 1 (length thought-lines)))
                            (if actions (+ 10 (* 28 (length actions))) 0)))
         (bottom (- *bubble-height* *cloud-trail-height*))
         (top (- bottom content-height 34))
         (trail-x (/ *bubble-width* 2)))
    ;; Rim first, then paper over it, so the rim shows only along the bottom.
    (draw-cloud pane left top right bottom *cloud-rim-ink* :dy *cloud-rim-depth*)
    (draw-cloud-trail pane trail-x bottom *cloud-rim-ink* :dy 3)
    (draw-cloud pane left top right bottom *cloud-paper-ink*)
    (draw-cloud-trail pane trail-x bottom *cloud-paper-ink*)
    (let ((y (+ top 20)))
      (if thought-lines
          (dolist (line thought-lines)
            (draw-styled-text pane line text-left (+ y 22)
                              *cloud-thought-style* *cloud-thought-ink*)
            (incf y 32))
          (progn
            (draw-thinking-dots pane (+ text-left 8) (+ y 15) (or phase 0)
                                *cloud-thought-ink* :radius 5 :spacing 17)
            (incf y 32)))
      (when actions
        (incf y 10)
        (dolist (action actions)
          (destructuring-bind (status phrase gist) action
            (draw-action-mark pane (+ text-left 7) (+ y 13) status phase)
            (let* ((phrase-left (+ text-left 24))
                   (available (- (+ text-left text-width) phrase-left))
                   (phrase-text (fit-to-width pane phrase *cloud-action-style* available))
                   (phrase-width (text-size pane phrase-text
                                            :text-style *cloud-action-style*)))
              (draw-styled-text pane phrase-text phrase-left (+ y 19)
                                *cloud-action-style* *cloud-action-ink*)
              (when (and gist (< (+ phrase-width 60) available))
                (draw-styled-text pane
                                  (fit-to-width pane (format nil " · ~A" gist)
                                                *cloud-action-style*
                                                (- available phrase-width))
                                  (+ phrase-left phrase-width) (+ y 19)
                                  *cloud-action-style*
                                  (if (eq status :error) *cloud-error-ink* *cloud-muted-ink*)))))
          (incf y 28))))))

(defclass gnome-bubble-overlay (mcluv:luvcraft-world-widget-overlay)
  ((gnome :initarg :gnome :reader bubble-overlay-gnome)
   (lift :initform 0.0 :accessor bubble-lift
         :documentation "Where the cloud floats now, in blocks above its rest.")
   (visible-state :initform nil :accessor bubble-visible-state)))

(defmethod luvcraft:luvcraft-focus-score ((overlay gnome-bubble-overlay) session)
  (declare (ignore overlay session)) nil)

(defun bubble-world-height ()
  (* *bubble-world-width* (/ *bubble-height* *bubble-width*)))

(defun place-bubble (overlay session)
  "Face the camera, the pane's bottom edge just above the agent's head."
  (let* ((gnome (bubble-overlay-gnome overlay))
         (camera (luvcraft:luvcraft-session-camera session))
         (half-width (/ *bubble-world-width* 2.0))
         (half-height (/ (bubble-world-height) 2.0))
         (center (embodied-agent-head-position
                  gnome (+ *bubble-gap* half-height (bubble-lift overlay)))))
    (multiple-value-bind (right up forward) (luvcraft:camera-basis camera)
      (declare (ignore up))
      (let ((flat-right (luvcraft::make-vec3 (luvcraft::vec3-x right) 0.0
                                             (luvcraft::vec3-z right))))
        (setf (mcluv::widget-overlay-center overlay) center
              (mcluv::widget-overlay-right-axis overlay)
              (luvcraft::vec3-scale flat-right half-width)
              (mcluv::widget-overlay-up-axis overlay)
              (luvcraft::make-vec3 0.0 (- half-height) 0.0)
              (mcluv::widget-overlay-normal-axis overlay)
              (luvcraft::vec3-scale forward -1.0))))))

(defmethod luvcraft:encode-luvcraft-overlay
    ((overlay gnome-bubble-overlay) session pass surface-texture)
  "Draw the cloud flat, in the scene, facing the player."
  (declare (ignore pass))
  (place-bubble overlay session)
  (let ((viewport-size
          (luv:canvas-extent (luvcraft:luvcraft-session-context session))))
    (mcluv:prepare-direct-widget-overlay
     overlay session surface-texture
     (mcluv::world-device-clip-state
      overlay session (first viewport-size) (second viewport-size))))
  overlay)

(defun repaint-bubble (overlay)
  (let* ((frame (mcluv:widget-overlay-frame overlay))
         (mirror (sheet-direct-mirror (frame-top-level-sheet frame))))
    (mcluv:repaint-gpu-mirror mirror)
    (setf (bubble-visible-state overlay) (bubble-state frame))))

(defmethod luvcraft:refresh-luvcraft-overlay ((overlay gnome-bubble-overlay) session)
  ;; Rise into place from just below: the cloud puffs out of the hat.
  (setf (bubble-lift overlay) (* 0.8 (bubble-lift overlay)))
  ;; Painter order reads every world panel's depth before any is encoded.
  (place-bubble overlay session)
  (let ((frame (mcluv:widget-overlay-frame overlay)))
    (unless (equal (bubble-state frame) (bubble-visible-state overlay))
      (repaint-bubble overlay)))
  overlay)

(defun ensure-gnome-cloud (gnome turn)
  "Return GNOME's cloud for TURN, putting one up above its head if needed."
  (or (find turn (gnome-bubbles gnome)
            :key (lambda (overlay) (bubble-item (mcluv:widget-overlay-frame overlay))))
      (let* ((session (gnome-session gnome))
             (frame (make-embedded-frame session 'gnome-bubble :gnome gnome :item turn))
             (mirror (sheet-direct-mirror (frame-top-level-sheet frame)))
             (overlay (make-instance 'gnome-bubble-overlay
                                     :session session :frame frame :mirror mirror
                                     :gnome gnome)))
        (clear-gnome-bubbles gnome)
        (setf (frame-pretty-name frame) "thought cloud"
              (mcluv:mirror-compositor mirror) overlay
              (bubble-lift overlay) -0.25)
        ;; A world panel has a place from birth: the frame's painter sort asks
        ;; for its depth before its first encoding would have placed it.
        (place-bubble overlay session)
        (luvcraft:add-luvcraft-overlay session overlay)
        ;; A terminal rejection releases OVERLAY before this publication point.
        (push overlay (gnome-bubbles gnome))
        (repaint-bubble overlay)
        overlay)))

(defun clear-gnome-bubbles (gnome)
  (dolist (overlay (gnome-bubbles gnome))
    (luvcraft:remove-luvcraft-overlay (gnome-session gnome) overlay))
  (setf (gnome-bubbles gnome) '()))

;;; ---------------------------------------------------------------------
;;; The conversation camera

(defun conversation-band (agent)
  "The heights the conversation camera must show: AGENT's feet to cloud top."
  (values (- (luvcraft::body-y agent) 0.05d0)
          (luvcraft::vec3-y
           (embodied-agent-head-position
            agent (+ *bubble-gap*
                     (* *conversation-cloud-room* (bubble-world-height)))))))

(defun solve-level-framing (band-bottom band-top rows row-top row-bottom fov)
  "The distance and height of a level camera showing a vertical band exactly.

With a level pinhole camera at distance D and height H, a height Y lands at
screen row  R(Y) = C - (Y - H) K,  where C is the middle row and
K = C / (D tan(fov/2)) the pixels per block.  Asking that the band's bottom B
and top T land on rows R_B and R_T gives two linear equations, solved by
K = (R_B - R_T) / (T - B),  D = C / (K tan(fov/2)),  H = T - (C - R_T) / K."
  (let* ((middle (/ rows 2d0))
         (scale (/ (- row-bottom row-top) (- band-top band-bottom))))
    (values (/ middle (* scale (tan (/ fov 2d0))))
            (- band-top (/ (- middle row-top) scale)))))

(defun sight-clear-p (world from to)
  "Whether nothing solid lies on the segment from FROM to TO.

A ray through the world's own lattice: a non-resident chunk counts as not
clear, and so does FROM being inside a block."
  (let* ((dx (- (luvcraft::vec3-x to) (luvcraft::vec3-x from)))
         (dy (- (luvcraft::vec3-y to) (luvcraft::vec3-y from)))
         (dz (- (luvcraft::vec3-z to) (luvcraft::vec3-z from)))
         (length (sqrt (+ (* dx dx) (* dy dy) (* dz dz)))))
    (or (< length 1d-6)
        (eq :miss
            (nth-value 1
                       (luvcraft::raycast-block-world
                        world from
                        (luvcraft::make-vec3 (/ dx length) (/ dy length) (/ dz length))
                        (lambda (block) (and block (luvcraft::block-solid-p block)))
                        :max-distance length))))))

(defparameter *conversation-approach-turns*
  (list 0 (/ pi 6) (- (/ pi 6)) (/ pi 3) (- (/ pi 3)) (/ pi 2) (- (/ pi 2))
        (* 2/3 pi) (* -2/3 pi) (* 5/6 pi) (* -5/6 pi) pi)
  "Turns from the player's own approach tried, in order, for a clear view.")

(defparameter *conversation-sight-half-width* 0.4
  "How far either side of the agent's middle the camera must see, in blocks.")

(defgeneric conversation-sight-clear-p (agent world from to)
  (:method (agent world from to) (sight-clear-p world from to)))

(defun conversation-yaw (agent world preferred distance height)
  "The first approach yaw from PREFERRED whose camera sees all of AGENT.

All of it means six sight lines: to the face and to just above the feet, each
at the middle and at either side, across the view."
  (let ((x (luvcraft::body-x agent))
        (z (luvcraft::body-z agent))
        (heights (list (+ (luvcraft::body-y agent) 0.2d0)
                       (luvcraft::vec3-y (embodied-agent-face-position agent)))))
    (or (loop for turn in *conversation-approach-turns*
              for yaw = (+ preferred turn)
              for eye = (luvcraft::make-vec3 (- x (* (sin yaw) distance))
                                             height
                                             (- z (* (cos yaw) distance)))
              ;; Across the view is the yaw turned a quarter: (cos, -sin).
              when (loop for side in (list 0d0 (- *conversation-sight-half-width*)
                                           *conversation-sight-half-width*)
                         always (loop for y in heights
                                      always (conversation-sight-clear-p
                                              agent world eye
                                              (luvcraft::make-vec3
                                               (+ x (* side (cos yaw)))
                                               y
                                               (- z (* side (sin yaw)))))))
                return yaw)
        preferred)))

(defmethod luvcraft:luvcraft-focus-camera-pose ((gnome embodied-agent) session)
  "Frame the agent and the cloud above it between the HUD's top and the card.

A short viewport tilts the camera to keep its eye above the ground."
  (or (alexandria:when-let ((approval (embodied-agent-pending-approval gnome)))
        (tool-approval-focus-camera-pose approval gnome session))
      (multiple-value-bind (inset-left inset-top inset-right inset-bottom)
          (luvcraft:luvcraft-session-focus-insets session)
        (declare (ignore inset-left inset-right))
        (multiple-value-bind (band-bottom band-top) (conversation-band gnome)
          (let* ((rows (nth-value 1 (luv:canvas-logical-size
                                     (luvcraft:luvcraft-session-canvas session))))
                 (fov luvcraft::+luvcraft-camera-focused-vertical-field-of-view+)
                 (camera (luvcraft:luvcraft-session-camera session))
                 (eye (luvcraft:camera-position camera))
                 (x (luvcraft::body-x gnome))
                 (z (luvcraft::body-z gnome))
                 (dx (- x (luvcraft::vec3-x eye)))
                 (dz (- z (luvcraft::vec3-z eye)))
                 (flat (sqrt (+ (* dx dx) (* dz dz))))
                 ;; Approach from where the player stands; straight on to the
                 ;; agent's face if the player is on top of it.
                 (yaw (if (> flat 1d-3)
                          (atan dx dz)
                          (+ (embodied-agent-facing-yaw gnome) pi))))
            (multiple-value-bind (distance height)
                (solve-level-framing
                 band-bottom band-top rows
                 (+ inset-top 28d0)
                 (max (+ inset-top 90d0)
                      (- rows (max inset-bottom (dialogue-focus-inset gnome)) 12d0))
                 fov)
              ;; Walls and builds come between: swing round to a clear view.
              (let* ((eye-height (max height (+ band-bottom 0.85d0)))
                     (yaw (conversation-yaw gnome (luvcraft:luvcraft-session-world session)
                                            yaw distance eye-height)))
                (luvcraft::make-camera-pose
                 (luvcraft::make-vec3 (- x (* (sin yaw) distance))
                                      eye-height
                                      (- z (* (cos yaw) distance)))
                 yaw (atan (- height eye-height) distance) fov))))))))

;;; ---------------------------------------------------------------------
;;; Realizing the transcript, on the canvas thread, once a frame.

(defun realize-gnome-note (gnome note)
  (destructuring-bind (kind object) note
    (ecase kind
      (:turn
       (clear-gnome-bubbles gnome)
       (setf (gnome-current-turn gnome) object))
      ((:thought :call)
       ;; A thought note carries its turn; a call note, the call.
       (alexandria:when-let ((turn (if (typep object 'turn)
                                       object
                                       (gnome-current-turn gnome))))
         (ensure-gnome-cloud gnome turn)))
      (:call-finished nil)
      (:agent-failed
       (gnome-say gnome (format nil "(~A)" object)))
      (:turn-finished
       (unless (string= (turn-text object) "")
         ;; A gnome that forgot to SAY still gets heard.
         (unless (and (gnome-said gnome)
                      (> (gnome-said-at gnome) (turn-started object)))
           (gnome-say gnome (turn-text object))))
       ;; The conversation moved on; so should the saved world.
       (alexandria:when-let ((session (gnome-session gnome)))
         (luvcraft:request-luvcraft-session-checkpoint session))))))

(defmethod luvcraft:refresh-luvcraft-overlay ((gnome embodied-agent) session)
  (declare (ignore session))
  ;; The gnome itself draws nothing; its refresh is where the turn thread's
  ;; notes become bubbles and lines, and where old bubbles are taken down.
  (loop for (note received-p) = (multiple-value-list
                                  (sb-concurrency:receive-message-no-hang (gnome-notes gnome)))
        while received-p
        do (realize-gnome-note gnome note))
  (alexandria:when-let ((finished (gnome-turn-finished-at gnome)))
    (when (and (gnome-bubbles gnome)
               (> (/ (- (get-internal-real-time) finished)
                     (float internal-time-units-per-second 1.0))
                  *bubble-linger-seconds*))
      (clear-gnome-bubbles gnome)))
  gnome)

(defparameter *embodied-agent-turn-speed* 5d0
  "How fast an idle agent turns to face the player, in radians per second.")

(defparameter *embodied-agent-attention-distance* 6d0
  "How near the player must be for an idle agent to turn to face them.")

(defun turn-embodied-agent-toward-player (agent session seconds)
  "Turn idle AGENT a little toward the player when focused or near."
  (let* ((player (luvcraft:luvcraft-session-player session))
         (dx (- (luvcraft:player-x player) (luvcraft::body-x agent)))
         (dz (- (luvcraft:player-z player) (luvcraft::body-z agent)))
         (distance (sqrt (+ (* dx dx) (* dz dz)))))
    (when (and (> distance 0.25d0)
               (or (eq agent (luvcraft:luvcraft-session-modal-focus session))
                   (< distance *embodied-agent-attention-distance*)))
      (let* ((yaw (embodied-agent-facing-yaw agent))
             ;; The signed difference, in (-pi, pi].
             (turn (- (mod (+ (- (atan dx dz) yaw) pi) (* 2 pi)) pi))
             (step (* *embodied-agent-turn-speed* seconds)))
        (setf (embodied-agent-facing-yaw agent)
              (+ yaw (max (- step) (min step turn))))))))

(defmethod luvcraft:advance-luvcraft-overlay
    ((agent embodied-agent) session seconds)
  "Run AGENT's Move To motor at the same fixed step as the player."
  (incf (embodied-agent-movement-accumulator agent) seconds)
  (loop while (>= (embodied-agent-movement-accumulator agent)
                  luvcraft::+player-physics-step+)
        do (when (luvcraft:body-movement-action agent)
             (luvcraft:advance-body-movement
              agent (luvcraft:luvcraft-session-world session)
              luvcraft::+player-physics-step+)
             (let* ((velocity (luvcraft:body-velocity agent))
                    (x (luvcraft::vec3-x velocity))
                    (z (luvcraft::vec3-z velocity)))
               (when (> (+ (* x x) (* z z)) 0.09d0)
                 (setf (embodied-agent-facing-yaw agent) (atan x z)))))
           (decf (embodied-agent-movement-accumulator agent)
                 luvcraft::+player-physics-step+))
  (unless (luvcraft:body-movement-action agent)
    (turn-embodied-agent-toward-player agent session seconds))
  ;; The public place follows the continuous base as it crosses cell bounds.
  (multiple-value-bind (x y z) (luvcraft:body-cell agent)
    (setf (gnome-x agent) x (gnome-y agent) y (gnome-z agent) z))
  agent)

(defmethod luvcraft:release-luvcraft-overlay :after ((gnome embodied-agent))
  (alexandria:when-let ((approval (embodied-agent-pending-approval gnome)))
    (deny-tool-approval approval "The embodied agent left the world."))
  (setf *agents* (delete gnome *agents* :test #'eq))
  (release-embodied-agent-harness gnome))

;;; ---------------------------------------------------------------------
;;; Spawning one

(defun spawn-embodied-agent (class &key (session luvcraft:*session*) x y z)
  "Spawn an embodied agent of CLASS at integer cell X,Y,Z and return it.

With no coordinate, choose an empty cell a few steps ahead of the player and
stand the agent on the first supporting block.  The cell names its discrete
place while its position and velocity continuously realize travel between
places."
  (let* ((player (luvcraft:luvcraft-session-player session))
         (camera (luvcraft:luvcraft-session-camera session))
         (world (luvcraft:luvcraft-session-world session)))
    (unless x
      (multiple-value-bind (right up forward) (luvcraft:camera-basis camera)
        (declare (ignore right up))
        (setf x (floor (+ (luvcraft:player-x player) (* 3.5 (luvcraft::vec3-x forward))))
              z (floor (+ (luvcraft:player-z player) (* 3.5 (luvcraft::vec3-z forward))))
              y (floor (luvcraft:player-y player)))
        ;; Stand on the ground, not in it.
        (loop while (luvcraft:world-block-at world x y z) do (incf y))
        (loop while (and (> y 0) (null (luvcraft:world-block-at world x (1- y) z)))
              do (decf y))))
    (unless (and (integerp x) (integerp y) (integerp z))
      (error "An agent needs an integer cell, got (~S ~S ~S)." x y z))
    (when (luvcraft:world-block-at world x y z)
      (error "Cell (~D ~D ~D) is occupied by terrain." x y z))
    (let ((existing (agent-at session x y z)))
      (cond ((null existing)
             (prog1 (attach-embodied-agent
                     class session x y z
                     ;; Facing back along the camera: toward whoever spawned it.
                     :facing-yaw (+ (luvcraft:camera-yaw camera) pi))
               (luvcraft:request-luvcraft-session-checkpoint session)))
            ((typep existing class) existing)
            (t (error "Cell (~D ~D ~D) is occupied by ~A."
                      x y z (embodied-agent-name existing)))))))

(defun spawn-agent (&key (session luvcraft:*session*) x y z)
  "Spawn a visible gnome agent, choosing a supported cell when omitted."
  (spawn-embodied-agent 'gnome :session session :x x :y y :z z))

(define-command (com-spawn-agent :command-table luvcraft.clim::luvcraft-world
                                  :name "Spawn Gnome")
    ()
  "Spawn a visible gnome agent a few discrete cells ahead of the player."
  (spawn-agent :session (luvcraft.clim::luvcraft-command-session)))
