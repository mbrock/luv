(in-package #:luft.render)

(defvar *viewer* nil)

;;; Host protocols deliberately name neither a game nor a widget toolkit.
;;; Attachment and detachment run on the canvas thread (or before it starts).
(defgeneric attach-viewer-overlay (overlay viewer)
  (:method (overlay viewer) (declare (ignore overlay viewer)) nil))
(defgeneric refresh-viewer-overlay (overlay viewer)
  (:documentation "Publish retained state before any render pass opens.")
  (:method (overlay viewer) (declare (ignore overlay viewer)) nil))
(defgeneric advance-viewer-overlay (overlay viewer seconds)
  (:method (overlay viewer seconds) (declare (ignore overlay viewer seconds)) nil))
(defgeneric viewer-overlay-stage (overlay)
  (:documentation "Return :SCENE, :WORLD-PANEL, :VIEWMODEL, :HUD, or :NONE.")
  (:method (overlay) (declare (ignore overlay)) :none))
(defgeneric viewer-world-panel-depth (overlay viewer)
  (:documentation "Camera-forward distance for far-to-near panel ordering.")
  (:method (overlay viewer) (declare (ignore overlay viewer)) 0))
(defgeneric encode-viewer-overlay (overlay viewer pass surface-texture)
  (:documentation "Replay prepared state into the host's open PASS.")
  (:method (overlay viewer pass surface-texture)
    (declare (ignore overlay viewer pass surface-texture)) nil))
(defgeneric handle-viewer-overlay-event (overlay viewer canvas event)
  (:method (overlay viewer canvas event)
    (declare (ignore overlay viewer canvas event)) nil))
(defgeneric quiesce-viewer-overlay (overlay)
  (:method (overlay) (declare (ignore overlay)) nil))
(defgeneric release-viewer-overlay (overlay)
  (:method (overlay) (declare (ignore overlay)) nil))
(defgeneric evict-viewer-overlay-frame-key (overlay frame-key)
  (:method (overlay frame-key) (declare (ignore overlay frame-key)) nil))
(defgeneric viewer-overlay-focus-insets (overlay viewer)
  (:method (overlay viewer) (declare (ignore overlay viewer)) (values 0 0 0 0)))
(defgeneric viewer-focus-score (focus viewer)
  (:method (focus viewer) (declare (ignore focus viewer)) nil))
(defgeneric viewer-focus-entered (focus viewer)
  (:method (focus viewer) (declare (ignore focus viewer)) nil))
(defgeneric viewer-focus-left (focus viewer)
  (:method (focus viewer) (declare (ignore focus viewer)) nil))
(defgeneric handle-viewer-focus-event (focus viewer canvas event)
  (:method (focus viewer canvas event)
    (declare (ignore focus viewer canvas event)) nil))
(defgeneric viewer-focus-dismiss-key-p (focus viewer event)
  (:documentation "Whether the host may dismiss FOCUS on Escape or Tab.")
  (:method (focus viewer event) (declare (ignore focus viewer event)) t))
(defgeneric viewer-focus-camera-pose (focus viewer)
  (:documentation "Return a host CAMERA-POSE in Luft's Z-up coordinates, or NIL.")
  (:method (focus viewer) (declare (ignore focus viewer)) nil))
(defgeneric viewer-focus-carries-player-p (focus)
  (:documentation "Whether FOCUS positions the player instead of player physics.")
  (:method (focus) (declare (ignore focus)) nil))
(defgeneric viewer-focus-return-camera-pose (viewer origin)
  (:documentation "Optional moving return pose to ease toward after leaving focus.")
  (:method (viewer origin) (declare (ignore viewer origin)) nil))

(defun add-viewer-overlay (viewer overlay)
  (unless (member overlay (viewer-overlays viewer) :test #'eq)
    (attach-viewer-overlay overlay viewer)
    (setf (viewer-overlays viewer)
          (append (viewer-overlays viewer) (list overlay))))
  overlay)

(defun remove-viewer-overlay (viewer overlay)
  (when (member overlay (viewer-overlays viewer) :test #'eq)
    (when (eq overlay (viewer-modal-focus viewer)) (unfocus-viewer viewer))
    (setf (viewer-overlays viewer) (remove overlay (viewer-overlays viewer) :test #'eq))
    (release-viewer-overlay overlay))
  overlay)

(defun encode-viewer-overlays (viewer stage pass surface-texture)
  (let ((overlays (remove-if-not (lambda (overlay) (eq stage (viewer-overlay-stage overlay)))
                                 (viewer-overlays viewer))))
    (when (eq stage :world-panel)
      (setf overlays (stable-sort overlays #'> :key (lambda (overlay)
                                                     (viewer-world-panel-depth overlay viewer)))))
    (dolist (overlay overlays)
      (encode-viewer-overlay overlay viewer pass surface-texture))))

(defun unfocus-viewer (viewer)
  (let ((focus (viewer-modal-focus viewer)))
    (when focus
      (setf (viewer-modal-focus viewer) nil)
      (clear-viewer-controls viewer)
      (viewer-focus-left focus viewer))
    focus))

(defun focus-viewer (viewer focus)
  (when (null focus) (error "Use UNFOCUS-VIEWER to leave focus."))
  (unless (eq focus (viewer-modal-focus viewer))
    (unfocus-viewer viewer)
    (unless (viewer-focus-camera-origin viewer)
      (setf (viewer-focus-camera-origin viewer)
            (camera-pose-from-camera (viewer-camera viewer))))
    (clear-viewer-controls viewer)
    (when (viewer-pointer-captured-p viewer)
      (set-canvas-relative-pointer-mode (viewer-canvas viewer) nil)
      (setf (viewer-pointer-captured-p viewer) nil))
    (setf (viewer-modal-focus viewer) focus)
    (handler-case (viewer-focus-entered focus viewer)
      (error (condition)
        (unfocus-viewer viewer)
        (error condition))))
  focus)

(defun soft-follow-step (current target seconds quiet-radius)
  "Move CURRENT toward TARGET outside a quiet zone, catching up with distance."
  (let* ((difference (- target current))
         (distance (abs difference))
         (excess (max 0.0 (- distance quiet-radius))))
    (if (zerop excess)
        current
        (let* ((rate (+ 1.8 (* 0.9 excess)))
               (blend (- 1.0 (exp (- (* rate seconds))))))
          (+ current (* (signum difference) excess blend))))))

(defun follow-character (camera player &key (distance 18.0) seconds)
  "Follow PLAYER through a quiet zone with distance-sensitive catch-up."
  (multiple-value-bind (right up forward) (camera-basis camera)
    (declare (ignore right up))
    (let* ((player-position (body-position (character-body player)))
           (heading-x (character-heading-x player))
           (heading-y (character-heading-y player))
           ;; Showing more of where the traveler is going makes movement legible.
           (aim-x (+ (vec3-x player-position) (* 2.4 heading-x)))
           (aim-y (+ (vec3-y player-position) (* 2.4 heading-y)))
           (aim-z (+ (vec3-z player-position) 1.45))
           (target-x (- aim-x (* distance (vec3-x forward))))
           (target-y (- aim-y (* distance (vec3-y forward))))
           (target-z (- aim-z (* distance (vec3-z forward))))
           (camera-position (camera-position camera)))
      (if (null seconds)
          (setf (vec3-x camera-position) target-x
                (vec3-y camera-position) target-y
                (vec3-z camera-position) target-z)
          (setf (vec3-x camera-position)
                (soft-follow-step (vec3-x camera-position)
                                  target-x seconds 0.28)
                (vec3-y camera-position)
                (soft-follow-step (vec3-y camera-position)
                                  target-y seconds 0.28)
                ;; Let a whole stair tread pass without bobbing the frame.
                (vec3-z camera-position)
                (soft-follow-step (vec3-z camera-position)
                                  target-z seconds 0.85)))))
  camera)

(defun character-render-lanes (player)
  "Return PLAYER's FIGURE-LANES for the renderer's figure stage."
  (let ((body (character-body player)))
    (figure-lanes (body-position body) (body-previous-position body)
                  (character-gait player) (character-previous-gait player)
                  (character-heading-x player) (character-heading-y player)
                  (character-previous-heading-x player)
                  (character-previous-heading-y player))))

(defparameter *inspection-ink-p* t
  "Whether a ray hit gets a blueprint reticle and local triangle-edge lens.")

(defparameter *inspection-reach* 600.0
  "How far, in cells, the atelier's pointer ray may inspect.")

(defparameter *character-time* nil
  "Animation clock, in seconds, to hold the traveler at, or NIL to run free.

A character plate needs the same pose every time it is rendered.  The viewer
otherwise derives the clock from its own frame counter, which no capture can
predict.")

(defclass viewer-mode () ())

(defclass isometric-walk-mode (viewer-mode) ()
  (:documentation
   "Absolute-pointer LUFT play: hover terrain, click a route, scroll zoom."))

(defclass world-edit-mode (isometric-walk-mode) ()
  (:documentation
   "Absolute-pointer authoring: inspect terrain and edit its occupied cells."))

(defclass first-person-mode (viewer-mode) ()
  (:documentation "Eye-level walking, mouse look, and short-reach block editing."))

(defparameter *first-person-eye-height* 1.62)
(defconstant +first-person-reach+ 6.0)

(defclass orbit-mode (viewer-mode) ()
  (:documentation
   "The original relative-pointer atelier orbit and direct keyboard mode."))

(defclass free-camera-mode (orbit-mode) ()
  (:documentation
   "A detached camera: mouse look, WASD and Space/Shift fly it, the character
waits where it stands, and streaming follows the camera."))

(defgeneric viewer-mode-inspection-p (mode)
  (:documentation "Whether MODE continuously points into LUFT terrain."))

(defmethod viewer-mode-inspection-p ((mode viewer-mode)) nil)
(defmethod viewer-mode-inspection-p ((mode first-person-mode)) t)
(defmethod viewer-mode-inspection-p ((mode isometric-walk-mode)) t)

(defgeneric viewer-mode-allows-atelier-keys-p (mode))
(defmethod viewer-mode-allows-atelier-keys-p ((mode viewer-mode)) nil)
(defmethod viewer-mode-allows-atelier-keys-p ((mode isometric-walk-mode)) t)

(defclass site-inspection ()
  ((source :initarg :source :reader site-inspection-source)
   (site :initarg :site :reader site-inspection-site)
   (cell :initarg :cell :reader site-inspection-cell)
   (point :initarg :point :reader site-inspection-point)
   (distance :initarg :distance :reader site-inspection-distance)
   (star-mask :initarg :star-mask :reader site-inspection-star-mask)
   (stock :initarg :stock :reader site-inspection-stock))
  (:documentation
   "One retained semantic ray hit, suitable for sparse inspection.

LUFT sites remain packed integers in dense products.  This object exists only
at the atelier boundary where a person has selected one site."))

(defmethod print-object ((inspection site-inspection) stream)
  (print-unreadable-object (inspection stream :type t)
    (let ((site (site-inspection-site inspection)))
      (format stream "(~D ~D ~D) extent ~3,'0B ~:[-~;+~] at ~,2F"
              (luft:site-x site) (luft:site-y site) (luft:site-z site)
              (luft:site-extent site) (luft:site-positive-p site)
              (site-inspection-distance inspection)))))

(defun make-fly-camera
    (&key (position
            (make-vec3 (+ 70.0 +sanctuary-origin-x+)
                       (+ -18.0 +sanctuary-origin-y+) 50.0))
          (yaw 2.2455373) (pitch -0.5165006)
          (field-of-view 0.9599311))
  (make-instance 'fly-camera :position position :yaw yaw :pitch pitch
                             :field-of-view field-of-view))

(defun make-scene-walking-character (scene)
  "Make SCENE's player at a supported authored spawn."
  (if (and (typep scene 'streaming-scene)
           (streaming-scene-source scene))
      (multiple-value-bind (x y z)
          (world-source-spawn (streaming-scene-source scene))
        (make-walking-character
         :position (make-vec3 (+ x 0.5) (+ y 0.5) (coerce z 'single-float))))
      (make-walking-character
       :position (make-vec3 (+ +sanctuary-origin-x+ 29.5)
                            (+ +sanctuary-origin-y+ 24.5) 14.0))))

(defun face-viewer-spawn-view (viewer)
  "Turn VIEWER's camera toward the summit its scenic spawn was chosen for."
  (let ((source (viewer-source viewer)))
    (when (and (typep source 'streaming-scene)
               (streaming-scene-source source))
      (setf (camera-yaw (viewer-camera viewer))
            (nth-value 3 (world-source-spawn (streaming-scene-source source)))
            ;; A little above level: the peak, and sky over it.
            (camera-pitch (viewer-camera viewer)) 0.08)))
  viewer)

(defun reset-viewer-camera (&optional (viewer *viewer*))
  "Return VIEWER to its scene's spawn and following isometric view."
  (when viewer
    (let ((camera (viewer-camera viewer))
          (player (viewer-player viewer)))
      (setf (camera-yaw camera) 2.2455373
            (camera-pitch camera) -0.5165006
            (camera-field-of-view camera) 0.9599311
            *projection* :isometric
            ;; The player owns the frame now: keep the playable view close
            ;; enough to read footsteps and terrain relief without losing the
            ;; next turn of the route.
            *isometric-height* (if player 18.0 64.0))
      (if player
          (let ((spawn (make-scene-walking-character (viewer-source viewer))))
            (remove-simulation-character (viewer-simulation viewer) player)
            (setf (viewer-player viewer) spawn)
            (follow-character camera spawn)
            ;; Reset is also a camera move: do not briefly reveal the old
            ;; outside perch when the spawn happens to be indoors.
            (if (typep (viewer-mode viewer) 'first-person-mode)
                (progn
                  (setf *projection* :perspective)
                  (face-viewer-spawn-view viewer)
                  (place-viewer-at-player-eyes viewer))
                (constrain-viewer-follow-camera viewer)))
          (setf (camera-position camera)
                (make-vec3 (+ 70.0 +sanctuary-origin-x+)
                           (+ -18.0 +sanctuary-origin-y+) 50.0)))
      (when (viewer-renderer viewer)
        (setf (renderer-history-valid-p (viewer-renderer viewer)) nil))))
  viewer)

(defun rotate-viewer-eighth-turn (viewer direction)
  "Orbit VIEWER's following isometric camera by one signed eighth-turn."
  (check-type direction (member -1 1))
  (when (typep (viewer-mode viewer) 'isometric-walk-mode)
    (let ((camera (viewer-camera viewer)))
      (target-camera-yaw
       camera (+ (camera-target-yaw camera) (* direction (/ pi 4))))))
  viewer)

(defgeneric inspection-face-stock (source face)
  (:documentation "Return the atelier stock at FACE in SOURCE."))

(defmethod inspection-face-stock ((source t) face)
  (default-face-stock face))

(defun make-site-inspection (source face cell-x cell-y cell-z point distance)
  (let* ((solid (inspection-source-solid source))
         (domain (luft:fiber-store-domain solid))
         (occupancy (lambda (x y z) (inspection-cell-bit solid x y z)))
         (cell (luft:make-site domain cell-x cell-y cell-z
                               luft:+cell-extent+ 1)))
    (make-instance
     'site-inspection :source source :site face :cell cell :point point
     :distance distance
     :star-mask
     (luft:site-star-occupancy-mask
      domain
      (luft:make-site domain cell-x cell-y cell-z luft:+vertex-extent+ 1)
      occupancy)
     :stock (inspection-face-stock source face))))

(defun raycast-site (source origin direction
                     &key (max-distance *inspection-reach*))
  "Return the SITE-INSPECTION of the first outward face a ray meets.

The terrain's RAYCAST-FACE answers the query; the inspection is the one
sparse object boundary over the chunk fibers and dense face records."
  (multiple-value-bind (face x y z point distance)
      (raycast-face source origin direction :max-distance max-distance
                                            :fixtures t)
    (when face
      (make-site-inspection source face x y z point distance))))

(defun constrain-viewer-follow-camera (viewer)
  "Keep the following eye and its near plane on the player's side of walls.

Start at the body, not the look-ahead target, which can itself be inside a
wall. Corner rays reserve space for the near plane, even at grazing angles."
  (let ((player (viewer-player viewer)))
    (when player
      (let* ((position (body-position (character-body player)))
             (aim (make-vec3 (vec3-x position)
                            (vec3-y position)
                            (+ (vec3-z position) 1.45)))
             (eye (camera-position (viewer-camera viewer)))
             (delta (make-vec3 (- (vec3-x eye) (vec3-x aim))
                              (- (vec3-y eye) (vec3-y aim))
                              (- (vec3-z eye) (vec3-z aim))))
             (distance (vec3-length delta))
             (safe-distance distance))
        (when (> distance 0.01)
          (dolist (offset '((0 0 0)
                            (-0.16 -0.16 -0.16) (-0.16 -0.16 0.16)
                            (-0.16 0.16 -0.16) (-0.16 0.16 0.16)
                            (0.16 -0.16 -0.16) (0.16 -0.16 0.16)
                            (0.16 0.16 -0.16) (0.16 0.16 0.16)))
            (let* ((origin (make-vec3
                            (+ (vec3-x aim) (first offset))
                            (+ (vec3-y aim) (second offset))
                            (+ (vec3-z aim) (third offset))))
                   (inspection (raycast-site (viewer-source viewer) origin delta
                                             :max-distance distance)))
              (when inspection
                (setf safe-distance
                      (min safe-distance
                           (max 0.0 (- (site-inspection-distance inspection) 0.02)))))))
          (when (< safe-distance distance)
            (setf (camera-position (viewer-camera viewer))
                  (add-scaled-directions aim delta (/ safe-distance distance))))))))
  viewer)

(defun viewer-logical-extent (viewer)
  (let ((canvas (viewer-canvas viewer)))
    (list (canvas-width canvas) (canvas-height canvas))))

(defun viewer-projection (viewer)
  "The active camera mode owns its projection, including across live reloads."
  (if (typep (viewer-mode viewer) 'isometric-walk-mode)
      :isometric :perspective))

(defun viewer-pointer-position (viewer)
  (let ((extent (viewer-logical-extent viewer)))
    (if (or (viewer-pointer-captured-p viewer)
            (typep (viewer-mode viewer) 'first-person-mode))
        (values (/ (first extent) 2.0) (/ (second extent) 2.0))
        (values (or (viewer-pointer-x viewer) (/ (first extent) 2.0))
                (or (viewer-pointer-y viewer) (/ (second extent) 2.0))))))

(defun viewer-pointer-ray (viewer)
  "Return the world-space origin and direction through VIEWER's pointer."
  (let ((*projection* (viewer-projection viewer))
        (extent (viewer-logical-extent viewer)))
    (multiple-value-bind (pointer-x pointer-y)
        (viewer-pointer-position viewer)
      (camera-pointer-ray (viewer-camera viewer)
                          (first extent) (second extent)
                          pointer-x pointer-y))))

(defun site-inspection-adjacent-cell (inspection)
  "Return the empty-side cell immediately outside INSPECTION's face."
  (let* ((source (site-inspection-source inspection))
         (domain (luft:fiber-store-domain (inspection-source-solid source)))
         (cell (site-inspection-cell inspection)))
    (multiple-value-bind (dx dy dz)
        (luft:face-oriented-normal (site-inspection-site inspection))
      (luft:make-site
       domain (+ (luft:site-x cell) dx) (+ (luft:site-y cell) dy)
       (+ (luft:site-z cell) dz) luft:+cell-extent+ 1))))

(defgeneric viewer-world-actor (viewer)
  (:documentation "The principal whose journal events VIEWER's edits are; undo is its own.")
  (:method (viewer)
    (declare (ignore viewer))
    :local))

(defvar *viewer-world-edit-cause* :edit
  "Why APPLY-VIEWER-WORLD-EDIT changes a cell: :UNDO and :REDO take back or
repeat the actor's own latest transaction rather than sequence a new change.")

(defgeneric apply-viewer-world-edit (viewer cell placement)
  (:documentation "Apply one world edit; games may account for owned materials."))

(defmethod apply-viewer-world-edit (viewer cell placement)
  "Sequence one edit as VIEWER's actor, returning its event and status."
  (let ((scene (viewer-source viewer))
        (production-system (viewer-production-system viewer)))
    (cond
      ((or (not (typep scene 'streaming-scene)) (null production-system))
       (setf (viewer-last-edit-status viewer) :not-editable)
       (values nil :not-editable))
      ((and placement
            (some (lambda (body) (body-overlaps-cell-p body cell))
                  (simulation-bodies (viewer-simulation viewer))))
       (setf (viewer-last-edit-status viewer) :occupied)
       (values nil :occupied))
      (t
       (multiple-value-bind (event status)
           (let ((actor (viewer-world-actor viewer))
                 (cause *viewer-world-edit-cause*)
                 (bevel-width luft:+mesh-bevel-width+))
             (case cause
               ((:undo :redo)
                (multiple-value-bind (events status)
                    (funcall (if (eq cause :undo) #'undo-world-events #'redo-world-events)
                             scene actor :production-system production-system
                                         :bevel-width bevel-width)
                  (values (first events) status)))
               (t (edit-world-cell scene cell placement
                                   :actor actor :cause cause
                                   :production-system production-system
                                   :bevel-width bevel-width))))
         (when event
           (setf (viewer-inspection viewer) nil))
         (setf (viewer-last-edit-status viewer) status)
         (values event status))))))

(defun repeat-viewer-world-edit (viewer cause)
  "Undo or redo VIEWER's actor's latest transaction through the edit boundary."
  (let ((scene (viewer-source viewer)))
    (when (typep scene 'streaming-scene)
      (let* ((journal (streaming-scene-journal scene))
             (transaction
               (funcall (if (eq cause :undo)
                            #'world-journal-undoable-transaction
                            #'world-journal-redoable-transaction)
                        journal (viewer-world-actor viewer)))
             (event (and transaction
                         (first (world-journal-transaction-events
                                 journal transaction)))))
        (when event
          ;; Games account for the cell's change, as they do for a click.
          (let ((*viewer-world-edit-cause* cause))
            (nth-value 1 (apply-viewer-world-edit
                          viewer (world-event-site event)
                          (if (eq cause :undo)
                              (world-event-before event)
                              (world-event-after event))))))))))

(defun undo-viewer-world-edit (viewer)
  (repeat-viewer-world-edit viewer :undo))

(defun redo-viewer-world-edit (viewer)
  (repeat-viewer-world-edit viewer :redo))

(defun same-inspected-site-p (left right)
  (or (eq left right)
      (and left right
           (= (site-inspection-site left) (site-inspection-site right)))))

(defun update-viewer-inspection (viewer)
  (multiple-value-bind (origin direction) (viewer-pointer-ray viewer)
    (let* ((inspection
             (handler-case
                 (raycast-site (viewer-source viewer) origin direction
                               :max-distance
                               (if (typep (viewer-mode viewer) 'first-person-mode)
                                   +first-person-reach+ *inspection-reach*))
               (luft:outside-domain () nil)))
           (changed-p
             (not (same-inspected-site-p
                   inspection (viewer-inspection viewer)))))
      ;; Retain the exact current distance and point even while the semantic
      ;; site remains the same; repaint McCLIM only at semantic boundaries.
      (setf (viewer-inspection viewer) inspection)
      (when changed-p (refresh-viewer-inspector viewer))
      inspection)))

(defun viewer-pointer-fraction (viewer)
  "Where VIEWER's pointer sits, as fractions of its logical extent."
  (let ((logical-extent (viewer-logical-extent viewer)))
    (multiple-value-bind (pointer-x pointer-y)
        (viewer-pointer-position viewer)
      (list (/ pointer-x (first logical-extent))
            (/ pointer-y (second logical-extent))))))

(declaim (ftype function load-luft-world-description
                restore-luft-world-player
                note-viewer-world-pathname
                persistent-world-source
                save-viewer-world
                autosave-viewer-world
                default-luft-world-pathname))

(declaim (ftype function viewer-surface-view
                viewer-inspector-p
                viewer-inspector-mirror
                refresh-viewer-tracy-capture
                quiesce-viewer-services
                attach-viewer-lobby
                make-tracked-renderer
                attach-viewer-live-artifact
                viewer-live-artifact
                release-viewer-live-artifact
                force-viewer-live-artifact-refresh
                note-viewer-renderer-replacement
                encode-viewer-frame-recording
                stop-viewer-frame-recording
                %stop-viewer-frame-recording
                %perform-viewer-stop))

(defun prepare-viewer-frame-renderer (viewer)
  "Publish frame-boundary service state, then borrow VIEWER's renderer.

An application operation may transactionally replace the complete renderer
cohort and retire the previous one.  No frame may borrow that previous cohort
before the operation boundary, or it would encode through resources which the
  same canvas thread has just retired."
  (refresh-viewer-tracy-capture viewer)
  (dolist (overlay (copy-list (viewer-overlays viewer)))
    ;; Refreshing a companion can remove and release its current thought cloud.
    (when (member overlay (viewer-overlays viewer) :test #'eq)
      (refresh-viewer-overlay overlay viewer)))
  ;; Inspector repaint is semantic and therefore sparse.  Shader definitions
  ;; are independently live, so the static retained stream still refreshes its
  ;; direct compositor here, before ENCODE-RENDERER-FRAME opens a pass.
  (when (and (viewer-inspector-p viewer)
             (viewer-inspector-mirror viewer))
    (mcluv:prepare-gpu-mirror-compositor
     (viewer-inspector-mirror viewer)))
  (or (viewer-renderer viewer)
      (error "LUFT viewer has no renderer after frame-boundary publication.")))

(defgeneric viewer-figures (viewer)
  (:documentation "The game's figure instances for this frame, including any visible player."))

(defmethod viewer-figures ((viewer t))
  (let ((player (and (not (typep (viewer-mode viewer) 'first-person-mode))
                     (not (viewer-focus-carries-player-p (viewer-modal-focus viewer)))
                     (viewer-player viewer))))
    (when player (list (character-render-lanes player)))))

(defmethod encode-viewer-frame
    (viewer encoder surface-texture extent
     &key (inspector-p (viewer-inspector-p viewer)))
  (let* ((*fixed-render-scale*
           (canvas-fixed-render-scale (viewer-canvas viewer)))
         (renderer (prepare-viewer-frame-renderer viewer))
         (*renderer-temporal-scene-overlay-encoder*
           (lambda (pass)
             (encode-viewer-overlays viewer :temporal-scene pass surface-texture)))
         (*renderer-scene-overlay-encoder*
           (lambda (pass)
             (encode-viewer-overlays viewer :scene pass surface-texture)
             (unless (renderer-temporal-p renderer)
               (encode-viewer-overlays viewer :temporal-scene pass surface-texture))))
         (*renderer-viewmodel-encoder*
           (lambda (pass)
             (encode-viewer-overlays viewer :viewmodel pass surface-texture)))
         (*renderer-world-panel-encoder*
           (lambda (pass)
             (encode-viewer-overlays viewer :world-panel pass surface-texture)))
         (inspection
           (and (or inspector-p
                    (viewer-mode-inspection-p (viewer-mode viewer)))
                (update-viewer-inspection viewer))))
    ;; Frame-boundary state is now published. Encoding below only replays
    ;; prepared GPU commands against the renderer borrowed afterward.
    (encode-renderer-view
     renderer (viewer-context viewer) encoder surface-texture
     (viewer-surface-view viewer surface-texture) extent (viewer-camera viewer)
     :projection (viewer-projection viewer)
     :figures (viewer-figures viewer)
     :pointer (viewer-pointer-fraction viewer)
     :ink-strength (if (and inspection (viewer-inspection-ink-p viewer)) 1.0 0.0)
     :bevel-width (viewer-bevel-width viewer)
     :material-bevels-p (viewer-material-bevels-p viewer)
     :fixed-exposure (viewer-fixed-exposure viewer)
     :first-person-p (and (typep (viewer-mode viewer) 'first-person-mode)
                          (null (viewer-modal-focus viewer)))
     :effect-time (or *flame-time* (viewer-last-timestamp viewer) 0.0)
     ;; Dense lattice dots are a close-study diagnostic, not a terrain view:
     ;; streamed chunks can each contain more than a million markers. The
     ;; shader-backed construction lines remain controlled by *WIREFRAME*.
     :construction-p (and (plusp *wireframe*)
                          (not (typep (viewer-source viewer)
                                      'streaming-scene)))
     :overlay-encoder
     (lambda (pass)
       (encode-viewer-overlays viewer :hud pass surface-texture)
       (when inspector-p
         (mcluv:encode-direct-gpu-mirror
          (viewer-inspector-compositor viewer) pass surface-texture
          (viewer-inspector-state viewer extent)))
       ;; The application supplies only its open final pass; the shell
       ;; remains the owner of layout, retained media, and replay state.
       (when-let
           ((workbench (luv.workbench:application-workbench viewer)))
         (luv.workbench:encode-workbench
          workbench pass surface-texture))))))

(clim:define-command-table luft-window)
(clim:define-command-table luft-window-release)
(clim:define-command-table luft-atelier-window :inherit-from (luft-window) :inherit-menu t)
;;; Walking, jumping, flight, and the workbench's tools belong to any game
;;; played in a viewer; the atelier's own instruments inherit them.
(clim:define-command-table luft-play)
(clim:define-command-table luft-play-release)
(clim:define-command-table luft-atelier :inherit-from (luft-play) :inherit-menu t)
(clim:define-command-table luft-atelier-release :inherit-from (luft-play-release) :inherit-menu t)

(defconstant +site-inspector-width+ 372)
(defconstant +site-inspector-height+ 306)

(defclass site-inspector-pane (clim:application-pane) ())

(clim:define-presentation-type luft-site ())

(defun site-extent-label (site)
  (with-output-to-string (stream)
    (dolist (axis '(:x :y :z))
      (when (luft:site-extends-p site axis)
        (write-char (char (symbol-name axis) 0) stream)))))

(defun inspector-row (stream y label value &key presentation)
  (clim:draw-text* stream label 18 y :align-y :center :text-size 12
                   :ink (clim:make-rgb-color 0.48 0.52 0.55))
  (flet ((draw ()
           (clim:draw-text* stream value 148 y :align-y :center :text-size 12
                            :ink (clim:make-rgb-color 0.86 0.88 0.84))))
    (if presentation
        (clim:with-output-as-presentation (stream presentation 'luft-site)
          (draw))
        (draw))))

(defun bevel-width-label (bevel-width)
  (cond
    ((zerop bevel-width) "0")
    ((integerp bevel-width)
     (let ((divisor (gcd bevel-width luft:+mesh-cell-size+)))
       (format nil "~D/~D"
               (/ bevel-width divisor)
               (/ luft:+mesh-cell-size+ divisor))))
    (t (format nil "~,2F" (/ bevel-width luft:+mesh-cell-size+)))))

(defun viewer-bevel-proportion (viewer)
  (/ (float (viewer-bevel-width viewer) 1.0f0)
     (float luft:+mesh-cell-size+ 1.0f0)))

(defun (setf viewer-bevel-proportion) (proportion viewer)
  (let* ((clamped (min 0.5f0 (max 0.0f0 (float proportion 1.0f0))))
         (ticks (* clamped luft:+mesh-cell-size+))
         (nearest (round ticks)))
    (setf (viewer-bevel-width viewer)
          (if (< (abs (- ticks nearest)) 1e-4) nearest ticks))
    clamped))

(defun viewer-bevel-label (viewer)
  (if (viewer-terrain-bevels-p viewer)
      (bevel-width-label (viewer-bevel-width viewer))
      "off"))

(defun display-site-inspector (viewer stream)
  "Draw VIEWER's current sparse ray hit as McCLIM presentations."
  (clim:draw-rectangle* stream 0 0 +site-inspector-width+
                        +site-inspector-height+
                        :ink (clim:make-rgb-color 0.025 0.070 0.090))
  (clim:draw-text* stream
                   (format nil "LUFT · BEVEL ~A · C LINES ~A"
                           (viewer-bevel-label viewer)
                           (if (plusp *wireframe*) "ON" "OFF"))
                   18 25 :align-y :center :text-size 14
                   :text-face :bold
                   :ink (clim:make-rgb-color 0.42 0.91 0.94))
  (let ((inspection (viewer-inspection viewer)))
    (if (null inspection)
        (progn
          (clim:draw-text* stream "point at the boundary" 18 60
                           :align-y :center :text-size 13
                           :ink (clim:make-rgb-color 0.58 0.62 0.62))
          (clim:draw-text* stream "escape releases input; click locks it" 18 84
                           :align-y :center :text-size 11
                           :ink (clim:make-rgb-color 0.40 0.44 0.45)))
        (let* ((site (site-inspection-site inspection))
               (cell (site-inspection-cell inspection))
               (point (site-inspection-point inspection))
               (star-mask (site-inspection-star-mask inspection)))
          (inspector-row
           stream 57 "site"
           (format nil "~D, ~D, ~D" (luft:site-x site)
                   (luft:site-y site) (luft:site-z site))
           :presentation site)
          (inspector-row stream 80 "extent"
                         (format nil "~A · dimension ~D"
                                 (site-extent-label site)
                                 (luft:site-dimension site)))
          (inspector-row stream 103 "orientation"
                         (if (luft:site-positive-p site) "+" "−"))
          (inspector-row
           stream 126 "solid cell"
           (format nil "~D, ~D, ~D" (luft:site-x cell)
                   (luft:site-y cell) (luft:site-z cell))
           :presentation cell)
          (inspector-row stream 149 "distance"
                         (format nil "~,3F cells"
                                 (site-inspection-distance inspection)))
          (inspector-row stream 172 "world hit"
                         (format nil "~,2F  ~,2F  ~,2F"
                                 (vec3-x point) (vec3-y point)
                                 (vec3-z point)))
          (inspector-row stream 195 "stock"
                         (format nil "~D" (site-inspection-stock inspection)))
          (inspector-row stream 218 "cell-corner star"
                         (format nil "#x~2,'0X" star-mask))
          (inspector-row stream 241 "star topology"
                         (if (luft:star-singular-p star-mask)
                             "singular"
                             "regular"))
          (inspector-row stream 264 "atlas sheets"
                         (format nil "~D"
                                 (luft:star-sheet-count star-mask)))))))

(defun refresh-viewer-inspector (viewer)
  (let ((pane (and (viewer-inspector-p viewer)
                   (ignore-errors (clim:find-pane-named viewer 'inspector)))))
    (when pane
      (let ((mirror (clim:sheet-direct-mirror
                     (clim:frame-top-level-sheet viewer))))
        (setf (viewer-inspector-mirror viewer) mirror)
        (mcluv:call-with-gpu-mirror-sheet-repaint
         mirror pane
         (lambda ()
           (clim:redisplay-frame-pane viewer pane :force-p t)
           ;; Application panes may follow their output cursor even without
           ;; visible scroll bars; this fixed HUD stays pinned at its origin.
           (clim:scroll-extent pane 0 0))))))
  viewer)

(defun viewer-inspector-state (viewer extent)
  (declare (ignore extent))
  (when (viewer-inspector-mirror viewer)
    (let* ((logical-extent (viewer-logical-extent viewer))
           (width (first logical-extent))
           (height (second logical-extent))
           (margin 14.0)
           (half-width (/ +site-inspector-width+ width))
           (half-height (/ +site-inspector-height+ height))
           (center-x (- 1.0 (/ (* 2.0 margin) width) half-width))
           (center-y (- 1.0 (/ (* 2.0 margin) height) half-height)))
      (make-array
       12 :element-type 'single-float
       :initial-contents
       (mapcar (lambda (value) (coerce value 'single-float))
               (list center-x center-y 0.0 1.0
                     half-width 0.0 0.0 0.0
                     0.0 half-height 0.0 0.0))))))

(defclass viewer-service-state ()
  ((service-lock
    :initform (sb-thread:make-mutex :name "LUFT viewer services")
    :reader viewer-service-lock)
   (lobby-client :initform nil :accessor viewer-lobby-client)
   (tracy-capture-controller
    :initform nil :accessor viewer-tracy-capture-controller)
   (tracy-canvas-thread-named-p
    :initform nil :accessor viewer-tracy-canvas-thread-named-p)
   (agent :initform nil :accessor viewer-agent-service)))

(clim:define-application-frame game-host
    (clim:standard-application-frame canvas-event-handler
     viewer-service-state)
  ((canvas :initarg :canvas :initform nil :reader viewer-canvas)
   (overlays :initform nil :accessor viewer-overlays)
   (modal-focus :initform nil :accessor viewer-modal-focus)
   (focus-camera-origin :initform nil :accessor viewer-focus-camera-origin)
   (context :initarg :context :initform nil :reader viewer-context)
   (device :initarg :device :initform nil :reader viewer-device)
   (simulation :initarg :simulation :accessor viewer-simulation)
   (renderer :initarg :renderer :initform nil :accessor viewer-renderer)
   (production-system :initarg :production-system :initform nil
                      :accessor viewer-production-system)
   (bevel-width :initarg :bevel-width :initform 1
                :accessor viewer-bevel-width)
   (terrain-bevels-p :initarg :terrain-bevels-p :initform *terrain-bevels-p*
                     :accessor viewer-terrain-bevels-p)
   (material-bevels-p :initarg :material-bevels-p :initform t
                      :accessor viewer-material-bevels-p)
   (fixed-exposure :initarg :fixed-exposure :initform nil
                   :reader viewer-fixed-exposure)
   (camera :initarg :camera :initform (make-fly-camera) :reader viewer-camera)
   (player :initarg :player :initform nil :accessor viewer-player
           :documentation "The locally controlled character, not the world population.")
   (mode :initarg :mode :initform (make-instance 'first-person-mode)
         :accessor viewer-mode)
   (surface-views :initform (make-hash-table :test #'eql)
                  :reader viewer-surface-views)
   (controls :initform (make-hash-table :test #'eq)
             :reader viewer-controls)
   ;; Presses not yet spent by an input frame: each reaches exactly one.
   (pending-jump-p :initform nil :accessor viewer-pending-jump-p)
   (pending-flight-p :initform nil :accessor viewer-pending-flight-p)
   (input-tape :initform nil :accessor viewer-input-tape
               :documentation "NIL, or an INPUT-TAPE recording every input frame the player gets.")
   (pointer-captured-p :initform nil :accessor viewer-pointer-captured-p)
   (pointer-x :initform nil :accessor viewer-pointer-x)
   (pointer-y :initform nil :accessor viewer-pointer-y)
   (inspection :initform nil :accessor viewer-inspection)
   (edit-material :initform nil
                  :accessor viewer-edit-material)
   (last-edit-status :initform nil :accessor viewer-last-edit-status)
   (last-timestamp :initform nil :accessor viewer-last-timestamp)
   (speed :initarg :speed :initform 4.0 :accessor viewer-speed)
   (sensitivity :initarg :sensitivity :initform 0.0032
                :accessor viewer-sensitivity)
   (shader-diagnostic :initform nil :accessor viewer-shader-diagnostic)
   (frame-recorder :initform nil :accessor viewer-frame-recorder)
   (running-p :initform t :accessor viewer-running-p)
   (stop-controller
    :initarg :stop-controller
    :initform (make-stop-controller :name "LUFT viewer")
    :reader viewer-stop-controller))
  (:command-table (game-host
                   :inherit-from (luft-window luft-window-release
                                  luft-play luft-play-release)
                   :inherit-menu t))
  (:panes)
  (:layouts (default nil))
  (:menu-bar nil))

;;; The atelier is a game, not the superclass of other games. In particular,
;;; its inspector pane and its camera commands do not belong to GAME-HOST.
(clim:define-application-frame viewer (game-host)
  ((edit-material :initform *terrain-material-placement*)
   (inspector-p :initarg :inspector-p :initform nil
                :accessor viewer-inspector-p)
   (inspector-mirror :initform nil :accessor viewer-inspector-mirror)
   (inspector-compositor :initform nil
                         :accessor viewer-inspector-compositor))
  (:command-table (luft-viewer
                   :inherit-from (luft-atelier-window luft-window-release
                                  luft-atelier luft-atelier-release)
                   :inherit-menu t))
  (:panes
   (inspector :application
              :display-function 'display-site-inspector
              :scroll-bars nil
              :default-text-style (clim:make-text-style :sans-serif nil
                                                        :normal)))
  (:layouts
   (default
    (clim:horizontally (:width +site-inspector-width+
                        :height +site-inspector-height+)
      inspector)))
  (:default-initargs :source (make-mountain-sanctuary-scene))
  (:menu-bar nil))

(defmethod viewer-inspector-p ((viewer game-host)) nil)
(defmethod viewer-inspector-mirror ((viewer game-host)) nil)

(defgeneric viewer-allows-mode-p (viewer mode)
  (:documentation "Whether this game's host offers MODE; checked before any transition.")
  (:method ((viewer game-host) mode) (typep mode 'first-person-mode))
  (:method ((viewer viewer) mode) (typep mode 'viewer-mode)))

(defgeneric viewer-inspection-ink-p (viewer)
  (:method ((viewer game-host)) nil)
  (:method ((viewer viewer)) *inspection-ink-p*))

(defmethod initialize-instance :after ((viewer game-host) &key source)
  (unless (viewer-allows-mode-p viewer (viewer-mode viewer))
    (error "~S does not offer mode ~S." viewer (viewer-mode viewer)))
  (unless (slot-boundp viewer 'simulation)
    (setf (viewer-simulation viewer)
          (make-world-simulation (or source (error "A game host needs a scene.")))))
  ;; Another game's scene has its own palette; edit with one of its members
  ;; rather than interning the atelier's stone into it.
  (let* ((source (viewer-source viewer))
         (vocabulary (and (typep source 'scene)
                          (scene-material-vocabulary source))))
    (when (and vocabulary
               (null (domains:identity-vocabulary-offset
                      vocabulary (viewer-edit-material viewer) nil)))
      (setf (viewer-edit-material viewer)
            (aref (domains:identity-vocabulary-members vocabulary) 0))))
  (when (viewer-player viewer)
    (add-simulation-character (viewer-simulation viewer) (viewer-player viewer))))

(defun viewer-source (viewer)
  (simulation-source (viewer-simulation viewer)))

(defmethod (setf viewer-player) :before (player (viewer game-host))
  (declare (ignore player))
  (clear-viewer-controls viewer))

(defmethod (setf viewer-player) :after (player (viewer game-host))
  ;; Selecting another character does not remove the old one from the world.
  (when player (add-simulation-character (viewer-simulation viewer) player)))

(defun viewer-surface-view (viewer surface)
  "Return VIEWER's texture view for the current presentation slot."
  (let* ((context (viewer-context viewer))
         (key (canvas-frame-resource-key context surface))
         (views (viewer-surface-views viewer))
         (view (gethash key views)))
    (when (and view (not (eq surface (gpu-texture-view-texture view))))
      ;; Metal returns a fresh borrowed wrapper when it revisits a drawable.
      ;; Keep the stable slot but never let its view retain the old wrapper.
      (destroy view)
      (setf view nil))
    (or view
        (setf (gethash key views)
              (create (viewer-device viewer)
                      (make-texture-view-descriptor :texture surface))))))

(defun release-viewer-surface-views (viewer)
  (with-release-report
    (maphash (lambda (key view)
               (declare (ignore key))
               (releasing :surface-view (destroy view)))
             (viewer-surface-views viewer))
    (clrhash (viewer-surface-views viewer)))
  (values))

(defun release-viewer-surface-view (viewer surface)
  "Release only VIEWER's cached view of SURFACE, when one exists."
  (let* ((context (viewer-context viewer))
         (key (canvas-frame-resource-key context surface))
         (views (viewer-surface-views viewer)))
    (dolist (overlay (viewer-overlays viewer))
      (evict-viewer-overlay-frame-key overlay key))
    (multiple-value-bind (view present-p) (gethash key views)
      (when present-p
        (when view (destroy view))
        (remhash key views))))
  (values))

(defun viewer-control-active-p (viewer direction)
  (gethash direction (viewer-controls viewer)))

(defun set-viewer-control (viewer direction active-p)
  (if active-p
      (setf (gethash direction (viewer-controls viewer)) t)
      (remhash direction (viewer-controls viewer)))
  viewer)

(defun clear-viewer-controls (viewer)
  "Let go of every held control and an unspent jump.  The player gets a still
frame now, so a player this view stops steering stands rather than walks on;
it equals the next frame a tape would record, so tapes still replay."
  (clrhash (viewer-controls viewer))
  (setf (viewer-pending-jump-p viewer) nil)
  (when (viewer-player viewer)
    (apply-viewer-input-frame viewer (make-input-frame)))
  viewer)

(defgeneric advance-viewer-game (viewer seconds)
  (:documentation "Advance game-owned inhabitants after the host's simulation step."))

(defmethod advance-viewer-game ((viewer t) seconds)
  (declare (ignore seconds)))

(defgeneric advance-viewer-sky (viewer seconds)
  (:documentation "Advance the host's environment clock, independently of its inhabitants.")
  (:method (viewer seconds)
    (declare (ignore viewer))
    (advance-sky-clock seconds)))

(defparameter *keyboard-look-rate* 2.2
  "Radians per second of camera turn while an arrow key is held.")

(defun advance-viewer-keyboard-look (viewer seconds)
  "Turn VIEWER's camera for held arrow keys wherever the mouse also looks."
  (when (typep (viewer-mode viewer) '(or orbit-mode first-person-mode))
    (flet ((axis (positive negative)
             (- (if (viewer-control-active-p viewer positive) 1 0)
                (if (viewer-control-active-p viewer negative) 1 0))))
      (let ((camera (viewer-camera viewer))
            (turn (* *keyboard-look-rate* seconds))
            (yaw (axis :look-left :look-right))
            (pitch (axis :look-up :look-down)))
        (unless (zerop yaw)
          (setf (camera-yaw camera) (+ (camera-yaw camera) (* yaw turn))))
        (unless (zerop pitch)
          (setf (camera-pitch camera)
                (max -1.5 (min 1.5 (+ (camera-pitch camera) (* pitch turn))))))))))

(defun take-viewer-input-frame (viewer)
  "Read VIEWER's held controls and camera as one tick's input frame for its
player, spending the presses it carries.  The look deltas turn the player's
look to the camera's, which the view turns directly."
  (let ((player (viewer-player viewer))
        (camera (viewer-camera viewer)))
    (flet ((axis (positive negative)
             (- (if (viewer-control-active-p viewer positive) 1.0 0.0)
                (if (viewer-control-active-p viewer negative) 1.0 0.0))))
      (prog1 (make-input-frame
              :forward (axis :forward :backward) :right (axis :right :left)
              :yaw-delta (- (camera-yaw camera) (character-look-yaw player))
              :pitch-delta (- (camera-pitch camera) (character-look-pitch player))
              :jump-p (viewer-pending-jump-p viewer)
              :flight-p (viewer-pending-flight-p viewer)
              :vertical (axis :up :down))
        (setf (viewer-pending-jump-p viewer) nil
              (viewer-pending-flight-p viewer) nil)))))

(defgeneric apply-viewer-input-frame (viewer frame)
  (:documentation "Steer VIEWER's local player by one input FRAME.")
  (:method (viewer frame)
    (apply-input-frame (viewer-player viewer) frame)))

(defun steer-viewer-player (viewer)
  "Give VIEWER's player, if any, its next input frame, recording it on a tape."
  (when (viewer-player viewer)
    (let ((frame (take-viewer-input-frame viewer)))
      (when (viewer-input-tape viewer)
        (record-input-frame (viewer-input-tape viewer) frame))
      (apply-viewer-input-frame viewer frame))))

(defun recover-viewer-player-from-void (viewer)
  "Return a player below a streamed world to its surface before drawing."
  (when-let ((player (viewer-player viewer)))
    (let* ((body (character-body player))
           (position (body-position body))
           (source (viewer-source viewer)))
      (when (and (minusp (vec3-z position)) (typep source 'streaming-scene)
                 (streaming-scene-source source))
        (let ((description (list :player (list (vec3-x position) (vec3-y position)
                                               (vec3-z position)))))
          (unfocus-viewer viewer)
          (clear-viewer-controls viewer)
          (cancel-character-route player)
          (setf (viewer-pending-flight-p viewer) nil
                (viewer-focus-camera-origin viewer) nil)
          (restore-luft-world-player viewer description)
          (luft.terrain::reset-body-interpolation body)
          (when-let ((renderer (viewer-renderer viewer)))
            (setf (renderer-history-valid-p renderer) nil)))))))

(defun advance-viewer-world (viewer timestamp)
  "Advance the whole world, even without a player, steering the player by one
input frame per tick."
  (let* ((last (viewer-last-timestamp viewer))
         (dt (if last (min 0.1 (max 0.0 (- timestamp last))) 0.0))
         (camera (viewer-camera viewer))
         (simulation (viewer-simulation viewer)))
    (setf (viewer-last-timestamp viewer) timestamp)
    (advance-camera-response camera dt)
    (advance-viewer-keyboard-look viewer dt)
    (advance-viewer-sky viewer dt)
    ;; A free camera leaves the character waiting, and no character moves
    ;; until the ground under it is resident again.
    (cond ((or (typep (viewer-mode viewer) 'free-camera-mode)
               (not (viewer-player-ground-resident-p viewer)))
           (reset-simulation-interpolation simulation))
          ((viewer-focus-carries-player-p (viewer-modal-focus viewer))
           ;; What carries the player moves once a frame, by this frame's input.
           ;; The clock runs on: a rider's poses are stamped with it.
           (pass-simulation-time simulation dt)
           (steer-viewer-player viewer))
          (t
           (advance-world-simulation
            simulation dt :before-tick (lambda (tick)
                                         (declare (ignore tick))
                                         (steer-viewer-player viewer)))))
    (recover-viewer-player-from-void viewer)
    (advance-viewer-game viewer dt)
    (dolist (overlay (copy-list (viewer-overlays viewer)))
      (advance-viewer-overlay overlay viewer dt))
    (values dt (null last))))

(defun viewer-player-ground-resident-p (viewer)
  "Whether VIEWER's player, if any, stands where its scene has collision."
  (let ((player (viewer-player viewer)))
    (or (null player)
        (let ((position (body-position (character-body player))))
          (scene-collision-resident-p (viewer-source viewer)
                                      (floor (vec3-x position))
                                      (floor (vec3-y position)))))))

(defun advance-viewer-camera (viewer dt first-frame-p)
  "Observe the simulated character, or move a free inspection camera."
  (when (viewer-modal-focus viewer)
    (let ((pose (viewer-focus-camera-pose (viewer-modal-focus viewer) viewer)))
      (when pose (advance-camera-focus (viewer-camera viewer) pose dt)))
    (return-from advance-viewer-camera nil))
  (when (and (viewer-focus-camera-origin viewer) (viewer-pointer-captured-p viewer))
    ;; Recapture gives the view back to direct mouse look. Keep its chosen
    ;; direction, restore the ordinary lens, and stop the cinematic return
    ;; before it can pull a mouse delta toward the old focus-entry direction.
    (setf (camera-field-of-view (viewer-camera viewer))
          (camera-pose-field-of-view (viewer-focus-camera-origin viewer))
          (viewer-focus-camera-origin viewer) nil))
  (when (viewer-focus-camera-origin viewer)
    ;; Ordinary following resumes from the saved viewing direction and FOV.
    (let ((origin (viewer-focus-camera-origin viewer))
          (camera (viewer-camera viewer)))
      (when-let ((pose (viewer-focus-return-camera-pose viewer origin)))
        (advance-camera-focus camera pose dt)
        (let ((p (camera-position camera)) (q (camera-pose-position pose)))
          (when (> (+ (abs (- (vec3-x p) (vec3-x q)))
                      (abs (- (vec3-y p) (vec3-y q)))
                      (abs (- (vec3-z p) (vec3-z q)))
                      (abs (shortest-angle-difference (camera-yaw camera) (camera-pose-yaw pose)))
                      (abs (- (camera-pitch camera) (camera-pose-pitch pose)))
                      (abs (- (camera-field-of-view camera) (camera-pose-field-of-view pose))))
                   1.0e-4)
            (return-from advance-viewer-camera nil))))
      (setf (camera-yaw camera) (camera-pose-yaw origin)
            (camera-pitch camera) (camera-pose-pitch origin)
            (camera-field-of-view camera) (camera-pose-field-of-view origin)
            (viewer-focus-camera-origin viewer) nil)))
  (let ((camera (viewer-camera viewer))
        (step (* dt (viewer-speed viewer))))
    (if (and (viewer-player viewer)
             (not (typep (viewer-mode viewer) 'free-camera-mode)))
        (if (typep (viewer-mode viewer) 'first-person-mode)
            (place-viewer-at-player-eyes viewer)
            (progn
              (follow-character camera (viewer-player viewer)
                                :seconds (unless first-frame-p dt))
              (constrain-viewer-follow-camera viewer)))
        (multiple-value-bind (right up forward) (camera-basis camera)
          (flet ((move (direction amount)
                   (let ((position (camera-position camera)))
                     (setf (camera-position camera)
                           (add-scaled-directions position direction amount)))))
            (when (viewer-control-active-p viewer :forward)
              (move forward step))
            (when (viewer-control-active-p viewer :backward)
              (move forward (- step)))
            (when (viewer-control-active-p viewer :right) (move right step))
            (when (viewer-control-active-p viewer :left) (move right (- step)))
            (when (viewer-control-active-p viewer :up) (move up step))
            (when (viewer-control-active-p viewer :down) (move up (- step))))))))

(zdefun (advance-viewer-streaming :zone :luft/advance-streaming)
    (viewer)
  "Drain completed meshes and demand terrain around the gameplay focus."
  (let ((source (viewer-source viewer))
        (production-system (viewer-production-system viewer)))
    (when (and (typep source 'streaming-scene) production-system)
      (drain-streaming-scene-production
       source (viewer-renderer viewer) production-system)
      ;; Sequenced edits wait out a cohort in flight, then show (#QQT86P).
      (apply-queued-world-events
       source production-system luft:+mesh-bevel-width+)
      ;; One complete neighborhood cohort crosses the owner boundary before
      ;; another residency change can invalidate it.
      (when (null (streaming-scene-replacement source))
        (incf (streaming-scene-frame-counter source))
        (when (>= (streaming-scene-frame-counter source)
                  (streaming-scene-frames-per-load source))
          (setf (streaming-scene-frame-counter source) 0)
          (retarget-viewer-streaming viewer)))
      ;; Update concentric distant-terrain rings incrementally around the focus.
      (let ((world-source (streaming-scene-source source))
            (renderer (viewer-renderer viewer)))
        (when (and renderer world-source (world-source-distant-terrain-p world-source))
          (let ((position (viewer-streaming-focus-position viewer)))
            (update-renderer-voxel-lod
             renderer world-source (vec3-x position) (vec3-y position) :background-p t)
            (update-renderer-distant-terrain
             renderer world-source (vec3-x position) (vec3-y position) :time-budget-ms *distant-terrain-frame-ms*)))))))

(defun viewer-streaming-focus-position (viewer)
  "The world position around which VIEWER demands streamed and distant terrain."
  (if (and (viewer-player viewer)
           (not (typep (viewer-mode viewer) 'free-camera-mode)))
      (body-position (character-body (viewer-player viewer)))
      (camera-position (viewer-camera viewer))))

(defun retarget-viewer-streaming (viewer)
  "Demand VIEWER's streamed terrain around its gameplay focus."
  ;; A following camera can cross a chunk seam while its player remains
  ;; on the other side. Collision residency belongs to the player; the
  ;; authored world's radius-one window also contains the camera view.
  (let ((position (viewer-streaming-focus-position viewer)))
    (retarget-streaming-scene
     (viewer-source viewer) (viewer-production-system viewer)
     luft:+mesh-bevel-width+ (vec3-x position) (vec3-y position))))

(defparameter *streaming-preroll-seconds* 30
  "The longest a game host waits for its first terrain before showing anyway.")

(defun preroll-viewer-streaming (viewer)
  "Stream and publish VIEWER's first terrain cohort before any frame is drawn.

The window then opens on real ground under a supported player instead of
fog that fills in over several seconds while the player hangs or falls.
Runs on the thread that made the renderer, before frames are requested, so
nothing else is drawing with it yet."
  (let ((source (viewer-source viewer))
        (production-system (viewer-production-system viewer))
        (deadline (+ (get-internal-real-time)
                     (* *streaming-preroll-seconds* internal-time-units-per-second))))
    (when (and (typep source 'streaming-scene) production-system)
      (loop
        (when (drain-streaming-scene-production
               source (viewer-renderer viewer) production-system
               :limit most-positive-fixnum)
          (let ((world-source (streaming-scene-source source))
                (renderer (viewer-renderer viewer)))
            (when (and renderer world-source (world-source-distant-terrain-p world-source))
              (let ((position (viewer-streaming-focus-position viewer)))
                (update-renderer-voxel-lod
                 renderer world-source (vec3-x position) (vec3-y position)
                 :budget 600)
                (update-renderer-distant-terrain
                 renderer world-source (vec3-x position) (vec3-y position)
                 :budget 600))))
          (return t))
        (when (or (streaming-scene-production-errors source)
                  (> (get-internal-real-time) deadline))
          (return nil))
        (when (null (streaming-scene-replacement source))
          (retarget-viewer-streaming viewer))
        (sleep 0.005)))))

(defgeneric advance-viewer-world-text (viewer)
  (:documentation
   "Refresh and publish VIEWER's world text surfaces before its frame.")
  (:method ((viewer t))
    (declare (ignore viewer))
    nil))

(zdefun (render-viewer-frame :zone :luft/frame)
    (viewer timestamp)
  (when (viewer-running-p viewer)
    ;; Source callbacks only advance revisions.  Compilation and complete
    ;; cohort publication happen here, before this frame borrows the renderer.
    (refresh-application-live-artifacts viewer)
    (advance-viewer-streaming viewer)
    (advance-viewer-world-text viewer)
    (autosave-viewer-world viewer)
    (when-let
        ((workbench (luv.workbench:application-workbench viewer)))
      (luv.workbench:refresh-workbench workbench))
    (let* ((canvas (viewer-canvas viewer))
           (renderer (viewer-renderer viewer))
           (finish-timing
             (and renderer
                  (start-renderer-gpu-timing
                   renderer canvas (canvas-time-unadjusted canvas)))))
      (present-canvas-frame
       (viewer-context viewer)
       (lambda (surface-texture encoder presentation-time)
         (multiple-value-bind (dt first-frame-p)
             (advance-viewer-world viewer presentation-time)
           (advance-viewer-camera viewer dt first-frame-p))
         (let ((extent (canvas-extent (viewer-context viewer))))
           (encode-viewer-frame viewer encoder surface-texture extent)
           (encode-viewer-frame-recording
            viewer encoder surface-texture extent timestamp))))
      ;; The stopwatch's sample reaches dynamic resolution a frame or so
      ;; later; the share it chooses applies at the next frame boundary.
      (when finish-timing (funcall finish-timing))
      (when renderer (pace-renderer-resolution renderer canvas)))))

(defun viewer-command-viewer ()
  "Return the LUFT application receiving the current McCLIM command."
  clim:*application-frame*)

(defun request-viewer-quit (viewer)
  "Begin an orderly stop once and return true when this call began it."
  ;; Native input closes capture admission without waiting.  The worker below
  ;; drains the capture beside this thread before crossing its frame barrier.
  (request-application-capture-shutdown viewer)
  (setf (viewer-running-p viewer) nil)
  ;; A native close and a command both run on the canvas thread.  Reserve the
  ;; one teardown owner here, but run it beside that thread so its synchronous
  ;; frame-boundary barrier can complete before CLOSE-CANVAS ends the loop.
  (nth-value
   0
   (request-controlled-stop
    (viewer-stop-controller viewer)
    (lambda () (%perform-viewer-stop viewer))
    :thread-name "LUFT viewer quit")))

(clim:define-command (com-start-moving :command-table luft-play
                                       :name "Start Moving")
    ((direction 'keyword :prompt "direction"))
  (set-viewer-control (viewer-command-viewer) direction t))

(clim:define-command (com-stop-moving :command-table luft-play-release
                                      :name "Stop Moving")
    ((direction 'keyword :prompt "direction"))
  (set-viewer-control (viewer-command-viewer) direction nil))

(clim:define-command (com-reset-view :command-table luft-atelier
                                     :name "Reset View"
                                     :keystroke (:r))
    ()
  (reset-viewer-camera (viewer-command-viewer)))

(defparameter *double-tap-seconds* 0.3
  "How close two Space presses must be to toggle flight.")

(defvar *viewer-space-press-times* (make-hash-table :test #'eq :weakness :key)
  "Each viewer's previous Space press, for spotting a double tap.")

(defun viewer-double-tapped-space-p (viewer)
  "Note a Space press on VIEWER and say whether it completes a double tap.
A completed pair is spent, so a third quick press starts a new one."
  (let* ((now (/ (get-internal-real-time)
                 (float internal-time-units-per-second 1d0)))
         (previous (gethash viewer *viewer-space-press-times*))
         (double-p (and previous (< (- now previous) *double-tap-seconds*))))
    (if double-p
        (remhash viewer *viewer-space-press-times*)
        (setf (gethash viewer *viewer-space-press-times*) now))
    double-p))

(defun viewer-player-flying-p (viewer)
  "Whether VIEWER's player flies once its unspent flight press is applied."
  (let ((player (viewer-player viewer)))
    (and player
         (not (eq (character-flying-p player) (viewer-pending-flight-p viewer))))))

(defun toggle-viewer-flight (viewer)
  "Take VIEWER's player into creative flight, or let it walk again, at the
next input frame; return whether it will fly."
  (when (viewer-player viewer)
    (setf (viewer-pending-flight-p viewer) (not (viewer-pending-flight-p viewer)))
    (set-viewer-control viewer :up nil)
    (set-viewer-control viewer :down nil)
    (viewer-player-flying-p viewer)))

(clim:define-command (com-jump :command-table luft-play
                                :name "Jump, Rise, or Double-Tap to Fly"
                                :keystroke (:space))
    ()
  (let* ((viewer (viewer-command-viewer))
         (player (viewer-player viewer)))
    (when player
      (cond ((viewer-double-tapped-space-p viewer)
             (toggle-viewer-flight viewer))
            ((viewer-player-flying-p viewer)
             (set-viewer-control viewer :up t))
            (t (setf (viewer-pending-jump-p viewer) t))))))

(clim:define-command (com-toggle-flight :command-table luft-play
                                        :name "Toggle Flight"
                                        :keystroke (:f6))
    ()
  (toggle-viewer-flight (viewer-command-viewer)))

(clim:define-command (com-toggle-construction-lines
                      :command-table luft-atelier
                      :name "Toggle Construction Lines"
                      :keystroke (:c))
    ()
  (let ((viewer (viewer-command-viewer)))
    (setf *wireframe* (if (plusp *wireframe*) 0.0 1.0))
    (when (viewer-renderer viewer)
      (setf (renderer-history-valid-p (viewer-renderer viewer)) nil))
    (refresh-viewer-inspector viewer)))

(declaim (ftype function refresh-viewer-renderer))

(clim:define-command (com-toggle-bevel-width
                      :command-table luft-atelier
                      :name "Toggle Terrain Bevels"
                      :keystroke (:b))
    ()
  (let* ((viewer (viewer-command-viewer))
         (knob (knobs:find-knob 'terrain-bevels)))
    (knobs:set-knob-value knob (not (knobs:knob-value knob viewer)) viewer)))

(clim:define-command (com-release-pointer :command-table luft-window
                                          :name "Release Pointer"
                                          :keystroke (:escape))
    ()
  (let* ((viewer (viewer-command-viewer))
         (canvas (viewer-canvas viewer)))
    (if (typep (viewer-mode viewer) 'world-edit-mode)
        (set-viewer-mode viewer (make-instance 'isometric-walk-mode))
        (progn
          (clear-viewer-controls viewer)
          (when (viewer-pointer-captured-p viewer)
            (set-canvas-relative-pointer-mode canvas nil)
            (setf (viewer-pointer-captured-p viewer) nil))))))

(clim:define-command (com-toggle-fullscreen :command-table luft-window
                                            :name "Toggle Fullscreen"
                                            :keystroke (:f11))
    ()
  (let ((canvas (viewer-canvas (viewer-command-viewer))))
    (set-canvas-fullscreen canvas (not (canvas-fullscreen-p canvas)))))

(defgeneric viewer-use-at-crosshair (viewer)
  (:documentation
   "Take up whatever device VIEWER's crosshair rests on; true when one was.")
  (:method ((viewer t))
    (declare (ignore viewer))
    nil))

(clim:define-command (com-rotate-view-clockwise :command-table luft-atelier
                                                :name "Use Terminal or Rotate View"
                                                :keystroke (:tab))
    ()
  (let ((viewer (viewer-command-viewer)))
    (unless (viewer-use-at-crosshair viewer)
      (rotate-viewer-eighth-turn viewer 1))))

(clim:define-command (com-rotate-view-counterclockwise
                      :command-table luft-atelier
                      :name "Rotate View Counterclockwise"
                      :keystroke (:tab :shift))
    ()
  (rotate-viewer-eighth-turn (viewer-command-viewer) -1))

(clim:define-command (com-enter-world-edit-mode :command-table luft-atelier
                                                :name "Edit World")
    ()
  (let ((viewer (viewer-command-viewer)))
    (if (and (typep (viewer-source viewer) 'streaming-scene)
             (viewer-production-system viewer))
        (progn
          (set-viewer-mode viewer (make-instance 'world-edit-mode))
          (setf (viewer-last-edit-status viewer) :ready))
        (setf (viewer-last-edit-status viewer) :not-editable))))

(clim:define-command (com-leave-world-edit-mode :command-table luft-atelier
                                                :name "Leave World Edit Mode")
    ()
  (let ((viewer (viewer-command-viewer)))
    (when (typep (viewer-mode viewer) 'world-edit-mode)
      (set-viewer-mode viewer (make-instance 'isometric-walk-mode)))))

(clim:define-command (com-undo-world-edit :command-table luft-atelier
                                         :name "Undo World Edit")
    ()
  (undo-viewer-world-edit (viewer-command-viewer)))

(clim:define-command (com-redo-world-edit :command-table luft-atelier
                                         :name "Redo World Edit")
    ()
  (redo-viewer-world-edit (viewer-command-viewer)))

(defgeneric place-viewer-at-player-eyes (viewer))

(defmethod place-viewer-at-player-eyes (viewer)
  (when (viewer-player viewer)
    (let ((position (simulation-body-position
                     (viewer-simulation viewer) (character-body (viewer-player viewer)))))
      (setf (camera-position (viewer-camera viewer))
            (make-vec3 (vec3-x position) (vec3-y position)
                       (+ (vec3-z position) *first-person-eye-height*))))))

(defun set-viewer-mode (viewer mode)
  "Install MODE, its projection, and its pointer ownership together."
  (check-type mode viewer-mode)
  (unless (viewer-allows-mode-p viewer mode)
    (error "~S does not offer mode ~S." viewer mode))
  (clear-viewer-controls viewer)
  (when (viewer-player viewer)
    (cancel-character-route (viewer-player viewer)))
  (when (viewer-pointer-captured-p viewer)
    (set-canvas-relative-pointer-mode (viewer-canvas viewer) nil)
    (setf (viewer-pointer-captured-p viewer) nil))
  (setf (viewer-mode viewer) mode
        *projection* (if (typep mode 'isometric-walk-mode)
                         :isometric :perspective))
  (if (typep mode 'first-person-mode)
      (progn
        (setf (camera-pitch (viewer-camera viewer)) -0.12
              (camera-field-of-view (viewer-camera viewer)) 1.2217305)
        (place-viewer-at-player-eyes viewer))
      (when (and (viewer-player viewer)
                 (not (typep mode 'free-camera-mode)))
        (setf (camera-pitch (viewer-camera viewer)) -0.5165006)
        (follow-character (viewer-camera viewer) (viewer-player viewer))))
  (when (viewer-renderer viewer)
    (setf (renderer-history-valid-p (viewer-renderer viewer)) nil))
  viewer)

(clim:define-command (com-cycle-camera :command-table luft-atelier-window
                                      :name "Cycle Camera" :keystroke (:f5))
    ()
  (let ((viewer (viewer-command-viewer)))
    (set-viewer-mode
     viewer (make-instance
             (typecase (viewer-mode viewer)
               (first-person-mode 'orbit-mode)
               (free-camera-mode 'isometric-walk-mode)
               (orbit-mode 'free-camera-mode)
               (t 'first-person-mode))))))

(defgeneric viewer-hotbar (viewer)
  (:documentation
   "Return the placements VIEWER's player chooses among, in key order.

The number keys, the wheel, and the workbench palette all read this row.  The
atelier offers its scene's whole small palette; a game with a larger one
offers the few its player carries.")
  (:method ((viewer game-host))
    (let ((source (viewer-source viewer)))
      (when (typep source 'scene)
        (coerce (domains:identity-vocabulary-members
                 (scene-material-vocabulary source))
                'list)))))

(defgeneric viewer-pick-material (viewer placement)
  (:documentation
   "Take up PLACEMENT, the material of a cell VIEWER's player picked.")
  (:method ((viewer game-host) placement)
    (setf (viewer-edit-material viewer) placement
          (viewer-last-edit-status viewer) :selected)))

(defun select-viewer-material (viewer index)
  (let ((hotbar (viewer-hotbar viewer)))
    (when hotbar
      (setf (viewer-edit-material viewer) (nth (mod index (length hotbar)) hotbar)
            (viewer-last-edit-status viewer) :selected))))

(clim:define-command (com-select-material :command-table luft-atelier
                                         :name "Select Material")
    ((index 'integer))
  (select-viewer-material (viewer-command-viewer) index))

(loop for key in '(:1 :2 :3 :4 :5 :6 :7 :8) for index from 0
      do (let ((index index))
           (clim:add-keystroke-to-command-table
            'luft-atelier (list key) :function
            (lambda (gesture numeric-argument)
              (declare (ignore gesture numeric-argument))
              (list 'com-select-material index)) :errorp nil)))

(clim:define-command (com-toggle-viewer-mode :command-table luft-atelier-window
                                             :name "Toggle Interaction Mode"
                                             :keystroke (:m))
    ()
  (let ((viewer (viewer-command-viewer)))
    (set-viewer-mode
     viewer
     (if (typep (viewer-mode viewer) 'isometric-walk-mode)
         (make-instance 'orbit-mode)
         (make-instance 'isometric-walk-mode)))))

(clim:define-command (com-quit :command-table luft-window
                               :name "Quit"
                               :keystroke (#\q :control))
    ()
  (request-viewer-quit (viewer-command-viewer)))

(defparameter +viewer-movement-keys+
  '((:w :forward) (:s :backward) (:a :left) (:d :right)
    ;; Arrows turn the camera, as in the original Luvcraft: a mouse for the
    ;; mouseless (see ADVANCE-VIEWER-KEYBOARD-LOOK).
    (:up :look-up) (:down :look-down) (:left :look-left) (:right :look-right)
    ;; A flying player sinks while Shift is held; Space rises (COM-JUMP).
    (:shift-left :down) (:shift-right :down))
  "Physical keys whose press and release urge the active controller or camera.")

(defun install-viewer-movement-commands ()
  "Install the atelier's held controls into their press and release tables."
  (dolist (binding +viewer-movement-keys+)
    (destructuring-bind (key direction) binding
      (let ((gesture (list key :any)))
        ;; Definition reloads replace the live vocabulary instead of stacking
        ;; another item at the same gesture coordinate.
        (dolist (table '(luft-play luft-play-release))
          (clim:remove-keystroke-from-command-table
           table gesture :errorp nil))
        (flet ((command-item (command)
                 (let ((direction direction))
                   (lambda (gesture numeric-argument)
                     (declare (ignore gesture numeric-argument))
                     (list command direction)))))
          (clim:add-keystroke-to-command-table
           'luft-play gesture :function
           (command-item 'com-start-moving) :errorp nil)
          (clim:add-keystroke-to-command-table
           'luft-play-release gesture :function
           (command-item 'com-stop-moving) :errorp nil)))))
  (values))

(install-viewer-movement-commands)

;;; Space presses through COM-JUMP, which may start a rise; its release ends
;;; one, whether or not the player is flying.
(clim:add-keystroke-to-command-table
 'luft-play-release '(:space :any) :function
 (lambda (gesture numeric-argument)
   (declare (ignore gesture numeric-argument))
   (list 'com-stop-moving :up))
 :errorp nil)

(defgeneric viewer-key-event-tables (viewer event)
  (:documentation
   "Return the window and in-world command tables VIEWER reads key EVENT in.

A game played in a viewer names its own in-world tables, which usually
inherit LUFT-PLAY and LUFT-PLAY-RELEASE."))

(defmethod viewer-key-event-tables ((viewer viewer) (event canvas-key-press-event))
  (values 'luft-atelier-window 'luft-atelier))

(defmethod viewer-key-event-tables ((viewer viewer) (event canvas-key-release-event))
  (values 'luft-window-release 'luft-atelier-release))

(defmethod viewer-key-event-tables ((viewer game-host) (event canvas-key-press-event))
  (values 'luft-window 'luft-play))

(defmethod viewer-key-event-tables ((viewer game-host) (event canvas-key-release-event))
  (values 'luft-window-release 'luft-play-release))

(defun viewer-key-command (viewer event)
  "Return the named McCLIM command VIEWER binds to key EVENT, or NIL."
  (multiple-value-bind (window atelier) (viewer-key-event-tables viewer event)
    ;; Window commands are global application controls: fullscreen, Tracy,
    ;; quit, and pointer release remain available after Escape.  Unmodified
    ;; atelier/gameplay commands still require captured input; modified tools
    ;; such as M-x deliberately remain global as well.
    (or (mcluv:canvas-key-event-command
         viewer event :command-table window)
        (when (or (viewer-pointer-captured-p viewer)
                  (viewer-mode-allows-atelier-keys-p (viewer-mode viewer))
                  (intersection '(:control :meta :super)
                                (canvas-key-event-modifiers event)))
          (mcluv:canvas-key-event-command
           viewer event :command-table atelier)))))

(defmethod handle-canvas-event :around
    ((viewer game-host) canvas (event canvas-event))
  ;; Window lifecycle events must always reach the host. Only input is modal.
  (if (typep event '(or canvas-key-event canvas-pointer-event))
      (let ((focus (viewer-modal-focus viewer)))
        (cond
          ((and focus (typep event 'canvas-key-press-event)
                (member (canvas-key-event-key-name event) '(:escape :tab))
                (viewer-focus-dismiss-key-p focus viewer event))
           (unfocus-viewer viewer) t)
          ((and (null focus) (typep event 'canvas-key-press-event)
                (eq :tab (canvas-key-event-key-name event))
                (let ((best nil) (score nil))
                  (dolist (overlay (viewer-overlays viewer))
                    (let ((candidate (viewer-focus-score overlay viewer)))
                      (when (and candidate (or (null score) (< candidate score)))
                        (setf best overlay score candidate))))
                  (when best (focus-viewer viewer best))))
           t)
          (focus (handle-viewer-focus-event focus viewer canvas event) t)
          ;; Relative motion belongs to the camera, not the absolute cursor's
          ;; incidental position over a HUD or world-space widget.
          ((and (typep event 'canvas-pointer-motion-event)
                (viewer-pointer-captured-p viewer)
                (typep (viewer-mode viewer) '(or orbit-mode first-person-mode)))
           (call-next-method))
          ((some (lambda (overlay)
                   (handle-viewer-overlay-event overlay viewer canvas event))
                 (reverse (viewer-overlays viewer))) t)
          (t (call-next-method))))
      (call-next-method)))

(defmethod handle-canvas-event
    ((viewer game-host) canvas (event canvas-window-close-request-event))
  (declare (ignore canvas event))
  (request-viewer-quit viewer)
  :defer-canvas-close)

(defmethod handle-canvas-event
    ((viewer game-host) canvas (event canvas-key-press-event))
  (declare (ignore canvas))
  (unless (canvas-key-event-repeat-p event)
    (let ((command (viewer-key-command viewer event)))
      (when command
        (clim:execute-frame-command viewer command))))
  nil)

(defmethod handle-canvas-event
    ((viewer game-host) canvas (event canvas-key-release-event))
  (declare (ignore canvas))
  (let ((command (viewer-key-command viewer event)))
    (when command
      (clim:execute-frame-command viewer command)))
  nil)

(defgeneric handle-viewer-mode-pointer-press (mode viewer canvas event))

(defmethod handle-canvas-event
    ((viewer game-host) canvas (event canvas-pointer-button-press-event))
  (setf (viewer-pointer-x viewer) (canvas-pointer-event-x event)
        (viewer-pointer-y viewer) (canvas-pointer-event-y event))
  (if (and (viewer-frame-recorder viewer)
           (eq :right (canvas-pointer-event-button event)))
      (stop-viewer-frame-recording viewer)
      (handle-viewer-mode-pointer-press
       (viewer-mode viewer) viewer canvas event))
  nil)

(defun viewer-edit-at-crosshair (viewer action)
  "Smash, build against, or pick the cell under VIEWER's pointer or crosshair.

ACTION is :SMASH, :BUILD, or :PICK; return the inspected site, or NIL."
  (let ((inspection (update-viewer-inspection viewer)))
    (when inspection
      (ecase action
        (:smash
         (apply-viewer-world-edit
          viewer (site-inspection-cell inspection) nil))
        (:build
         (handler-case
             (apply-viewer-world-edit
              viewer (site-inspection-adjacent-cell inspection)
              (viewer-edit-material viewer))
           (luft:outside-domain ()
             (setf (viewer-last-edit-status viewer) :outside-domain))))
        (:pick
         (let ((source (viewer-source viewer)))
           (when (typep source 'scene)
             (let ((placement (scene-authored-placement-at
                               source (site-inspection-cell inspection))))
               (when placement
                 (viewer-pick-material viewer placement)))))))
      inspection)))

(defmethod handle-viewer-mode-pointer-press
    ((mode world-edit-mode) viewer canvas event)
  (declare (ignore mode canvas))
  (let ((action (case (canvas-pointer-event-button event)
                  (:left :smash) (:right :build) (:middle :pick))))
    (when action
      (viewer-edit-at-crosshair viewer action))))

(defmethod handle-viewer-mode-pointer-press
    ((mode isometric-walk-mode) viewer canvas event)
  (declare (ignore mode canvas))
  (let ((player (viewer-player viewer)))
    (when player
      (case (canvas-pointer-event-button event)
        (:left
         (let ((inspection (update-viewer-inspection viewer)))
           (when inspection
             (let ((site (site-inspection-site inspection))
                   (cell (site-inspection-cell inspection)))
               ;; Only an upward horizontal surface promises a standable
               ;; destination.  Walls remain useful inspection targets but do
               ;; not turn into surprising roof teleports.
               (when (and (= luft:+xy-face-extent+ (luft:site-extent site))
                          (luft:site-positive-p site))
                 (start-character-route
                  player (viewer-source viewer)
                  (luft:site-x cell) (luft:site-y cell)
                  (1+ (luft:site-z cell))))))))))))

(defmethod handle-viewer-mode-pointer-press
    ((mode first-person-mode) viewer canvas event)
  (declare (ignore mode))
  (if (not (viewer-pointer-captured-p viewer))
      (progn
        (set-canvas-relative-pointer-mode canvas t)
        (setf (viewer-pointer-captured-p viewer) t))
      (handle-viewer-mode-pointer-press
       (make-instance 'world-edit-mode) viewer canvas event)))

(defmethod handle-viewer-mode-pointer-press
    ((mode orbit-mode) viewer canvas event)
  (declare (ignore mode event))
  (unless (viewer-pointer-captured-p viewer)
    (set-canvas-relative-pointer-mode canvas t)
    (setf (viewer-pointer-captured-p viewer) t)))

(defmethod handle-canvas-event
    ((viewer game-host) canvas (event canvas-pointer-wheel-event))
  (declare (ignore canvas))
  (when (typep (viewer-mode viewer) 'first-person-mode)
    (when (viewer-pointer-captured-p viewer)
      (let ((index (or (position (viewer-edit-material viewer)
                                 (viewer-hotbar viewer))
                       0)))
        (select-viewer-material
         viewer (- index (signum (round (canvas-pointer-event-scroll-y event)))))))
    (return-from handle-canvas-event nil))
  (let ((factor (expt 1.10 (- (canvas-pointer-event-scroll-y event)))))
    (if (eq (viewer-projection viewer) :isometric)
        (setf *isometric-height*
              (max 6.0 (min 96.0 (* *isometric-height* factor))))
        (let ((camera (viewer-camera viewer)))
          (setf (camera-field-of-view camera)
                (max 0.43633232
                     (min 1.7453293
                          (* (camera-field-of-view camera) factor)))))))
  nil)

(defmethod handle-canvas-event
    ((viewer game-host) canvas (event canvas-pointer-motion-event))
  (declare (ignore canvas))
  (setf (viewer-pointer-x viewer) (canvas-pointer-event-x event)
        (viewer-pointer-y viewer) (canvas-pointer-event-y event))
  (when (and (typep (viewer-mode viewer) '(or orbit-mode first-person-mode))
             (viewer-pointer-captured-p viewer))
    (let ((camera (viewer-camera viewer))
          (sensitivity (viewer-sensitivity viewer)))
      ;; Relative mouse look is direct manipulation rather than a requested
      ;; cinematic pose, so this assignment also settles the yaw target.
      (setf (camera-yaw camera)
            (- (camera-yaw camera)
               (* (canvas-pointer-event-delta-x event) sensitivity)))
      (setf (camera-pitch camera)
            (max -1.5 (min 1.5
                           (- (camera-pitch camera)
                              (* (canvas-pointer-event-delta-y event)
                                 sensitivity)))))))
  nil)

(defmethod handle-canvas-event
    ((viewer game-host) canvas (event canvas-window-focus-lost-event))
  (declare (ignore event))
  (clear-viewer-controls viewer)
  (when (viewer-pointer-captured-p viewer)
    (set-canvas-relative-pointer-mode canvas nil)
    (setf (viewer-pointer-captured-p viewer) nil))
  nil)

(defmethod handle-canvas-event ((viewer game-host) canvas event)
  (declare (ignore viewer canvas event))
  nil)

(defun start-viewer (&rest arguments
                     &key
                       (solid (make-authored-world-streaming-scene
                               :mesh-preparer +render-population-preparer+))
                       (world-pathname (default-luft-world-pathname))
                       (saved-world (load-luft-world-description solid world-pathname))
                     &allow-other-keys)
  "Play the atelier on the shared game host, with its world and instruments."
  (apply #'start-game-host
         :solid solid :world-pathname world-pathname :saved-world saved-world
         (append
          (alexandria:remove-from-plist arguments :solid :world-pathname :saved-world)
          (list :frame-class 'viewer :lattice-factory 'make-lattice-drawing
                :title "LUFT — click to play · WASD move · Space jump, twice to fly · L/R edit · 1–8 material · Tab terminal · F5 camera · Esc release"))))

(defun start-game-host (&key
                       solid
                       (bevel-width 1)
                       (terrain-bevels-p *terrain-bevels-p*)
                       surface-mesh
                       surface-generation
                       fixed-exposure
                       (exposure-factory 'make-automatic-exposure)
                       (sky-factory 'make-sky-drawing)
                       (figure-factory 'make-figure-drawing)
                       (torch-factory 'make-framed-torch-drawing)
                       (terrain-factory 'make-terrain-drawing)
                       (shadow-factory 'make-sun-shadow)
                       lattice-factory
                       (reconstruction-factory 'make-reconstruction)
                       (finishing-factory 'make-image-finishing)
                       (camera (make-fly-camera :yaw 0.35))
                       (player-p t)
                       (title "Luft game")
                       (width 1100) (height 800)
                       fullscreen-p
                       (inspector-p nil)
                       (frames-per-second 60)
                       (provider *gpu-provider*)
                       world-pathname
                       saved-world
                       (frame-class 'game-host)
                       frame-initargs)
  "Open SOLID in a game's McCLIM host, without atelier panes or commands.

SKY-FACTORY and PLAYER-FACTORY select independently owned scene drawings;
NIL omits either program. TORCH-FACTORY similarly selects or omits torch
drawing. LATTICE-FACTORY selects or omits diagnostics. TERRAIN-FACTORY,
SHADOW-FACTORY, RECONSTRUCTION-FACTORY, and FINISHING-FACTORY select the
remaining owners; see MAKE-RENDERER for their interfaces. All choices survive
renderer and shader refresh.

TERRAIN-BEVELS-P selects bevelled terrain or plain cube faces for this host;
the metabar can switch it without changing the world. BEVEL-WIDTH remains
a compatibility input for inspection. SURFACE-MESH
supplies an already constructed diagnostic mesh
while retaining SOLID as the semantic inspection source. SURFACE-GENERATION,
when supplied with that mesh, preserves its exact immutable realized-light
cohort. EXPOSURE-FACTORY receives the device and constructs a fresh exposure
control. FIXED-EXPOSURE selects a constant control instead, omitting GPU
measurement entirely for reproducible evidence. WORLD-PATHNAME (NIL for
none) is where the game's save protocol writes its edits and player; the
caller loads its save and supplies SAVED-WORLD. PLAYER-P is the game's
choice of whether a traveler walks SOLID: the terrain does not say, and a
study scene may want the frame to itself.

A game hosts itself by naming its FRAME-CLASS, a subclass of
GAME-HOST, with FRAME-INITARGS for its own slots; its SAVED-WORLD is a pose
description whose player, flight, and look the viewer starts from, and its
WORLD-PATHNAME is where VIEWER-WORLD-DESCRIPTION is written as it plays."
  (check-type solid scene)
  (unless (subtypep frame-class 'game-host)
    (error "~S is not a GAME-HOST subclass." frame-class))
  (when (and inspector-p (not (subtypep frame-class 'viewer)))
    (error "The site inspector belongs to the atelier, not ~S." frame-class))
  (when fixed-exposure
    (setf fixed-exposure (checked-exposure-value fixed-exposure)))
  (when (and surface-generation (null surface-mesh))
    (error "SURFACE-GENERATION is only meaningful with SURFACE-MESH."))
  ;; A stopped session's meshes and worlds are tenured into old generations
  ;; that ordinary collections rarely visit, so repeated play/stop cycles in
  ;; one image pile up hundreds of megabytes of garbage each until the heap is
  ;; exhausted.  Collect them while nothing is drawing.
  (sb-ext:gc :full t)
  (when surface-mesh
    (check-type surface-mesh luft:surface-mesh))
  (when surface-generation
    (check-type surface-generation scene-mesh-generation)
    (unless (eq solid (scene-mesh-generation-scene surface-generation))
      (error "SURFACE-GENERATION belongs to a different semantic scene.")))
  (let ((canvas
          (make-sdl-canvas
           :title title :width width :height height :visible-p nil
           :fullscreen-p fullscreen-p
           :high-pixel-density-p t
           :presentation-api (sdl-presentation-api-for provider)))
        (device nil)
        (renderer nil)
        (viewer-state nil)
        (renderer-source-values nil)
        (renderer-source-revision 0)
        (production-system nil)
        (completed-p nil))
    (open-canvas canvas)
    (unwind-protect-releasing
         (let* ((device*
                  (setf device
                        (request-gpu-device
                         provider (make-device-descriptor :label title))))
                (context
                  (make-canvas-context
                   canvas provider
                   ;; :copy-src drops the Metal framebuffer-only contract so
                   ;; CAPTURE-VIEWER-FRAME can read the drawable back.
                   (make-canvas-configuration
                    :device device*
                    :usage '(:render-attachment :copy-src))))
                (renderer*
                  (multiple-value-bind
                      (created source-values before after)
                      (make-tracked-renderer
                       device* (canvas-format context) (canvas-extent context)
                       :terrain-bevels-p terrain-bevels-p
                       :exposure-factory
                       (if fixed-exposure
                           (lambda (device)
                             (declare (ignore device))
                             (make-fixed-exposure fixed-exposure))
                           exposure-factory)
                       :sky-factory sky-factory
                       :figure-factory figure-factory
                       :torch-factory torch-factory
                       :terrain-factory terrain-factory :shadow-factory shadow-factory
                       :lattice-factory lattice-factory
                       :reconstruction-factory reconstruction-factory
                       :finishing-factory finishing-factory)
                    ;; If source moved during construction, BEFORE deliberately
                    ;; remains the installed attempt: the first frame sees the
                    ;; newer AFTER revision and transactionally rebuilds.
                    (declare (ignore after))
                    (setf renderer created
                          renderer-source-values source-values
                          renderer-source-revision before)
                    created))
                (port (clim:find-port :server-path '(:luv-gpu)))
                (manager
                  (or (first (clim-internals::frame-managers port))
                      (make-instance 'mcluv:luv-frame-manager :port port)))
                (viewer
                  (setf viewer-state
                        (let ((mcluv:*embedded-mirror-target* canvas)
                              (mcluv:*embedded-mirror-context* context)
                              (mcluv:*embedded-mirror-device* device*))
                          (when (and (typep solid 'streaming-scene)
                                     (null surface-mesh))
                            (reset-streaming-scene-publication solid)
                            (setf production-system
                                  (production:make-single-worker-production-system
                                   :name "LUFT mesh producer")))
                          (apply
                           #'clim:make-application-frame
                           frame-class :frame-manager manager :enable t
                                   :canvas canvas :context context
                                   :device device* :renderer renderer*
                                   :stop-controller
                                   (make-canvas-stop-controller
                                    canvas :name "LUFT viewer")
                                   :production-system production-system
                                   :camera camera :source solid
                                   :player (and player-p
                                                (make-scene-walking-character
                                                 solid))
                                   :bevel-width bevel-width
                                   :terrain-bevels-p terrain-bevels-p
                                   :fixed-exposure fixed-exposure
                                   (append
                                    (when (subtypep frame-class 'viewer)
                                      (list :inspector-p inspector-p))
                                    frame-initargs))))))
           ;; Establish the following pose before the first streaming tick;
           ;; otherwise the legacy sanctuary camera demands the wrong chunks.
           (when (viewer-player viewer)
             (setf *isometric-height* 18.0)
             (set-viewer-mode viewer (viewer-mode viewer))
             ;; After the mode, whose own pose this replaces.
             (face-viewer-spawn-view viewer)
             (when saved-world
               (restore-luft-world-player viewer saved-world)))
           (when world-pathname
             (note-viewer-world-pathname viewer world-pathname))
           (cond
             (surface-mesh
              (renderer-set-mesh
               renderer* 0 surface-mesh
               :scene-generation surface-generation)
              ;; A synchronous streaming snapshot remains a static diagnostic
              ;; until a later explicit refresh.  Only successful renderer
              ;; publication makes its exact field reusable by the view.
              (when (and surface-generation
                         (typep solid 'streaming-scene))
                (setf (streaming-scene-light-generation solid)
                      (scene-mesh-generation-light-generation
                       surface-generation))))
             ((typep solid 'streaming-scene))
             (t
              (multiple-value-bind (mesh generation)
                  (make-render-mesh solid :bevel-width bevel-width)
                (renderer-set-mesh
                 renderer* 0 mesh :scene-generation generation))))
           (attach-viewer-live-artifact
            viewer renderer-source-values renderer-source-revision)
           (setf (canvas-event-handler canvas) viewer)
           (when inspector-p
             (refresh-viewer-inspector viewer)
             (let* ((mirror (viewer-inspector-mirror viewer))
                    (compositor
                      (make-instance 'mcluv:direct-gpu-mirror-compositor
                                     :mirror mirror)))
               (setf (mcluv:mirror-compositor mirror) compositor
                     (viewer-inspector-compositor viewer) compositor)
               ;; Realization painted before the compositor existed; publish
               ;; only the inspector pane for direct final-pass replay.
               (refresh-viewer-inspector viewer)))
           ;; The radio is application infrastructure and remains active while
           ;; its old detailed panel is hidden.  The compact shared status line
           ;; is the default visible representation.
           (attach-viewer-lobby viewer)
           ;; One Luv-owned shell becomes the outer event handler and owns the
           ;; passive status pane's layout, retained stream, and final replay.
           (luv.workbench:start-workbench viewer)
           (preroll-viewer-streaming viewer)
           (request-canvas-frame
            canvas (lambda (timestamp) (render-viewer-frame viewer timestamp)))
           (show-canvas canvas)
           (setf (canvas-clock canvas)
                 (make-cadence-clock
                  (lambda (native-canvas timestamp)
                    (declare (ignore native-canvas))
                    (render-viewer-frame viewer timestamp))
                  :frames-per-second frames-per-second))
           (setf *viewer* viewer
                 completed-p t)
           viewer)
      (unless completed-p
        (when viewer-state
          (releasing :services
            (quiesce-viewer-services viewer-state))
          (when-let
              ((workbench (luv.workbench:application-workbench viewer-state)))
            (releasing :workbench
              (luv.workbench:stop-workbench workbench))))
        (when production-system
          (releasing :production-system
            (production:stop-production-system production-system)))
        (if (and viewer-state (viewer-live-artifact viewer-state))
            (releasing :renderer-artifact
              (release-viewer-live-artifact viewer-state))
            (when renderer
              (releasing :renderer (destroy-renderer renderer))))
        (when (eq :open (canvas-state canvas))
          (releasing :canvas (close-canvas canvas)))
        (when device (releasing :device (destroy device)))))))

(defmethod luv:capture-canvas ((viewer game-host))
  (viewer-canvas viewer))

(defmethod luv:prepare-capture
    ((viewer game-host) (capture luv:application-capture))
  (when (eq :film (luv:capture-kind capture))
    (setf (luv:capture-client-state capture)
          (list :running-p (viewer-running-p viewer))
          (viewer-running-p viewer) nil))
  viewer)

(defmethod luv:advance-capture-frame
    ((viewer game-host) (capture luv:application-capture) frame-index)
  (declare (ignore capture frame-index))
  (advance-viewer-streaming viewer))

(defmethod luv:encode-capture-frame
    ((viewer game-host) (capture luv:application-capture)
     encoder target extent)
  (encode-viewer-frame
   viewer encoder target extent
   :inspector-p
   (luv:capture-option
    capture :inspector-p
    (and (eq :screenshot (luv:capture-kind capture))
         (viewer-inspector-p viewer)))))

(defmethod luv:cleanup-capture
    ((viewer game-host) (capture luv:application-capture))
  (let ((target (luv:capture-target capture))
        (canvas (viewer-canvas viewer))
        (saved-state (luv:capture-client-state capture)))
    (unwind-protect
         (when (and target (eq :open (canvas-state canvas)))
           (request-canvas-frame
            canvas
            (lambda (timestamp)
              (declare (ignore timestamp))
              ;; The shared target is still alive.  Evict only its cached
              ;; view; normal drawable views remain warm.
              (release-viewer-surface-view viewer target))))
      (when (and (eq :film (luv:capture-kind capture)) saved-state)
        ;; Test and publication share the capture gate lock.  If cleanup wins,
        ;; a following stop request writes NIL afterward; if shutdown wins,
        ;; cleanup cannot resurrect a terminal viewer.
        (call-if-application-captures-open
         viewer
         (lambda ()
           (setf (viewer-running-p viewer)
                 (getf saved-state :running-p)))))))
  (values))

(defun capture-viewer-frame
    (pathname &optional (viewer *viewer*)
     &key (inspector-p (viewer-inspector-p viewer)) (render-scale 1.0))
  "Render one native-resolution VIEWER frame offscreen into PATHNAME.

INSPECTOR-P defaults to VIEWER's inspector setting.  A source-defined
evidence capture may override it when the subject is the geometry rather than
the atelier UI. RENDER-SCALE fixes the scene's linear native-pixel scale,
independently of interactive resolution and pacing."
  (luv:capture-application-screenshot
   viewer (merge-pathnames pathname)
   :label "LUFT screenshot"
   :options (list :inspector-p inspector-p :render-scale render-scale)))

(defun film-viewer (viewer pathname
                    &key (seconds 8) (frame-rate 30) before-frame (render-scale 1.0))
  "Film VIEWER offscreen into an MP4 at PATHNAME.

BEFORE-FRAME, when supplied, receives the frame index before streaming and
rendering that frame.  Recording is paced in real time so asynchronous chunk
production gets the same opportunity to publish as it does in the window.
RENDER-SCALE fixes the scene's linear native-pixel scale (default 1.0)."
  (luv:capture-application-film
   viewer pathname
   :seconds seconds
   :frame-rate frame-rate
   :before-frame before-frame
   :progress-function
   (lambda (frame frame-count)
     (when (zerop (mod frame frame-rate))
       (format t "LUFT film: frame ~D / ~D~%" frame frame-count)
       (force-output)))
   :label "LUFT film"
   :options (list :inspector-p nil :render-scale render-scale)))

(defstruct viewer-frame-recorder-state
  "A timestamped CPU ring fed by a small asynchronous GPU staging ring."
  directory
  title
  seconds
  capacity
  extent
  format
  buffers
  submitted
  stage-frames
  stage-times
  frames
  times
  frame-numbers
  (next-frame 0))

(defun %drain-viewer-frame-recorder (recorder &key wait-p)
  "Move completed staging copies into RECORDER's timestamped CPU ring."
  (let ((submitted (viewer-frame-recorder-state-submitted recorder))
        (buffers (viewer-frame-recorder-state-buffers recorder)))
    (dotimes (index (length buffers))
      (when (= 1 (aref submitted index))
        (multiple-value-bind (pixels ready-p)
            (if wait-p
                (values (read-buffer (aref buffers index)) t)
                (read-buffer-if-ready (aref buffers index)))
          (when ready-p
            (let* ((frame
                     (aref (viewer-frame-recorder-state-stage-frames recorder)
                           index))
                   (slot
                     (mod frame
                          (viewer-frame-recorder-state-capacity recorder))))
              (setf (aref (viewer-frame-recorder-state-frames recorder) slot)
                    pixels
                    (aref (viewer-frame-recorder-state-times recorder) slot)
                    (aref (viewer-frame-recorder-state-stage-times recorder)
                          index)
                    (aref (viewer-frame-recorder-state-frame-numbers recorder)
                          slot)
                    frame
                    (aref submitted index) 0
                    (aref (viewer-frame-recorder-state-stage-frames recorder)
                          index)
                    nil
                    (aref (viewer-frame-recorder-state-stage-times recorder)
                          index)
                    nil)))))))
  recorder)

(defun encode-viewer-frame-recording
    (viewer encoder surface-texture extent timestamp)
  "Append the exact presented frame to VIEWER's active two-second ring."
  (when-let ((recorder (viewer-frame-recorder viewer)))
    (unless (equal extent (viewer-frame-recorder-state-extent recorder))
      (format t "~&LUFT frame ring stopping at resize from ~S to ~S.~%"
              (viewer-frame-recorder-state-extent recorder) extent)
      (%stop-viewer-frame-recording viewer)
      (return-from encode-viewer-frame-recording (values)))
    (%drain-viewer-frame-recorder recorder)
    (let* ((submitted (viewer-frame-recorder-state-submitted recorder))
           (stage (position 0 submitted)))
      ;; Never stall gameplay merely to obtain a diagnostic frame.  Four
      ;; staging buffers normally leave several complete submissions to map.
      (when stage
        (let ((frame (viewer-frame-recorder-state-next-frame recorder)))
          (encode encoder
                  (make-gpu-copy-texture-to-buffer-command
                   :source surface-texture
                   :destination
                   (aref (viewer-frame-recorder-state-buffers recorder)
                         stage)))
          (setf (aref (viewer-frame-recorder-state-stage-frames recorder)
                      stage)
                frame
                (aref (viewer-frame-recorder-state-stage-times recorder)
                      stage)
                timestamp
                (viewer-frame-recorder-state-next-frame recorder)
                (1+ frame)
                (aref submitted stage) 1)))))
  (values))

(defun %viewer-frame-recorder-entries (recorder)
  "Return retained (FRAME TIMESTAMP PIXELS) entries in presentation order."
  (let ((entries nil)
        (latest-time nil))
    (dotimes (slot (viewer-frame-recorder-state-capacity recorder))
      (when-let
          ((frame
             (aref (viewer-frame-recorder-state-frame-numbers recorder)
                   slot)))
        (let ((time (aref (viewer-frame-recorder-state-times recorder) slot)))
          (push (list frame time
                      (aref (viewer-frame-recorder-state-frames recorder) slot))
                entries)
          (when (or (null latest-time) (> time latest-time))
            (setf latest-time time)))))
    (when latest-time
      (setf entries
            (delete-if
             (lambda (entry)
               (> (- latest-time (second entry))
                  (viewer-frame-recorder-state-seconds recorder)))
             entries)))
    (sort entries #'< :key #'first)))

(defun %write-viewer-frame-recording (recorder entries)
  "Write chronological PNG evidence and a small manifest."
  (let* ((directory (viewer-frame-recorder-state-directory recorder))
         (extent (viewer-frame-recorder-state-extent recorder))
         (format (viewer-frame-recorder-state-format recorder))
         (manifest (merge-pathnames "manifest.sexp" directory)))
    (ensure-directories-exist manifest)
    (destructuring-bind (width height) extent
      (loop for entry in entries
            for ordinal from 0
            for path = (merge-pathnames
                        (format nil "frame-~4,'0D.png" ordinal) directory)
            do (luv::write-rgba-png
                path (third entry) width height format)))
    (with-open-file
        (stream manifest :direction :output :if-exists :supersede
                         :if-does-not-exist :create)
      (with-standard-io-syntax
        (pprint
         (list :version 1 :extent extent :format format
               :seconds (viewer-frame-recorder-state-seconds recorder)
               :frame-count (length entries)
               :source-frames (mapcar #'first entries)
               :timestamps (mapcar #'second entries))
         stream)))
    (format t "~&LUFT frame ring wrote ~D frames to ~A~%"
            (length entries) directory)
    (force-output)
    directory))

(defun %start-viewer-frame-recording
    (&optional (viewer *viewer*) &key (seconds 2.0) directory)
  "Start recording exact presented frames into a two-second rolling ring."
  (when (viewer-frame-recorder viewer)
    (error "LUFT's frame ring is already recording; right-click to stop it."))
  (check-type seconds (real (0) *))
  (let* ((extent (copy-list (canvas-extent (viewer-context viewer))))
         (format (canvas-format (viewer-context viewer)))
         ;; Sixty is the viewer's requested maximum cadence.  Timestamps trim
         ;; this allocation to the actual final two seconds at lower rates.
         (capacity (max 2 (ceiling (* seconds 60))))
         (frame-bytes (* 4 (first extent) (second extent)))
         (directory
           (uiop:ensure-directory-pathname
            (or directory
                (merge-pathnames
                 (format nil "build/frame-ring-~D-~D/"
                         (get-universal-time) (get-internal-real-time))
                 (uiop:getcwd)))))
         (buffers
           (make-array
            4 :initial-contents
            (loop repeat 4 collect
              (create
               (viewer-device viewer)
               (make-buffer-descriptor
                :label "LUFT live frame ring staging"
                :size frame-bytes :usage '(:copy-dst)))))))
    (setf (viewer-frame-recorder viewer)
          (make-viewer-frame-recorder-state
           :directory directory :title (canvas-title (viewer-canvas viewer))
           :seconds (coerce seconds 'double-float)
           :capacity capacity :extent extent :format format :buffers buffers
           :submitted (make-array 4 :element-type 'bit :initial-element 0)
           :stage-frames (make-array 4 :initial-element nil)
           :stage-times (make-array 4 :initial-element nil)
           :frames (make-array capacity :initial-element nil)
           :times (make-array capacity :initial-element nil)
           :frame-numbers (make-array capacity :initial-element nil)))
    (setf (canvas-title (viewer-canvas viewer))
          "LUFT — RECORDING LAST 2 SECONDS · right-click to save")
    (format t "~&LUFT frame ring recording ~,1F seconds; right-click to stop.~%"
            seconds)
    (force-output)
    directory))

(defun start-viewer-frame-recording
    (&optional (viewer *viewer*) &key (seconds 2.0) directory)
  "Start VIEWER's live ring safely from M-x, Sly, or another thread."
  (luv::call-on-sdl-canvas-thread
   (viewer-canvas viewer)
   (lambda ()
     (%start-viewer-frame-recording
      viewer :seconds seconds :directory directory))))

(defun %stop-viewer-frame-recording (&optional (viewer *viewer*))
  "Stop VIEWER's live frame ring and write its retained PNG frames."
  (when-let ((recorder (viewer-frame-recorder viewer)))
    ;; Detach first: the stopping click cannot enqueue another copy while the
    ;; staging resources are being drained and retired.
    (setf (viewer-frame-recorder viewer) nil)
    (when (viewer-frame-recorder-state-title recorder)
      (setf (canvas-title (viewer-canvas viewer))
            (viewer-frame-recorder-state-title recorder)))
    (unwind-protect
         (progn
           (%drain-viewer-frame-recorder recorder :wait-p t)
           (let ((entries (%viewer-frame-recorder-entries recorder)))
             (sb-thread:make-thread
              (lambda () (%write-viewer-frame-recording recorder entries))
              :name "LUFT frame ring PNG writer")
             (viewer-frame-recorder-state-directory recorder)))
      (map nil #'destroy (viewer-frame-recorder-state-buffers recorder)))))

(defun stop-viewer-frame-recording (&optional (viewer *viewer*))
  "Stop VIEWER's live ring safely from right-click, Sly, or another thread."
  (luv::call-on-sdl-canvas-thread
   (viewer-canvas viewer)
   (lambda () (%stop-viewer-frame-recording viewer))))

(clim:define-command (com-record-frame-ring
                      :command-table luft-atelier
                      :name "Record Two-Second Frame Ring")
    ()
  (start-viewer-frame-recording (viewer-command-viewer)))

(defun %bright-frame-discontinuity
    (current previous width height
     &key (top 30) (threshold 230) (jump 40) (radius 2)
          (border 32) (sample-limit 64) following)
  "Measure bright CURRENT pixels absent near the same place in adjacent frames.

Return the candidate count, largest brightness jump, and a bounded list of
(X Y CURRENT PREVIOUS-MAX DELTA) witnesses.  When FOLLOWING is supplied,
require the brightness to be absent there too and return
(X Y CURRENT PREVIOUS-MAX FOLLOWING-MAX DELTA) witnesses.  The neighborhood
tolerates slow camera motion; TOP excludes the atelier status strip and BORDER
excludes newly entering content at the other three screen boundaries."
  (check-type current (simple-array (unsigned-byte 8) (*)))
  (check-type previous (simple-array (unsigned-byte 8) (*)))
  (when following
    (check-type following (simple-array (unsigned-byte 8) (*))))
  (unless (and (= (length current) (length previous) (* width height 4))
               (or (null following) (= (length following) (length current))))
    (error "Frame discontinuity inputs do not share ~Dx~D BGRA storage."
           width height))
  (labels ((brightness (pixels x y)
             (let ((offset (* 4 (+ x (* y width)))))
               (max (aref pixels offset)
                    (aref pixels (+ offset 1))
                    (aref pixels (+ offset 2))))))
    (let ((count 0)
          (largest 0)
          (samples nil))
      (loop for y from (max top border radius)
              below (- height (max border radius)) do
        (loop for x from (max border radius)
                below (- width (max border radius))
              for value = (brightness current x y)
              when (>= value threshold) do
                (let ((old-maximum 0)
                      (next-maximum 0))
                  (loop for dy from (- radius) to radius do
                    (loop for dx from (- radius) to radius do
                      (setf old-maximum
                            (max old-maximum
                                 (brightness previous (+ x dx) (+ y dy))))
                      (when following
                        (setf next-maximum
                              (max next-maximum
                                   (brightness following
                                               (+ x dx) (+ y dy)))))))
                  (let ((delta (- value (if following
                                            (max old-maximum next-maximum)
                                            old-maximum))))
                    (when (>= delta jump)
                      (incf count)
                      (setf largest (max largest delta))
                      (when (< (length samples) sample-limit)
                        (push (if following
                                  (list x y value old-maximum next-maximum
                                        delta)
                                  (list x y value old-maximum delta))
                              samples)))))))
      (values count largest (nreverse samples)))))

(defun %write-frame-ring-evidence
    (directory ring-path frame-count capacity centre width height format radius)
  "Write chronological PNGs around CENTRE from an exact raw frame ring."
  (let ((first-retained (max 0 (- frame-count capacity)))
        (first-frame (max 0 (- centre radius)))
        (last-frame (min (1- frame-count) (+ centre radius)))
        (frame-bytes (* width height 4))
        (paths nil))
    (with-open-file
        (stream ring-path :direction :input
                          :element-type '(unsigned-byte 8))
      (loop for frame from (max first-retained first-frame) to last-frame do
        (let ((pixels
                (make-array frame-bytes :element-type '(unsigned-byte 8)))
              (path
                (merge-pathnames
                 (format nil "frame-~6,'0D.png" frame) directory)))
          (file-position stream (* (mod frame capacity) frame-bytes))
          (unless (= frame-bytes (read-sequence pixels stream))
            (error "The frame ring ended while reading frame ~D." frame))
          (luv::write-rgba-png path pixels width height format)
          (push path paths))))
    (nreverse paths)))

(defun record-viewer-frame-ring
    (directory &optional (viewer *viewer*)
     &key (capacity 500) (max-frames 500)
          (yaw-step 0.00075f0) (pitch-amplitude 0.0f0)
          (warmup 16) (post-roll 24) (evidence-radius 8)
          (bright-threshold 230) (bright-jump 40)
          (bright-neighborhood-radius 2) (bright-border 32)
          (trigger-count 12))
  "Record exact moving-camera output and retain the latest CAPACITY frames.

Frames are native BGRA bytes in RING.BGRA, addressed by FRAME mod CAPACITY as
described by MANIFEST.SEXP.  A reproducible slow camera orbit runs while the
ordinary viewer is paused.  Flame time and exposure are fixed.  When at least
TRIGGER-COUNT newly bright pixels appear without a nearby bright predecessor,
record POST-ROLL more frames and export PNG evidence around the trigger.  A
NIL TRIGGER-COUNT disables online scoring so the complete run can be rescored
later with SCAN-VIEWER-FRAME-RING's stronger three-frame detector.

If no trigger occurs, export around the highest-scoring frame.  Return the
manifest property list.  This diagnostic records final presentation pixels;
it makes no claim about which earlier render pass caused a discontinuity."
  (check-type viewer viewer)
  (check-type capacity (integer 2 *))
  (check-type max-frames (integer 2 *))
  (check-type warmup (integer 0 *))
  (check-type post-roll (integer 0 *))
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (ring-path (merge-pathnames "ring.bgra" directory))
         (manifest-path (merge-pathnames "manifest.sexp" directory))
         (camera (viewer-camera viewer))
         (saved-yaw (camera-yaw camera))
         (saved-pitch (camera-pitch camera))
         (saved-flame-time *flame-time*)
         (saved-fixed-exposure (viewer-fixed-exposure viewer))
         (fixed-exposure (renderer-exposure (viewer-renderer viewer)))
         (capture
           (make-instance 'luv:application-capture
                          :application viewer :kind :film
                          :label "LUFT exact frame ring"
                          :options '(:inspector-p nil)))
         (previous nil)
         (records nil)
         (trigger-frame nil)
         (best-frame 0)
         (best-count -1)
         (frame-count 0)
         extent format)
    (ensure-directories-exist ring-path)
    (unwind-protect
         (progn
           (setf *flame-time* 1.0f0
                 (slot-value viewer 'fixed-exposure) fixed-exposure)
           (luv::call-with-capture-target
            (lambda (capture)
              (setf extent (copy-list (luv::capture-extent capture))
                    format (luv::capture-format capture))
              (destructuring-bind (width height) extent
                (let ((frame-bytes (* width height 4)))
                  (with-open-file
                      (ring ring-path :direction :io
                                      :if-exists :supersede
                                      :if-does-not-exist :create
                                      :element-type '(unsigned-byte 8))
                    (loop for frame below max-frames do
                      (setf (camera-yaw camera)
                            (+ saved-yaw (* frame yaw-step))
                            (camera-pitch camera)
                            (+ saved-pitch
                               (* pitch-amplitude
                                  (sin (* frame 0.03125f0))))
                            (luv:capture-frame-index capture) frame)
                      (let ((pixels
                              (luv::render-capture-frame
                               capture :advance-p t))
                            (count 0)
                            (largest 0)
                            (samples nil))
                        (when (and trigger-count previous (>= frame warmup))
                          (multiple-value-setq (count largest samples)
                            (%bright-frame-discontinuity
                             pixels previous width height
                             :threshold bright-threshold :jump bright-jump
                             :radius bright-neighborhood-radius
                             :border bright-border)))
                        (file-position ring
                                       (* (mod frame capacity) frame-bytes))
                        (write-sequence pixels ring)
                        (setf frame-count (1+ frame))
                        (when (> count best-count)
                          (setf best-count count best-frame frame))
                        (push (list :frame frame
                                    :renderer-frame
                                    (renderer-frame-index
                                     (viewer-renderer viewer))
                                    :yaw (camera-yaw camera)
                                    :pitch (camera-pitch camera)
                                    :new-bright count
                                    :largest-jump largest
                                    :samples samples)
                              records)
                        (when (and trigger-count (null trigger-frame)
                                   (>= frame warmup)
                                   (>= count trigger-count))
                          (setf trigger-frame frame)
                          (format t
                                  "LUFT frame ring trigger ~D: ~D new bright pixels, largest jump ~D.~%"
                                  frame count largest)
                          (force-output))
                        (when (zerop (mod frame 60))
                          (format t "LUFT frame ring: ~D / ~D, best ~D at ~D.~%"
                                  frame max-frames best-count best-frame)
                          (force-output))
                        (setf previous pixels)
                        (when (and trigger-frame
                                   (>= frame (+ trigger-frame post-roll)))
                          (return))))))))
            capture))
      (setf (camera-yaw camera) saved-yaw
            (camera-pitch camera) saved-pitch
            *flame-time* saved-flame-time
            (slot-value viewer 'fixed-exposure) saved-fixed-exposure))
    (let* ((centre (or trigger-frame
                       (and (>= best-count 0) best-frame)
                       (1- frame-count)))
           (report
             (list :version 1 :extent extent :format format
                   :capacity capacity :frame-count frame-count
                   :first-retained-frame (max 0 (- frame-count capacity))
                   :slot-rule '(mod frame capacity)
                   :ring-path (namestring ring-path)
                   :trigger-frame trigger-frame
                   :evidence-centre centre
                   :best-frame best-frame :best-count best-count
                   :yaw-step yaw-step :pitch-amplitude pitch-amplitude
                   :bright-threshold bright-threshold
                   :bright-jump bright-jump
                   :bright-neighborhood-radius bright-neighborhood-radius
                   :bright-border bright-border
                   :trigger-count trigger-count
                   :records (nreverse records))))
      (with-open-file
          (stream manifest-path :direction :output :if-exists :supersede
                                :if-does-not-exist :create)
        (with-standard-io-syntax (pprint report stream)))
      (setf (getf report :evidence-paths)
            (%write-frame-ring-evidence
             directory ring-path frame-count capacity centre
             (first extent) (second extent) format evidence-radius))
      report)))

(defun scan-viewer-frame-ring
    (directory
     &key (top 30) (bright-threshold 230) (bright-jump 40)
          (bright-neighborhood-radius 2) (bright-border 32)
          (trigger-count 12) (evidence-radius 8))
  "Rescore an existing exact frame ring without rendering it again."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (manifest-path (merge-pathnames "manifest.sexp" directory))
         (scan-path (merge-pathnames "scan.sexp" directory))
         (source
           (with-open-file (stream manifest-path :direction :input)
             (with-standard-io-syntax (read stream))))
         (extent (getf source :extent))
         (width (first extent))
         (height (second extent))
         (format (getf source :format))
         (capacity (getf source :capacity))
         (frame-count (getf source :frame-count))
         (first-frame (getf source :first-retained-frame))
         (ring-path (pathname (getf source :ring-path)))
         (frame-bytes (* width height 4))
         (previous nil)
         (current nil)
         (records nil)
         (trigger-frame nil)
         (best-frame first-frame)
         (best-count -1))
    (with-open-file
        (ring ring-path :direction :input :element-type '(unsigned-byte 8))
      (loop for following-frame from first-frame below frame-count do
        (let ((following
                (make-array frame-bytes :element-type '(unsigned-byte 8)))
              (count 0)
              (largest 0)
              (samples nil))
          (file-position ring (* (mod following-frame capacity) frame-bytes))
          (unless (= frame-bytes (read-sequence following ring))
            (error "The frame ring ended while scanning frame ~D."
                   following-frame))
          (when (and previous current)
            (multiple-value-setq (count largest samples)
              (%bright-frame-discontinuity
               current previous width height
               :top top :threshold bright-threshold :jump bright-jump
               :radius bright-neighborhood-radius :border bright-border
               :following following))
            (let ((frame (1- following-frame)))
              (when (> count best-count)
                (setf best-count count best-frame frame))
              (when (and (null trigger-frame) (>= count trigger-count))
                (setf trigger-frame frame))
              (push (list :frame frame :transient-bright count
                          :largest-jump largest :samples samples)
                    records)))
          (setf previous current
                current following))))
    (let* ((centre (or trigger-frame best-frame))
           (report
             (list :version 2 :detector :three-frame-bright-transient
                   :source-manifest (namestring manifest-path)
                   :trigger-frame trigger-frame :evidence-centre centre
                   :best-frame best-frame :best-count best-count
                   :top top :bright-threshold bright-threshold
                   :bright-jump bright-jump
                   :bright-neighborhood-radius bright-neighborhood-radius
                   :bright-border bright-border :trigger-count trigger-count
                   :records (nreverse records))))
      (with-open-file
          (stream scan-path :direction :output :if-exists :supersede
                            :if-does-not-exist :create)
        (with-standard-io-syntax (pprint report stream)))
      (setf (getf report :evidence-paths)
            (%write-frame-ring-evidence
             directory ring-path frame-count capacity centre
             width height format evidence-radius))
      report)))

(defun refresh-viewer-renderer (&optional (viewer *viewer*)
                                &key (solid (make-mountain-sanctuary-scene))
                                     (bevel-width
                                       (and viewer
                                            (viewer-bevel-width viewer))))
  "Rebuild VIEWER's fixed-star renderer."
  (when viewer
    (luv::call-on-sdl-canvas-thread
     (viewer-canvas viewer)
     (lambda ()
       (let* ((bevel-width (or bevel-width (viewer-bevel-width viewer)))
              (context (viewer-context viewer))
              (old (viewer-renderer viewer))
              (old-production-system (viewer-production-system viewer))
              (candidate-renderer nil)
              (candidate-source-values nil)
              (candidate-source-revision 0)
              (production-system nil)
              (was-running-p (viewer-running-p viewer)))
         (setf (viewer-running-p viewer) nil)
         (unwind-protect
              (handler-case
                  (let ((renderer
                          (multiple-value-bind
                              (created source-values before after)
                              (apply #'make-tracked-renderer
                               (viewer-device viewer)
                               (canvas-format context)
                               (canvas-extent context)
                               :terrain-bevels-p (viewer-terrain-bevels-p viewer)
                               (renderer-component-options old))
                            (unless (= before after)
                              (when created (destroy-renderer created))
                              (error 'renderer-source-changed-during-build
                                     :before before :after after))
                            (setf candidate-renderer created
                                  candidate-source-values source-values
                                  candidate-source-revision before)
                            created)))
                    (cond
                      ((typep solid 'streaming-scene)
                       (setf production-system
                             (production:make-single-worker-production-system
                              :name "LUFT mesh producer")))
                      (t
                       (multiple-value-bind (mesh generation)
                           (make-render-mesh solid :bevel-width bevel-width)
                         (renderer-set-mesh
                          renderer 0 mesh :scene-generation generation))))
                    (when (typep solid 'streaming-scene)
                      (reset-streaming-scene-publication solid))
                    ;; Rebuilding graphics leaves the world alone. Replacing
                    ;; terrain starts a new simulation, not a second authority.
                    (unless (eq solid (viewer-source viewer))
                      (setf (viewer-simulation viewer) (make-world-simulation solid)
                            (viewer-player viewer)
                            ;; The atelier keeps its decision to walk.
                            (and (viewer-player viewer)
                                 (make-scene-walking-character solid))
                            (viewer-last-timestamp viewer) nil))
                    (setf (viewer-renderer viewer) renderer
                          (viewer-production-system viewer) production-system
                          (viewer-bevel-width viewer) bevel-width
                          (viewer-inspection viewer) nil
                          candidate-renderer nil)
                    (note-viewer-renderer-replacement
                     viewer candidate-source-values
                     candidate-source-revision))
                (error (condition)
                  (when candidate-renderer
                    (destroy-renderer candidate-renderer))
                  (when production-system
                    (production:stop-production-system production-system))
                  (error condition)))
           (setf (viewer-running-p viewer) was-running-p))
         (when old-production-system
           (production:stop-production-system old-production-system))
         (when old (destroy-renderer old))))))
  (values))

(defun refresh-viewer-shaders (&optional (viewer *viewer*))
  "Force a complete renderer-cohort rebuild on VIEWER's canvas thread."
  (when viewer
    (luv::call-on-sdl-canvas-thread
     (viewer-canvas viewer)
     (lambda () (force-viewer-live-artifact-refresh viewer))))
  (values))

(defun %perform-viewer-stop (viewer)
  "Release VIEWER after its stop controller granted this caller ownership."
  ;; The world is written first, while every value it reads is still live.
  (handler-case (save-viewer-world viewer)
    (error (condition)
      (warn "Could not save the LUFT world on stop: ~A" condition)))
  ;; A native request only closed admission.  This sole off-canvas owner waits
  ;; for the active capture to encode and evict its surface view before any
  ;; renderer, canvas, or device release can begin.
  (quiesce-application-captures viewer)
  ;; Source tools may be waiting to submit a live-load fence to this canvas.
  ;; Stop that work before any terminal frame-boundary request below.
  (when-let
      ((workbench (luv.workbench:application-workbench viewer)))
    (luv.workbench:quiesce-workbench workbench))
  ;; Named nonvisual services quiesce while the canvas still accepts the final
  ;; application calls of an active agent turn.
  (quiesce-viewer-services viewer)
  (dolist (overlay (viewer-overlays viewer))
    (quiesce-viewer-overlay overlay))
  (setf (viewer-running-p viewer) nil)
  (when (viewer-frame-recorder viewer)
    (stop-viewer-frame-recording viewer))
  (let ((canvas (viewer-canvas viewer)))
    (unwind-protect-releasing
        (with-release-report
          (releasing :controls (clear-viewer-controls viewer))
          (when (member (canvas-state canvas) '(:opening :open))
            (releasing :clock
              (setf (canvas-clock canvas) (make-demand-clock)))
            (when (viewer-pointer-captured-p viewer)
              (releasing :pointer-capture
                (set-canvas-relative-pointer-mode canvas nil)
                (setf (viewer-pointer-captured-p viewer) nil)))
            (releasing :canvas-quiescence
              ;; A synchronous no-op after changing the clock is the frame
              ;; boundary: no encoder still borrows application resources.
              (request-canvas-frame
               canvas (lambda (timestamp) (declare (ignore timestamp))))))
          (releasing :event-handler
            (setf (canvas-event-handler canvas) nil))
          ;; Focus callbacks can still repaint another overlay (a companion's
          ;; dialogue, for example). Leave while all of those surfaces live,
          ;; not halfway through reverse-order overlay destruction.
          (releasing :focus (unfocus-viewer viewer))
          (releasing :overlays
            (dolist (overlay (reverse (viewer-overlays viewer)))
              (remove-viewer-overlay viewer overlay)))
          ;; The Luv shell owns retained compositor resources. It must detach
          ;; after the terminal frame fence but before application renderer
          ;; resources and the device are destroyed.
          (when-let
              ((workbench (luv.workbench:application-workbench viewer)))
            (releasing :workbench
              (luv.workbench:stop-workbench workbench)))
          (when (viewer-production-system viewer)
            (releasing :production-system
              (production:stop-production-system
               (viewer-production-system viewer))
              (setf (viewer-production-system viewer) nil)))
          (releasing :surface-views (release-viewer-surface-views viewer))
          ;; The live artifact is the renderer cohort's sole owner.  It
          ;; detaches the renderer before native retirement and makes release
          ;; terminal even when the backend reports a retirement failure.
          (releasing :renderer-artifact
            (release-viewer-live-artifact viewer))
          (unless (eq :disowned (clim:frame-state viewer))
            (releasing :inspector-frame (clim:destroy-frame viewer)))
          ;; Native window and GPU device are deliberately the final handles.
          (when (member (canvas-state canvas) '(:opening :open))
            (releasing :canvas (close-canvas canvas)))
          (when (viewer-device viewer)
            (releasing :device (destroy (viewer-device viewer)))))
      (releasing :viewer-publication
        (when (eq viewer *viewer*) (setf *viewer* nil)))))
  (values))

(defun stop-viewer (&optional (viewer *viewer*))
  "Stop VIEWER exactly once and publish one result to every caller.

Native canvas-thread handlers use REQUEST-VIEWER-QUIT instead: a synchronous
  owner or waiter is rejected there because teardown crosses a frame boundary."
  (when viewer
    (request-application-capture-shutdown viewer)
    (setf (viewer-running-p viewer) nil)
    (call-with-stop-controller
     (viewer-stop-controller viewer)
     (lambda () (%perform-viewer-stop viewer))))
  (values))

(defun run-standalone-viewer ()
  (let ((viewer (start-viewer)))
    (unwind-protect
         (loop while (viewer-running-p viewer) do (sleep 0.05))
      (stop-viewer viewer))))

;;; The host's tunable places and their frame-boundary realizations.
(math:define-unit 'atlas-tick :reference quantities:cell
                            :magnitude (/ luft:+mesh-cell-size+)
                            :quantity-kind quantities:spatial-coordinate)
(math:define-unit 'resident-chunk :reference quantities:cell
                                :magnitude luft:+chunk-size+
                                :quantity-kind quantities:spatial-coordinate)
(math:define-unit 'pointer-pixel :dimension nil :quantity-kind :dimensionless)
(defmethod knobs:unit-abbreviation ((unit (eql 'atlas-tick))) "ticks")
(defmethod knobs:unit-abbreviation ((unit (eql 'resident-chunk))) "chunks")
(defmethod knobs:unit-abbreviation ((unit (eql 'pointer-pixel))) "px")

(defclass bevel-knob (knobs:switch-knob) ())
(defclass bevel-width-knob (knobs:scalar-knob) ())
(defclass material-bevels-knob (knobs:switch-knob) ())
(defclass voxel-lod-knob (knobs:switch-knob) ())
(defclass construction-knob (knobs:switch-knob) ())
(defclass walking-speed-knob (knobs:scalar-knob) ())
(defclass walking-gravity-knob (knobs:scalar-knob) ())
(defclass residency-knob (knobs:scalar-knob) ())

(defmethod knobs:realize-knob progn ((knob residency-knob) (session game-host))
  ;; Retarget even while the player stays in the same chunk.
  (setf (luft.terrain::streaming-scene-focus (viewer-source session)) nil))

(defmethod knobs:realize-knob progn ((knob bevel-knob) (session game-host))
  (when (viewer-renderer session)
    ;; Only the atlas changes; retain the published world, lighting, and
    ;; resident meshes rather than restarting streaming production.
    (refresh-viewer-shaders session))
  (refresh-viewer-inspector session))

(defmethod knobs:realize-knob progn ((knob bevel-width-knob) (session game-host))
  (cond
    ((and (plusp (viewer-bevel-width session))
          (not (viewer-terrain-bevels-p session)))
     (setf (viewer-terrain-bevels-p session) t)
     (when (viewer-renderer session)
       (refresh-viewer-shaders session)))
    ((viewer-renderer session)
     ;; Star-atlas geometry morphs continuously via RENDER-PARAMETERS.X with no
     ;; mesh or shader rebuild; only reset temporal history so MetalFX snaps.
     (setf (renderer-history-valid-p (viewer-renderer session)) nil)))
  (refresh-viewer-inspector session))

(defmethod knobs:realize-knob progn ((knob material-bevels-knob) (session game-host))
  (when (viewer-renderer session)
    (setf (renderer-history-valid-p (viewer-renderer session)) nil))
  (refresh-viewer-inspector session))

(defmethod knobs:realize-knob progn ((knob voxel-lod-knob) (session game-host))
  (when (viewer-renderer session)
    (setf (renderer-history-valid-p (viewer-renderer session)) nil))
  (refresh-viewer-inspector session))

(defun construction-lines-p () (plusp *wireframe*))
(defun (setf construction-lines-p) (enabled-p)
  (setf *wireframe* (if enabled-p 1.0 0.0))
  enabled-p)

(defmethod knobs:realize-knob progn
    ((knob construction-knob) (session game-host))
  (when (viewer-renderer session)
    (setf (renderer-history-valid-p (viewer-renderer session)) nil))
  (refresh-viewer-inspector session))

(defmethod knobs:realize-knob progn
    ((knob walking-speed-knob) (session game-host))
  (when (viewer-player session)
    (setf (character-speed (viewer-player session)) (viewer-speed session))))

(defun viewer-walk-speed (viewer)
  (if (viewer-player viewer)
      (character-speed (viewer-player viewer))
      (viewer-speed viewer)))

(defun (setf viewer-walk-speed) (value viewer)
  (setf (viewer-speed viewer) value))

(defun walking-gravity-magnitude () (- luft.terrain::*walking-gravity*))
(defun (setf walking-gravity-magnitude) (value)
  (setf luft.terrain::*walking-gravity* (- value))
  value)

(defmethod knobs:realize-knob progn
    ((knob walking-gravity-knob) (session game-host))
  (when (and (viewer-player session)
             (not (character-flying-p (viewer-player session))))
    (setf (body-gravity (character-body (viewer-player session)))
          luft.terrain::*walking-gravity*)))

(knobs:define-knob terrain-bevels
    (:group :geometry :class 'bevel-knob :type boolean
     :quantity (:quantity :dimensionless :unit :one))
  (viewer-terrain-bevels-p session))
(knobs:define-knob bevel-width
    (:group :geometry :class 'bevel-width-knob :label "bevel width"
     :quantity (:quantity quantities:bevel-proportion :unit :one)
     :minimum 0.0 :maximum 0.5 :step 0.025)
  (viewer-bevel-proportion session))
(knobs:define-knob material-bevels
    (:group :geometry :class 'material-bevels-knob :label "material bevels"
     :type boolean :quantity (:quantity :dimensionless :unit :one))
  (viewer-material-bevels-p session))
(knobs:define-knob voxel-lod
    (:group :geometry :class 'voxel-lod-knob :label "voxel LOD"
     :type boolean :quantity (:quantity :dimensionless :unit :one))
  *voxel-lod-p*)
(defclass stride-four-mode-knob (knobs:scalar-knob) ())

(defun stride-four-mode-index ()
  (position *stride-four-mode* #(:heightfield :direct :exact :auto)))

(defun (setf stride-four-mode-index) (index)
  (setf *stride-four-mode* (aref #(:heightfield :direct :exact :auto) index)))

(defmethod knobs:format-knob-value ((knob stride-four-mode-knob) session)
  (declare (ignore session))
  (string-downcase *stride-four-mode*))

(knobs:define-knob stride-four-mode
    (:group :geometry :class 'stride-four-mode-knob :label "stride 4" :type integer
     :quantity (:quantity :dimensionless :unit :one) :minimum 0 :maximum 3 :step 1)
  (stride-four-mode-index))

(knobs:define-knob construction-lines
    (:group :geometry :class 'construction-knob :type boolean
     :quantity (:quantity :dimensionless :unit :one))
  (construction-lines-p))
(knobs:define-knob movement-speed
    (:group :player :class 'walking-speed-knob :label "walk speed"
     :quantity (:quantity quantities:world-velocity
                :unit ((quantities:cell 1) (:second -1)))
     :minimum 1.0 :maximum 12.0 :step 0.5)
  (viewer-walk-speed session))
(knobs:define-knob jump-speed
    (:group :player
     :quantity (:quantity quantities:world-velocity
                :unit ((quantities:cell 1) (:second -1)))
     :minimum 0.0 :maximum 20.0 :step 0.5)
  (character-jump-speed (viewer-player session)))
(knobs:define-knob player-gravity
    (:group :player :class 'walking-gravity-knob
     :quantity (:quantity quantities:world-acceleration
                :unit ((quantities:cell 1) (:second -2)))
     :minimum 0.0 :maximum 60.0 :step 1.0)
  (walking-gravity-magnitude))
(knobs:define-knob eye-height
    (:group :player
     :quantity (:quantity quantities:world-distance :unit quantities:cell)
     :minimum 0.4 :maximum 2.0 :step 0.02)
  *first-person-eye-height*)
(knobs:define-knob mouse-sensitivity
    (:group :camera
     :quantity (:quantity :angle :unit ((:radian 1) (pointer-pixel -1)))
     :minimum 0.0005 :maximum 0.01 :step 0.0005)
  (viewer-sensitivity session))
(knobs:define-knob field-of-view
    (:group :camera :quantity (:quantity :angle :unit :radian)
     :minimum 0.45 :maximum 1.75 :step 0.05)
  (camera-field-of-view (viewer-camera session)))
(knobs:define-knob residency-radius
    (:group :streaming :type integer :class 'residency-knob
     :quantity (:quantity quantities:world-distance :unit resident-chunk)
     :minimum 0 :maximum 4 :step 1)
  (streaming-scene-residency-radius (viewer-source session)))
(knobs:define-knob distant-terrain
    (:group :streaming :class 'knobs:switch-knob :label "distant terrain")
  *distant-terrain-p*)
