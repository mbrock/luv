;;;; A mark belongs to a player, not to terrain. A single reliable snapshot
;;;; replaces that player's previous marks and also serves as late join state.
(in-package #:luvcraft.luft.game)

(defun presence-message (player)
  (let* ((fields (player-presence player))
         (waypoint (getf fields :waypoint))
         (plan (getf fields :plan)))
    (wire:make-presence-message :player (player-id player)
                                :appearance (getf fields :appearance)
                                :waypoint (car waypoint) :label (or (cdr waypoint) "")
                                :plan (car plan) :material (or (cdr plan) ""))))

(defun welcome-presences (session peer)
  (dolist (player (world-players (session-world session)))
    (when (and (player-presence player) (not (eq player (guest-peer-player session peer))))
      (net:send-message (session-endpoint session) (presence-message player) peer))))

(defun send-local-presence (session)
  (session-broadcast session (presence-message (session-local-player session))))

(defun valid-mark-text-p (text)
  (and (<= 1 (length text) 32) (every #'graphic-char-p text)))

(defun set-presence-field (world field value)
  (let ((session (world-session world)))
    (unless (and session (eq (session-state session) :open))
      (error "Open your world to friends or join a game first."))
    (when value
      (ecase field
        (:appearance (unless (valid-appearance-p value) (error "Unknown avatar color.")))
        ((:waypoint :plan)
         (unless (valid-mark-text-p (cdr value)) (error "Use a label of 1 to 32 characters.")))))
    (setf (getf (player-presence (session-local-player session)) field) value)
    (send-local-presence session)))

(defun receive-presence (player message)
  (let ((appearance (wire:presence-message-appearance message))
        (waypoint (wire:presence-message-waypoint message))
        (label (wire:presence-message-label message))
        (plan (wire:presence-message-plan message))
        (material (wire:presence-message-material message)))
    (when (and (or (null appearance) (valid-appearance-p appearance))
               (if waypoint (valid-mark-text-p label) (zerop (length label)))
               (if plan (valid-mark-text-p material) (zerop (length material))))
      (setf (player-presence player)
            (list :appearance appearance :waypoint (and waypoint (cons waypoint label))
                  :plan (and plan (cons plan material)))))))

(defmethod handle-session-message ((session host-session) peer (message wire:presence-message))
  (let ((player (guest-peer-player session peer)))
    (when (and player (receive-presence player message))
      ;; Attribute marks to the connection, never to the supplied name.
      (session-broadcast session (presence-message player)))))

(defmethod handle-session-message ((session guest-session) peer (message wire:presence-message))
  (declare (ignore peer))
  (let ((player (find-world-player (session-world session) (wire:presence-message-player message))))
    (when (and player (player-track player)) (receive-presence player message))))

(defun mark-target (viewer)
  (let ((inspection (render:viewer-inspection viewer)))
    (unless inspection (error "Aim at a block first."))
    (site-wire (render::site-inspection-adjacent-cell inspection))))

(clim:define-command (com-share-waypoint :command-table luvcraft-world :name "Share Waypoint") ()
  (let ((viewer (render:viewer-command-viewer)))
    (call-companion-ui
     viewer
     (lambda ()
       (let ((target (mark-target viewer)))
         (luv.workbench:open-workbench-prompt
          (luv.workbench:application-workbench viewer) :label "Name this waypoint" :action "Share" :limit 32
          :function (lambda (text)
                      (call-companion-ui
                       viewer (lambda ()
                                (set-presence-field (viewer-world viewer) :waypoint
                                                    (cons target (string-trim " " text))))))))))))

(clim:define-command (com-plan-block :command-table luvcraft-world :name "Plan Block") ()
  (let ((viewer (render:viewer-command-viewer)))
    (call-companion-ui
     viewer
     (lambda ()
       (let ((placement (render:viewer-edit-material viewer)))
         (unless placement (error "Choose a block first."))
         (set-presence-field (viewer-world viewer) :plan
                             (cons (mark-target viewer)
                                   (string-downcase (terrain:material-placement-name placement)))))))))

(defun clear-mark (field)
  (let ((viewer (render:viewer-command-viewer)))
    (call-companion-ui viewer (lambda () (set-presence-field (viewer-world viewer) field nil)))))

(clim:define-command (com-clear-waypoint :command-table luvcraft-world :name "Clear Waypoint") ()
  (clear-mark :waypoint))

(clim:define-command (com-clear-plan :command-table luvcraft-world :name "Clear Plan") ()
  (clear-mark :plan))

(defun mark-placements (viewer)
  "Face each mark toward the camera, matching the player's nameplate."
  (let* ((world (viewer-world viewer))
         (eye (render:camera-position (render:viewer-camera viewer)))
         (plates nil))
    (when (world-session world)
      (dolist (player (world-players world))
        (dolist (field '(:waypoint :plan))
          (let* ((mark (getf (player-presence player) field)) (site (car mark)))
            (when site
              (let* ((x (+ 0.5 (wire:site-x site))) (y (+ 0.5 (wire:site-y site)))
                     (z (+ (if (eq field :plan) 1.2 0.5) (wire:site-z site)))
                     (dx (- (vec3:vec3-x eye) x)) (dy (- (vec3:vec3-y eye) y))
                     (flat (max 1d-6 (sqrt (+ (* dx dx) (* dy dy)))))
                     (distance (sqrt (+ (* flat flat) (expt (- (vec3:vec3-z eye) z) 2))))
                     (text (if (eq field :plan)
                               (format nil "~A plans ~A" (player-name player) (cdr mark))
                               (format nil "~A · ~A · ~D m" (cdr mark) (player-name player) (round distance)))))
                (push (list text (vec3:make-vec3 x y z)
                            (if (< flat 1d-5) (vec3:make-vec3 1 0 0)
                                (vec3:make-vec3 (- (/ dy flat)) (/ dx flat) 0))
                            (vec3:make-vec3 0 0 1) (max 0.12 (* 0.021 distance))
                            (third (player-appearance player)))
                      plates)))))))
    plates))

(defun push-planned-blocks (world panels)
  "Draw a translucent cell without placing a block or reserving stock."
  (dolist (player (world-players world))
    (let ((site (car (getf (player-presence player) :plan))))
      (when site
        (let ((tint (append (third (player-appearance player)) '(0.24))))
          ;; Keep the preview just inside the cell, off coplanar terrain.
          (loop for ((sx sy sz) (x y z) right up) in *cell-faces*
                do (render::push-panel-record
                    panels (vec3:make-vec3 (- (+ x (wire:site-x site)) (* sx 0.003))
                                           (- (+ y (wire:site-y site)) (* sy 0.003))
                                           (- (+ z (wire:site-z site)) (* sz 0.003)))
                    (apply #'vec3:make-vec3 right) (apply #'vec3:make-vec3 up) tint)))))))
