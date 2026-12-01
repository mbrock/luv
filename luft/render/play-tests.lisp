(in-package #:luft.render.tests)

(defclass stopped-test-canvas (luv:canvas) ())
(defmethod luv:canvas-state ((canvas stopped-test-canvas)) :closed)

(defclass teardown-test-overlay ()
  ((name :initarg :name :reader teardown-test-name)
   (log :initarg :log :reader teardown-test-log)))

(defmethod render:viewer-focus-left ((focus teardown-test-overlay) viewer)
  (declare (ignore viewer))
  (push :left (car (teardown-test-log focus))))

(defmethod render:release-viewer-overlay ((overlay teardown-test-overlay))
  (push (teardown-test-name overlay) (car (teardown-test-log overlay))))

(define-test stopping-leaves-focus-before-releasing-its-dependent-surfaces
  (let* ((log (list nil))
         (viewer (make-instance 'render:game-host
                                :source (world:make-mountain-sanctuary-scene)
                                :canvas (make-instance 'stopped-test-canvas)))
         (focus (make-instance 'teardown-test-overlay :name :focus :log log))
         (panel (make-instance 'teardown-test-overlay :name :panel :log log)))
    (render:add-viewer-overlay viewer focus)
    (render:add-viewer-overlay viewer panel)
    (render:focus-viewer viewer focus)
    (render:stop-viewer viewer)
    (true (equal '(:left :panel :focus) (reverse (car log))))
    (true (null (render:viewer-modal-focus viewer)))
    (true (null (render:viewer-overlays viewer)))
    (render:stop-viewer viewer)
    (true (= 3 (length (car log))))))

(defclass refresh-test-overlay ()
  ((refresh :initarg :refresh :reader test-overlay-refresh)))

(defmethod render:refresh-viewer-overlay ((overlay refresh-test-overlay) viewer)
  (funcall (test-overlay-refresh overlay) viewer))

(define-test refreshing-an-overlay-can-replace-a-dependent-overlay
  (let* ((viewer (make-instance 'render:game-host
                                :source (world:make-mountain-sanctuary-scene)
                                :renderer :test-renderer))
         (refreshed nil)
         (old (make-instance 'refresh-test-overlay
                             :refresh (lambda (viewer)
                                        (declare (ignore viewer))
                                        (push :old refreshed))))
         (new (make-instance 'refresh-test-overlay
                             :refresh (lambda (viewer)
                                        (declare (ignore viewer))
                                        (push :new refreshed))))
         (parent (make-instance 'refresh-test-overlay
                                :refresh (lambda (viewer)
                                           (push :parent refreshed)
                                           (render:remove-viewer-overlay viewer old)
                                           (render:add-viewer-overlay viewer new)))))
    (render:add-viewer-overlay viewer parent)
    (render:add-viewer-overlay viewer old)
    (render::prepare-viewer-frame-renderer viewer)
    (true (equal '(:parent) refreshed))
    (render::prepare-viewer-frame-renderer viewer)
    (true (equal '(:new :parent :parent) refreshed))))

(define-test game-host-shares-player-instruments-not-the-ateliers-camera-modes
  (let* ((scene (world:make-mountain-sanctuary-scene))
         (host (make-instance 'render:game-host :source scene))
         (atelier (make-instance 'render:viewer :source scene)))
    (true (equal (mcluv:metabar-groups-for host)
                 (mcluv:metabar-groups-for atelier)))
    (let ((knob (luv.knobs:find-knob 'render::movement-speed)))
      (mcluv:perform-metabar-control-set-fraction knob host 0.5)
      (true (= 6.5 (mcluv:metabar-control-value knob host))))
    (let ((bevels (luv.knobs:find-knob 'render::terrain-bevels)))
      (true (typep bevels 'luv.knobs:switch-knob))
      (true (member bevels (luv.knobs:knobs-for-host host)))
      (mcluv:perform-metabar-control-toggle bevels host)
      (true (not (mcluv:metabar-control-value bevels host)))
      ;; A game changes its own presentation, not the atelier or future hosts.
      (true (mcluv:metabar-control-value bevels atelier))
      (mcluv:perform-metabar-control-toggle bevels host)
      (true (mcluv:metabar-control-value bevels host)))
    (let ((width (luv.knobs:find-knob 'render::bevel-width)))
      (true (typep width 'luv.knobs:scalar-knob))
      (true (member width (luv.knobs:knobs-for-host host)))
      ;; Raising bevel width from plain-cube mode auto-enables terrain bevels.
      (setf (render::viewer-terrain-bevels-p host) nil)
      (mcluv:perform-metabar-control-set-fraction width host 1.0)
      (true (render::viewer-terrain-bevels-p host))
      (true (= 0.5f0 (mcluv:metabar-control-value width host)))
      (true (= 4 (render::viewer-bevel-width host)))
      (true (string= "1/2" (render::viewer-bevel-label host)))
      (mcluv:perform-metabar-control-set-fraction width host 0.5)
      (true (= 0.25f0 (mcluv:metabar-control-value width host)))
      (true (= 2 (render::viewer-bevel-width host)))
      (mcluv:perform-metabar-control-set-fraction width host 0.25)
      (true (= 1 (render::viewer-bevel-width host)))
      (true (string= "1/8" (render::viewer-bevel-label host))))
    (let ((material-bevels (luv.knobs:find-knob 'render::material-bevels)))
      (true (typep material-bevels 'luv.knobs:switch-knob))
      (true (member material-bevels (luv.knobs:knobs-for-host host)))
      (true (mcluv:metabar-control-value material-bevels host))
      (mcluv:perform-metabar-control-toggle material-bevels host)
      (true (not (mcluv:metabar-control-value material-bevels host)))
      (mcluv:perform-metabar-control-toggle material-bevels host)
      (true (mcluv:metabar-control-value material-bevels host)))
    (dolist (mode '(render:isometric-walk-mode render:orbit-mode
                    render:free-camera-mode render:world-edit-mode))
      (true (not (render:viewer-allows-mode-p host (make-instance mode))))
      (true (render:viewer-allows-mode-p atelier (make-instance mode))))
    (dolist (captured-p '(nil t))
      (setf (render:viewer-pointer-captured-p host) captured-p)
      (dolist (key '(:m :f5))
        (let ((event (make-instance 'luv:canvas-key-press-event
                                    :timestamp 0 :key-name key :modifiers nil)))
          (true (null (render::viewer-key-command host event)))
          (true (render::viewer-key-command atelier event))
          (luv:handle-canvas-event host nil event)
          (true (typep (render:viewer-mode host) 'render:first-person-mode)))))
    ;; Without a captured pointer, the atelier still offers both global keys.
    (loop for key in '(:m :f5 :f5 :f5)
          for mode in '(render:isometric-walk-mode render:first-person-mode
                        render:orbit-mode render:free-camera-mode)
          do (luv:handle-canvas-event
              atelier nil (make-instance 'luv:canvas-key-press-event
                                         :timestamp 0 :key-name key :modifiers nil))
             (true (typep (render:viewer-mode atelier) mode)))))

(define-test authored-world-spawns-in-view-of-a-summit-away-from-the-corner
  (let* ((scene (world:make-authored-world-streaming-scene))
         (source (render::streaming-scene-source scene)))
    (multiple-value-bind (x y yaw) (render::large-world-scenic-spawn source)
      (true (>= x 192) "the spawn is well inside the corner")
      (true (= y (round (render::large-world-road-centre-y x)))
            "the spawn stands on the road")
      (true (typep yaw 'single-float))
      (true (render::large-world-spawn-view source x y)
            "a snow-line summit is in plain sight from there"))))

(define-test flying-characters-rise-hover-and-fall-when-they-land
  (let* ((scene (world:make-authored-world-streaming-scene))
         (source (render::streaming-scene-source scene))
         (player (render::make-scene-walking-character scene))
         (simulation (render::make-world-simulation scene))
         (body (render::character-body player))
         (position (render::body-position body))
         (key (luft:chunk-key-at (floor (vec3-x position)) (floor (vec3-y position)))))
    (setf (gethash key (render::streaming-scene-store scene))
          (render::materialize-world-source-chunk source key 1))
    (render::rebuild-authored-world-resident-values scene (list key))
    (render::add-simulation-character simulation player)
    (let ((ground (vec3-z position)))
      (render::set-character-flying player t)
      (render::set-character-vertical-urge player 1.0)
      (dotimes (i 20) (render::advance-world-simulation simulation 1/20))
      (true (> (vec3-z position) (+ ground 3.0)) "flight rises under urge")
      (render::set-character-vertical-urge player 0.0)
      (dotimes (i 10) (render::advance-world-simulation simulation 1/20))
      (let ((hover (vec3-z position)))
        (dotimes (i 10) (render::advance-world-simulation simulation 1/20))
        (true (< (abs (- hover (vec3-z position))) 0.01) "flight holds height"))
      (render::set-character-flying player nil)
      (dotimes (i 60) (render::advance-world-simulation simulation 1/20))
      (true (< (abs (- ground (vec3-z position))) 0.01)
            "walking again falls back to the ground"))))

(define-test restoring-an-escaped-player-preserves-flight-and-returns-it-to-the-map
  (let* ((scene (world:make-authored-world-streaming-scene))
         (player (render::make-scene-walking-character scene))
         (viewer (make-instance 'render:game-host :source scene :player player))
         (body (render::character-body player))
         (position (render::body-position body))
         (y-limit (luft:world-domain-y-limit (render::scene-domain scene)))
         (altitude (+ luft:+top-z+ 100.0)))
    (render::restore-luft-world-player
     viewer (list :player (list 100.5 (+ y-limit 1.0) altitude) :flying-p t))
    (true (= 100.5 (vec3-x position)))
    (true (<= (+ (vec3-y position) (render::body-radius body)) y-limit))
    (true (> (vec3-y position) (1- y-limit)))
    (true (= altitude (vec3-z position)))
    (true (render::character-flying-p player))
    (true (equalp position (render::body-previous-position body)))))

(define-test restoring-a-player-saved-below-an-unloaded-world-uses-its-spawn
  (let* ((scene (world:make-authored-world-streaming-scene))
         (player (render::make-scene-walking-character scene))
         (viewer (make-instance 'render:game-host :source scene :player player))
         (position (render::body-position (render:character-body player)))
         (spawn (list (vec3-x position) (vec3-y position) (vec3-z position))))
    (render::restore-luft-world-player
     viewer '(:player (100.5 140.5 -900.0) :flying-p t))
    (true (every #'= spawn (list (vec3-x position) (vec3-y position) (vec3-z position))))
    (true (not (render::character-flying-p player)))))

(define-test luft-world-saves-replay-their-edits-into-a-fresh-source
  (let* ((pathname (uiop:with-temporary-file (:pathname path :keep t) path))
         (description
           (list :luft-world 1 :seed 121 :x-bits 11 :y-bits 11
                 :edits '((300 140 20 :terminal) (301 140 20 nil))
                 :yaw 1.0 :pitch 0.0 :sky-hour 12.0
                 :player '(300.5 141.5 21.0) :flying-p t)))
    (unwind-protect
         (let ((render::*sky-hour* render::*sky-hour*))
           (render::write-luft-world-description description pathname)
           (true (equalp description
                         (render::read-luft-world-description pathname)))
           (let* ((scene (world:make-authored-world-streaming-scene))
                  (source (render::streaming-scene-source scene))
                  (domain (render::world-source-domain source)))
             (true (render::load-luft-world-description scene pathname))
             (multiple-value-bind (placement present-p)
                 (render::world-source-edit-at
                  source (luft:make-site domain 300 140 20 luft:+cell-extent+ 1))
               (true present-p)
               (true (eq render::*terminal-material-placement* placement)))
             (multiple-value-bind (placement present-p)
                 (render::world-source-edit-at
                  source (luft:make-site domain 301 140 20 luft:+cell-extent+ 1))
               (true present-p "a removal is an edit too")
               (true (null placement))))
           ;; Another seed's save is not applied to this landscape.
           (render::write-luft-world-description
            (list* :luft-world 1 :seed 7 (cddddr description)) pathname)
           (let ((scene (world:make-authored-world-streaming-scene)))
             (true (null (handler-bind ((warning #'muffle-warning))
                           (render::load-luft-world-description
                            scene pathname))))))
      (uiop:delete-file-if-exists pathname))))

(defclass motion-consuming-test-overlay ()
  ((hits :initform 0 :accessor motion-overlay-hits)))

(defmethod render:handle-viewer-overlay-event
    ((overlay motion-consuming-test-overlay) viewer canvas event)
  (declare (ignore viewer canvas event))
  (incf (motion-overlay-hits overlay))
  t)

(defmethod render:handle-viewer-focus-event
    ((overlay motion-consuming-test-overlay) viewer canvas event)
  (declare (ignore viewer canvas event))
  (incf (motion-overlay-hits overlay))
  t)

(define-test captured-motion-bypasses-overlay-hit-testing
  (let* ((viewer (allocate-instance (find-class 'render:game-host)))
         (camera (make-instance 'render:fly-camera))
         (overlay (make-instance 'motion-consuming-test-overlay))
         (event (make-instance 'luv:canvas-pointer-motion-event
                               :x 100.0 :y 100.0 :delta-x 10.0 :delta-y 5.0)))
    (setf (slot-value viewer 'render::modal-focus) nil
          (slot-value viewer 'render::overlays) (list overlay)
          (slot-value viewer 'render::mode) (make-instance 'render::first-person-mode)
          (slot-value viewer 'render::pointer-captured-p) t
          (slot-value viewer 'render::camera) camera
          (slot-value viewer 'render::sensitivity) 0.01)
    (luv:handle-canvas-event viewer nil event)
    (true (zerop (motion-overlay-hits overlay)))
    (true (< (abs (+ 0.1 (render:camera-yaw camera))) 0.00001))
    (let ((yaw (render:camera-yaw camera)))
      ;; Released cursors and explicit modal focus still belong to the UI.
      (setf (render::viewer-pointer-captured-p viewer) nil)
      (luv:handle-canvas-event viewer nil event)
      (true (= 1 (motion-overlay-hits overlay)))
      (true (= yaw (render:camera-yaw camera)))
      (setf (render::viewer-pointer-captured-p viewer) t
            (render:viewer-modal-focus viewer) overlay)
      (luv:handle-canvas-event viewer nil event)
      (true (= 2 (motion-overlay-hits overlay)))
      (true (= yaw (render:camera-yaw camera))))))
