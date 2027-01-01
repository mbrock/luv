(defpackage #:luvcraft.luft.game.tests
  (:use #:cl)
  (:import-from #:parachute #:define-test #:is #:true #:fail)
  (:local-nicknames (#:host #:luvcraft.luft.game)
                    (#:game #:luvcraft.luft)
                    (#:render #:luft.render)
                    (#:terrain #:luft.terrain)
                    (#:v #:luv.arithmetic.lisp.vec3)))

(in-package #:luvcraft.luft.game.tests)

(defstruct held-item-test-binding descriptor released-p)

(defmethod luv:create ((device (eql 'held-item-test-device)) descriptor)
  (make-held-item-test-binding :descriptor descriptor))

(defmethod luv:destroy ((binding held-item-test-binding))
  (setf (held-item-test-binding-released-p binding) t))

(define-test held-item-rebinds-when-the-host-replaces-borrowed-inputs
  (let* ((drawing (make-instance 'host::held-item-drawing))
         (legacy-group (make-held-item-test-binding))
         (vertices (make-held-item-test-binding))
         (frame (list legacy-group vertices)))
    (dolist (slot '(host::atlas host::sampler host::layout host::comparison host::normal))
      (setf (slot-value drawing slot) slot))
    (flet ((binding (uniforms shadow)
             (host::held-item-frame-binding frame drawing 'held-item-test-device uniforms shadow)))
      (let* ((first (binding :camera :shadow))
             (same (binding :camera :shadow))
             (new-shadow (binding :camera :replacement))
             (new-camera (binding :new-camera :replacement))
             (entries (luv::bind-group-descriptor-entries (held-item-test-binding-descriptor new-camera))))
        (true (held-item-test-binding-released-p legacy-group))
        (is eq first same)
        (true (held-item-test-binding-released-p first))
        (true (held-item-test-binding-released-p new-shadow))
        (is eq :new-camera (getf (third entries) :resource))
        (is eq :replacement (getf (fourth entries) :resource))
        (true (not (held-item-test-binding-released-p vertices)))
        (true (not (held-item-test-binding-released-p new-camera)))
        (host::release-held-item-frame frame)
        (true (held-item-test-binding-released-p vertices))
        (true (held-item-test-binding-released-p new-camera))))))

(define-test player-instruments-share-the-old-quickbar-without-spending-stock
  (let* ((player (host:make-luvcraft-player
                  :hotbar (list (game:block-placement luvcraft::*grass-block*))))
         (inventory (luvcraft:player-inventory player))
         (block (luvcraft::ensure-film "quickbar-stock")))
    (luvcraft:add-block-to-inventory inventory block 7)
    (luvcraft:assign-luvcraft-quickbar-slot player block 3)
    (is eq block (luvcraft:player-selected-block player))
    (is eq (game:block-placement block) (third (host:player-hotbar player)))
    (is = 7 (luvcraft:block-inventory-entry-quantity
             (luvcraft:block-inventory-entry-for inventory block)))
    ;; Simple mode is the same six-block kit the old inventory edits, not
    ;; another palette. Selection through the old public operation reaches
    ;; the engine while retaining the very same finite entry.
    (setf (luvcraft::block-inventory-simple-p inventory) t
          (luvcraft::block-inventory-kit inventory) (list block))
    (luvcraft:put-luvcraft-block-on-quickbar player luvcraft::*planks-block*)
    (is eq luvcraft::*planks-block* (luvcraft:player-selected-block player))
    (is = 2 (length (host:player-hotbar player)))
    (is = 7 (luvcraft:block-inventory-entry-quantity
             (luvcraft:block-inventory-entry-for inventory block)))))

(define-test game-host-m-x-and-metabar-have-their-executable-vocabulary
  (let* ((viewer (make-instance 'host:luvcraft-viewer
                                :hotbar (list (game:block-placement luvcraft::*stone-block*))
                                :source (luft.world:make-mountain-sanctuary-scene)))
         (labels (mapcar #'mcluv:command-menu-entry-label
                         (mcluv:command-menu-entries-for-tables
                          (mcluv:command-menu-tables-for viewer)))))
    (dolist (label '("Execute Command" "Toggle Metabar" "Inventory" "Creative Mode" "Use Terminal"))
      (true (member label labels :test #'string=)))
    (true (member :player (mcluv:metabar-groups-for viewer)))
    (let ((keys (cdr (assoc "show keys"
                            (cdr (assoc "Any time" (mcluv::keymap-legend-sections viewer)
                                        :test #'string=)) :test #'string=))))
      (true (member "F1" keys :test #'string=))
      (true (member "H" keys :test #'string=)))
    (let ((walk (luv.knobs:find-knob 'render::movement-speed))
          (clock (luv.knobs:find-knob 'render::time-of-day)))
      (true (member walk (mcluv:metabar-controls-for viewer :player)))
      (is eq :scalar (mcluv:metabar-control-kind walk viewer))
      (is eq :scalar (mcluv:metabar-control-kind clock viewer)))
    ;; The vocabulary alone is insufficient: McCLIM needs inherited menus
    ;; enabled for inherited keystrokes, even though the commands are present.
    (setf (render:viewer-pointer-captured-p viewer) nil
          (slot-value viewer 'clim:command-table)
          (clim:find-command-table 'host:luvcraft-viewer)
          (slot-value viewer 'clim-internals::disabled-commands) nil
          (render:viewer-mode viewer) (make-instance 'render:first-person-mode))
    (let ((menu (clim:make-application-frame 'mcluv:command-menu :owner-frame viewer
                                             :command-tables (mcluv:command-menu-tables-for viewer))))
      (flet ((press (key &optional character)
               (mcluv:handle-command-menu-key-event
                menu (make-instance 'luv:canvas-key-press-event :timestamp 0 :key-name key :character character))))
        (is equal '(host::com-inventory) (mcluv:command-menu-selected-command menu))
        (press :tab)
        (press :tab)
        (is equal '(host::com-open-to-friends) (mcluv:command-menu-selected-command menu))
        (press :down)
        (is eq :continue (press :return))
        (true (null (mcluv:command-menu-selected-command menu)))
        (mcluv:handle-command-menu-pointer-press menu 50 120 :left)
        (map nil (lambda (c) (press :text c)) "hotbar blocks")
        (is equal '(:execute (host::com-inventory))
            (multiple-value-list (mcluv:handle-command-menu-pointer-press menu 520 380 :left)))))
    (dolist (event (list (make-instance 'luv:canvas-key-press-event
                                      :timestamp 0 :key-name :x
                                      :unshifted-character #\x :modifiers '(:meta))
                        (make-instance 'luv:canvas-key-press-event
                                       :timestamp 0 :key-name :return)
                        (make-instance 'luv:canvas-key-press-event
                                       :timestamp 0 :key-name :f1)
                        (make-instance 'luv:canvas-key-press-event
                                       :timestamp 0 :key-name :h :unshifted-character #\h)))
      (true (render::viewer-key-command viewer event)))))

(define-test game-terminal-material-and-keyboard-use-the-host-protocol
  (let* ((terminal (game:block-placement luvcraft::*terminal-block*))
         (builder (luft.terrain:make-scene-builder
                   :horizontal-bits 11
                   :material-vocabulary (game:luvcraft-palette-vocabulary game:*luvcraft-palette*)
                   :ground-material terminal :architecture-material terminal)))
    (loop for x from 1024 below 1028 do
      (loop for z from 4 below 7 do (luft.terrain:scene-builder-cell builder x 1024 z)))
    (let* ((scene (luft.terrain:finish-scene-builder builder))
           (viewer (make-instance 'host:luvcraft-viewer :source scene :hotbar (list terminal)))
           (surface (render::find-terminal-surface scene 1025 1024 5 '(0 -1 0)))
           (state (render::viewer-terminals viewer))
           (screen (make-instance 'render::world-terminal :surface surface
                                  :columns 40 :rows 15 :terminal nil :glyph-cache nil)))
      (true surface)
      (is = 4 (render::terminal-surface-width surface))
      (is = 3 (render::terminal-surface-height surface))
      (setf (render::viewer-terminals-terminals state) (list screen)
            (render::viewer-terminals-focus state) screen)
      (render:focus-viewer viewer state)
      ;; F1, Return, and companion letters belong to the shell, not host drawers.
      (dolist (name '(:f1 :return :escape :g :t))
        (luv:handle-canvas-event viewer nil
                                (make-instance 'luv:canvas-key-press-event :timestamp 0 :key-name name))
        (is eq state (render:viewer-modal-focus viewer)))
      (luv:handle-canvas-event viewer nil
                              (make-instance 'luv:canvas-key-press-event :timestamp 0 :key-name :tab
                                             :modifiers '(:shift)))
      (true (null (render:viewer-modal-focus viewer)))
      (true (null (render::viewer-terminals-focus state)))
      (render:remove-viewer-overlay viewer state)
      (true (null (render::viewer-terminals-terminals state))))))

(define-test inventory-and-carried-identities-round-trip-through-the-game-save
  (let* ((block-world (luvcraft:make-empty-little-block-world :seed 291 :chunk-height 16))
         (source (game:luvcraft-world-luft-source block-world))
         (world (host:make-luvcraft-world
                 :block-world block-world :scene (game:make-luvcraft-streaming-scene source)))
         (player (host:make-luvcraft-player
                  :character (render::make-walking-character
                              :position (v:make-vec3 1024.5 1024.5 8.0))))
         (inventory (luvcraft:player-inventory player))
         (film (luvcraft::ensure-film "inventory-round-trip" :title "A carried film")))
    (host:add-world-player world player)
    (luvcraft:add-block-to-inventory inventory luvcraft::*planks-block* 7)
    (luvcraft:add-block-to-inventory inventory film 2)
    (setf (luvcraft:player-creative-p player) t
          (host:player-held-block player) film)
    ;; Choosing the film puts it on the number row, in place of slot one.
    (host::put-on-hotbar player (game:block-placement film))
    (true (member (game:block-placement film) (host:player-hotbar player)))
    ;; Exercise the game's actual save protocol, then Luvcraft's reader.
    (uiop:with-temporary-file (:pathname pathname :type "sexp")
      (host:save-luvcraft-world world player pathname)
      (multiple-value-bind (restored-world resume inhabitants journal)
          (luvcraft:read-luvcraft-save pathname)
        (declare (ignore inhabitants))
        (true restored-world)
        ;; The player is the players table's first record, not a resume.
        (is eq nil resume)
        (let* ((record (first (getf journal :players)))
               (restored (host::restore-inventory record))
               (again (host:make-luvcraft-player :record record)))
          (is equal "local" (getf record :id))
          ;; Materials are unlimited; stock counted for them is not restored.
          (is eq nil (luvcraft:block-inventory-entry-quantity
                      (luvcraft:block-inventory-entry-for restored luvcraft::*planks-block*)))
          (is = 2 (luvcraft:block-inventory-entry-quantity
                   (luvcraft:block-inventory-entry-for restored film)))
          (is eq film (getf record :selected-block))
          (is eq film (host:player-held-block again))
          (true (getf record :creative-p))
          (is equal (host:player-hotbar player) (host:player-hotbar again))
          ;; Written again, the record is what it was.
          (is equal (getf (rest (host:luvcraft-world-save-description world player)) :players)
              (getf (rest (host:luvcraft-world-save-description
                           world (progn (host:remove-world-player world player)
                                        (host:add-world-player
                                         world (host:make-luvcraft-player
                                                :record record
                                                :character (host:player-character player))))))
                    :players)))))))

(define-test legacy-carried-blocks-enter-finite-storage
  (let* ((film (luvcraft::ensure-film "legacy-inventory"))
         (inventory (host::restore-inventory
                     (host::resume-player-record
                      (list :carried (list (luvcraft::block-save-description film)))))))
    (is = 1 (luvcraft:block-inventory-entry-quantity
             (luvcraft:block-inventory-entry-for inventory film)))
    (is eq nil (luvcraft:block-inventory-entry-quantity
                (luvcraft:block-inventory-entry-for inventory luvcraft::*stone-block*)))))

(define-test a-save-with-zero-material-stock-can-build-again
  ;; Saves written while every material was finite hold zero counts; only
  ;; a carried film keeps its count.
  (let* ((film (luvcraft::ensure-film "zero-stock-save"))
         (inventory (host::restore-inventory
                     (host::resume-player-record
                      (list :inventory
                            (list (list (luvcraft::block-save-description luvcraft::*grass-block*) 0)
                                  (list (luvcraft::block-save-description film) 0)))))))
    (true (luvcraft:remove-block-from-inventory inventory luvcraft::*grass-block*))
    (true (not (luvcraft:remove-block-from-inventory inventory film)))))

(define-test companions-cross-the-inhabitant-save-without-losing-other-inhabitants
  (let* ((block-world (luvcraft:make-empty-little-block-world :seed 7 :chunk-height 16))
         (source (game:luvcraft-world-luft-source block-world))
         (descriptions '((:gnome :cell (3 5 0) :facing-yaw 0.4
                                 :conversation "response-test" :asked "Build" :said "Yes")
                         (:cat :cell (0 5 3)) (:fantus :cell (-3 5 0))
                         (:gnome :cell (99999 5 0))
                         (:luft-critters :animals nil) (:future-inhabitant :value 42))))
    (let ((world (host:make-luvcraft-world
                  :block-world block-world :inhabitants descriptions
                  :scene (game:make-luvcraft-streaming-scene source))))
      (host::initialize-world-agents world)
      (is = 3 (length (host::world-agents world)))
      (let* ((gnome (find :gnome (host::world-agents world) :key #'host::inhabitant-kind))
             (position (host::inhabitant-position gnome)))
        (is equal "Yes" (host::inhabitant-notified gnome))
        ;; Move in Luft's horizontal Y and save in old Luvcraft's horizontal Z.
        (incf (luv.arithmetic.lisp.vec3:vec3-y position) 2)
        (let* ((saved (host::agent-inhabitant-descriptions world descriptions))
               (record (assoc :gnome saved)))
          (is = 6 (length saved))
          (true (member (fourth descriptions) saved))
          (true (member (sixth descriptions) saved))
          (is equal '(3 5 2) (getf (rest record) :cell))
          (is equal "response-test" (getf (rest record) :conversation))
          (is equal "Build" (getf (rest record) :asked))
          ;; Old Luvcraft's inhabitant reader accepts the new game's record.
          (let ((old (luvcraft.agent::described-embodied-agent 'luvcraft.agent:gnome nil (rest record))))
            (is equal '(3 5 2) (list (luvcraft.agent::gnome-x old)
                                     (luvcraft.agent::gnome-y old) (luvcraft.agent::gnome-z old))))
          (setf (host::world-saved-inhabitants world) saved
                (host::world-agents-initialized-p world) nil
                (host::world-agents world) nil)
          (host::initialize-world-agents world)
          (is = 3 (length (host::world-agents world)))
          (is equal saved (host::agent-inhabitant-descriptions world saved)))))))

(define-test targeting-a-map-edge-block-draws-its-outline
  (let* ((placement (game:block-placement luvcraft::*red-wool-block*))
         (builder (terrain:make-scene-builder
                   :horizontal-bits 4
                   :material-vocabulary (game:luvcraft-palette-vocabulary game:*luvcraft-palette*))))
    (terrain:scene-builder-cell builder 8 15 7 :material placement)
    (let* ((scene (terrain:finish-scene-builder builder :voxel-light-propagation-p nil))
           (domain (terrain:scene-domain scene))
           (cell (luft:make-site domain 8 15 7 luft:+cell-extent+ 1))
           (face (luft:make-site domain 8 15 8 luft:+xy-face-extent+ 1)))
      (dolist (bevels '(nil t))
        (let* ((render::*terrain-bevels-p* bevels)
               (boundary (host::target-face-boundary scene face cell)))
          (is = 4 (length boundary))
          (dolist (point boundary)
            (is = 8 (v:vec3-z point))))))))

(define-test mining-at-the-crosshair-emits-material-tinted-fragments-only-on-success
  (let* ((block luvcraft::*red-wool-block*)
         (placement (game:block-placement block))
         (world (luvcraft:make-empty-little-block-world :chunk-height 16))
         (source (game:luvcraft-world-luft-source world))
         (builder (luft.terrain:make-scene-builder
                   :horizontal-bits 11
                   :material-vocabulary (game:luvcraft-palette-vocabulary game:*luvcraft-palette*)))
         (producer (luv.production:make-single-worker-production-system)))
    (unwind-protect
         (progn
           (luft.terrain:scene-builder-cell builder 1032 1033 5 :material placement)
           (let* ((scene (luft.terrain:make-streaming-scene
                          (luft.terrain:finish-scene-builder builder :voxel-light-propagation-p nil)))
                  (viewer (make-instance 'host:luvcraft-viewer :source scene :luvcraft-world world
                                         :production-system producer :hotbar (list placement)
                                         :camera (render:make-fly-camera
                                                  :position (luv.arithmetic.lisp.vec3:make-vec3 1032.5 1030.5 5.5)
                                                  :yaw (/ pi 2) :pitch 0.0))))
             ;; Source-backed edits retain resident material records, unlike
             ;; the finite-scene fixture's initial bare fiber store. Supply
             ;; its empty halo too, so the real production snapshot is valid.
             (loop for x from 15 to 17 do
               (loop for y from 15 to 17
                     for key = (luft:chunk-key-at (* 64 x) (* 64 y))
                     for fibers = (or (gethash key (luft.terrain:streaming-scene-store scene))
                                      (luft:make-chunk-fibers (luft.terrain:scene-domain scene) key))
                     do (setf (gethash key (luft.terrain:streaming-scene-store scene))
                              (luft.terrain:%make-resident-cell-chunk
                               key 1 fibers
                               (or (gethash key (luft.terrain::material-store-chunks
                                                 (luft.terrain:scene-material-cells scene)))
                                   (make-hash-table :test #'eql))))))
             (setf (slot-value scene 'luft.terrain::source) source
                   (slot-value viewer 'render::canvas) (luv:make-sdl-canvas :width 800 :height 600)
                   (render:viewer-mode viewer) (make-instance 'render:first-person-mode)
                   (render:viewer-pointer-captured-p viewer) t)
             (let* ((hit (render::update-viewer-inspection viewer))
                    (boundary (host::target-face-boundary
                               scene (render:site-inspection-site hit) (render:site-inspection-cell hit))))
               ;; An isolated block's true front starts a bevel tick in from
               ;; each side, rather than at the uncut voxel corners.
               (is = 4 (length boundary))
               (dolist (p boundary)
                 (true (member (luv.arithmetic.lisp.vec3:vec3-x p) '(1032.125 1032.875) :test #'=))
                 (is = 1033 (luv.arithmetic.lisp.vec3:vec3-y p))
                 (true (member (luv.arithmetic.lisp.vec3:vec3-z p) '(5.125 5.875) :test #'=))))
             (luv:handle-canvas-event
              viewer nil (make-instance 'luv:canvas-pointer-button-press-event
                                        :timestamp 0 :x 400 :y 300 :button :left))
             (is eq :edited (render:viewer-last-edit-status viewer))
             ;; Particles follow from the confirmed event, as a peer's would.
             (host::derive-viewer-particles viewer)
             (is = 18 (luvcraft::block-particle-count (host::viewer-particles viewer)))
             (let ((figures (render:viewer-figures viewer)))
               (is = 18 (length figures))
               (is equal (append (nth-value 1 (luft.terrain:material-kind-oriented-tones
                                               (luft.terrain:material-placement-kind placement))) '(0.0))
                   (fifth (first figures))))
             ;; The same click now hits air: there is no phantom second burst.
             (luv:handle-canvas-event
              viewer nil (make-instance 'luv:canvas-pointer-button-press-event
                                        :timestamp 0 :x 400 :y 300 :button :left))
             (host::derive-viewer-particles viewer)
             (is = 18 (luvcraft::block-particle-count (host::viewer-particles viewer)))))
      (luv.production:stop-production-system producer))))

(define-test creature-figures-retain-original-atlas-and-mesh
  (let* ((animal (make-instance 'luvcraft::turtle :seed 7 :yaw 0.65d0
                                :position (luv.arithmetic.lisp.vec3:make-vec3 8d0 4d0 6d0)))
         (figures (host::animal-figures animal))
         (data (render:pack-figure-instances figures))
         (actual (host::creature-figure-vertices data))
         (expected (make-array (length actual) :element-type 'single-float :fill-pointer 0)))
    ;; The original emitter is the oracle, including UV scale, body-part tile,
    ;; face shading, normals and winding. Packing loses only float precision.
    (luvcraft::map-critter-boxes
     animal (lambda (x y z hx hy hz tile)
              (luvcraft::emit-critter-box expected animal x y z hx hy hz tile 1.0 0.0)))
    (is = 5040 (length actual))
    (is = (length expected) (length actual))
    (true (loop for a across actual for b across expected always (< (abs (- a b)) 0.0002)))
    (is = 3 (length (remove-duplicates (mapcar (lambda (figure) (fourth (fifth figure))) figures))))
    ;; A prior pose belongs to this presentation, not a shared model or the
    ;; current pose. Temporal reconstruction must see the animal's motion.
    (incf (aref data 4) 1.0)
    (setf (aref data 10) 1.0 (aref data 11) 0.0)
    (let ((positions (nth-value 1 (host::creature-figure-vertices data))))
      ;; The first corner is (-hx,-hy,-hz). A quarter turn maps X,Z to Z,-X.
      (is = (* 360 12) (length positions))
      (is = (+ 1024.0 (aref actual 0)) (aref positions 0))
      (is = (- (aref data 4) (aref data 13)) (aref positions 4))
      (is = (+ (aref data 5) (aref data 12)) (aref positions 5))
      (is = (- (aref data 6) (aref data 14)) (aref positions 6)))))

(define-test quiet-game-status-follows-the-world-clock
  (let ((viewer (allocate-instance (find-class 'host:luvcraft-viewer)))
        (host::*status-diagnostics-p* nil))
    (setf (slot-value viewer 'host::world) (host:make-luvcraft-world :scene (ball-test-scene))
          (render::host-sky-hour viewer) 11.5)
    (is equal '(:daytime :fps) (mcluv:status-bar-channels-for viewer))
    (is eq :chip (mcluv:status-bar-presentation viewer))
    (is string= "11:30" (mcluv:status-bar-channel-value :daytime viewer nil))
    (setf (render::host-sky-hour viewer) 24.0)
    (is string= "00:00" (mcluv:status-bar-channel-value :daytime viewer nil))))

(define-test daylight-look-preserves-night-and-warms-day
  (flet ((sample (factor)
           (let ((light (host::make-luvcraft-light)))
             (setf (render::light-day-factor light) factor
                   (render::light-sun-color light) (vector 1.0 1.0 1.0 1.0)
                   (render::light-sky-color light) (vector 1.0 1.0 1.0 1.0)
                   (render::light-ground-color light) (vector 1.0 1.0 1.0 1.0)
                   (render::light-zenith-color light) (vector 1.0 1.0 1.0 1.0)
                   (render::light-cloudiness light) 0.5)
             (host::apply-daylight-look light))))
    (let ((host::*daylight-look-strength* 1.0))
      (is equalp #(1.0 1.0 1.0 1.0) (render::light-sun-color (sample 0.0)))
      (is = 0.5 (render::light-cloudiness (sample 0.0)))
      (true (> (aref (render::light-sun-color (sample 1.0)) 0) 1.0))
      (true (< (render::light-cloudiness (sample 1.0)) 0.5)))
    (let ((host::*daylight-look-strength* 0.0))
      (is equalp #(1.0 1.0 1.0 1.0) (render::light-sun-color (sample 1.0))))))

(define-test restored-companion-dialogue-is-history-not-a-fresh-subtitle
  (let* ((viewer (allocate-instance (find-class 'host:luvcraft-viewer)))
         (inhabitant (make-instance 'host::inhabitant :asked "Old question" :said "Old reply"))
         (agent (make-instance 'luvcraft.agent:gnome :session viewer)))
    (setf (render:viewer-modal-focus viewer) nil)
    (host::restore-companion-dialogue agent inhabitant)
    (true (null (luvcraft.agent::dialogue-view agent)))
    ;; Deliberately opening the conversation still reveals its saved history.
    (setf (render:viewer-modal-focus viewer) agent)
    (is equal "Old reply" (getf (luvcraft.agent::dialogue-view agent) :said))
    (is equal "Old question" (getf (luvcraft.agent::dialogue-view agent) :asked))
    ;; A new line gets the ordinary subtitle behavior, even if text repeats.
    (setf (render:viewer-modal-focus viewer) nil
          (luvcraft.agent::gnome-said-at agent) (get-internal-real-time))
    (is equal "Old reply" (getf (luvcraft.agent::dialogue-view agent) :said))))

(defclass dialogue-test-canvas (luv:sdl-canvas) ())

(defmethod luv:set-canvas-relative-pointer-mode ((canvas dialogue-test-canvas) enabled)
  enabled)

(defclass dialogue-test-mirror (mcluv::luv-gpu-mirror) ())

(defmethod luv:handle-canvas-event
    ((mirror dialogue-test-mirror) canvas (event luv:canvas-pointer-button-press-event))
  (declare (ignore mirror canvas event))
  nil)

(define-test clicking-a-companion-subtitle-returns-to-play
  (let* ((viewer (make-instance 'host:luvcraft-viewer
                                :source (luft.world:make-mountain-sanctuary-scene)))
         (canvas (make-instance 'dialogue-test-canvas))
         (agent (make-instance 'luvcraft.agent:fantus :session viewer))
         (overlay (make-instance 'luvcraft.agent::gnome-dialogue-overlay
                                 :session viewer :gnome agent
                                 :mirror (make-instance 'dialogue-test-mirror :target canvas))))
    ;; Lay out the card without realizing a native window or GPU mirror.
    (setf (slot-value viewer 'render::canvas) canvas
          (mcluv::widget-overlay-render-state overlay)
          (luvcraft.agent::dialogue-screen-state overlay))
    (render:add-viewer-overlay viewer overlay)
    (destructuring-bind (x y &rest projection)
        (mcluv::direct-mirror-projected-screen-vertex
         (mcluv::widget-overlay-render-state overlay)
         (luv:canvas-width canvas) (luv:canvas-height canvas) 0.5 0.5)
      (declare (ignore projection))
      (true (mcluv::luvcraft-widget-texture-coordinate overlay x y))
      ;; The card has the same screen area whether or not it shows a subtitle.
      (dolist (said '("Still here." nil))
        (setf (luvcraft.agent::gnome-said agent) said
              (luvcraft.agent::gnome-said-at agent) (get-internal-real-time)
              (render:viewer-pointer-captured-p viewer) nil)
        (luv:handle-canvas-event viewer canvas
                                 (make-instance 'luv:canvas-pointer-button-press-event
                                                :timestamp 0 :x x :y y :button :left))
        (true (null (render:viewer-modal-focus viewer)))
        (true (render:viewer-pointer-captured-p viewer))))))

(defclass gated-sdf-test-overlay (luvcraft.agent::sdf-agent-body-overlay) ())

(defmethod render:encode-viewer-overlay
    ((overlay gated-sdf-test-overlay) (viewer host:luvcraft-viewer) pass surface)
  (declare (ignore overlay viewer pass surface))
  :drawn)

(define-test world-sdf-workaround-leaves-its-draw-path-disabled
  (let ((body (make-instance 'gated-sdf-test-overlay))
        (viewer (allocate-instance (find-class 'host:luvcraft-viewer))))
    (let ((host::*companion-sdf-bodies-p* nil))
      (true (null (render:encode-viewer-overlay body viewer nil nil))))
    (let ((host::*companion-sdf-bodies-p* t))
      (is eq :drawn (render:encode-viewer-overlay body viewer nil nil)))))

(define-test companion-foot-probes-agree-between-y-up-and-offset-z-up-hosts
  (let* ((world (luvcraft:make-empty-little-block-world :chunk-height 16))
         (source (game:luvcraft-world-luft-source world))
         (offset (game:luvcraft-world-source-offset source))
         (placement (game:block-placement luvcraft::*stone-block*))
         (builder (luft.terrain:make-scene-builder
                   :horizontal-bits 11
                   :material-vocabulary (game:luvcraft-palette-vocabulary game:*luvcraft-palette*))))
    (luvcraft.world:ensure-world-chunk world 0 0 0)
    ;; Asymmetric coordinates distinguish an accidental Y/Z exchange and a
    ;; missing offset. A neighboring taller support needs a different ray.
    (setf (luvcraft.world:world-block-at world 3 4 7) luvcraft::*stone-block*
          (luvcraft.world:world-block-at world 4 5 7) luvcraft::*stone-block*)
    (luft.terrain:scene-builder-cell builder (+ offset 3) (+ offset 7) 4 :material placement)
    (luft.terrain:scene-builder-cell builder (+ offset 4) (+ offset 7) 5 :material placement)
    (let* ((scene (luft.terrain:make-streaming-scene (luft.terrain:finish-scene-builder builder)))
           (viewer (make-instance 'host:luvcraft-viewer :source scene :luvcraft-world world
                                                      :hotbar (list placement)))
           (old (make-instance 'luvcraft:luvcraft-session :world world)))
      (setf (slot-value scene 'luft.terrain::source) source)
      (dolist (session (list old viewer))
        (is = 5 (luvcraft.agent::companion-ground-height session 3.4d0 7.2d0 5.5d0 3d0))
        (is = 6 (luvcraft.agent::companion-ground-height session 4.4d0 7.2d0 6.5d0 3d0))
        (true (null (luvcraft.agent::companion-ground-height session 3.4d0 7.2d0 4.5d0 3d0)))
        (true (null (luvcraft.agent::companion-ground-height session 3.4d0 8.2d0 5.5d0 3d0)))
        (true (null (luvcraft.agent::companion-ground-height session 300.4d0 7.2d0 5.5d0 3d0)))))))

(defun hollow-walk-test-scene (world &key journal)
  "WORLD's real streaming scene with the Hollow Walk's four chunks resident."
  (multiple-value-bind (source dropped)
      (game:luvcraft-world-luft-source world :journal journal)
    (assert (zerop dropped))
    (let ((scene (game:make-luvcraft-streaming-scene source))
          (keys nil))
      (dolist (x '(960 1024))
        (dolist (y '(1024 1088))
          (let ((key (luft:chunk-key-at x y)))
            (push key keys)
            (setf (gethash key (terrain:streaming-scene-store scene))
                  (terrain:materialize-world-source-chunk
                   source key 1 :edits (terrain:capture-world-source-chunk-edits source key))))))
      (terrain:rebuild-authored-world-resident-values scene keys)
      scene)))

(defun hollow-walk-test-viewer (world resume &key journal record)
  "Real source materialization and game motor, without a canvas or renderer.
The player is format 1's RESUME, or a players-table RECORD."
  (let* ((scene (hollow-walk-test-scene world :journal journal))
         (source (terrain:streaming-scene-source scene)))
    (multiple-value-bind (position yaw pitch)
        (game:luvcraft-resume-luft-pose source (or record resume))
      (let ((viewer (make-instance
                     'host:luvcraft-viewer :source scene :luvcraft-world world
                                           :resume resume :record record
                     :camera (render:make-fly-camera :yaw yaw :pitch pitch)
                     :player (terrain:make-walking-character :position (apply #'v:make-vec3 position))
                     :hotbar (list (game:block-placement luvcraft::*stone-block*)))))
        (assert (null (render:viewer-canvas viewer)))
        (assert (typep (render:viewer-player viewer) 'host::luvcraft-character))
        viewer))))

(define-test falling-through-a-mined-shaft-returns-the-player-to-solid-ground
  (let* ((block-world (luvcraft:make-empty-little-block-world :chunk-height 16))
         (scene (hollow-walk-test-scene block-world))
         (player (terrain:make-walking-character :position (v:make-vec3 1040.5 1040.5 0.01)))
         (viewer (make-instance 'host:luvcraft-viewer :source scene
                                :luvcraft-world block-world :player player))
         (body (terrain:character-body player))
         (solid (terrain:scene-solid scene)))
    ;; A fully mined column has no floor within the world's voxel range.
    (loop for z below 16
          when (= 1 (luft:fiber-store-cell-bit solid 1040 1040 z))
            do (luft:fiber-store-edit-cell solid 1040 1040 z 0))
    (dolist (flying-p '(nil t))
      (render::restore-luft-world-player
       viewer (list :player '(1040.5 1040.5 0.01) :flying-p flying-p))
      (when flying-p (render::set-viewer-control viewer :down t))
      (setf (v:vec3-z (terrain:body-velocity body)) -7.0
            (render::viewer-last-timestamp viewer) 0.0d0)
      (render::advance-viewer-world viewer 1/120)
      (let* ((position (terrain:body-position body))
             (x (floor (v:vec3-x position)))
             (y (floor (v:vec3-y position)))
             (z (v:vec3-z position)))
        (is = 1 (max (abs (- x 1040)) (abs (- y 1040))))
        (true (plusp z))
        (true (terrain:body-standable-cell-p body scene x y (floor z)))
        (is eq player (render:viewer-player viewer))
        (true (not (terrain:character-flying-p player)))
        (true (not (render::viewer-control-active-p viewer :down)))
        (is = 0 (v:vec3-z (terrain:body-velocity body)))))))

(define-test companion-powers-follow-their-kind-and-keep-live-lisp-solo
  (let* ((viewer (make-instance 'host:luvcraft-viewer
                                :source (luft.world:make-mountain-sanctuary-scene)))
         (world (host:viewer-world viewer))
         (gnome (make-instance 'host::inhabitant :kind :gnome)))
    (dolist (row '((:cat "gpt-6-luna" "low" nil nil nil)
                   (:fantus "gpt-6.2-sol" "high" "fast" t nil)
                   (:robot "gpt-6.3-astra" "xhigh" "fast" t t)
                   (:gnome "gpt-6.3-astra" "high" "fast" t t)))
      (destructuring-bind (kind model effort tier proposal-p eval-p) row
        (let* ((options (host::inhabitant-provider-options
                         viewer (make-instance 'host::inhabitant :kind kind)))
               (commands (getf options :commands)))
          (is equal (list model effort tier)
              (mapcar (lambda (key) (getf options key)) '(:model :reasoning-effort :service-tier)))
          (is eq proposal-p (not (null (member 'host::com-propose-cell commands))))
          (is eq proposal-p (not (null (member 'host::com-propose-block-box commands))))
          (is eq eval-p (not (null (member 'host::com-eval commands)))))))
    (let ((luv.application-agent:*current-agent*
            (make-instance 'host::inhabitant-agent :application viewer :inhabitant gnome :model "test")))
      (is eq :live-lisp (host::com-eval ":live-lisp"))
      (setf (host:world-session world) :connected)
      (true (not (member 'host::com-eval
                         (getf (host::inhabitant-provider-options viewer gnome) :commands))))
      (fail (host::com-eval "(+ 1 2)")))))

(define-test companion-box-is-previewed-then-sequenced-as-one-transaction
  (let* ((block-world (luvcraft:make-empty-little-block-world :chunk-height 16))
         (scene (hollow-walk-test-scene block-world))
         (viewer (make-instance 'host:luvcraft-viewer :source scene :luvcraft-world block-world))
         (world (host:viewer-world viewer))
         (fantus (host::make-inhabitant world :fantus (v:make-vec3 1030.5 1030.5 32.0)))
         (luv.application-agent:*current-agent*
           (make-instance 'host::inhabitant-agent :application viewer :inhabitant fantus :model "test"))
         (journal (terrain:streaming-scene-journal scene))
         (first (host::agent-cell world 1032 1030 32))
         (second (host::agent-cell world 1033 1030 32)))
    (push fantus (host::world-agents world))
    (let* ((tool (luv.application-agent:make-command-tool 'host::com-propose-block-box))
           (args (openai::decode-json
                  "{\"material\":\"bricks\",\"from-x\":1032,\"from-y\":1030,\"from-z\":32,\"to-x\":1033,\"to-y\":1030,\"to-z\":32}"))
           (command (luv.application-agent:command-tool-parse tool args))
           (approval (apply (first command) (rest command))))
      (true (zerop (terrain:world-journal-head journal)))
      (is = 2 (length (host::box-approval-changes approval)))
      (is equal "Add 2 bricks?" (host::proposal-title approval))
      (let* ((figure (host::proposal-preview-figure approval))
             (tile (luvcraft:block-atlas-tile-offset :bricks)))
        (is equal '(1033.0 1030.5 32.5 0.0) (first figure))
        (true (< 0.99 (first (fourth figure)) 1.0))
        (is = 5 (fourth (fourth figure)))
        (is equal (make-list 3 :initial-element (+ tile (* 256 tile)))
            (subseq (fifth figure) 0 3)))
      (let* ((pose (host::proposal-orbit-pose approval viewer 0 1))
             (p (render::camera-pose-position pose))
             (q (render::camera-pose-position (host::proposal-orbit-pose approval viewer pi 1))))
        ;; The orbit brackets the center of the inclusive box in world space.
        (true (< (v:vec3-x q) 1033 (v:vec3-x p)))
        (true (< (abs (- (v:vec3-y p) 1030.5)) 0.01))
        (true (> (v:vec3-z p) 32.5))
        (true (minusp (render::camera-pose-pitch pose))))
      (luvcraft.agent:deny-tool-approval approval)
      (true (null (host::inhabitant-approval fantus)))
      (true (zerop (terrain:world-journal-head journal))))
    (let ((proposal (host::com-propose-cell 1032 1030 32 "bricks")))
      (is equal "Add bricks?" (host::proposal-title proposal))
      ;; The review owns its decision even if the conversation selection changed.
      (setf (render:viewer-modal-focus viewer) proposal
            (host::viewer-conversation-agent viewer) nil)
      (luv:handle-canvas-event viewer nil
                               (make-instance 'luv:canvas-key-press-event :key-name :n :timestamp 0))
      (is eq :denied (luvcraft.agent:tool-approval-state proposal))
      (true (null (render:viewer-modal-focus viewer)))
      (true (null (host::inhabitant-approval fantus)))
      (true (zerop (terrain:world-journal-head journal))))
    (let ((approval (host::com-propose-block-box "bricks" 1032 1030 32 1033 1030 32)))
      (terrain:sequence-world-events scene (list (list second nil luvcraft::*stone-block*)))
      (luvcraft.agent:approve-tool-approval approval)
      (is eq :failed (luvcraft.agent:tool-approval-state approval))
      (true (null (terrain:world-cell-value scene first)))
      (is = 1 (terrain:world-journal-head journal)))
    (let ((approval (host::com-propose-block-box "bricks" 1032 1031 32 1033 1031 32)))
      (luvcraft.agent:approve-tool-approval approval)
      (is eq :approved (luvcraft.agent:tool-approval-state approval))
      (is = 3 (terrain:world-journal-head journal))
      (let* ((events (terrain:world-journal-events journal))
             (a (aref events 1))
             (b (aref events 2)))
        (is = (terrain:world-event-transaction a) (terrain:world-event-transaction b))
        (is equal (host::inhabitant-actor fantus) (terrain:world-event-actor a))
        (is eq luvcraft::*bricks-block* (terrain:world-event-after b))))))

(define-test solo-gnome-auto-approval-settles-pending-and-new-builds
  (let* ((block-world (luvcraft:make-empty-little-block-world :chunk-height 16))
         (scene (hollow-walk-test-scene block-world))
         (viewer (make-instance 'host:luvcraft-viewer :source scene :luvcraft-world block-world))
         (world (host:viewer-world viewer))
         (gnome (host::make-inhabitant world :gnome (v:make-vec3 1030.5 1030.5 32.0)))
         (luv.application-agent:*current-agent*
           (make-instance 'host::inhabitant-agent :application viewer :inhabitant gnome :model "test"))
         (knob (luv.knobs:find-knob 'host::gnome-auto-approve-builds))
         (journal (terrain:streaming-scene-journal scene)))
    (push gnome (host::world-agents world))
    (setf (host::viewer-conversation-agent viewer) gnome)
    (let ((pending (host::com-propose-block-box "bricks" 1032 1030 32 1033 1030 32)))
      (is eq :proposed (luvcraft.agent:tool-approval-state pending))
      (mcluv:perform-metabar-control-toggle knob viewer)
      (is eq :approved (luvcraft.agent:tool-approval-state pending))
      (true (null (host::inhabitant-approval gnome))))
    (let ((new (host::com-propose-block-box "bricks" 1032 1031 32 1033 1031 32)))
      (is eq :approved (luvcraft.agent:tool-approval-state new))
      (is eq new (luvcraft.agent::settle-command-result 'host::com-propose-block-box new))
      (true (null (host::inhabitant-approval gnome)))
      (is = 4 (terrain:world-journal-head journal)))
    (true (not (host::gnome-auto-approve-build-p viewer (make-instance 'host::inhabitant :kind :gnome))))
    (setf (host:world-session world) :connected)
    (true (not (host::gnome-auto-approve-build-p viewer gnome)))
    (setf (host:world-session world) nil)
    (mcluv:perform-metabar-control-toggle knob viewer)
    (true (not (host::gnome-auto-approve-build-p viewer gnome)))))

(defun walk-hollow-route (viewer points)
  "Walk POINTS continuously; return simulated seconds, travel and largest frame step."
  (let* ((scene (render:viewer-source viewer))
         (simulation (render:viewer-simulation viewer))
         (player (render:viewer-player viewer))
         (body (terrain:character-body player))
         (frames 0) (travel 0d0) (largest 0d0))
    (dolist (point points)
      (destructuring-bind (x y z) point
        (assert (terrain:body-standable-cell-p body scene (+ x 1024) (+ z 1024) y))
        (let ((route (terrain:start-character-route player scene (+ x 1024) (+ z 1024) y)))
          (loop repeat 2400 while (eq :running (terrain:walking-route-status route)) do
            (let* ((p (terrain:body-position body))
                   (px (v:vec3-x p)) (py (v:vec3-y p)) (pz (v:vec3-z p)))
              (terrain:advance-world-simulation simulation (/ 1d0 60))
              (incf frames)
              (let* ((next (terrain:body-position body))
                     (distance (sqrt (+ (expt (- px (v:vec3-x next)) 2)
                                        (expt (- py (v:vec3-y next)) 2)
                                        (expt (- pz (v:vec3-z next)) 2)))))
                (incf travel distance)
                (setf largest (max largest distance))
                (assert (< distance 0.5))
                (assert (not (terrain:character-flying-p player)))
                (assert (terrain:body-clear-at-p
                         (terrain:scene-solid scene) (v:vec3-x next) (v:vec3-y next)
                         (v:vec3-z next) (terrain:body-height body) (terrain:body-radius body)))
                (when (terrain:body-grounded-p body)
                  (assert (not (terrain:body-clear-at-p
                                (terrain:scene-solid scene) (v:vec3-x next) (v:vec3-y next)
                                (- (v:vec3-z next) 0.01)
                                (terrain:body-height body) (terrain:body-radius body))))))))
          (unless (eq :arrived (terrain:walking-route-status route))
            (error "Hollow Walk stuck before ~S: ~S at ~S (~A)" point
                   (terrain:walking-route-status route) (terrain:body-position body)
                   (terrain:walking-route-detail route))))))
    (values (/ frames 60d0) travel largest)))

(define-test hollow-walk-is-traversable-by-the-real-luvcraft-motor
  (multiple-value-bind (world camera player review) (luvcraft:make-first-journey-world)
    (let* ((description (luvcraft:make-luvcraft-save-description
                         world :camera camera :player player :selected-block luvcraft::*stone-block*))
           (viewer (hollow-walk-test-viewer world (getf (rest description) :resume)))
           (points (getf review :foot-cells)))
      ;; Not only destination reachability: walk every centreline cell in both
      ;; directions, across chunk seams and down into the cave. No pose writes.
      (multiple-value-bind (seconds travel largest)
          (walk-hollow-route viewer (append points (reverse points)))
        (true (> travel 600))
        (true (< largest 0.5))
        (format t "~&Hollow Walk: ~D waypoints, ~,2Fs simulated, ~,2F cells travelled, max frame ~,4F.~%"
                (* 2 (length points)) seconds travel largest))
      ;; Negative controls operate on the same real scene. An occupied foot
      ;; cell or low ceiling must fail, and removing it restores reachability.
      (let* ((scene (render:viewer-source viewer))
             (source (terrain:streaming-scene-source scene))
             (character (render:viewer-player viewer)))
        (dolist (height '(8 9))
          (let ((cell (game:luvcraft-cell-site source -23 height 72)))
            (true (terrain:edit-streaming-scene-cell scene cell (game:block-placement luvcraft::*stone-block*)))
            (is eq :failed (terrain:walking-route-status
                            (terrain:start-character-route character scene 1001 1096 8)))
            (true (terrain:edit-streaming-scene-cell scene cell nil))
            (is eq :running (terrain:walking-route-status
                             (terrain:start-character-route character scene 1001 1096 8)))))))))

(define-test hollow-walk-game-save-keeps-mining-building-and-the-walkers-pose
  (multiple-value-bind (world camera player review) (luvcraft:make-first-journey-world)
    (let* ((initial (luvcraft:make-luvcraft-save-description
                    world :camera camera :player player :selected-block luvcraft::*stone-block*))
           (viewer (hollow-walk-test-viewer world (getf (rest initial) :resume)))
           (scene (render:viewer-source viewer))
           (source (terrain:streaming-scene-source scene))
           (route (getf review :route))
           (return-leg (member '(24 14 104) route :test #'equal))
           (mined (game:luvcraft-cell-site source 29 17 108))
           (built (game:luvcraft-cell-site source 23 14 106)))
      (walk-hollow-route viewer (ldiff route (rest return-leg)))
      (true (terrain:edit-world-cell scene mined nil))
      (true (terrain:edit-world-cell scene built luvcraft::*crystal-block*))
      (setf (render:camera-yaw (render:viewer-camera viewer)) 0.75
            (render:camera-pitch (render:viewer-camera viewer)) -0.12)
      (let* ((saved (render:viewer-world-description viewer))
             (record (first (getf (rest saved) :players))))
        (uiop:with-temporary-file (:pathname pathname :type "sexp")
          (render:write-viewer-world-description viewer saved pathname)
          (multiple-value-bind (restored restored-resume inhabitants journal)
              (luvcraft:read-luvcraft-save pathname)
            (declare (ignore inhabitants))
            (is eq nil restored-resume)
            ;; The walker's pose is the players table's first record's.
            (dolist (key '(:player-position :look :flying))
              (true (member key record))
              (is equalp (getf record key) (getf (first (getf journal :players)) key)))
            (is = 2 (getf (rest saved) :format-version))
            (is equal (getf (rest saved) :recipe) (luvcraft::world-recipe-description restored))
            ;; Mining and building are the journal's first two events, kept
            ;; in its tail after an empty edit set.
            (is = 0 (getf journal :watermark))
            (is equal '(1 2) (mapcar (lambda (event) (getf event :sequence))
                                     (getf journal :journal)))
            (is eq luvcraft::*crystal-block* (getf (second (getf journal :journal)) :after))
            (let* ((again (hollow-walk-test-viewer restored nil
                                                   :record (first (getf journal :players))
                                                   :journal journal))
                   (next-scene (render:viewer-source again)))
              ;; Drop all four derived chunks, including collision, then
              ;; regenerate from the restored source, never the constructor.
              (let* ((next-source (terrain:streaming-scene-source next-scene))
                     (store (terrain:streaming-scene-store next-scene))
                     (keys (loop for key being the hash-keys of store collect key)))
                (is = 4 (length keys))
                (clrhash (terrain:streaming-scene-desired next-scene))
                (terrain:evict-undesired-authored-world-residents next-scene)
                (terrain:rebuild-authored-world-resident-values next-scene nil)
                (is = 0 (hash-table-count store))
                (is = 0 (luft:fiber-store-count (terrain:scene-solid next-scene)))
                (dolist (key keys)
                  (setf (gethash key store)
                        (terrain:materialize-world-source-chunk
                         next-source key 2
                         :edits (terrain:capture-world-source-chunk-edits next-source key))))
                (terrain:rebuild-authored-world-resident-values next-scene keys)
                (is = 4 (hash-table-count store)))
              (is equalp (terrain:body-position (terrain:character-body (render:viewer-player viewer)))
                  (terrain:body-position (terrain:character-body (render:viewer-player again))))
              (is = 0.75 (render:camera-yaw (render:viewer-camera again)))
              (is = -0.12 (render:camera-pitch (render:viewer-camera again)))
              (is = 0 (terrain:scene-cell-bit next-scene 1053 1132 17))
              (is eq (game:block-placement luvcraft::*crystal-block*)
                  (terrain:scene-material-placement-at next-scene built))
              (multiple-value-bind (value present-p)
                  (gethash mined (terrain:world-source-edits (terrain:streaming-scene-source next-scene)))
                (true present-p)
                (is eq nil value))
              ;; Resume is a new body's initial pose, not a teleport during a
              ;; walk. Continue out the opposite doorway and back to spawn.
              (walk-hollow-route again return-leg)
              (let ((next-save (render:viewer-world-description again)))
                (is equalp (getf (rest saved) :edits) (getf (rest next-save) :edits))))))))))

(define-test a-headless-world-with-one-player-advances-edits-and-saves
  (multiple-value-bind (block-world camera walker) (luvcraft:make-first-journey-world)
    (let* ((resume (getf (rest (luvcraft:make-luvcraft-save-description
                                block-world :camera camera :player walker
                                :selected-block luvcraft::*stone-block*))
                         :resume))
           (scene (hollow-walk-test-scene block-world))
           (source (terrain:streaming-scene-source scene))
           (world (host:make-luvcraft-world :block-world block-world :scene scene))
           (player (host:make-luvcraft-player
                    :id "ada" :resume resume
                    :character (terrain:make-walking-character
                                :position (apply #'v:make-vec3
                                                 (game:luvcraft-resume-luft-pose source resume)))))
           (body (terrain:character-body (host:player-character player)))
           (inventory (luvcraft:player-inventory player))
           (film (luvcraft::ensure-film "headless-world"))
           (mined (game:luvcraft-cell-site source 29 17 108))
           (built (game:luvcraft-cell-site source 23 14 106)))
      (host:add-world-player world player)
      (is eq player (host:find-world-player world "ada"))
      ;; The players table admits more than one player and keeps ids unique.
      (let ((guest (host:make-luvcraft-player
                    :id "bea" :character (terrain:make-walking-character
                                          :position (v:make-vec3 980.5d0 1036.5d0 12d0)))))
        (host:add-world-player world guest)
        (is equal '("ada" "bea") (mapcar #'host:player-id (host:world-players world)))
        (fail (host:add-world-player world (host:make-luvcraft-player :id "bea")))
        (host:remove-world-player world guest)
        (true (not (member (host:player-character guest)
                           (terrain:simulation-characters (host:world-simulation world))))))
      ;; Advance: the player walks, the sky turns, and turtles find ground.
      (let ((start (v:vec3-x (terrain:body-position body))))
        (terrain:set-character-movement (host:player-character player) 1d0 0d0)
        (dotimes (i 60) (host:advance-luvcraft-world world 1/60))
        (true (> (- (v:vec3-x (terrain:body-position body)) start) 1.0)))
      (true (< (abs (- 1.0 (host::world-sky-elapsed world))) 0.001))
      (is = 6 (length (host::world-animals world)))
      ;; Edit: mining reports its block; a carried film is spent once.
      (multiple-value-bind (edit status block) (host:player-edit-world-cell world player mined nil)
        (true edit)
        (is eq :edited status)
        (true (typep block 'luvcraft:block-kind)))
      (luvcraft:add-block-to-inventory inventory film 1)
      (setf (luvcraft:player-selected-block player) film)
      (is eq :edited (nth-value 1 (host:player-edit-world-cell world player built (game:block-placement film))))
      (is = 0 (luvcraft:block-inventory-entry-quantity
               (luvcraft:block-inventory-entry-for inventory film)))
      ;; The journal holds the film itself; Luvcraft's overlay is its view.
      (is eq film (gethash built (terrain:world-source-edits source)))
      (is eq film (apply #'luvcraft.world:block-edit-at
                         (luvcraft:little-world-source-edits
                          (luvcraft:block-world-source block-world))
                         (game:site-luvcraft-cell source built)))
      (is eq :empty (nth-value 1 (host:player-edit-world-cell world player mined (game:block-placement film))))
      ;; Save, then raise a second world from it in the same image.
      (uiop:with-temporary-file (:pathname pathname :type "sexp")
        (host:save-luvcraft-world world player pathname :yaw 0.75 :pitch -0.12)
        (multiple-value-bind (restored resume inhabitants journal)
            (luvcraft:read-luvcraft-save pathname)
          (declare (ignore resume))
          ;; Every event fits in the tail after an empty edit set; numbering
          ;; goes on from the head.
          (is = 0 (getf journal :watermark))
          (is = (terrain:world-journal-head (terrain:world-source-journal source))
              (length (getf journal :journal)))
          (let* ((restored-resume (first (getf journal :players)))
                 (again (host:make-luvcraft-world
                         :block-world restored :inhabitants inhabitants
                         :scene (hollow-walk-test-scene restored :journal journal)))
                 (next (host:add-world-player
                        again (host:make-luvcraft-player :id "ada" :record restored-resume)))
                 (next-source (host:world-source again)))
            (true (not (eq player next)))
            (is = (terrain:world-journal-head (terrain:world-source-journal source))
                (terrain:world-journal-head (terrain:world-source-journal next-source)))
            (is equal (luvcraft::block-save-description film)
                (luvcraft::block-save-description
                 (gethash (game:luvcraft-cell-site next-source 23 14 106)
                          (terrain:world-source-edits next-source))))
            (is eq player (host:find-world-player world "ada"))
            (is eq nil (terrain:scene-material-placement-at
                        (host:world-scene again) (game:luvcraft-cell-site next-source 29 17 108)))
            (is eq (game:block-placement film)
                (terrain:scene-material-placement-at
                 (host:world-scene again) (game:luvcraft-cell-site next-source 23 14 106)))
            (is = 0 (luvcraft:block-inventory-entry-quantity
                     (find (luvcraft::block-save-description film)
                           (luvcraft:block-inventory-entries (luvcraft:player-inventory next))
                           :key (lambda (entry)
                                  (luvcraft::block-save-description
                                   (luvcraft:block-inventory-entry-block entry)))
                           :test #'equal)))
            (is = 6 (length (getf (rest (assoc :luft-critters inhabitants)) :animals)))
            (multiple-value-bind (position yaw pitch)
                (game:luvcraft-resume-luft-pose next-source restored-resume)
              (true (< (reduce #'+ (map 'list (lambda (a b) (abs (- a b)))
                                        position
                                        (list (v:vec3-x (terrain:body-position body))
                                              (v:vec3-y (terrain:body-position body))
                                              (v:vec3-z (terrain:body-position body)))))
                       1d-6))
              (true (< (abs (- yaw 0.75)) 1e-6))
              (true (< (abs (- pitch -0.12)) 1e-6))))))
      ;; Undo is per player: Ada's undo takes back her film, not Bea's stone.
      (let ((guest (host:add-world-player
                    world (host:make-luvcraft-player
                           :id "bea" :character (terrain:make-walking-character
                                                 :position (v:make-vec3 980.5d0 1036.5d0 12d0)))))
            (stone (game:block-placement luvcraft::*stone-block*)))
        (is eq :edited (nth-value 1 (host:player-edit-world-cell world guest mined stone)))
        (is eq :edited (nth-value 1 (terrain:undo-world-events scene "ada")))
        (is eq nil (terrain:scene-material-placement-at scene built))
        ;; The overlay follows the journal at the next step, undo included.
        (host:advance-luvcraft-world world 1/60)
        (is eq nil (apply #'luvcraft.world:block-edit-at
                          (luvcraft:little-world-source-edits
                           (luvcraft:block-world-source block-world))
                          (game:site-luvcraft-cell source built)))
        (is eq stone (terrain:scene-material-placement-at scene mined))))))

(define-test creature-surface-shader-preserves-outlined-helpers
  (let* ((fragment (host::creature-shader-specification :fragment t))
         (helpers (luv.shader:shader-specification-helper-functions fragment))
         (msl (luv.msl:msl-document-source (luv.msl:compile-msl fragment))))
    (true (plusp (length helpers)))
    (dolist (helper helpers)
      (true (search (format nil "static ~A ~A("
                            (luv.msl::msl-type-name
                             (luv.shader:shader-helper-function-return-type helper)
                             (luv.shader:shader-object-source-form helper))
                            (luv.msl::msl-identifier
                             (luv.shader:shader-object-name helper)))
                    msl)))
    (true (plusp (length (luv.spir-v:assemble-shader-specification fragment))))))

(define-test disco-fixtures-join-an-older-inventory-after-the-hotbar
  (let* ((bar (mapcar #'luvcraft:block-kind-named host::*starting-hotbar*))
         (inventory (host::restore-inventory
                     (list :inventory (loop for block in bar collect (list block nil))))))
    (is equal bar (luvcraft:block-inventory-quickbar-blocks inventory))
    (dolist (name '(:disco-lamp :disco-ball))
      (let* ((block (luvcraft:block-kind-named name))
             (entry (luvcraft:block-inventory-entry-for inventory block)))
        (true entry)
        (is eq nil (luvcraft:block-inventory-entry-quantity entry))
        (is eq name (terrain:material-kind-body
                     (terrain:material-placement-kind (game:block-placement block))))))))
