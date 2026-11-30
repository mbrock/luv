(defpackage #:luft.render.tests
  (:use #:cl)
  (:import-from #:parachute #:define-test #:true #:fail)
  (:import-from #:luv.arithmetic.lisp.vec3
                #:make-vec3 #:vec3-x #:vec3-y #:vec3-z)
  (:local-nicknames (#:render #:luft.render)
                    (#:terrain #:luft.terrain)
                    (#:world #:luft.world)
                    (#:shaders #:luft.render.shaders)
                    (#:quantities #:luft.quantities)
                    (#:math #:luv.arithmetic)
                    (#:records #:luv.arithmetic.records)
                    (#:arithmetic #:luv.arithmetic.lisp)
                    (#:production #:luv.production)))

(in-package #:luft.render.tests)

(define-test terrain-packed-products-retain-quantities-and-scales
  (true (render::ensure-terrain-quantity-contract))
  (let* ((declaration (math:value-declaration-for 'terrain:compile-terrain-material-descriptors))
         (layout (math:declaration-quantity-layout declaration))
         (projections (math:quantity-layout-projections layout))
         (emission (find 216 projections
                         :key (lambda (projection)
                                (first (math:quantity-projection-positions projection)))))
         (specification (math:quantity-projection-specification emission))
         ;; The eighth word's low byte is what a translucent kind lets through.
         (transmission (car (last projections))))
    (true (= 256 (math:repeated-quantity-layout-stride layout)))
    (true (equal '(216 217 218 219 220 221 222 223)
                 (math:quantity-projection-positions emission)))
    (true (= 4/255 (math:unit-conversion-factor
                   (math:quantity-specification-unit specification) :one)))
    (true (eq 'quantities::surface-emission (math:quantity-specification-name specification)))
    (true (equal '(224 225 226 227 228 229 230 231)
                 (math:quantity-projection-positions transmission)))
    (true (eq 'quantities::surface-transmission
              (math:quantity-specification-name
               (math:quantity-projection-specification transmission)))))
  ;; A raw vec4 cannot bypass the declared heterogeneous output contract.
  (true
   (handler-case
       (progn
         (luv.shader:parse-shader-specification
          'invalid-light-product
          `(:stage :vertex
            :outputs ((result :vec4 :location 0
                       :components ,(terrain::terrain-varying-components :light))))
          '((luv.shader:set-output result (luv.shader:vec4 0.0 0.0 0.0 1.0))))
         nil)
     (luv.shader:shader-language-error (condition)
       (eq :output-quantity-layout-mismatch (luv.shader:shader-language-error-reason condition))))))

(defun scalar-star-light-words (mesh)
  "Uncached specification of the seven-corner sidecar, including its spare lane."
  (let* ((sites (luft:surface-mesh-star-site-words mesh))
         (field (luft:surface-mesh-voxel-light mesh))
         (sky (and field (luft:voxel-light-field-skylight field)))
         (words (make-array (length sites) :element-type '(unsigned-byte 32)
                                           :initial-element #xf000f000)))
    (when field
      (loop for i from 0 below (length sites) by 4
            for x = (aref sites i) for y = (aref sites (+ i 1)) for z = (aref sites (+ i 2))
            when (or sky (render::%light-page-near-p field (luft:surface-mesh-domain mesh) x y z)) do
              (dotimes (word 4) (setf (aref words (+ i word)) 0))
              (dotimes (point 7)
                (let* ((px (+ x (logand point 1)))
                       (py (+ y (ldb (byte 1 1) point)))
                       (pz (+ z (ldb (byte 1 2) point)))
                       (light (logior (luft:voxel-light-at-lattice-point field px py pz)
                                      (ash (if sky (luft:voxel-sky-at-lattice-point sky px py pz) 15) 12))))
                  (setf (aref words (+ i (floor point 2)))
                        (logior (aref words (+ i (floor point 2)))
                                (ash light (* 16 (mod point 2)))))))))
    words))

(define-test star-light-packing-is-bit-identical-to-scalar-sampling
  ;; Cross all three page seams, domain edges, and the open top, with both
  ;; page directories. The large fixture also exercises sparse point caching.
  (dolist (spec '((nil nil) (nil t) (t t)))
    (let* ((sparse-p (first spec))
           (hashed-p (second spec))
           (domain (luft:make-world-domain :horizontal-bits (if sparse-p 8 4)))
           (coordinates (if sparse-p '(0 255) (loop for i from 0 to 16 collect i)))
           (sites (make-array 0 :element-type '(unsigned-byte 32) :adjustable t :fill-pointer 0))
           (cells (make-hash-table :test #'eql))
           (opacity (make-array 1 :element-type '(unsigned-byte 8) :initial-element 15))
           (source (vector (luft:make-voxel-light-source
                            (luft:make-site domain 7 8 8 luft:+cell-extent+ 1) #xf73)))
           (field (luft:solve-voxel-light domain cells opacity source :hashed-p hashed-p))
           (sky (luft:solve-voxel-light domain cells opacity #() :hashed-p hashed-p)))
      (dolist (x coordinates)
        (dolist (y coordinates)
          (dolist (z '(0 1 7 8 9 15 16 17 254 255))
            (dolist (word (list x y z 1)) (vector-push-extend word sites)))))
      (let ((mesh (luft:make-surface-mesh domain
                    (coerce sites '(simple-array (unsigned-byte 32) (*))))))
        (dolist (state '(:absent :rgb :sky :sky-witness))
          (setf (luft:surface-mesh-voxel-light mesh) (unless (eq state :absent) field)
                (luft:voxel-light-field-skylight field) (when (member state '(:sky :sky-witness)) sky)
                (luft::voxel-light-field-baseline sky)
                (lambda (x y z) (if (and (oddp x) (evenp y) (> z 7)) 15 3))
                (luft::voxel-light-field-baseline-column sky)
                (when (eq state :sky-witness)
                  (let ((short (make-array 8 :element-type '(unsigned-byte 8) :initial-element 3))
                        (full (make-array luft:+top-z+ :element-type '(unsigned-byte 8) :initial-element 3)))
                    (lambda (x y) (if (and (oddp x) (evenp y)) short full)))))
          (true (equalp (scalar-star-light-words mesh) (render::star-lattice-light-words mesh))))))))

(define-test light-corner-kernel-matches-scalar-byte-maxima
  (let ((cells (make-array 729 :element-type '(unsigned-byte 32)))
        (expected (make-array 4 :element-type '(unsigned-byte 32)))
        (actual (make-array 4 :element-type '(unsigned-byte 32))))
    (dotimes (i 729)
      (setf (aref cells i) (logand #xffffffff (* (+ i 17) 2654435761))))
    (dotimes (x 8)
      (dotimes (y 8)
        (loop for z from 0 below 8 by 4
              for index = (+ (* 81 x) (* 9 y) z) do
                (render::%join-four-light-corners-scalar cells index expected 0)
                (#+x86-64 render::%join-four-light-corners
                 #-x86-64 render::%join-four-light-corners-scalar cells index actual 0)
                (true (equalp expected actual)))))))

(define-test prepared-light-reuse-observes-implicit-sky-without-page-changes
  (let* ((domain (luft:make-world-domain :horizontal-bits 6))
         (sites (make-array 4 :element-type '(unsigned-byte 32) :initial-contents '(8 8 8 1)))
         (cells (make-hash-table :test #'eql))
         (opacity (make-array 1 :element-type '(unsigned-byte 8) :initial-element 15)))
    (labels ((mesh (level witnessed-p)
               (let* ((mesh (luft:make-surface-mesh domain sites))
                      (field (luft:solve-voxel-light domain cells opacity #() :hashed-p t))
                      (sky (luft:solve-voxel-light domain cells opacity #() :hashed-p t))
                      (column (make-array luft:+top-z+ :element-type '(unsigned-byte 8)
                                                      :initial-element level)))
                 (setf (luft:surface-mesh-appearance-codes mesh)
                       (make-array 8 :element-type '(unsigned-byte 8) :initial-element 1)
                       (luft:surface-mesh-voxel-light mesh) field
                       (luft:voxel-light-field-skylight field) sky
                       (luft::voxel-light-field-baseline sky) (lambda (x y z) (declare (ignore x y z)) level)
                       (luft::voxel-light-field-baseline-column sky)
                       (when witnessed-p (lambda (x y) (declare (ignore x y)) column)))
                 mesh)))
      (let* ((old (mesh 5 t))
             (previous (render::prepare-render-mesh old)))
        (dolist (spec '((5 t) (3 t) (2 nil)))
          (let* ((new (mesh (first spec) (second spec)))
                 (prepared (terrain:prepare-streamed-mesh
                            render::+render-population-preparer+ new previous))
                 (words (render::render-population-light-words
                         (render::prepared-render-mesh-population prepared))))
            (true (equalp (scalar-star-light-words new) words))
            (true (eq (= (first spec) 5)
                      (eq words (render::render-population-light-words
                                 (render::prepared-render-mesh-population previous))))))
            (true (equalp (scalar-star-light-words old)
                          (render::render-population-light-words
                           (render::prepared-render-mesh-population previous)))))))))

(defclass key-owning-focus ()
  ((keys :initform nil :accessor focus-test-keys)))

(defmethod render:viewer-focus-dismiss-key-p ((focus key-owning-focus) viewer event)
  (declare (ignore viewer event)) nil)

(defmethod render:handle-viewer-focus-event ((focus key-owning-focus) viewer canvas event)
  (declare (ignore viewer canvas))
  (push (luv:canvas-key-event-key-name event) (focus-test-keys focus)))

(define-test focused-instruments-can-own-tab-and-escape
  (let ((viewer (allocate-instance (find-class 'render:game-host)))
        (focus (make-instance 'key-owning-focus)))
    (setf (slot-value viewer 'render::modal-focus) focus
          (slot-value viewer 'render::controls) (make-hash-table)
          (slot-value viewer 'render::player) nil)
    (dolist (key '(:tab :escape))
      (luv:handle-canvas-event viewer nil (make-instance 'luv:canvas-key-press-event :key-name key))
      (true (eq focus (render:viewer-modal-focus viewer))))
    (true (equal '(:escape :tab) (focus-test-keys focus)))
    ;; Other focused objects retain the ordinary host dismissal shortcut.
    (setf (render:viewer-modal-focus viewer) :ordinary-focus)
    (luv:handle-canvas-event viewer nil (make-instance 'luv:canvas-key-press-event :key-name :escape))
    (true (null (render:viewer-modal-focus viewer)))))

(define-test player-shaders-compile-for-both-backends
  (dolist (specification (list (shaders:player-sdf-vertex-specification)
                               (shaders:player-sdf-fragment-specification)
                               (shaders::figure-box-vertex-specification)
                               (shaders::figure-box-fragment-specification)))
    (true (luv.msl:compile-msl specification))
    (true (luv.spir-v:compile-shader-specification specification))))

(define-test shadow-lattice-follows-the-eye-through-a-moving-day
  ;; Exercise the actual uniform packer, including ownership of the preceding
  ;; origin. Here the original world-origin lattice slides rapidly at noon.
  (let* ((shadow (make-instance 'render::sun-shadow))
         (render::*light* (make-instance 'render::light :name :test
                                         :shadow-half-extent 96.0 :shadow-depth-radius 160.0
                                         :shadow-base-bias 0.0006 :shadow-filter-radius 1.25))
         (camera (make-instance 'render:fly-camera :position (make-vec3 1024.5d0 1024.5d0 6.62d0))))
    (flet ((footprint (hour)
             (let* ((render::*sky-hour* hour)
                    (view (render::capture-frame-view camera 640 480 #(0.0 0.0)))
                    (lanes (render::camera-uniform-data view view '(0 0 0 0) 0 nil 0 1 nil shadow)))
               (multiple-value-bind (x y) (funcall (render::light-clip-function lanes) 1027.0d0 1025.0d0 6d0)
                 (mapcar (lambda (v) (* v 0.5 render::+shadow-map-size+)) (list x y))))))
      (dolist (hour '(1d0 8d0 12d0 17d0))
        (let ((before (footprint hour)) (after (footprint (+ hour (/ 24d0 72000)))))
          (true (every (lambda (a b) (< (abs (- a b)) 0.01d0)) before after))))
      (let ((before (footprint 12d0)))
        (incf (vec3-x (render:camera-position camera)) 0.01d0)
        (true (every (lambda (a b) (< (abs (- a b)) 0.001d0)) before (footprint 12d0)))))))

(define-test sunrise-block-edges-cross-shadow-rows-at-different-times
  ;; In Luvcraft the pole follows the world's Y axis. A straight block edge
  ;; along Y used to cross a whole column of shadow texel centres at once.
  (let* ((render::*sky-sunset-azimuth* (make-vec3 -1 0 0))
         (light (make-instance 'render::light :name :test :shadow-half-extent 96.0
                                              :shadow-depth-radius 160.0 :shadow-base-bias 0.0006))
         (center (make-vec3 1024.5d0 1024.5d0 11d0)))
    (dolist (hour '(1d0 6.65d0 7.25d0 12d0 17d0))
      (let* ((rows (render::light-shadow-rows (render::update-light-from-sky light hour) center))
             ;; The Y coefficients of the two rows project that edge into the map.
             (slope (/ (second rows) (sixth rows)))
             (phases (loop for row below 8 collect (mod (* row slope) 1d0))))
        ;; A sweep of one eighth of a texel may switch at most two of the
        ;; eight neighbouring rows, including intervals that wrap at 1.
        (dolist (start phases)
          (true (<= (count-if (lambda (phase) (< (mod (- phase start) 1d0) 0.125d0)) phases) 2)))))))

(define-test player-frame-lanes-retain-both-headings
  (let* ((player (render::make-walking-character
                  :position (make-vec3 2.0 3.0 4.0)
                  :heading-x 0.6 :heading-y 0.8))
         (camera (render:make-fly-camera))
         (view (render::capture-frame-view camera 640 480 #(0.0 0.0))))
    (setf (vec3-x (render::body-position (render::character-body player))) 5.0
          (render::character-heading-x player) -1.0
          (render::character-heading-y player) 0.0
          (render::character-gait player) 2.0)
    (let ((lanes (render::character-render-lanes player)))
      (true (= 5 (length lanes)))
      (true (equalp '(5.0 3.0 5.48 2.0) (first lanes)))
      (true (equalp '(2.0 3.0 5.48 0.0) (second lanes)))
      (true (equalp '(-1.0 0.0 0.6 0.8) (third lanes))))
    (dolist (body (list nil player))
      (let ((uniform (render::camera-uniform-data
                      view view '(0.0 0.0 0.0 0.0) 0.0
                      (and body (first (render::character-render-lanes body))))))
        (true (= 136 (length uniform)))
        (true (equalp #(0.0 1.0 0.0 1.0)
                      (subseq uniform 96 100)))))
    (true (= 34 (length shaders::*scene-uniform-members*)))))

(define-test figure-instances-pack-independent-poses-and-kinds
  (let* ((wizard (render:figure-lanes (make-vec3 10.0 20.0 3.0) (make-vec3 9.0 18.0 2.0)
                                     1.5 0.75 1.0 0.0 0.0 1.0))
         (box (render:box-figure (make-vec3 40.0 50.0 6.0) (make-vec3 39.0 48.0 5.0)
                                0.0 -1.0 '(0.2d0 0.3d0 0.4d0) '(0.1 0.2 0.3)))
         (data (render:pack-figure-instances (list wizard box))))
    (true (= 48 (length data)))
    (true (typep data '(simple-array single-float (*))))
    (true (equalp #(10.0 20.0 4.48 1.5 9.0 18.0 3.48 0.75 1.0 0.0 0.0 1.0)
                  (subseq data 0 12)))
    (true (equalp #(40.0 50.0 6.0 0.0 39.0 48.0 5.0 0.0 0.0 -1.0 0.0 -1.0 0.2 0.3 0.4 1.0 0.1 0.2 0.3 0.0 0.0 0.0 0.0 1.0)
                  (subseq data 24)))
    (true (zerop (length (render:pack-figure-instances nil))))))

(define-test input-frames-walk-along-the-look-and-never-pitch
  (dolist (case '((0.0 1.0 0.0 1.0 0.0)
                  (0.0 0.0 1.0 0.0 -1.0)
                  (1.5707963 1.0 0.0 0.0 1.0)
                  (1.5707963 0.0 1.0 1.0 0.0)))
    (destructuring-bind (yaw forward right expected-x expected-y) case
      (let ((character (render::make-walking-character)))
        (terrain:apply-input-frame
         character (terrain:make-input-frame :yaw-delta yaw :pitch-delta 0.7
                                             :forward forward :right right))
        (let ((intent (render:character-controller character)))
          (true (< (abs (- (render::intent-direction-x intent) expected-x)) 0.00001))
          (true (< (abs (- (render::intent-direction-y intent) expected-y)) 0.00001)))))))

(define-test luft-status-is-semantic-only-with-no-pane-adapter
  (dolist (name '("VIEWER-STATUS-BAR"
                  "VIEWER-STATUS-BAR-ATTACHMENT"
                  "%OPEN-VIEWER-STATUS-BAR"
                  "OPEN-VIEWER-STATUS-BAR"))
    (true (null (find-symbol name '#:luft.render))))
  (true (find-method #'mcluv:status-bar-application-name
                     nil (list (find-class 'render:viewer)) nil))
  (true (find-method #'mcluv:status-bar-channels-for
                     nil (list (find-class 'render:game-host)) nil))
  (let ((viewer (allocate-instance (find-class 'render:viewer))))
    (true (= 12 (length (mcluv:status-bar-channels-for viewer))))
    (true (eq :mode (second (mcluv:status-bar-channels-for viewer))))
    (true (equal '(:coordinates :chunks :stream :bevel :view)
                 (last (mcluv:status-bar-channels-for viewer) 5))))
  (let ((position (make-vec3 130.25 63.75 17.0)))
    (true (string= "130.3,63.8,17.0"
                   (render::status-bar-position position)))
    (true (string= "2,0"
                   (render::status-bar-position-chunk position)))))

(define-test viewer-services-have-named-owners-with-no-instrument-protocol
  (let ((state (make-instance 'render::viewer-service-state)))
    (true (null (render:viewer-lobby-client state)))
    (true (null (render::viewer-tracy-capture-controller state)))
    (true (null (render::viewer-agent-service state)))
    (true (typep (render::viewer-service-lock state)
                 'sb-thread:mutex)))
  (dolist (name '("VIEWER-INSTRUMENTS"
                  "ADD-VIEWER-INSTRUMENT"
                  "REMOVE-VIEWER-INSTRUMENT"
                  "VIEWER-INSTRUMENT-PRIORITY"
                  "VIEWER-INSTRUMENT-PRESENT-P"
                  "REFRESH-VIEWER-INSTRUMENT"
                  "ENCODE-VIEWER-INSTRUMENT"
                  "HANDLE-VIEWER-INSTRUMENT-EVENT"
                  "QUIESCE-VIEWER-INSTRUMENT"
                  "RELEASE-VIEWER-INSTRUMENT"))
    (true (not (eq :external
                   (nth-value 1 (find-symbol name '#:luft.render))))))
  (let ((system (asdf:find-system "luft/render")))
    (true (null (find "luft/render/instruments"
                      (asdf:component-children system)
                      :key #'asdf:component-name
                      :test #'string=)))
    (true (null (find "luft/render/workbench-proof"
                      (asdf:component-children system)
                      :key #'asdf:component-name
                      :test #'string=)))))

(define-test terrain-shaders-are-vertex-stages
  (let ((scene (shaders:terrain-vertex-specification))
        (shadow (shaders:terrain-shadow-vertex-specification))
        (rectangles (shaders:terrain-shadow-rectangle-vertex-specification))
        (fragment (shaders:star-fragment-specification))
        (filtered-fragment
          (let ((shaders::*terrain-screen-filter-p* t))
            (shaders:star-fragment-specification))))
    (true (eq :vertex (luv.shader:shader-specification-stage scene)))
    (true (eq :vertex (luv.shader:shader-specification-stage shadow)))
    (true (eq :vertex (luv.shader:shader-specification-stage rectangles)))
    (dolist (specification (list scene shadow rectangles fragment filtered-fragment))
      (true (luv.msl:compile-msl specification))
      (true (luv.spir-v:compile-shader-specification specification)))
    (let ((scene-bindings
            (mapcar #'luv.shader:shader-resource-binding
                    (luv.shader:shader-specification-resources scene)))
          (shadow-bindings
            (mapcar #'luv.shader:shader-resource-binding
                    (luv.shader:shader-specification-resources shadow))))
      (true (member 3 scene-bindings)
            "the scene stage binds active-star appearance")
      (true (member 6 scene-bindings)
            "the scene stage binds the material descriptor table")
      (true (not (member 3 shadow-bindings))
            "the shadow stage remains geometry-only")
      (true (not (member 6 shadow-bindings))
            "the shadow stage does not bind material descriptors"))))

(luv.shader:define-shader-function visibility-test-material-character
    (tone relief world normal distance)
  ;; Like the game's material treatment, this reaches the footprint through
  ;; another typed function, not directly from the fragment's lexical scope.
  (* tone 0.8125 (shaders::material-detail-weight world 12.0)))

(define-test terrain-visibility-shaders-preserve-the-compact-contract
  (let* ((vertex (shaders:terrain-visibility-vertex-specification))
         (fragment (shaders:terrain-visibility-fragment-specification))
         (material (shaders:terrain-visibility-material-vertex-specification)))
    (true (equal '(0 1 2 8 9)
                 (mapcar #'luv.shader:shader-resource-binding
                         (luv.shader:shader-specification-resources vertex))))
    (true (= 2 (length (luv.shader:shader-specification-outputs fragment))))
    (true (= 1 (length (luv.shader:shader-specification-outputs material))))
    (dolist (specification (list vertex fragment material))
      (true (luv.msl:compile-msl specification))
      (true (luv.spir-v:compile-shader-specification specification)))))

(define-test terrain-visibility-material-reparses-same-surface-derivatives
  ;; Build the input before the host bindings. The source, not its already
  ;; expanded graph, must observe both the later host treatment and edge knob.
  (let ((fragment (shaders:star-fragment-specification)))
    (dolist (mode '(:atelier :beveled :rounded))
      (let* ((shaders::*terrain-screen-filter-p* (not (eq mode :atelier)))
             (shaders::*terrain-edge-shaping-p* (eq mode :rounded))
             (shaders::*terrain-material-character-function*
               (unless (eq mode :atelier) 'visibility-test-material-character))
             (specification (shaders:terrain-visibility-material-fragment-specification fragment))
             (msl (luv.msl:msl-document-source (luv.msl:compile-msl specification)))
             (resources (luv.shader:shader-specification-resources specification)))
        (true (luv.spir-v:compile-shader-specification specification))
        (true (equal '(0 1 2 3 4 5 6 7 8 9 10 11)
                     (sort (mapcar #'luv.shader:shader-resource-binding resources) #'<)))
        (true (not (search "dfdx(" msl)))
        (true (not (search "dfdy(" msl)))
        (true (< (search "discard_fragment();" msl) (search "sites[" msl))
              "discard sky pixels before any storage buffer access")
        (true (eq (not (null (search "0.8125f" msl))) (not (eq mode :atelier)))
              "host material treatment is reparsed, including its nested footprint"))))
  (true
   (handler-case
       (progn
         (shaders::terrain-visibility-surface-source
          '(luv.shader:derivative-x unknown-surface) 'dx 'dy 'hx 'hy)
         nil)
     (error () t))
   "new derivative contracts must not silently use neighbouring surfaces"))

(define-test terrain-visibility-footprint-uses-explicit-plane-gradients
  ;; Realize the actual specialized shader expression on the CPU. A huge
  ;; discontinuity in the world input must not invent a different footprint:
  ;; only the supplied same-plane samples determine it. This survives the
  ;; choice to keep a typed call or inline it and does not count source calls.
  (let* ((specification
           (luv.shader:parse-shader-specification
            'same-plane-footprint
            '(:stage :fragment
              :inputs ((world :vec3 :location 0) (dx :vec3 :location 1) (dy :vec3 :location 2))
              :outputs ((result :float :location 0)))
            `((luv.shader:set-output result
                ,(shaders::terrain-visibility-surface-source
                  '(shaders::material-pixel-footprint world) 'dx 'dy 'hx 'hy)))))
         (expression (luv.shader:shader-assignment-value
                      (first (luv.shader:shader-specification-statements specification))))
         (function
           (compile nil
                    `(lambda (world dx dy)
                       ,(arithmetic:lower-lisp-arithmetic-expression
                         expression
                         (mapcar #'cons (luv.shader:shader-specification-inputs specification)
                                 '(world dx dy)))))))
    (dolist (world '(#(0.0 0.0 0.0) #(24000.0 -800.0 192.0)))
      (true (= 4.0 (funcall function world #(3.0 0.0 0.0) #(0.0 4.0 0.0))))
      (true (= 0.125 (funcall function world #(0.0 0.125 0.0) #(0.0 0.0 0.0625))))
      (true (= 0.0 (funcall function world #(0.0 0.0 0.0) #(0.0 0.0 0.0)))))))

(define-test one-cell-is-eight-sites-with-no-cpu-geometry
  (let* ((domain (luft:make-world-domain :horizontal-bits 4))
         (builder (luft:make-chain-builder domain)))
    (luft:chain-builder-add-site
     builder (luft:make-site domain 4 4 4 luft:+cell-extent+ 1))
    (let* ((chain (luft:finish-chain-builder builder))
           (key (luft:chunk-key-at 4 4))
           (mesh
             (handler-bind
                 ((luft:missing-chunk
                    (lambda (condition)
                      (declare (ignore condition))
                      (invoke-restart 'luft:treat-as-air))))
               (luft:mesh-star-chunk
                chain key
                :outside-domain-policy :air)))
           (population (render::make-render-population (list mesh))))
      (true (= 8 (render::render-population-site-count
                  population)))
      (true (= 32 (length (luft:surface-mesh-star-site-words mesh))))
      (true (= 64 (length (luft:surface-mesh-appearance-codes mesh))))
      (loop for site-offset from 3 below 32 by 4
            for appearance-offset from 0 by 8
            for star = (aref (luft:surface-mesh-star-site-words mesh)
                             site-offset)
            do (dotimes (sample 8)
                 (true (= (if (logbitp sample star) 1 0)
                          (aref (luft:surface-mesh-appearance-codes mesh)
                                (+ appearance-offset sample)))))))))

(define-test material-repainting-is-an-appearance-only-product
  (let* ((domain (luft:make-world-domain :horizontal-bits 4))
         (builder (luft:make-chain-builder domain))
         (first (luft:make-site domain 4 4 4 luft:+cell-extent+ 1))
         (second (luft:make-site domain 5 4 4 luft:+cell-extent+ 1))
         (materials (make-hash-table :test #'eql))
         (vocabulary (render::make-scene-material-vocabulary))
         (descriptors
           (render::compile-terrain-material-descriptors vocabulary)))
    (luft:chain-builder-add-site builder first)
    (luft:chain-builder-add-site builder second)
    (let* ((chain (luft:finish-chain-builder builder))
           (mesh
             (handler-bind
                 ((luft:missing-chunk
                    (lambda (condition)
                      (declare (ignore condition))
                      (invoke-restart 'luft:treat-as-air))))
               (luft:mesh-star-chunk chain (luft:chunk-key-at 4 4)
                                     :outside-domain-policy :air)))
           (geometry (copy-seq (luft:surface-mesh-star-site-words mesh)))
           (triangles (luft:surface-mesh-triangle-count mesh)))
      ;; Dense code 1 is earth and code 3 is limestone (air remains code 0).
      (setf (gethash first materials) 0
            (gethash second materials) 2)
      (render::compile-surface-mesh-appearance
       mesh materials descriptors)
      (let ((mixed (copy-seq (luft:surface-mesh-appearance-codes mesh))))
        (setf (gethash first materials) 1)
        (render::compile-surface-mesh-appearance
         mesh materials descriptors)
        (true (not (equalp mixed
                           (luft:surface-mesh-appearance-codes mesh)))
              "material-only repaint replaces the sidecar")
        (true (equalp geometry (luft:surface-mesh-star-site-words mesh))
              "material-only repaint preserves every geometry byte")
        (true (= triangles (luft:surface-mesh-triangle-count mesh))
              "material-only repaint preserves triangle count")
        (true
         (loop for site-offset from 3 below (length geometry) by 4
               for appearance-offset from 0 by 8
               for star = (aref geometry site-offset)
               for codes = (subseq mixed appearance-offset
                                   (+ appearance-offset 8))
               thereis
               (and (find 1 codes) (find 3 codes)
                    (some
                     (lambda (masks)
                       (let ((mask (first masks)))
                         (and (> (logcount mask) 1)
                              (loop for sample below 8
                                    thereis
                                    (and (logbitp sample mask)
                                         (= 1 (aref codes sample))))
                              (loop for sample below 8
                                    thereis
                                    (and (logbitp sample mask)
                                         (= 3 (aref codes sample)))))))
                     (luft:star-atlas-owned-appearance-masks star))))
         "one emitted band or junction reduces both material samples")))))

(defun same-material-cell-table-p (left right)
  (render::material-chunk= left right))

(define-test authored-world-source-is-deterministic-and-seam-independent
  (let* ((domain (luft:make-world-domain :x-bits 8 :y-bits 8))
         (source (make-instance 'render::authored-world-source
                                :domain domain :seed 121))
         (left-key (luft:chunk-key-at 0 0))
         (right-key (luft:chunk-key-at 64 0))
         (left-a (render::materialize-world-source-chunk source left-key 1))
         (left-b (render::materialize-world-source-chunk source left-key 2))
         (right (render::materialize-world-source-chunk source right-key 3)))
    (true (luft:fibers=
           (render::resident-cell-chunk-fibers left-a)
           (render::resident-cell-chunk-fibers left-b))
          "incarnation does not enter deterministic source content")
    (true (same-material-cell-table-p
           (render::resident-cell-chunk-material-cells left-a)
           (render::resident-cell-chunk-material-cells left-b)))
    ;; The authored road crosses this exact chunk seam. Both independently
    ;; generated columns expose its continuous limestone surface.
    (loop for x in '(63 64)
          for resident in (list left-a right)
          for y = (round (render::large-world-road-centre-y x))
          for z = (1- (render::large-world-terrain-height source x y))
          for cell = (luft:make-site domain x y z luft:+cell-extent+ 1)
          do (true (= 1 (luft:fibers-cell-bit
                         (render::resident-cell-chunk-fibers resident)
                         x y z)))
             (true (= 2 (render::material-chunk-at
                         (render::resident-cell-chunk-material-cells resident)
                         cell))
                   "the cross-seam road is authored limestone"))
    (true (<= (abs
               (- (render::large-world-river-centre-x 255)
                  (render::large-world-river-centre-x 256)))
              2.0d0)
          "the authored river has no chunk-coordinate discontinuity")
    (true (render::large-world-citadel-cell-p 1464 640 31)
          "the masonry destination spans its western chunk seam")))

(define-test authored-world-sparse-edits-survive-rematerialization
  (let* ((domain (luft:make-world-domain :x-bits 8 :y-bits 8))
         (source (make-instance 'render::authored-world-source
                                :domain domain :seed 121))
         (key (luft:chunk-key-at 64 0))
         (x 70) (y (round (render::large-world-road-centre-y x)))
         (z (1- (render::large-world-terrain-height source x y)))
         (cell (luft:make-site domain x y z luft:+cell-extent+ 1)))
    (render::record-world-events (render::world-source-journal source)
                                 (list (list cell :unrecorded nil)))
    (let ((resident
            (render::materialize-world-source-chunk
             source key 1
             :edits (render::capture-world-source-chunk-edits
                     source key))))
      (true (zerop (luft:fibers-cell-bit
                    (render::resident-cell-chunk-fibers resident) x y z))
            "an explicit-air edit overrides regenerated road content")
      (true (not (nth-value
                  1 (render::material-chunk-at
                     (render::resident-cell-chunk-material-cells resident)
                     cell)))))))

(define-test authored-world-demand-rejects-stale-incarnations
  (let* ((scene (world:make-authored-world-streaming-scene
                 :horizontal-bits 8 :residency-radius 0))
         (source (render::streaming-scene-source scene))
         (key (luft:chunk-key-at 64 64))
         (request
           (make-instance
            'render::authored-chunk-load-request
            :key '(:test-load) :priority 0 :scene scene :source source
            :chunk-key key :demand-token 7 :incarnation 12 :edits nil))
         (resident
           (render::%make-resident-cell-chunk
            key 12 (luft:make-chunk-fibers (render::scene-domain scene) key)
            (make-hash-table :test #'eql))))
    (setf (production:production-request-ticket request) 3
          (gethash key (render::streaming-scene-load-outstanding scene)) 3
          (gethash key (render::streaming-scene-desired scene)) 8)
    (true (not (render::accept-authored-chunk-load-result
                scene request resident))
          "a result from the old demand token cannot install")
    (setf (gethash key (render::streaming-scene-desired scene)) 7)
    (true (render::accept-authored-chunk-load-result
           scene request resident)
          "the exact token, ticket, key, and incarnation install once")))

(define-test authored-world-settled-residency-does-not-rematerialize-gameplay
  (let* ((scene (world:make-authored-world-streaming-scene
                 :horizontal-bits 8 :residency-radius 0))
         (domain (render::scene-domain scene))
         (key (luft:chunk-key-at 64 64))
         (resident
           (render::%make-resident-cell-chunk
            key 1 (luft:make-chunk-fibers domain key)
            (make-hash-table :test #'eql)))
         (revision (render::scene-content-revision scene)))
    (setf (render::streaming-scene-focus scene) (cons 1 1)
          (gethash key (render::streaming-scene-desired scene)) 1
          (gethash key (render::streaming-scene-store scene)) resident
          (gethash key (render::streaming-scene-loaded scene)) 1)
    (true (not (render::retarget-authored-world scene nil 1 64 64)))
    (true (= revision (render::scene-content-revision scene))
          "a settled frame does not rebuild immutable gameplay values")))

(define-test authored-world-residency-is-bounded-and-absence-is-explicit
  (let* ((scene (world:make-authored-world-streaming-scene
                 :horizontal-bits 8 :residency-radius 1))
         (domain (render::scene-domain scene))
         (materials (make-hash-table :test #'eql))
         (keep (luft:chunk-key-at 64 64))
         (evict (luft:chunk-key-at 192 192)))
    (setf (gethash keep (render::streaming-scene-desired scene)) 1
          (gethash keep (render::streaming-scene-store scene))
          (render::%make-resident-cell-chunk
           keep 1 (luft:make-chunk-fibers domain keep) materials)
          (gethash evict (render::streaming-scene-store scene))
          (render::%make-resident-cell-chunk
           evict 2 (luft:make-chunk-fibers domain evict) materials))
    (true (equal (list evict)
                 (render::evict-undesired-authored-world-residents scene)))
    (true (= 1 (hash-table-count
                (render::streaming-scene-store scene))))
    (true (eq :open-sky
              (render::streaming-scene-cell-state scene 64 64 60)))
    (true (eq :unknown-nonresident
              (render::streaming-scene-cell-state scene 0 0 60)))
    (true (eq :closed-boundary
              (render::streaming-scene-cell-state scene -1 0 60)))))

(define-test authored-world-player-spawns-supported-with-a-traversable-window
  (let* ((scene (world:make-authored-world-streaming-scene))
         (source (render::streaming-scene-source scene))
         (player (render::make-scene-walking-character scene))
         (position (render::body-position (render::character-body player)))
         (x (floor (vec3-x position)))
         (y (floor (vec3-y position)))
         (z (floor (vec3-z position)))
         (key (luft:chunk-key-at x y))
         (resident
           (render::materialize-world-source-chunk source key 1)))
    (true (= 1 (render::streaming-scene-residency-radius scene))
          "ordinary play overlaps visible chunks across player seam crossings")
    (true (= 1 render::+authored-world-gameplay-radius+)
          "collision reads a wider resident guard for seam crossing")
    (true (= (render::large-world-terrain-height source x y) z)
          "the authored spawn derives its foot height from the source")
    (let ((store (luft:make-fiber-store (render::scene-domain scene))))
      (setf (luft:fiber-store-chunk store key)
            (render::resident-cell-chunk-fibers resident)
            (render:scene-solid scene) store))
    (true (render::body-standable-cell-p (render::character-body player) scene x y z)
          "the player starts above rather than inside the road")
    (true (render::body-standable-cell-p
           (render::character-body player) scene (1+ x) y
           (render::large-world-terrain-height source (1+ x) y))
          "the authored road has an immediately traversable neighboring cell")))

(define-test authored-world-player-waits-for-initial-collision-publication
  (let* ((scene (world:make-authored-world-streaming-scene))
         (source (render::streaming-scene-source scene))
         (player (render::make-scene-walking-character scene))
         (simulation (render::make-world-simulation scene))
         (body (render::character-body player))
         (position (render::body-position body))
         (x (vec3-x position))
         (y (vec3-y position))
         (z (vec3-z position))
         (key (luft:chunk-key-at (floor x) (floor y))))
    ;; Demand completion is not collision publication. Even an accepted CPU
    ;; chunk must not start physics before the owner publishes SCENE-SOLID.
    (setf (gethash key (render::streaming-scene-store scene))
          (render::materialize-world-source-chunk source key 1))
    (render::add-simulation-character simulation player)
    (render::set-character-movement player 1.0 0.0)
    (render::request-character-jump player)
    (dotimes (i 10)
      (render::advance-world-simulation simulation 0.1))
    (true (= x (vec3-x position)))
    (true (= y (vec3-y position)))
    (true (= z (vec3-z position)))
    (true (zerop (vec3-z (render::body-velocity body))))
    (true (render::intent-jump-requested-p (render::character-controller player)))
    (true (equalp position (render::body-previous-position body)))
    (true (zerop (render::simulation-clock simulation)))
    (true (zerop (terrain:simulation-phase simulation)))
    (true (equalp position (terrain:simulation-body-position simulation body)))
    (render::rebuild-authored-world-resident-values scene (list key))
    (render::set-character-movement player 0.0 0.0)
    (render::advance-world-simulation simulation 0.1)
    (true (< z (vec3-z position) (+ z 1.0))
          "publication releases the queued jump with only this frame's time")
    (true (not (render::intent-jump-requested-p (render::character-controller player))))
    (setf (luft:fiber-store-chunk (render:scene-solid scene) key)
          (luft:make-chunk-fibers (render::scene-domain scene) key))
    (let ((falling (render::make-scene-walking-character scene)))
      (render::add-simulation-character simulation falling)
      (render::advance-world-simulation simulation 0.1)
      (true (< (vec3-z (render::body-position (render::character-body falling))) z)
            "published empty terrain is air, not a loading barrier"))))

(define-test authored-world-gameplay-collision-crosses-the-render-seam
  (let* ((scene (world:make-authored-world-streaming-scene
                 :horizontal-bits 8))
         (source (render::streaming-scene-source scene))
         (left-key (luft:chunk-key-at 0 0))
         (right-key (luft:chunk-key-at 64 0))
         (left (render::materialize-world-source-chunk source left-key 1))
         (right (render::materialize-world-source-chunk source right-key 2)))
    (setf (gethash left-key (render::streaming-scene-store scene)) left
          (gethash right-key (render::streaming-scene-store scene)) right)
    (render::rebuild-authored-world-resident-values
     scene (list left-key) (list left-key right-key))
    (loop for x in '(63 64)
          for y = (round (render::large-world-road-centre-y x))
          for z = (render::large-world-terrain-height source x y)
          do (true (render::body-standable-cell-p
                    (make-instance 'render::physical-body) scene x y z)
                   "collision stays supported across the one-source render seam"))))

(define-test camera-yaw-follows-intent-smoothly
  (let ((camera (render:make-fly-camera :yaw 0.0)))
    (render::target-camera-yaw camera (/ pi 2))
    (true (zerop (render:camera-yaw camera))
          "requesting a pose does not move the rendered camera immediately")
    (render::advance-camera-response camera 0.1)
    (true (< 0.0 (render:camera-yaw camera) (/ pi 2))
          "a frame advances only partway toward the requested pose")
    (let ((one-step (render:camera-yaw camera)))
      (setf (render:camera-yaw camera) 0.0)
      (render::target-camera-yaw camera (/ pi 2))
      (render::advance-camera-response camera 0.05)
      (render::advance-camera-response camera 0.05)
      (true (< (abs (- one-step (render:camera-yaw camera))) 1.0e-6)
            "the response is independent of frame subdivision"))))

(define-test camera-yaw-target-takes-the-shortest-turn
  (let ((camera (render:make-fly-camera :yaw (- pi 0.1))))
    (render::target-camera-yaw camera (+ (- pi) 0.1))
    (render::advance-camera-response camera 0.05)
    (true (> (render:camera-yaw camera) (- pi 0.1))
          "crossing the angle seam continues through the nearby orientation")
    (setf (render:camera-yaw camera) 0.25)
    (true (= 0.25 (render::camera-target-yaw camera))
          "an explicit pose assignment remains an immediate settled cut")))

(define-test material-edits-share-other-chunks-and-freeze-worker-input
  (let* ((scene (world:make-authored-world-streaming-scene
                 :horizontal-bits 8 :seed 121))
         (source (render::streaming-scene-source scene))
         (keys (list (luft:chunk-key-at 0 0) (luft:chunk-key-at 64 0))))
    (loop for key in keys for incarnation from 1
          do (setf (gethash key (render::streaming-scene-store scene))
                   (render::materialize-world-source-chunk
                    source key incarnation)))
    (render::rebuild-authored-world-resident-values scene keys)
    (let* ((snapshot (render::snapshot-streaming-scene-input scene))
           (before (render::scene-material-cells snapshot))
           (other (gethash (second keys) (render::material-store-chunks before)))
           (domain (render::scene-domain scene))
           (cell (luft:make-site domain 20 20 0 luft:+cell-extent+ 1)))
      (true (nth-value 1 (render::material-cell-at before cell)))
      (multiple-value-bind (edit status key)
          (render::edit-streaming-scene-cell scene cell nil)
        (true edit)
        (true (eq :edited status))
        (true (= key (first keys)))
        (let ((after (render::scene-material-cells scene)))
          (true (not (nth-value 1 (render::material-cell-at after cell))))
          (true (nth-value 1 (render::material-cell-at before cell)))
          (true (eq other (gethash (second keys)
                                   (render::material-store-chunks after))))
          (true (= 1 (render::scene-cell-bit snapshot 20 20 0)))
          (true (zerop (render::scene-cell-bit scene 20 20 0)))))
      (render::edit-streaming-scene-cell
       scene cell render::*terrain-material-placement*)
      (multiple-value-bind (offset present-p)
          (render::material-cell-at (render::scene-material-cells scene) cell)
        (true present-p)
        (true (zerop offset) "offset zero is a real placement, not air")))))

(define-test walking-body-sweeps-ceilings-and-falls-after-floor-removal
  (let* ((domain (luft:make-world-domain :x-bits 8 :y-bits 8))
         (store (luft:make-fiber-store domain))
         (fibers (luft:make-chunk-fibers domain 0))
         (player (render::make-walking-character
                  :position (make-vec3 10.5 10.5 1.0)))
         (body (render::character-body player))
         (simulation (render::make-world-simulation store)))
    (setf (luft:fiber-store-chunk store 0) fibers
          (luft:fibers-cell-bit fibers 10 10 0) 1
          (luft:fibers-cell-bit fibers 10 10 3) 1
          (render::body-height body) 1.8)
    (render::add-simulation-character simulation player)
    (render::request-character-jump player)
    (dotimes (i 30)
      (render::advance-world-simulation simulation 0.016)
      (true (<= (+ (vec3-z (render::body-position body)) 1.8)
                3.0001)))
    (true (render::body-grounded-p body))
    (true (= 1.0 (vec3-z (render::body-position body))))
    (luft:fiber-store-edit-cell store 10 10 0 0)
    (render::advance-world-simulation simulation 0.016)
    (true (not (render::body-grounded-p body)))
    (true (< (vec3-z (render::body-position body)) 1.0))))

(define-test first-person-camera-uses-the-body-and-centre-ray
  (let* ((viewer (allocate-instance (find-class 'render:viewer)))
         (player (render::make-walking-character
                  :position (make-vec3 12.5 19.5 8.0)))
         (camera (render::make-fly-camera :yaw 0.0 :pitch 0.0))
         (canvas (luv:make-sdl-canvas :width 800 :height 600))
         (render::*projection* :perspective))
    (setf (slot-value viewer 'render::player) player
          (slot-value viewer 'render::simulation) (render:make-world-simulation nil)
          (slot-value viewer 'render::camera) camera
          (slot-value viewer 'render::canvas) canvas
          (slot-value viewer 'render::mode)
          (make-instance 'render::first-person-mode)
          (slot-value viewer 'render::pointer-captured-p) nil)
    (render::place-viewer-at-player-eyes viewer)
    (multiple-value-bind (origin direction) (render::viewer-pointer-ray viewer)
      (true (= 12.5 (vec3-x origin)))
      (true (< (abs (- (vec3-z origin) 9.62)) 0.0001))
      (true (= 1.0 (vec3-x direction)))
      (true (zerop (vec3-y direction)))
      (true (zerop (vec3-z direction))))))

(define-test chunk-material-lookups-preserve-light-propagation
  (let* ((domain (luft:make-world-domain :x-bits 8 :y-bits 8))
         (cells (make-hash-table :test #'eql))
         (opacity (make-array 1 :element-type '(unsigned-byte 8)
                               :initial-element 15))
         (cell (luft:make-site domain 64 12 5 luft:+cell-extent+ 1))
         (source (luft:make-site domain 63 12 5 luft:+cell-extent+ 1))
         (sources (vector (luft:make-voxel-light-source
                           source (luft:pack-voxel-light 8 4 2)))))
    (setf (gethash cell cells) 0)
    (let* ((store (render::material-store-from-table cells))
           (a (luft:solve-voxel-light domain cells opacity sources))
           (b (luft:solve-voxel-light
               domain (render::material-cell-reader store) opacity sources)))
      (loop for x from 61 to 66
            do (loop for y from 10 to 14
                     do (loop for z from 3 to 7
                              do (true (= (luft:voxel-light-at a x y z)
                                          (luft:voxel-light-at b x y z)))))))))

(define-test mesh-snapshots-retain-guard-chunk-materials
  (let* ((scene (world:make-authored-world-streaming-scene
                 :horizontal-bits 8 :seed 121))
         (source (render::streaming-scene-source scene))
         (keys (list (luft:chunk-key-at 0 0) (luft:chunk-key-at 64 0))))
    (loop for key in keys for incarnation from 1
          do (setf (gethash key (render::streaming-scene-store scene))
                   (render::materialize-world-source-chunk
                    source key incarnation)))
    (render::rebuild-authored-world-resident-values scene (list (first keys)) keys)
    (let* ((cell (luft:make-site (render::scene-domain scene)
                                64 0 0 luft:+cell-extent+ 1))
           (snapshot (render::snapshot-streaming-scene-input scene)))
      (true (not (nth-value 1 (render::material-cell-at
                              (render::scene-material-cells scene) cell))))
      (true (nth-value 1 (render::material-cell-at
                         (render::scene-material-cells snapshot) cell)))
      (true (= 1 (render::scene-cell-bit snapshot 64 0 0))))))

(defun make-body-collision-fixture ()
  (let* ((domain (luft:make-world-domain :x-bits 8 :y-bits 8))
         (store (luft:make-fiber-store domain)))
    (setf (luft:fiber-store-chunk store 0) (luft:make-chunk-fibers domain 0))
    store))

(defun make-test-walking-body (x y z)
  (render::make-walking-character :position (make-vec3 x y z)))

(define-test viewer-control-does-not-own-the-world-population
  (let* ((store (make-body-collision-fixture))
         (simulation (render:make-world-simulation store))
         (viewer (allocate-instance (find-class 'render:viewer)))
         (a (make-test-walking-body 10.5 10.5 20.0))
         (b (make-test-walking-body 20.5 10.5 20.0)))
    (setf (slot-value viewer 'render::simulation) simulation
          (slot-value viewer 'render::player) nil
          (slot-value viewer 'render::controls) (make-hash-table :test #'eq)
          (slot-value viewer 'render::pending-jump-p) nil
          (slot-value viewer 'render::pending-flight-p) nil
          (slot-value viewer 'render::input-tape) nil
          (slot-value viewer 'render::camera) (render:make-fly-camera :yaw 0.0)
          (slot-value viewer 'render::speed) 7.0
          (slot-value viewer 'render::mode) (make-instance 'render::orbit-mode)
          (slot-value viewer 'render::overlays) nil
          (slot-value viewer 'render::modal-focus) nil
          (slot-value viewer 'render::focus-camera-origin) nil
          (slot-value viewer 'render::last-timestamp) nil)
    (setf (render:viewer-player viewer) a)
    (render::set-viewer-control viewer :forward t)
    (render::advance-viewer-world viewer 0d0)
    (render::advance-viewer-world viewer 0.1d0)
    (true (plusp (vec3-x (render:body-velocity (render:character-body a)))))
    (setf (render:viewer-player viewer) b)
    (true (= 2 (length (render:simulation-bodies simulation))))
    (true (zerop (render::intent-direction-x (render:character-controller a))))
    (render::advance-viewer-world viewer 0.2d0)
    (true (< (vec3-z (render:body-position (render:character-body a))) 20.0))
    (true (< (vec3-z (render:body-position (render:character-body b))) 20.0))
    ;; An unattached viewer still advances all registered bodies. Observing
    ;; a character with a camera must never constitute another physics step.
    (setf (render:viewer-player viewer) nil)
    (render::advance-viewer-world viewer 0.3d0)
    (render::advance-viewer-camera viewer 1/60 nil)
    ;; Three frames of 0.1 s each catch up only six ticks.
    (true (= 18 (terrain:simulation-tick simulation)))
    (true (= 3/20 (render:simulation-clock simulation)))
    (true (= 2 (length (render:simulation-characters simulation))))))

(define-test world-simulation-steps-independent-bodies-once
  (let* ((store (make-body-collision-fixture))
         (simulation (render::make-world-simulation store))
         (a (make-instance 'render::physical-body
                           :position (make-vec3 10.0 10.0 30.0)
                           :velocity (make-vec3 2.0 3.0 4.0) :gravity -12.0))
         (b (make-instance 'render::physical-body
                           :position (make-vec3 20.0 20.0 30.0)
                           :velocity (make-vec3 -3.0 1.0 -2.0) :gravity 6.0))
         (character (render::make-walking-character :body b :controller nil)))
    (render::add-simulation-body simulation a)
    (render::add-simulation-body simulation b)
    (render::add-simulation-character simulation character)
    (render::add-simulation-character simulation character)
    (render::add-simulation-body simulation a)
    (true (= 2 (length (render::simulation-bodies simulation))))
    (dotimes (i 120) (render::advance-world-simulation simulation 1/120))
    (loop for body in (list a b)
          for expected in '((12.0 13.0 28.0) (17.0 21.0 31.0))
          do (let ((p (render::body-position body)))
               (true (< (abs (- (vec3-x p) (first expected))) 1.0e-5))
               (true (< (abs (- (vec3-y p) (second expected))) 1.0e-5))
               (true (< (abs (- (vec3-z p) (third expected))) 1.0e-5))))
    (true (< (abs (+ 8.0 (vec3-z (render::body-velocity a)))) 1.0e-5))
    (true (< (abs (- 4.0 (vec3-z (render::body-velocity b)))) 1.0e-5))
    (true (not (eq (render::body-velocity a) (render::body-velocity b))))
    (render::remove-simulation-character simulation character)
    (true (equal (list a) (render::simulation-bodies simulation)))
    (true (null (render::simulation-characters simulation)))))

(define-test world-simulation-history-and-queued-jump
  (let* ((store (make-body-collision-fixture))
         (simulation (render::make-world-simulation store))
         (character (make-test-walking-body 10.5 10.5 1.0))
         (body (render::character-body character)))
    (loop for x from 9 to 20 do (luft:fiber-store-edit-cell store x 10 0 1))
    (render::add-simulation-character simulation character)
    (render::request-character-jump character)
    (render::advance-world-simulation simulation 0)
    (render::advance-world-simulation simulation 1/480)
    (true (render::intent-jump-requested-p (render::character-controller character)))
    (true (= 1.0 (vec3-z (render::body-position body))))
    (render::set-character-movement character 1.0 0.0)
    (render::advance-world-simulation simulation 1/240)
    (true (not (render::intent-jump-requested-p (render::character-controller character))))
    (true (> (vec3-z (render::body-position body)) 1.0))
    (let ((x (vec3-x (render::body-position body)))
          (z (vec3-z (render::body-position body)))
          (gait (render::character-gait character))
          (heading (render::character-heading-x character)))
      (render::advance-world-simulation simulation 1/10)
      (true (= x (vec3-x (render::body-previous-position body))))
      (true (= z (vec3-z (render::body-previous-position body))))
      (true (= gait (render::character-previous-gait character)))
      (true (= heading (render::character-previous-heading-x character)))
      (true (> (render::character-gait character) gait)))
    ;; Airborne input is buffered until the next supported tick.
    (render::request-character-jump character)
    (render::advance-world-simulation simulation 1/120)
    (true (render::intent-jump-requested-p (render::character-controller character)))))

(define-test world-simulation-fixed-clock-is-frame-partition-independent
  (let* ((store (make-body-collision-fixture))
         (a (render::make-world-simulation store))
         (b (render::make-world-simulation store))
         (ca (make-test-walking-body 10.0 10.0 30.0))
         (cb (make-test-walking-body 10.0 10.0 30.0)))
    (render::add-simulation-character a ca)
    (render::add-simulation-character b cb)
    (render::set-character-movement ca 1.0 1.0)
    (render::set-character-movement cb 1.0 1.0)
    (dotimes (i 120) (render::advance-world-simulation a 1/120))
    (dotimes (i 144) (render::advance-world-simulation b (/ 1d0 144)))
    (true (= 1 (render::simulation-clock a) (render::simulation-clock b)))
    (true (< (abs (render::simulation-phase b)) 1d-9))
    (true (equalp (render::body-position (render::character-body ca))
                  (render::body-position (render::character-body cb))))
    (true (equalp (render::body-velocity (render::character-body ca))
                  (render::body-velocity (render::character-body cb))))
    (true (= (render::character-gait ca) (render::character-gait cb)))))

(define-test a-recorded-input-tape-replays-the-same-walk
  ;; Live play records the frames its player gets on irregular frames; the
  ;; tape alone, one frame per tick, replays that walk from the same start.
  (flet ((ground ()
           (let ((store (make-body-collision-fixture)))
             (loop for x from 4 to 40 do
               (loop for y from 4 to 30 do (luft:fiber-store-edit-cell store x y 0 1)))
             (luft:fiber-store-edit-cell store 16 12 1 1)
             store)))
    (let* ((live (make-test-walking-body 10.5 10.5 1.0))
           (viewer (make-instance 'render:game-host :source (ground) :player live))
           (camera (render:viewer-camera viewer))
           (tape (terrain:make-input-tape)))
      (setf (render:viewer-input-tape viewer) tape
            (render:camera-yaw camera) 0.3)
      (loop for frame below 150
            for time = 0d0 then (+ time (if (evenp frame) 0.0158d0 0.0175d0))
            do (case frame
                 (5 (render::set-viewer-control viewer :forward t))
                 (40 (setf (render::viewer-pending-jump-p viewer) t))
                 (60 (render::set-viewer-control viewer :right t))
                 (90 (render::set-viewer-control viewer :right nil)
                  (setf (render:camera-yaw camera) 1.2))
                 (120 (render::set-viewer-control viewer :forward nil)))
               (render::advance-viewer-world viewer time))
      (true (= (terrain:input-tape-length tape)
               (terrain:simulation-tick (render:viewer-simulation viewer))))
      (true (= 1 (count-if #'terrain:input-frame-jump-p (terrain::input-tape-frames tape)))
            "a press is one edge")
      ;; The tape it saves is the tape it replays.
      (uiop:with-temporary-file (:pathname pathname :type "tape")
        (setf tape (terrain:read-input-tape (terrain:write-input-tape tape pathname))))
      (let* ((body (render:character-body live))
             (replayed (make-test-walking-body 10.5 10.5 1.0))
             (simulation (render:make-world-simulation (ground))))
        (true (> (vec3-x (render:body-position body)) 13.0) "the live player walked")
        (render:add-simulation-character simulation replayed)
        (dotimes (i (terrain:input-tape-length tape))
          (terrain:advance-world-simulation
           simulation 1/120 :before-tick (lambda (tick)
                                           (terrain:apply-input-frame
                                            replayed (terrain:input-tape-frame tape tick)))))
        (true (equalp (render:body-position body)
                      (render:body-position (render:character-body replayed))))
        (true (equalp (render:body-velocity body)
                      (render:body-velocity (render:character-body replayed))))
        (true (= (terrain:character-look-yaw live) (terrain:character-look-yaw replayed)))))))

(define-test simulation-render-position-uses-tick-not-frame-endpoints
  (let* ((simulation (terrain:make-world-simulation (make-body-collision-fixture)))
         (body (make-instance 'terrain:physical-body :position (make-vec3 10d0 10d0 30d0)
                              :velocity (make-vec3 12d0 0d0 0d0) :gravity 0d0)))
    (terrain:add-simulation-body simulation body)
    (true (= 10d0 (vec3-x (terrain:simulation-body-position simulation body))))
    ;; Two and a half ticks round to three, leaving half a tick owed. The
    ;; pose is half a tick behind elapsed time, between the last two ticks:
    ;; 10.2 and 10.3, not the frame's initial 10.0 and final 10.3.
    (terrain:advance-world-simulation simulation 5/240)
    (true (= 3 (terrain:simulation-tick simulation)))
    (true (= -1/2 (terrain:simulation-phase simulation)))
    (true (< (abs (- 10.3d0 (vec3-x (terrain:body-position body)))) 1d-10))
    (true (= 10d0 (vec3-x (terrain:body-previous-position body))))
    (true (< (abs (- 10.2d0 (vec3-x (terrain:simulation-body-position simulation body)))) 1d-10))
    ;; Registration is idempotent; observing an existing body cannot cut it.
    (terrain:add-simulation-body simulation body)
    (true (< (abs (- 10.2d0 (vec3-x (terrain:simulation-body-position simulation body)))) 1d-10))
    ;; A zero-tick frame updates frame history but must retain both tick poses.
    (terrain:advance-world-simulation simulation 1/480)
    (true (= 1/40 (terrain:simulation-clock simulation)))
    (true (equalp (terrain:body-position body) (terrain:body-previous-position body)))
    (true (< (abs (- 10.225d0 (vec3-x (terrain:simulation-body-position simulation body)))) 1d-10))
    (terrain:advance-world-simulation simulation 0)
    (true (< (abs (- 10.225d0 (vec3-x (terrain:simulation-body-position simulation body)))) 1d-10))
    (terrain:advance-world-simulation simulation 1/480)
    (true (= 1/40 (terrain:simulation-clock simulation)))
    (true (< (abs (- 10.25d0 (vec3-x (terrain:simulation-body-position simulation body)))) 1d-10))
    ;; Half a tick more reaches the next rounding boundary.
    (terrain:advance-world-simulation simulation 1/240)
    (true (= 1/30 (terrain:simulation-clock simulation)))
    (true (< (abs (- 10.3d0 (vec3-x (terrain:simulation-body-position simulation body)))) 1d-10))
    ;; The public result is not a borrowed mutable physical or history vector.
    (setf (vec3-x (terrain:simulation-body-position simulation body)) -50d0)
    (true (< (abs (- 10.4d0 (vec3-x (terrain:body-position body)))) 1d-10))
    (true (< (abs (- 10.3d0 (vec3-x (terrain:simulation-body-position simulation body)))) 1d-10))))

(define-test simulation-clock-rounds-to-the-nearest-tick-and-bounds-catch-up
  ;; Moppe's simulation_clock cases: common cadences, jitter, and delays.
  (let ((simulation (terrain:make-world-simulation (make-body-collision-fixture))))
    (flet ((ticks (seconds)
             (let ((before (terrain:simulation-tick simulation)))
               (terrain:advance-world-simulation simulation seconds)
               (- (terrain:simulation-tick simulation) before))))
      (true (= 1 (ticks 1/120)))
      (true (= 2 (ticks 1/60)))
      (true (= 3 (ticks 1/40)))
      (true (zerop (terrain:simulation-phase simulation)))
      ;; A slightly early 120 Hz frame still ticks, and the late one after
      ;; it does not tick twice: rounding, not flooring.
      (true (= 1 (ticks 0.0076d0)))
      (true (= 1 (ticks (- 1/60 0.0076d0))))
      (true (< (abs (terrain:simulation-phase simulation)) 1d-9))
      (dotimes (i 50)
        (true (= 1 (ticks (if (evenp i) 0.0080d0 0.0087d0))))
        (true (<= (abs (terrain:simulation-phase simulation)) 1/2)))
      ;; Half a second of stall catches up six ticks and forgets the rest.
      (let ((tick (terrain:simulation-tick simulation)))
        (true (= 6 (ticks 1/2)))
        (true (= (+ tick 6) (terrain:simulation-tick simulation))))
      (true (<= (abs (terrain:simulation-phase simulation)) 1/2))
      (true (= 0 (ticks 0))))))

(define-test simulation-render-position-cuts-edits-pauses-and-live-slot-updates
  (let* ((simulation (terrain:make-world-simulation (make-body-collision-fixture)))
         (body (make-instance 'terrain:physical-body :position (make-vec3 10d0 10d0 30d0)
                              :velocity (make-vec3 12d0 0d0 0d0) :gravity 0d0)))
    (terrain:add-simulation-body simulation body)
    (terrain:advance-world-simulation simulation 5/240)
    ;; Both supported ways of moving an inspectable body are cuts, including
    ;; a restore/teleport followed by rendering without any simulation tick.
    (setf (terrain:body-position body) (make-vec3 20d0 10d0 30d0))
    (true (= 20d0 (vec3-x (terrain:simulation-body-position simulation body))))
    (setf (vec3-x (terrain:body-position body)) 21d0)
    (terrain:advance-world-simulation simulation 0)
    (true (= 21d0 (vec3-x (terrain:simulation-body-position simulation body))))
    (terrain:advance-world-simulation simulation 1/60)
    (let ((clock (terrain:simulation-clock simulation))
          (history-x (vec3-x (terrain:body-previous-position body))))
      (terrain:reset-simulation-interpolation simulation)
      (true (= clock (terrain:simulation-clock simulation)))
      (true (= history-x (vec3-x (terrain:body-previous-position body))))
      (true (zerop (terrain:simulation-phase simulation)))
      (true (equalp (terrain:body-position body) (terrain:simulation-body-position simulation body)))
      (terrain:advance-world-simulation simulation 1/480)
      (true (equalp (terrain:body-position body) (terrain:simulation-body-position simulation body))))
    ;; Exercise the same migration hook used by existing live instances when
    ;; the two new slots appear; no class redefinition leaks out of the test.
    (slot-makunbound body 'terrain::previous-tick-position)
    (slot-makunbound body 'terrain::tick-position)
    (update-instance-for-redefined-class
     body '(terrain::previous-tick-position terrain::tick-position) nil nil)
    (true (equalp (terrain:body-position body) (terrain:simulation-body-position simulation body)))
    (terrain:advance-world-simulation simulation 1/60)
    (true (< (vec3-x (terrain:simulation-body-position simulation body))
             (vec3-x (terrain:body-position body))))))

(define-test first-person-interpolation-preserves-physical-pose-and-direct-look
  (let* ((body (make-instance 'terrain:physical-body :position (make-vec3 10d0 10d0 30d0)
                              :velocity (make-vec3 12d0 0d0 0d0) :gravity 0d0))
         (player (terrain:make-walking-character :body body :controller nil))
         (viewer (make-instance 'render:game-host :source (make-body-collision-fixture) :player player))
         (camera (render:viewer-camera viewer))
         (simulation (render:viewer-simulation viewer)))
    (setf (render:camera-yaw camera) 0.7d0
          (render:camera-pitch camera) 0.2d0)
    (terrain:advance-world-simulation simulation 5/240)
    (render::place-viewer-at-player-eyes viewer)
    (true (< (abs (- 10.2d0 (vec3-x (render:camera-position camera)))) 1d-10))
    (true (< (abs (- 10.3d0 (vec3-x (terrain:body-position body)))) 1d-10))
    (true (= 10d0 (vec3-x (terrain:body-previous-position body))))
    (true (= 0.7d0 (render:camera-yaw camera)))
    (true (= 0.2d0 (render:camera-pitch camera)))
    (setf (render:viewer-pointer-captured-p viewer) t)
    (luv:handle-canvas-event
     viewer nil (make-instance 'luv:canvas-pointer-motion-event :timestamp 0 :x 0 :y 0
                              :delta-x 10 :delta-y 5))
    (let ((yaw (render:camera-yaw camera)) (pitch (render:camera-pitch camera)))
      (true (< yaw 0.7d0))
      (true (< pitch 0.2d0))
      (terrain:advance-world-simulation simulation 1/480)
      (render::advance-viewer-camera viewer 1/480 nil)
      (true (< (abs (- 10.225d0 (vec3-x (render:camera-position camera)))) 1d-10))
      (true (= yaw (render:camera-yaw camera)))
      (true (= pitch (render:camera-pitch camera))))))

(define-test character-controller-replacement-and-idle-physics
  (let* ((store (make-body-collision-fixture))
         (simulation (render::make-world-simulation store))
         (character (make-test-walking-body 10.5 10.5 1.0))
         (body (render::character-body character)))
    (loop for x from 10 to 12 do (luft:fiber-store-edit-cell store x 10 0 1))
    (render::add-simulation-character simulation character)
    (let ((route (render::start-character-route character store 12 10 1)))
      (true (typep route 'render::movement-controller))
      (render::set-character-movement character 0.0 1.0)
      (true (eq :cancelled (render::walking-route-status route)))
      (true (typep (render::character-controller character) 'render::movement-intent)))
    (let ((route (render::start-character-route character store 12 10 1)))
      (render::request-character-jump character)
      (true (eq :cancelled (render::walking-route-status route))))
    ;; Exercise every inactive controller state without any viewer action.
    (dolist (state '(nil :cancelled :arrived :failed))
      (setf (render::body-position body) (make-vec3 10.5 10.5 1.0)
            (render::body-velocity body) (make-vec3 0.0 0.0 0.0)
            (render::character-controller character)
            (when state (make-instance 'render::walking-route :status state)))
      (luft:fiber-store-edit-cell store 10 10 0 1)
      (render::advance-world-simulation simulation 1/120)
      (true (render::body-grounded-p body))
      (luft:fiber-store-edit-cell store 10 10 0 0)
      (render::advance-world-simulation simulation 1/120)
      (true (< (vec3-z (render::body-position body)) 1.0))
      (true (not (render::body-grounded-p body))))))

(define-test walking-route-clearance-belongs-to-each-body
  (let* ((store (make-body-collision-fixture))
         (short (make-test-walking-body 10.5 10.5 1.0))
         (tall (render::make-walking-character
                :body (make-instance 'render::physical-body :height 2.9
                                     :position (make-vec3 10.5 10.5 1.0))))
         (wide (render::make-walking-character
                :body (make-instance 'render::physical-body :radius 0.6
                                     :position (make-vec3 10.5 10.5 1.0)))))
    (loop for x from 10 to 12 do
      (luft:fiber-store-edit-cell store x 10 0 1)
      (luft:fiber-store-edit-cell store x 10 3 1))
    (true (eq :running (render::walking-route-status
                       (render::start-character-route short store 12 10 1))))
    (true (eq :failed (render::walking-route-status
                      (render::start-character-route tall store 12 10 1))))
    (luft:fiber-store-edit-cell store 12 11 1 1)
    (true (eq :running (render::walking-route-status
                       (render::start-character-route short store 12 10 1))))
    (true (eq :failed (render::walking-route-status
                      (render::start-character-route wide store 12 10 1))))))

(define-test walking-route-drives-world-direction-without-a-camera
  (let* ((store (make-body-collision-fixture))
         (player (make-test-walking-body 10.5 10.5 1.0))
         (body (render::character-body player))
         (simulation (render::make-world-simulation store)))
    (loop for y from 10 to 13 do
      (luft:fiber-store-edit-cell store 10 y 0 1))
    (render::add-simulation-character simulation player)
    (render::start-character-route player store 10 12 1)
    (render::advance-world-simulation simulation 0.1)
    (let ((position (render::body-position body))
          (previous (render::body-previous-position body)))
      (true (= 10.5 (vec3-x position)))
      (true (< 10.5 (vec3-y position) 11.2))
      (true (= 10.5 (vec3-y previous)))
      (true (= 1.0 (vec3-z position))))
    (dotimes (i 180) (render::advance-world-simulation simulation 1/60))
    (true (eq :arrived (render::walking-route-status
                       (render::character-controller player))))
    (true (< (abs (- (vec3-y (render::body-position body)) 12.5)) 0.1))
    (true (zerop (vec3-y (render::body-velocity body))))))

(define-test walking-body-stops-at-wall-and-slides-without-climbing
  (let* ((store (make-body-collision-fixture))
         (player (make-test-walking-body 10.5 10.5 1.0))
         (body (render::character-body player))
         (position (render::body-position body))
         (simulation (render::make-world-simulation store)))
    (loop for y from 8 to 16 do
      (loop for z from 1 to 5 do (luft:fiber-store-edit-cell store 12 y z 1)))
    (setf (render::body-gravity body) 0.0
          (render::body-velocity body) (make-vec3 200.0 0.0 0.0))
    (render::add-simulation-body simulation body)
    (dotimes (i 2) (render::advance-world-simulation simulation 1/20))
    (true (< (abs (- (vec3-x position) 11.7)) 0.0001)
          "a long sweep stops a body radius before the wall")
    (true (= 1.0 (vec3-z position)) "horizontal movement never changes height")
    (true (zerop (vec3-x (render::body-velocity body))))
    (setf (vec3-y (render::body-velocity body)) 20.0)
    (dotimes (i 2) (render::advance-world-simulation simulation 1/20))
    (true (< (abs (- 12.5 (vec3-y position))) 0.0001)
          "the touching body slides along the wall")
    (true (= 20.0 (vec3-y (render::body-velocity body))))
    (true (render::body-clear-at-p store 11.7 12.5 1.0 1.8))
    (true (not (render::body-clear-at-p store 11.9 12.5 1.0 1.8))
          "an empty centre column does not imply an empty body")))

(define-test character-placement-respects-body-edge
  (let* ((store (make-body-collision-fixture))
         (character (make-test-walking-body 10.8 12.5 1.0))
         (cell (luft:make-site (luft:fiber-store-domain store)
                               11 12 1 luft:+cell-extent+ 1)))
    (true (render::body-overlaps-cell-p (render:character-body character) cell)
          "placement rejects blocks overlapping only the body's edge")))

(define-test block-placement-protects-uncontrolled-bodies
  (let* ((scene (world:make-authored-world-streaming-scene))
         (simulation (render:make-world-simulation scene))
         (viewer (allocate-instance (find-class 'render:viewer)))
         (body (make-instance 'render:physical-body
                             :position (make-vec3 10.8 12.5 20.0)))
         (cell (luft:make-site (render::scene-domain scene)
                               11 12 20 luft:+cell-extent+ 1)))
    (setf (slot-value viewer 'render::simulation) simulation
          (slot-value viewer 'render::player) nil
          ;; Rejection happens before production is asked to schedule work.
          (slot-value viewer 'render::production-system) :unused)
    (render:add-simulation-body simulation body)
    (multiple-value-bind (edit status) (render::apply-viewer-world-edit viewer cell t)
      (true (null edit))
      (true (eq :occupied status)))))

(define-test free-body-collision-preserves-tangential-velocity
  (let* ((store (make-body-collision-fixture))
         (simulation (render::make-world-simulation store))
         (body (make-instance 'render::physical-body
                             :position (make-vec3 10.5 10.5 1.0)
                             :velocity (make-vec3 1.0 0.0 200.0) :gravity 0.0)))
    (loop for x from 9 to 13 do (luft:fiber-store-edit-cell store x 10 4 1))
    (render::add-simulation-body simulation body)
    (dotimes (i 2) (render::advance-world-simulation simulation 1/20))
    (true (< (abs (- (vec3-z (render::body-position body)) 2.2)) 1.0e-5))
    (true (zerop (vec3-z (render::body-velocity body))))
    (true (= 1.0 (vec3-x (render::body-velocity body))))
    (true (not (render::body-grounded-p body)))
    (true (< (abs (- (vec3-x (render::body-position body)) 10.6)) 1.0e-5))))

(define-test body-boundary-policy-keeps-missing-chunks-air
  (let ((store (make-body-collision-fixture)))
    (true (render::body-clear-at-p store 100.5 100.5 20.0))
    (true (not (render::body-clear-at-p store -0.1 10.5 20.0)))
    (multiple-value-bind (distance blocked)
        (render::sweep-body-axis store (make-vec3 0.5 10.5 20.0)
                                 1.8 0.3 :x -2.0)
      (true blocked)
      (true (< (abs (+ distance 0.2)) 1.0e-5)))))

(define-test horizontal-world-walls-extend-beyond-voxel-heights
  (let ((store (make-body-collision-fixture)))
    (dolist (z (list -10.0 (+ luft:+top-z+ 10.0)))
      (true (render::body-clear-at-p store 0.5 10.5 z))
      (true (not (render::body-clear-at-p store 0.1 10.5 z)))
      (dolist (axis '(:x :y))
        (dolist (direction '(-1 1))
          (let* ((edge (if (minusp direction) 0.5 255.5))
                 (position (if (eq axis :x)
                               (make-vec3 edge 10.5 z)
                               (make-vec3 10.5 edge z))))
            (multiple-value-bind (travel blocked-p)
                (render::sweep-body-axis store position 1.8 0.3 axis direction)
              (true blocked-p)
              (true (< (abs (- travel (* direction 0.2))) 1.0e-5)))))))))

(define-test walking-body-sweeps-both-directions-on-every-axis
  (dolist (axis '(:x :y :z))
    (dolist (sign '(-1 1))
      (let* ((store (make-body-collision-fixture))
             (position (make-vec3 10.5 10.5 10.0))
             (x (if (eq axis :x) (if (plusp sign) 12 8) 10))
             (y (if (eq axis :y) (if (plusp sign) 12 8) 10))
             (z (if (eq axis :z) (if (plusp sign) 13 8) 10))
             (expected (if (eq axis :z) (if (plusp sign) 1.2 -1.0)
                           (* sign 1.2))))
        (luft:fiber-store-edit-cell store x y z 1)
        (multiple-value-bind (travel blocked-p)
            (render::sweep-body-axis store position 1.8 0.3 axis (* sign 20.0))
          (true blocked-p)
          (true (< (abs (- travel expected)) 0.0001)))))))

(define-test walking-off-a-ledge-falls-instead-of-snapping-down
  (let* ((store (make-body-collision-fixture))
         (player (make-test-walking-body 10.5 10.5 4.0))
         (body (render::character-body player))
         (position (render::body-position body))
         (simulation (render::make-world-simulation store)))
    (luft:fiber-store-edit-cell store 10 10 3 1)
    (luft:fiber-store-edit-cell store 11 10 0 1)
    (render::add-simulation-body simulation body)
    (setf (vec3-x (render::body-velocity body)) 6.0)
    (dotimes (i 2) (render::advance-world-simulation simulation 1/20))
    (true (= 4.0 (vec3-z position)) "the trailing edge still has support")
    (setf (vec3-x (render::body-velocity body)) 4.0)
    (dotimes (i 2) (render::advance-world-simulation simulation 1/20))
    (setf (vec3-x (render::body-velocity body)) 0.0)
    (true (< 3.8 (vec3-z position) 4.0) "gravity begins a continuous fall")
    (true (not (render::body-grounded-p body)))
    (dotimes (i 60) (render::advance-world-simulation simulation 1/120))
    (true (= 1.0 (vec3-z position)))
    (true (render::body-grounded-p body))))

(define-test walking-up-a-block-requires-a-physical-jump
  (let* ((store (make-body-collision-fixture))
         (player (make-test-walking-body 10.5 10.5 1.0))
         (body (render::character-body player))
         (position (render::body-position body))
         (simulation (render::make-world-simulation store)))
    (loop for x from 8 to 20 do
      (luft:fiber-store-edit-cell store x 10 0 1)
      (when (>= x 11) (luft:fiber-store-edit-cell store x 10 1 1)))
    (render::add-simulation-character simulation player)
    (render::set-character-movement player 1.0 0.0)
    (dotimes (i 30) (render::advance-world-simulation simulation 1/60))
    (true (< (abs (- (vec3-x position) 10.7)) 0.0001))
    (true (= 1.0 (vec3-z position)))
    (render::request-character-jump player)
    (dotimes (i 50)
      (render::advance-world-simulation simulation 1/60)
      (true (render::body-clear-at-p
             store (vec3-x position) (vec3-y position) (vec3-z position) 1.8)))
    (true (> (vec3-x position) 11.3))
    (true (= 2.0 (vec3-z position)))
    (true (render::body-grounded-p body))))

(define-test walking-ballistics-check-storage-without-wrapping-values
  (math:define-unit 'walking-millisecond
    :reference :second :magnitude 1/1000 :quantity-kind :duration)
  (let* ((position (make-vec3 10.5 10.5 30.0))
         (body (make-instance 'render::physical-body :position position))
         (velocity render::*body-vertical-velocity-declaration*)
         (vector-velocity (records:record-slot-declaration
                           'render::physical-body 'terrain::velocity))
         (gravity (records:record-slot-declaration
                   'render::physical-body 'terrain::gravity))
         (duration render::*walking-duration-declaration*)
         (realization render::*walking-displacement-realization*)
         (result (math:declaration-quantity-specification
                  (arithmetic:lisp-arithmetic-realization-result-declaration
                   realization))))
    (true (eq position (render::body-position body)))
    (true (not (eq position (render::body-previous-position body))))
    (true (equalp position (render::body-previous-position body)))
    (true (= 1 (math:quantity-specification-tensor-order
                (math:declaration-quantity-specification vector-velocity))))
    (fail
     (arithmetic:bind-lisp-arithmetic-realization
      realization (list vector-velocity gravity duration))
     'math:declaration-compatibility-error)
    (true (eq :difference (math:quantity-specification-character result)))
    (true (eq 'quantities:world-z-position
              (math:quantity-specification-name result)))
    (true (null (records:record-slot-declaration
                 'render::physical-body 'terrain::grounded-p)))
    (true (compiled-function-p render::*walking-displacement-function*))
    ;; Signed motion and both float representations retain the old equation.
    (dolist (v '(0.0 9.0 -7.0 9d0))
      (dolist (dt '(0.0 0.125 0.5 1d0))
        (true (= (+ (* v dt) (* 0.5 -24.0 dt dt))
                 (funcall render::*walking-displacement-function*
                          v -24.0 dt)))))
    (fail
     (arithmetic:bind-lisp-arithmetic-realization
      realization (list gravity velocity duration))
     'math:declaration-compatibility-error)
    (flet ((declaration (&rest options)
             (math:make-represented-value-declaration
              :representation-type 'real
              :quantity-specification
              (math:make-declared-quantity-specification options))))
      ;; Milliseconds require an explicit conversion, not a relabelled number.
      (fail
       (arithmetic:bind-lisp-arithmetic-realization
        realization
        (list velocity gravity
              (declaration :quantity 'quantities:elapsed-time
                           :unit 'walking-millisecond)))
       'math:declaration-compatibility-error)
      ;; The sweep consumes displacement, not an absolute foot height.
      (fail
       (arithmetic:bind-lisp-arithmetic-realization
        realization (list velocity gravity duration)
        :actual-result-declaration
        (declaration :quantity 'quantities:world-z-position
                     :unit 'quantities:cell :character :point))
       'math:declaration-compatibility-error))))

(define-test walking-gravity-agrees-across-render-frame-rates
  (let* ((store (make-body-collision-fixture))
         (heights
           (loop for rate in '(30 60 144) collect
             (let* ((player (make-test-walking-body 10.5 10.5 30.0))
                    (position (render::body-position (render::character-body player)))
                    (simulation (render::make-world-simulation store)))
               (render::add-simulation-character simulation player)
               (dotimes (i rate)
                 (render::advance-world-simulation simulation (/ 1.0 rate)))
               (vec3-z position)))))
    (dolist (height heights)
      (true (< (abs (- height 18.0)) 0.001) "one second falls half g times t squared"))))

(define-test follow-camera-starts-inside-the-body-and-reserves-clearance
  (let* ((store (make-body-collision-fixture))
         (viewer (allocate-instance (find-class 'render:viewer)))
         (player (make-test-walking-body 10.5 10.5 1.0))
         (camera (render::make-fly-camera)))
    (loop for y from 8 to 13 do
      (loop for z from 0 to 6 do (luft:fiber-store-edit-cell store 11 y z 1)))
    (setf (slot-value viewer 'render::player) player
          (slot-value viewer 'render::camera) camera
          (slot-value viewer 'render::simulation) (render:make-world-simulation store)
          (render::character-heading-x player) 1.0
          (render::character-heading-y player) 0.0
          (render::camera-position camera) (make-vec3 14.0 10.5 2.45))
    (render::constrain-viewer-follow-camera viewer)
    (true (< (vec3-x (render::camera-position camera)) 10.85)
          "look-ahead beyond the wall cannot put the camera through it")
    (true (> (vec3-x (render::camera-position camera)) 10.5))))

(define-test star-culling-sphere-encloses-the-complete-atlas
  ;; Culling assumes every possible emitted vertex lies within radius two
  ;; cells of its site, including concave and singular star templates.
  (let ((largest-square 0))
    (dotimes (star 256)
      (dolist (triangle (luft:star-atlas-owned-triangles star))
        (dolist (point triangle)
          (setf largest-square
                (max largest-square (reduce #'+ point :key (lambda (x) (* x x))))))))
    (true (< largest-square (* 4 luft:+mesh-cell-size+ luft:+mesh-cell-size+))
          "every atlas vertex is strictly inside the shader's culling sphere")))

(define-test streaming-star-reuse-matches-cold-compilation
  (let ((builder (render::make-world-scene-builder :horizontal-bits 8)))
    (dolist (xy '((10 10) (63 10) (64 10) (63 63) (64 64) (200 200)))
      (render::scene-builder-cell builder (first xy) (second xy) 2))
    (let* ((scene (render::make-streaming-scene
                   (render::finish-scene-builder builder)
                   :mesh-preparer render::+render-population-preparer+))
           (domain (render::scene-domain scene))
           (keys (mapcar (lambda (xy) (luft:chunk-key-at (first xy) (second xy)))
                         '((0 0) (64 0) (0 64) (64 64) (192 192)))))
      ;; Stable, explicitly resident empty guards exercise the same immutable
      ;; chunk identity contract as the authored-world loader.
      (dotimes (x 4)
        (dotimes (y 4)
          (let ((key (luft:chunk-key-at (* 64 x) (* 64 y))))
            (unless (gethash key (render::streaming-scene-store scene))
              (setf (gethash key (render::streaming-scene-store scene))
                    (luft:make-chunk-fibers domain key))))))
      (dolist (key keys)
        (setf (gethash key (render::streaming-scene-loaded scene)) 1))
      (labels ((compile-current ()
                 (production:perform-production-request
                  (make-instance
                   'render::streaming-mesh-request :key :test :priority 0
                   :snapshot (render::make-streaming-region-snapshot
                              scene keys 1))))
               (remember (result)
                 (setf (render::streaming-scene-mesh-cache scene)
                       (render::streaming-mesh-result-mesh-cache result)))
               (check-cold (warm)
                 (let ((saved (render::streaming-scene-mesh-cache scene)))
                   (unwind-protect
                        (progn
                          (setf (render::streaming-scene-mesh-cache scene) nil)
                          (let ((cold (compile-current)))
                            (loop for a in (render::streaming-mesh-result-meshes warm)
                                  for b in (render::streaming-mesh-result-meshes cold)
                                  for am = (render::prepared-render-mesh-mesh (cdr a))
                                  for bm = (render::prepared-render-mesh-mesh (cdr b))
                                  for ap = (render::prepared-render-mesh-population (cdr a))
                                  for bp = (render::prepared-render-mesh-population (cdr b))
                                  do (true (eql (car a) (car b)))
                                     (true (equalp (luft:surface-mesh-star-site-words am)
                                                  (luft:surface-mesh-star-site-words bm)))
                                     (true (equalp (luft:surface-mesh-appearance-codes am)
                                                  (luft:surface-mesh-appearance-codes bm)))
                                     (true (equalp (render::render-population-instance-words ap)
                                                  (render::render-population-instance-words bp)))
                                     (true (equalp (render::render-population-appearance-words ap)
                                                  (render::render-population-appearance-words bp)))
                                     (true (equalp (scalar-star-light-words am)
                                                  (render::render-population-light-words ap)))
                                     (true (equalp (render::render-population-light-words ap)
                                                  (render::render-population-light-words bp))))))
                     (setf (render::streaming-scene-mesh-cache scene) saved)))))
        (let* ((first (compile-current))
               (far (cdr (assoc (car (last keys))
                                (render::streaming-mesh-result-meshes first))))
               (old-mesh (render::prepared-render-mesh-mesh far))
               (old-field (luft:surface-mesh-voxel-light old-mesh)))
          (remember first)
          ;; Interior, both sides of a seam, and an emissive edit must agree
          ;; byte-for-byte with a cold compile while distant products survive.
          (dolist (xy '((10 10) (63 10) (64 10) (63 63) (64 64)))
            (let* ((cell (luft:make-site domain (first xy) (second xy) 2
                                         luft:+cell-extent+ 1))
                   (material (render::scene-material-placement-at scene cell)))
              (dolist (placement (list nil material))
                (true (render::edit-streaming-scene-cell scene cell placement))
                (let* ((result (compile-current))
                       (new-far (cdr (assoc (car (last keys))
                                           (render::streaming-mesh-result-meshes result)))))
                  (true (eq (render::prepared-render-mesh-population far)
                            (render::prepared-render-mesh-population new-far)))
                  (true (not (eq old-mesh (render::prepared-render-mesh-mesh new-far))))
                  (true (eq old-field (luft:surface-mesh-voxel-light old-mesh)))
                  (true (not (eq old-field
                                 (luft:surface-mesh-voxel-light
                                  (render::prepared-render-mesh-mesh new-far)))))
                  (check-cold result)
                  (remember result)))))
          (let ((cell (luft:make-site domain 11 10 2 luft:+cell-extent+ 1)))
            (true (render::edit-streaming-scene-cell
                   scene cell render::*crystal-material-placement*))
            (let ((result (compile-current)))
              (check-cold result)
              (remember result)))
          ;; Repainting can replace a material chunk without changing fibers.
          ;; It must invalidate the old appearance even with identical geometry.
          (setf (render::scene-material-cells scene)
                (render::material-store-with-cell
                 (render::scene-material-cells scene)
                 (luft:make-site domain 10 10 2 luft:+cell-extent+ 1) 2))
          (check-cold (compile-current)))))))

(define-test rounded-edge-upload-preserves-canonical-stars
  (let* ((mesh (luft:mesh-star-chunk (luft::%one-cell-chain) 0
                                     :outside-domain-policy :air))
         (canonical (luft:surface-mesh-star-site-words mesh))
         (packed (render::pack-site-edge-shaping mesh)))
    (true (not (equalp canonical packed)))
    (loop for i from 3 below (length packed) by 4 do
      (true (= (aref canonical i) (logand #xff (aref packed i))))
      (true (< (aref canonical i) 256)))
    (true (equalp (render::merge-terrain-shadow-faces canonical)
                  (render::merge-terrain-shadow-faces packed)))
    (multiple-value-bind (sorted appearances runs)
        (render::sort-sites-by-star
         packed (render::pack-terrain-appearance-codes
                 (luft:surface-mesh-appearance-codes mesh)))
      (declare (ignore appearances))
      (dolist (run runs)
        (destructuring-bind (star first count) run
          (loop for site from first below (+ first count) do
            (true (= star (logand #xff (aref sorted (+ 3 (* site 4))))))))))))

(define-test rounded-edge-fragment-compiles
  (let ((shaders::*terrain-edge-shaping-p* t))
    (true (shaders:star-fragment-specification))))
