(in-package #:luft.render.shaders)

;;; Retain the original material/UV program verbatim. The host contributes
;;; projection, jitter, velocity and field readings, not another surface model.
(define-live-shader creature-projection-specification
    (:stage :vertex
     :inputs ((vertex-index :uint :built-in :vertex-index))
     :outputs ((host-clip :vec4 :built-in :position)
               (creature-current :vec4 :location 9)
               (creature-previous :vec4 :location 10)
               (creature-rgb :vec3 :location 12 :quantity :block-light-level :unit :one))
     :resources ((camera-state :uniform-block :binding 7 :members #.*scene-uniform-members*)
                 (creature-positions :storage-buffer :binding 8 :element :vec4)))
  (let* ((base (* vertex-index (uint 3)))
         (world (assume-quantity (swizzle (buffer-element creature-positions base) :xyz)
                                 :quantity quantities:world-position :unit quantities:cell))
         (old (assume-quantity (swizzle (buffer-element creature-positions (+ base (uint 1))) :xyz)
                               :quantity quantities:world-position :unit quantities:cell))
         (divisor (swizzle (representation render-parameters) :z))
         (current (mesh-view-clip world camera-position camera-right camera-up
                                  camera-forward camera-projection divisor))
         (previous (mesh-view-clip old previous-camera-position previous-camera-right
                                   previous-camera-up previous-camera-forward previous-camera-projection divisor))
         (jitter (representation (swizzle temporal-parameters :xy))))
    (set-output host-clip
                (vec4 (+ (swizzle current :x) (* (swizzle jitter :x) (swizzle current :w)))
                      (+ (swizzle current :y) (* (swizzle jitter :y) (swizzle current :w)))
                      (swizzle current :z) (swizzle current :w)))
    (set-output creature-current current)
    (set-output creature-rgb
                (assume-quantity (swizzle (buffer-element creature-positions (+ base (uint 2))) :xyz)
                                 :quantity :block-light-level :unit :one))
    (set-output creature-previous previous)))

(define-live-shader creature-motion-specification
    (:stage :fragment
     :inputs ((creature-current :vec4 :location 9) (creature-previous :vec4 :location 10))
     :outputs ((creature-motion :vec2 :location 1)))
  (set-output creature-motion (mesh-temporal-motion creature-previous creature-current)))

(define-live-shader proposal-surface-specification
    (:stage :fragment
     :inputs ((normal :vec3 :location 0)
              (tile-pairs :vec3 :location 1 :interpolation :flat)
              (current :vec4 :location 2) (previous :vec4 :location 3)
              (body-light :vec4 :location 4 :interpolation :flat)
              (face :vec4 :location 5))
     :outputs ((color-output :vec4 :location 0) (motion-output :vec2 :location 1))
     :resources ((camera-state :uniform-block :binding 0 :members #.*scene-uniform-members*)
                 (block-atlas :texture-2d :binding 3 :sample-transfer :srgb-to-linear)))
  (let* ((size (swizzle face :zw))
         (uv (swizzle face :xy))
         (pair (dot tile-pairs (abs normal)))
         (positive (floor (/ pair 256.0)))
         (tile (if (> (+ (swizzle normal :x) (swizzle normal :y) (swizzle normal :z)) 0.0)
                   positive (- pair (* positive 256.0))))
         (cells (* (/ uv size) (floor (+ size (vec2 0.5 0.5)))))
         (atlas-v (if (> (abs (swizzle normal :z)) 0.5) (swizzle cells :y) (- (swizzle cells :y))))
         (texel (floor (* (fract (vec2 (swizzle cells :x) atlas-v)) #.(float luvcraft::+block-atlas-tile-size+))))
         (albedo (swizzle (texel-load block-atlas
                                      (uvec2 (uint (+ (* tile #.(float luvcraft::+block-atlas-tile-size+))
                                                      (swizzle texel :x))) (uint (swizzle texel :y)))) :xyz))
         (sun (representation (swizzle sun-vector :xyz)))
         (shade (+ 0.46 (* 0.22 (max 0.0 (swizzle normal :z))) (* 0.38 (max 0.0 (dot normal sun)))))
         (paint (* albedo shade (+ 0.65 (* 0.35 (swizzle body-light :w)))))
         ;; Measure the distance to the four exterior edges in raster pixels.
         ;; One filtered stroke on the surface shares its depth and motion.
         (footprint (max (+ (abs (derivative-x uv)) (abs (derivative-y uv))) (vec2 0.0001 0.0001)))
         (edge (/ (min uv (- size uv)) footprint))
         (distance (min (swizzle edge :x) (swizzle edge :y)))
         (rim (- 1.0 (smoothstep 0.8 2.0 distance)))
         (keyline (- 1.0 (smoothstep 1.8 2.9 distance)))
         ;; A quiet joint between adjacent blocks preserves their count. It
         ;; fades when multiple joints would fall in one sample.
         (grid (/ (abs (- (fract (+ cells (vec2 0.5 0.5))) (vec2 0.5 0.5))) footprint))
         (joint (* (- 1.0 (smoothstep 0.3 1.1 (min (swizzle grid :x) (swizzle grid :y))))
                   (- 1.0 (smoothstep 0.12 0.5 (max (swizzle footprint :x) (swizzle footprint :y))))))
         (color (mix (* paint (- 1.0 (* 0.40 joint)) (- 1.0 (* 0.38 keyline)))
                     (vec3 0.96 0.82 0.53) rim)))
    (set-output color-output (vec4 color 1.0))
    (set-output motion-output (mesh-temporal-motion previous current))))

(in-package #:luvcraft.luft.game)

(defun creature-shader-specification (stage temporal-p)
  "Join the old surface with the host's projection/velocity interface."
  (let* ((old (ecase stage
                (:vertex (luvcraft.shaders::block-world-vertex-specification))
                (:fragment (luvcraft.shaders::block-world-fragment-specification))))
         (extra (ecase stage
                  (:vertex (luft.render.shaders::creature-projection-specification))
                  (:fragment (and temporal-p (luft.render.shaders::creature-motion-specification))))))
    (if (null extra) old
        (flet ((host-output-p (output)
                 (or (eq :position (luv.shader:shader-interface-built-in output))
                     (and (eq stage :vertex)
                          (eql 12 (luv.shader:shader-interface-location output))))))
          (make-instance
           'luv.shader:shader-specification :name 'creature-surface :stage stage
           :inputs (append (luv.shader:shader-specification-inputs old)
                           (luv.shader:shader-specification-inputs extra))
           :outputs (append (remove-if #'host-output-p (luv.shader:shader-specification-outputs old))
                            (luv.shader:shader-specification-outputs extra))
           :resources (append (luv.shader:shader-specification-resources old)
                              (luv.shader:shader-specification-resources extra))
           :math-mode (if (or (eq :precise (luv.shader:shader-specification-math-mode old))
                              (eq :precise (luv.shader:shader-specification-math-mode extra)))
                          :precise :default)
           :helper-functions
           (remove-duplicates
            (append (luv.shader:shader-specification-helper-functions old)
                    (luv.shader:shader-specification-helper-functions extra))
            :test #'eq :from-end t)
           :bindings (append (luv.shader:shader-specification-bindings old)
                             (luv.shader:shader-specification-bindings extra))
           :statements
           (append (remove-if
                    (lambda (statement)
                      (and (typep statement 'luv.shader:shader-output-assignment)
                           (host-output-p (luv.shader:shader-assignment-output statement))))
                    (luv.shader:shader-specification-statements old))
                   (luv.shader:shader-specification-statements extra)))))))

;;; Keep the original creature mesh builder AND surface program. Only the
;;; frame ABI changes: these Y-up vertices sample Luft's actual sun map.
(defclass creature-figure-drawing (ball-figure-drawing)
  ((proposal-program :accessor proposal-program)
   (surface :accessor creature-surface)
   (shadow :accessor creature-shadow)
   (atlas :accessor creature-atlas)
   (normal-atlas :accessor creature-normal-atlas)
   (sampler :accessor creature-sampler)
   (comparison :accessor creature-comparison)))

(defclass creature-figure-binding (ball-figure-binding)
  ((proposal-binding :accessor proposal-binding)
   (source-buffer :initform nil :accessor creature-source-buffer)
   (vertices :initform nil :accessor creature-vertices)
   (positions :initform nil :accessor creature-positions)
   (uniforms :initform nil :accessor creature-uniforms)
   (surface :initform nil :accessor creature-surface-binding)
   (shadow :initform nil :accessor creature-shadow-binding)
   (creature-capacity :initform 0 :accessor creature-capacity)
   (count :initform 0 :accessor creature-count)))

(defun make-creature-figure-drawing (device formats samples)
  (let ((drawing (change-class (make-ball-figure-drawing device formats samples)
                               'creature-figure-drawing)))
    (render::with-gpu-construction (drawing)
      (flet ((own (descriptor) (render::own-gpu-resource drawing device descriptor)))
        (setf (creature-sampler drawing)
              (own (luv:make-sampler-descriptor :min-filter :nearest :mag-filter :nearest))
              (creature-comparison drawing)
              (own (luv:make-sampler-descriptor :compare :less-or-equal)))
        (loop for pixels in (list (luvcraft::make-block-texture-atlas)
                                  (luvcraft::make-block-normal-atlas))
              for slot in '(atlas normal-atlas)
              for format in (list luvcraft::+block-atlas-texture-format+
                                   luvcraft::+block-normal-atlas-texture-format+)
              do (let* ((width (array-dimension pixels 1))
                        (height (array-dimension pixels 0))
                        (texture (own (luv:make-texture-descriptor
                                       :size (list width height) :dimensions :2d :format format
                                       :usage '(:copy-dst :texture-binding)))))
                   (luv:write-texture
                    (luv:device-queue device) (luv:make-texture-copy :texture texture) pixels
                    (luv:make-texture-data-layout :bytes-per-row (* width 4) :rows-per-image height)
                    (list width height))
                   (setf (slot-value drawing slot)
                         (own (luv:make-texture-view-descriptor :texture texture))))))
      (let ((buffers
              '((:array-stride 56
                 :attributes ((:shader-location 0 :offset 0 :format :float32x3)
                              (:shader-location 1 :offset 12 :format :float32x3)
                              (:shader-location 2 :offset 24 :format :float32x3)
                              (:shader-location 3 :offset 36 :format :float32x3)
                              (:shader-location 4 :offset 48 :format :float32x2))))))
        (setf (proposal-program drawing)
              (render::own-gpu-object
               drawing
               (render:make-drawing-program
                device :label "Outlined proposal material"
                :vertex (luft.render.shaders::figure-box-vertex-specification)
                :fragment (luft.render.shaders::proposal-surface-specification)
                :targets (mapcar (lambda (format) `(:format ,format)) formats)
                :sample-count samples
                :depth-stencil '(:format :depth32-float :depth-write-enabled t :depth-compare :greater)))
              (creature-surface drawing)
              (render::own-gpu-object
               drawing
               (render:make-drawing-program
                device :label "original Luvcraft creature surfaces"
                :vertex (creature-shader-specification :vertex (> (length formats) 1))
                :fragment (creature-shader-specification :fragment (> (length formats) 1))
                :vertex-buffers buffers
                :targets (mapcar (lambda (format) `(:format ,format)) formats)
                :sample-count samples
                :depth-stencil '(:format :depth32-float :depth-write-enabled t :depth-compare :greater)))
              (creature-shadow drawing)
              (render::own-gpu-object
               drawing
               (render:make-drawing-program
                device :label "original Luvcraft creatures in Luft sun map"
                :vertex (luvcraft.shaders::block-world-shadow-vertex-specification)
                :vertex-buffers buffers
                :depth-stencil '(:format :depth32-float :depth-write-enabled t :depth-compare :less))))))))

(defmethod render::make-scene-drawing-binding
    ((drawing creature-figure-drawing) device camera shadow sampler)
  (make-instance 'creature-figure-binding :inputs (list device camera shadow sampler)))

(defun %count-creature-figures (data)
  (loop for base from 0 below (length data) by render::+figure-scalar-count+
        count (= 4.0 (aref data (+ base 15)))))

(defun creature-figure-vertices (data &optional (box-count (%count-creature-figures data)))
  "Return block vertices and the paired Luft positions for motion reconstruction.
Emit each distinct box in local coordinates once per upload, preserving the
original atlas UVs and winding. Only positions need both poses."
  (declare (type (simple-array single-float (*)) data))
  (let* ((templates (make-hash-table :test 'equal))
         (origin (make-instance 'luvcraft::turtle))
         (stride luvcraft::+block-mesh-floats-per-vertex+)
         (vertices (make-array (* box-count 36 stride) :element-type 'single-float))
         (positions (make-array (* box-count 36 12) :element-type 'single-float :initial-element 0.0))
         (gain (sqrt luft.render.shaders::*voxel-light-gain*))
         (v 0) (p 0))
    (declare (type fixnum v p))
    (loop for base from 0 below (length data) by render::+figure-scalar-count+
          when (= 4.0 (aref data (+ base 15))) do
            (let* ((hx (aref data (+ base 12))) (hy (aref data (+ base 14)))
                   (hz (aref data (+ base 13))) (tile (round (aref data (+ base 19))))
                   (key (list hx hy hz tile))
                   (box (or (gethash key templates)
                            (setf (gethash key templates)
                                  (luvcraft::emit-critter-box
                                   (make-array (* 36 stride) :element-type 'single-float :fill-pointer 0)
                                   origin 0.0 0.0 0.0 hx hy hz
                                   (luvcraft::block-atlas-tile-at-offset tile) 1.0 0.0))))
                   (s (aref data (+ base 8))) (c (aref data (+ base 9)))
                   (old-s (aref data (+ base 10))) (old-c (aref data (+ base 11))))
              (replace vertices box :start1 v)
              (dotimes (corner 36)
                ;; Block vertices are Y-up and centred on the old world origin.
                (let* ((x (aref vertices v)) (y (aref vertices (+ v 1))) (z (aref vertices (+ v 2)))
                       (nx (aref vertices (+ v 6))) (nz (aref vertices (+ v 8)))
                       (wx (+ (- (aref data base) 1024.0) (* c x) (* s z)))
                       (wy (+ (aref data (+ base 2)) y))
                       (wz (+ (- (aref data (+ base 1)) 1024.0) (- (* c z) (* s x)))))
                  (setf (aref vertices v) wx (aref vertices (+ v 1)) wy (aref vertices (+ v 2)) wz
                        (aref vertices (+ v 6)) (+ (* c nx) (* s nz))
                        (aref vertices (+ v 8)) (- (* c nz) (* s nx))
                        (aref vertices (+ v 9)) (aref data (+ base 23))
                        (aref positions p) (+ 1024.0 wx)
                        (aref positions (+ p 1)) (+ 1024.0 wz)
                        (aref positions (+ p 2)) wy
                        (aref positions (+ p 4))
                        (+ 1024.0 (+ (- (aref data (+ base 4)) 1024.0) (* old-c x) (* old-s z)))
                        (aref positions (+ p 5))
                        (+ 1024.0 (+ (- (aref data (+ base 5)) 1024.0) (- (* old-c z) (* old-s x))))
                        (aref positions (+ p 6)) (+ (aref data (+ base 6)) y))
                  (dotimes (channel 3)
                    (setf (aref positions (+ p 8 channel)) (* gain (aref data (+ base 20 channel)))))
                  (incf v stride)
                  (incf p 12)))))
    (values vertices positions)))

(defun %ensure-creature-storage (drawing binding box-count)
  (let ((needed (max 64 box-count)))
    (when (or (null (creature-vertices binding))
              (> needed (creature-capacity binding)))
      (let ((capacity (max needed (* 2 (creature-capacity binding)))))
        (destructuring-bind (device camera shadow sampler) (render::figure-binding-inputs binding)
          (declare (ignore sampler))
          (flet ((own (descriptor) (render::own-gpu-resource binding device descriptor)))
            (unless (creature-uniforms binding)
              (setf (creature-uniforms binding)
                    (own (luv:make-buffer-descriptor :size (* 76 4) :usage '(:uniform :copy-dst)))
                    (creature-shadow-binding binding)
                    (render::own-gpu-object
                     binding (render:make-program-binding
                              (creature-shadow drawing) device :frame-state (creature-uniforms binding)))))
            (setf (creature-vertices binding)
                  (own (luv:make-buffer-descriptor
                        :size (* capacity 36 56) :usage '(:vertex :copy-dst)))
                  (creature-positions binding)
                  (own (luv:make-buffer-descriptor
                        :size (* capacity 36 48) :usage '(:storage :copy-dst)))
                  (creature-surface-binding binding)
                  (render::own-gpu-object
                   binding
                   (render:make-program-binding
                    (creature-surface drawing) device
                    :block-atlas (creature-atlas drawing) :block-normal-atlas (creature-normal-atlas drawing)
                    :block-sampler (creature-sampler drawing) :frame-state (creature-uniforms binding)
                    :shadow-map shadow :shadow-sampler (creature-sampler drawing)
                    :shadow-comparison-sampler (creature-comparison drawing)
                    :camera-state camera :creature-positions (creature-positions binding)))
                  (creature-capacity binding) capacity)))))))

(defmethod render::upload-figure-instances :after
    ((drawing creature-figure-drawing) (binding creature-figure-binding) data)
  (when (and (plusp (length data))
             (not (eq (creature-source-buffer binding) (render::figure-binding-buffer binding))))
    (destructuring-bind (device camera shadow sampler) (render::figure-binding-inputs binding)
      (declare (ignore shadow sampler))
      (setf (proposal-binding binding)
            (render::own-gpu-object
             binding (render:make-program-binding
                      (proposal-program drawing) device :camera-state camera
                      :figure-instances (render::figure-binding-buffer binding)
                      :box-vertices (render::figure-box-vertices drawing)
                      :block-atlas (creature-atlas drawing)))
            (creature-vertices binding) nil
            (creature-positions binding) nil
            (creature-uniforms binding) nil
            (creature-surface-binding binding) nil
            (creature-shadow-binding binding) nil
            (creature-capacity binding) 0
            (creature-source-buffer binding) (render::figure-binding-buffer binding))))
  (let ((box-count (%count-creature-figures data)))
    (when (zerop box-count)
      (setf (creature-count binding) 0)
      (return-from render::upload-figure-instances))
    (%ensure-creature-storage drawing binding box-count)
    (multiple-value-bind (vertices positions) (creature-figure-vertices data box-count)
      (setf (creature-count binding) (* box-count 36))
      (luv:write-buffer (creature-vertices binding) vertices)
      (luv:write-buffer (creature-positions binding) positions))))

(defun creature-frame-uniforms (data)
  "Translate the current Luft camera/light ABI, never recompute another sun map."
  (let ((out (make-array 76 :element-type 'single-float :initial-element 0.0)))
    (flet ((copy-row (destination source)
             (replace out data :start1 (* destination 4) :start2 (* source 4) :end2 (* (1+ source) 4)))
           (direction (destination source)
             (loop for axis in '(0 2 1) for i from (* destination 4)
                   do (setf (aref out i) (aref data (+ (* source 4) axis))))))
      (direction 0 0)
      (decf (aref out 0) 1024.0)
      (decf (aref out 2) 1024.0)
      (loop for row from 1 to 3 do (direction row row))
      (copy-row 4 4)
      ;; Fog and surface weathering keep the original shader's source space.
      (setf (aref out 20) 0.0 (aref out 21) 180.0
            (aref out 22) (aref data 116) (aref out 23) (aref data 107))
      (direction 6 14)
      (setf (aref out 27) (aref data 103))
      (copy-row 7 15)
      (setf (aref out 31) (aref data 59))
      (copy-row 8 25)
      (copy-row 9 26)
      (copy-row 10 16)
      (copy-row 11 27)
      (setf (aref out 47) 0.0)
      (copy-row 12 22)
      ;; Old PCSS uses depth span and world/texel, derived from the exact rows.
      (flet ((row-length (row)
               (sqrt (loop for axis below 3
                           for value = (aref data (+ (* row 4) axis)) sum (* value value)))))
        (let ((radius (aref data 91)))
          (setf (aref out 51) 0.0
                (aref out 52) (/ 1.0 (row-length 20))
                (aref out 53) (/ (* 2.0 (aref data 88)) (row-length 18))
                (aref out 54) radius (aref out 55) radius)))
      (setf (aref out 56) (float (* luvcraft::+block-atlas-tile-size+
                                                    luvcraft::*block-atlas-tile-capacity*) 1.0))
      (loop for source from 18 to 21 for destination from 15 do
        (direction destination source)
        (setf (aref out (+ (* destination 4) 3))
              (+ (aref data (+ (* source 4) 3))
                 (* 1024.0 (+ (aref data (* source 4)) (aref data (+ (* source 4) 1))))))))
    out))

(defmethod render::upload-scene-drawing-environment
    ((drawing creature-figure-drawing) (binding creature-figure-binding) data)
  (when (plusp (creature-count binding))
    (luv:write-buffer (creature-uniforms binding) (creature-frame-uniforms data))))

(defun encode-creatures (drawing pass binding shadow-p)
  (when (plusp (creature-count binding))
    (let ((program (if shadow-p (creature-shadow drawing) (creature-surface drawing))))
      (luv:set-pipeline pass (render::program-pipeline program))
      (luv:set-bind-group
       pass 0 (if shadow-p (creature-shadow-binding binding) (creature-surface-binding binding)))
      ;; Metal's vertex slots belong to the selected pipeline's argument table.
      (luv:set-vertex-buffer pass 0 (creature-vertices binding))
      (luv:draw pass (creature-count binding)))))

(defmethod render::encode-scene-drawing :around
    ((drawing creature-figure-drawing) pass (binding creature-figure-binding))
  (let ((runs (render::figure-binding-runs binding)))
    (unwind-protect
         (progn
           (setf (render::figure-binding-runs binding) (remove-if (lambda (run) (member (first run) '(4 5))) runs))
           (call-next-method)
           (encode-creatures drawing pass binding nil)
           (loop for (kind start count) in runs when (= kind 5) do
             (render:encode-program (proposal-program drawing) pass (proposal-binding binding)
                                    (luv:make-gpu-draw-command :vertex-count 36 :first-instance start
                                                               :instance-count count))))
      (setf (render::figure-binding-runs binding) runs))))

(defmethod render::encode-scene-drawing-shadow :after
    ((drawing creature-figure-drawing) pass (binding creature-figure-binding))
  (encode-creatures drawing pass binding t))
