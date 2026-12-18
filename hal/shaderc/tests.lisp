;;;; Executable claims for shader programs and luv-shaderc.
;;;;
;;;; The example program is compiled to every output; when the native tools
;;;; are present, its MSL goes through Apple's metal, its HLSL through DXC,
;;;; its WGSL through Dawn, which also creates the program's pipeline, and
;;;; its header through the C++ compiler against a copy of moppe's
;;;; reflection header.

(defpackage #:luv.shaderc.tests
  (:use #:cl)
  (:import-from #:parachute #:define-test #:true #:false #:is #:fail)
  (:import-from #:luv.test-support #:xcrun-command
                #:metal-compiler-unavailable #:with-metal-compiler)
  (:local-nicknames (#:shader #:luv.shader)
                    (#:shaderc #:luv.shaderc)
                    (#:hlsl #:luv.hlsl)
                    (#:spv #:luv.spir-v)
                    (#:wgsl #:luv.wgsl)))

(in-package #:luv.shaderc.tests)

(defparameter *root* (asdf:system-source-directory "luv/shaderc"))

(defparameter *example*
  (merge-pathnames "hal/shaderc/examples/textured-instances.lisp" *root*))

(defparameter *compute-example*
  (merge-pathnames "hal/shaderc/examples/particle-advance.lisp" *root*))

(defun tool-available-p (&rest command)
  (ignore-errors
   (zerop (nth-value 2 (uiop:run-program command :ignore-error-status t)))))

(defun run-tool (command)
  "Run COMMAND; return NIL on success, else its diagnostics."
  (multiple-value-bind (output error-output status)
      (uiop:run-program command :output :string :error-output :string
                                :ignore-error-status t)
    (unless (zerop status)
      (format nil "~{~A~^ ~}~%~A~A" command output error-output))))

(defparameter *wgsl-validator*
  (merge-pathnames "scripts/wgsl-validate.mjs" *root*))

(defun wgsl-program-diagnostics (directory)
  "Compile every WGSL module luv-shaderc wrote into DIRECTORY with Dawn and
create each program's pipeline against bind group layouts built from its
manifest; NIL on success, or without node and the webgpu package that
scripts/wgsl-validate.mjs describes."
  (let ((command (list (or (uiop:getenv "LUV_NODE") "node")
                       (uiop:native-namestring *wgsl-validator*))))
    (when (apply #'tool-available-p (append command '("--probe")))
      (run-tool (append command
                        (list "--programs"
                              (uiop:native-namestring directory)))))))

(defun header-diagnostics (pathname)
  "Compile the generated header PATHNAME against the copy of moppe's
reflection header; NIL on success or without a C++ compiler."
  (let ((compiler (or (uiop:getenv "CXX") "c++")))
    (when (tool-available-p compiler "--version")
      (run-tool
       (list compiler "-std=c++20" "-fsyntax-only" "-x" "c++"
             "-I" (uiop:native-namestring
                   (merge-pathnames "hal/shaderc/fixtures/" *root*))
             (uiop:native-namestring pathname))))))

(defun native-diagnostics (directory program stage)
  "Compile PROGRAM's STAGE in DIRECTORY with metal and DXC when present;
return their failures."
  (let ((base (format nil "~A.~A" program stage))
        (failures nil))
    (unless (metal-compiler-unavailable)
      (push (run-tool
             (xcrun-command
              "-sdk" "macosx" "metal" "-std=metal4.0" "-c"
              (uiop:native-namestring
               (merge-pathnames (format nil "~A.metal" base) directory))
              "-o" (uiop:native-namestring
                    (merge-pathnames (format nil "~A.air" base) directory))))
            failures))
    (let ((dxc (or (uiop:getenv "LUV_DXC") "dxc")))
      (when (tool-available-p dxc "--version")
        (push (run-tool
               (list dxc "-HV" "2021" "-WX"
                     "-T" (format nil "~A_6_0"
                                  (cond ((string= stage "vertex") "vs")
                                        ((string= stage "fragment") "ps")
                                        (t "cs")))
                     "-E" (format nil "~A_~A" program stage)
                     "-Fo" (uiop:native-namestring
                            (merge-pathnames (format nil "~A.dxil" base)
                                             directory))
                     (uiop:native-namestring
                      (merge-pathnames (format nil "~A.hlsl" base)
                                       directory))))
              failures)))
    (remove nil failures)))

(defmacro with-scratch-directory ((directory) &body body)
  (let ((scratch (gensym "SCRATCH")))
    `(uiop:with-temporary-file (:pathname ,scratch :keep nil)
       (let ((,directory (uiop:ensure-directory-pathname
                          (format nil "~A.d" (uiop:native-namestring
                                              ,scratch)))))
         (unwind-protect (progn ,@body)
           (uiop:delete-directory-tree ,directory :validate t
                                                  :if-does-not-exist
                                                  :ignore))))))

(defun failure-reason (thunk)
  (handler-case (progn (funcall thunk) nil)
    (shader:shader-language-error (condition)
      (shader:shader-language-error-reason condition))))

(defmacro with-example-program ((program) &body body)
  "Run BODY with PROGRAM bound to the example's one program."
  `(let ((,program (first (shaderc:load-shader-source *example*))))
     ,@body))

(defun stage-probe (name stage &key inputs outputs resources body)
  (let ((specification
          (shader:parse-shader-specification
           name `(:stage ,stage :inputs ,inputs :outputs ,outputs
                  :resources ,resources)
           (list body))))
    (setf (fdefinition name) (lambda () specification))
    specification))

(defun probe-program (&rest stages)
  (shader:make-shader-program 'probe-program stages))

(define-test clip-planes-are-linked-and-keep-the-varying
  (let* ((vertex
           (stage-probe
            'clip-vertex :vertex
            :outputs '((position :vec4 :built-in :position)
                       (height :float :location 0 :clip-min 0.125))
            :body '(let* ()
                    (shader:set-output position (shader:vec4 1.0))
                    (shader:set-output height 0.5))))
         (fragment
           (stage-probe
            'clip-fragment :fragment
            :inputs '((height :float :location 0 :clip-min 0.125))
            :outputs '((color :float :location 0))
            :body '(shader:set-output color height)))
         (compiled (shaderc:compile-shader-program
                    (probe-program :vertex 'clip-vertex :fragment 'clip-fragment)))
         (vs (luv.msl:msl-document-source (luv.msl:compile-msl vertex)))
         (fs (luv.msl:msl-document-source (luv.msl:compile-msl fragment)))
         (wgsl (wgsl:wgsl-document-source (wgsl:compile-wgsl fragment))))
    (true (search "[[clip_distance]][1]" vs))
    (true (search "result.height - 0.125f" vs))
    (true (search "stage_in.height" fs))
    (false (search "discard_fragment()" fs))
    (true (search "discard" wgsl))
    (with-scratch-directory (directory)
      (shaderc:write-compiled-program compiled directory)
      (is equal nil (native-diagnostics directory "probe_program" "vertex"))
      (is equal nil (native-diagnostics directory "probe_program" "fragment"))
      (is eq nil (wgsl-program-diagnostics directory)))
    (fail (shader:link-shader-program (probe-program :vertex 'clip-vertex))
          shader:shader-language-error)
    (dolist (minimum '(nil 0.25))
      (stage-probe 'clip-mismatch :fragment
                   :inputs `((height :float :location 0 :clip-min ,minimum))
                   :outputs '((color :float :location 0))
                   :body '(shader:set-output color height))
      (fail (shader:link-shader-program
             (probe-program :vertex 'clip-vertex :fragment 'clip-mismatch))
            shader:shader-language-error))))

(define-test clip-planes-require-perspective-floats-and-preserve-other-discards
  (dolist (input '((x :float :location 0 :clip-min 0.0 :interpolation :flat)
                   (x :vec2 :location 0 :clip-min 0.0)
                   (x :float :location 0 :clip-min invalid)))
    (fail (stage-probe 'clip-invalid :fragment
                       :inputs (list input) :outputs '((color :float :location 0))
                       :body '(shader:set-output color 1.0))
          shader:shader-language-error))
  (let* ((fragment (stage-probe
                    'clip-more :fragment
                    :inputs '((x :float :location 0 :clip-min 0.0))
                    :outputs '((color :float :location 0))
                    :body '(let* ()
                            (when (> x 0.5) (shader:discard))
                            (shader:set-output color x))))
         (source (luv.msl:msl-document-source (luv.msl:compile-msl fragment))))
    (true (search "discard_fragment()" source))))

(define-test example-program-links-in-binding-families
  (with-example-program (program)
    (let* ((linkage (shader:link-shader-program program))
           (resources (shader:shader-program-linkage-resources linkage)))
      (is equal '("FRAME" "CORNERS" "INSTANCES" "ALBEDO" "SHADOW-MAP"
                  "LINEAR-CLAMP" "SHADOW-COMPARE")
          (mapcar (lambda (resource)
                    (symbol-name (shader:shader-program-resource-name
                                  resource)))
                  resources))
      (is equal '(:uniform-block :storage-buffer :storage-buffer :texture-2d
                  :depth-texture-2d :sampler :comparison-sampler)
          (mapcar #'shader:shader-program-resource-kind resources))
      ;; Buffers and textures number independently: both start at 0.
      (is equal '(0 1 2 0 1 0 3)
          (mapcar #'shader:shader-program-resource-binding resources))
      (is equal '(:vertex :fragment)
          (shader:shader-program-resource-stages (first resources)))
      ;; The fragment stage declares a prefix; the program keeps the whole.
      (is = 128 (shader:shader-uniform-block-byte-size
                 (shader:shader-program-resource-declaration
                  (first resources))))
      (is = 1 (length (shader:shader-program-linkage-color-outputs linkage))))))

(define-test program-linking-rejects-what-the-stages-disagree-on
  (let ((vertex
          (stage-probe 'probe-vertex :vertex
                       :inputs '((index :uint :built-in :vertex-index))
                       :outputs '((position :vec4 :built-in :position)
                                  (uv :vec2 :location 0))
                       :resources '((camera :uniform-block :binding 0
                                     :members ((origin :vec4)))
                                    (image :texture-2d :binding 0))
                       :body '(let* ((x (float index)))
                               (shader:set-output position
                                (shader:vec4 x 0.0 0.0 1.0))
                               (shader:set-output uv (shader:vec2 x x))))))
    (declare (ignore vertex))
    (flet ((fragment (&key (inputs '((uv :vec2 :location 0)))
                           (outputs '((color :vec4 :location 0)))
                           resources)
             (stage-probe 'probe-fragment :fragment
                          :inputs inputs :outputs outputs
                          :resources resources
                          :body '(shader:set-output color
                                  (shader:vec4 0.0 0.0 0.0 1.0))))
           (reason (&rest stages)
             (failure-reason
              (lambda () (shader:link-shader-program
                          (apply #'probe-program stages))))))
      (fragment :resources '((other :texture-2d :binding 0)))
      (is eq :program-binding-collision
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :resources '((image :texture-2d :binding 1)))
      (is eq :program-resource-moved
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :resources '((image :depth-texture-2d :binding 0)))
      (is eq :incompatible-program-resource
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :resources '((other :storage-buffer :binding 0
                              :element :vec4)))
      (is eq :program-binding-collision
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :inputs '((uv :vec2 :location 3)))
      (is eq :fragment-input-without-vertex-output
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :inputs '((uv :vec4 :location 0)))
      (is eq :stage-interface-type-mismatch
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :inputs '((uv :vec2 :location 0 :interpolation :flat)))
      (is eq :stage-interface-interpolation-mismatch
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :inputs '((uv :vec2 :location 0 :unit :metre)))
      (is eq :stage-interface-quantity-mismatch
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :inputs '((uv :vec2 :location 0
                              :components ((:x :quantity :distance :unit :metre)
                                           (:y :quantity :distance :unit :metre)))))
      (is eq :stage-interface-quantity-layout-mismatch
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (fragment :outputs '((color :vec4 :location 1)))
      (is eq :sparse-color-outputs
          (reason :vertex 'probe-vertex :fragment 'probe-fragment))
      (is eq :program-stage-mismatch
          (reason :vertex 'probe-fragment :fragment 'probe-vertex))
      ;; A sampler texture of binding 0 beside a buffer of binding 0 is
      ;; fine: the families are separate.
      (fragment :resources '((image :texture-2d :binding 0)
                             (camera :uniform-block :binding 0
                              :members ((origin :vec4)))))
      (true (shader:link-shader-program
             (probe-program :vertex 'probe-vertex :fragment 'probe-fragment)))
      (is eq :invalid-program-stages
          (failure-reason
           (lambda () (probe-program :fragment 'probe-fragment))))
      ;; A depth pass is a vertex stage alone.
      (true (shader:link-shader-program
             (probe-program :vertex 'probe-vertex))))))

(define-test the-binding-contract-is-checked-before-anything-is-written
  (flet ((contract-error (resources &key (stage-inputs '()))
           (stage-probe 'contract-vertex :vertex
                        :inputs (append
                                 '((index :uint :built-in :vertex-index))
                                 stage-inputs)
                        :outputs '((position :vec4 :built-in :position))
                        :body '(shader:set-output position
                                (shader:vec4 0.0 0.0 0.0 1.0)))
           (stage-probe 'contract-fragment :fragment
                        :outputs '((color :vec4 :location 0))
                        :resources resources
                        :body '(shader:set-output color
                                (shader:vec4 0.0 0.0 0.0 1.0)))
           (handler-case
               (progn
                 (shaderc:compile-shader-program
                  (probe-program :vertex 'contract-vertex
                                 :fragment 'contract-fragment)
                  :targets nil)
                 nil)
             (error (condition) condition))))
    (true (typep (contract-error '((image :texture-2d :binding 16)))
                 'shaderc:shaderc-error))
    (true (typep (contract-error '((filter :sampler :binding 9)))
                 'shaderc:shaderc-error))
    ;; Sampler 3 is the standard comparison sampler, and only it compares.
    (true (typep (contract-error '((filter :sampler :binding 3)))
                 'shaderc:shaderc-error))
    (true (typep (contract-error '() :stage-inputs
                                 '((position :vec4 :location 0)))
                 'shaderc:shaderc-error))))

(define-test spir-v-lines-follow-the-reader
  (flet ((lines (words)
           ;; Step past each complete instruction, not its literal operands.
           (loop for i = 5 then (+ i (ash header -16))
                 while (< i (length words))
                 for header = (aref words i)
                 when (= 8 (ldb (byte 16 0) header))
                   collect (aref words (+ i 2))))
         (vertex ()
           (with-example-program (program)
             (shaderc:compiled-stage-spir-v
              (first (shaderc:compiled-program-stages
                      (shaderc:compile-shader-program program :targets '(:spir-v))))))))
    (false (lines (vertex)))
    (let ((shader:*shader-source-lines* (make-hash-table :test #'eq)))
      (let ((mapped (lines (vertex))))
        (true (member 29 mapped)) ; corner buffer read
        (true (member 30 mapped)) ; placement buffer read
        (true (member 38 mapped)))))) ; first clip-position dot product

(define-test luv-shaderc-writes-stages-manifest-and-header
  (uiop:with-temporary-file (:pathname scratch :keep nil)
    (let ((directory (uiop:ensure-directory-pathname
                      (format nil "~A.d" (uiop:native-namestring scratch)))))
      (unwind-protect
           (multiple-value-bind (programs written)
               (let ((shader:*shader-programs* nil))
                 (shaderc:compile-shader-files (list *example*)
                                               :directory directory))
             (is = 1 (length programs))
             (is equal '("textured_instances.vertex.metal"
                         "textured_instances.vertex.hlsl"
                         "textured_instances.vertex.spv"
                         "textured_instances.vertex.wgsl"
                         "textured_instances.fragment.metal"
                         "textured_instances.fragment.hlsl"
                         "textured_instances.fragment.spv"
                         "textured_instances.fragment.wgsl"
                         "textured_instances.json"
                         "textured_instances.hh")
                 (mapcar #'file-namestring written))
             (let ((json (uiop:read-file-string
                          (merge-pathnames "textured_instances.json"
                                           directory)))
                   (header (uiop:read-file-string
                            (merge-pathnames "textured_instances.hh"
                                             directory)))
                   (vertex-msl (uiop:read-file-string
                                (merge-pathnames
                                 "textured_instances.vertex.metal" directory)))
                   (fragment-hlsl (uiop:read-file-string
                                   (merge-pathnames
                                    "textured_instances.fragment.hlsl"
                                    directory)))
                   (vertex-wgsl (uiop:read-file-string
                                 (merge-pathnames
                                  "textured_instances.vertex.wgsl" directory)))
                   (fragment-wgsl (uiop:read-file-string
                                   (merge-pathnames
                                    "textured_instances.fragment.wgsl"
                                    directory))))
               (true (search "\"entry\": \"textured_instances_vertex\"" json))
               (true (search "\"hlsl_profile\": \"ps_6_0\"" json))
               (true (search "\"kind\": \"comparison_sampler\"" json))
               (true (search "\"hlsl\": \"t1, space0\"" json))
               (true (search "\"color_outputs\": 1" json))
               (true (search "namespace moppe::nhal::shaders::textured_instances {"
                             header))
               (true (search "#include <moppe/nhal/reflection.hh>" header))
               (true (search "std::array<float, 4> sun_direction;" header))
               (true (search "static_assert(sizeof(Frame) == 128);" header))
               (true (search "{\"frame\", ResourceKind::uniform_block, 0,"
                             header))
               (true (search "stage_vertex | stage_fragment, sizeof(Frame)}"
                             header))
               (true (search "ResourceKind::comparison_sampler, 3," header))
               (true (search ".vertex_entry = \"textured_instances_vertex\","
                             header))
               (true (search ".compute_entry = nullptr," header))
               ;; Both languages name the entry the same way.
               (true (search "textured_instances_vertex(" vertex-msl))
               (true (search "constant Frame& frame [[buffer(0)]]" vertex-msl))
               (true (search "textured_instances_fragment(" fragment-hlsl))
               (true (search "SamplerComparisonState shadow_compare : register(s3);"
                             fragment-hlsl))
               ;; WebGPU binds a group at a time: buffers are group 0,
               ;; textures group 1, and the standard samplers group 2.
               (true (search "\"wgsl\": \"textured_instances.vertex.wgsl\""
                             json))
               (true (search "\"wgsl\": \"group 0, binding 1\"" json))
               (true (search "\"wgsl\": \"group 1, binding 1\"" json))
               (true (search "\"wgsl\": \"group 2, binding 3\"" json))
               (true (search "fn textured_instances_vertex(" vertex-wgsl))
               (true (search "@group(0) @binding(0) var<uniform> frame: Frame;"
                             vertex-wgsl))
               (true (search "@group(1) @binding(1) var shadow_map: texture_depth_2d;"
                             fragment-wgsl))
               (true (search "@group(2) @binding(3) var shadow_compare: sampler_comparison;"
                             fragment-wgsl)))
             (is eq nil (wgsl-program-diagnostics directory))
             (with-metal-compiler
               (dolist (stage '("vertex" "fragment"))
                 (is eq nil
                     (run-tool
                      (xcrun-command
                       "-sdk" "macosx" "metal" "-std=metal4.0"
                       "-c" (uiop:native-namestring
                             (merge-pathnames
                              (format nil "textured_instances.~A.metal" stage)
                              directory))
                       "-o" (uiop:native-namestring
                             (merge-pathnames (format nil "~A.air" stage)
                                              directory)))))))
             (let ((dxc (or (uiop:getenv "LUV_DXC") "dxc")))
               (when (tool-available-p dxc "--version")
                 (loop for (stage profile) in '(("vertex" "vs_6_0")
                                                ("fragment" "ps_6_0"))
                       do (is eq nil
                              (run-tool
                               (list dxc "-HV" "2021" "-WX" "-T" profile
                                     "-E" (format nil "textured_instances_~A"
                                                  stage)
                                     "-Fo" (uiop:native-namestring
                                            (merge-pathnames
                                             (format nil "~A.dxil" stage)
                                             directory))
                                     (uiop:native-namestring
                                      (merge-pathnames
                                       (format nil "textured_instances.~A.hlsl"
                                               stage)
                                       directory))))))))
             (let ((compiler (or (uiop:getenv "CXX") "c++")))
               (when (tool-available-p compiler "--version")
                 (is eq nil
                     (run-tool
                      (list compiler "-std=c++20" "-fsyntax-only" "-x" "c++"
                            "-I" (uiop:native-namestring
                                  (merge-pathnames "hal/shaderc/fixtures/"
                                                   *root*))
                            (uiop:native-namestring
                             (merge-pathnames "textured_instances.hh"
                                              directory))))))))
        (uiop:delete-directory-tree directory :validate t
                                              :if-does-not-exist :ignore)))))

(define-test names-become-cpp-identifiers
  (is string= "frame_state" (shaderc:snake-identifier 'frame-state))
  (is string= "default_" (shaderc:snake-identifier 'default))
  (is string= "FrameState" (shaderc:camel-identifier 'frame-state))
  (is string= "ProgramBlock" (shaderc:camel-identifier 'program)))

(define-test errors-name-the-file-program-and-stage
  (uiop:with-temporary-file (:pathname source :type "lisp" :keep nil
                             :stream stream :direction :output)
    (write-string "(define-shader broken-vertex
    (:stage :vertex
     :inputs ((index :uint :built-in :vertex-index))
     :outputs ((position :vec4 :built-in :position)))
  (set-output position (vec4 index 0.0 0.0)))
(define-shader-program broken :vertex broken-vertex)
" stream)
    :close-stream
    (let ((condition
            (handler-case
                (let ((shader:*shader-programs* nil))
                  (shaderc:compile-shader-files (list source)))
              (shader:shader-language-error (condition) condition))))
      (true (typep condition 'shader:shader-language-error))
      (is eq :invalid-vector-width
          (shader:shader-language-error-reason condition)))))

(define-test compute-programs-lower-to-every-target
  (uiop:with-temporary-file (:pathname scratch :keep nil)
    (let ((directory (uiop:ensure-directory-pathname
                      (format nil "~A.d" (uiop:native-namestring scratch)))))
      (unwind-protect
           (multiple-value-bind (programs written)
               (shaderc:compile-shader-files (list *compute-example*)
                                             :directory directory)
             (is = 1 (length programs))
             (is equal '("particle_advance.compute.metal"
                         "particle_advance.compute.hlsl"
                         "particle_advance.compute.spv"
                         "particle_advance.compute.wgsl"
                         "particle_advance.json"
                         "particle_advance.hh")
                 (mapcar #'file-namestring written))
             (let* ((header (uiop:read-file-string
                             (merge-pathnames "particle_advance.hh"
                                              directory)))
                    (json (uiop:read-file-string
                           (merge-pathnames "particle_advance.json"
                                            directory)))
                    (spir-v (merge-pathnames "particle_advance.compute.spv"
                                             directory)))
               (true (search "ResourceKind::read_write_storage_buffer, 1,"
                             header))
               (true (search ".compute_entry = \"particle_advance_compute\","
                             header))
               (true (search ".workgroup_size = {64, 1, 1}," header))
               (is eq nil (header-diagnostics
                           (merge-pathnames "particle_advance.hh"
                                            directory)))
               (true (search "\"hlsl\": \"u1, space0\"" json))
               (true (search "\"hlsl_profile\": \"cs_6_0\"" json))
               ;; Vulkan's module folds the families into set 0: the
               ;; read-write buffer keeps buffer binding 1.
               (true (search "\"spirv\": \"set 0, binding 1\"" json))
               (true (search "\"wgsl\": \"group 0, binding 1\"" json))
               (is eq nil (wgsl-program-diagnostics directory))
               (when (tool-available-p "spirv-val" "--version")
                 (is eq nil (run-tool
                             (list "spirv-val" "--target-env" "vulkan1.0"
                                   (uiop:native-namestring spir-v)))))
               (with-metal-compiler
                 (is eq nil
                     (run-tool
                      (xcrun-command
                       "-sdk" "macosx" "metal" "-std=metal4.0" "-c"
                       (uiop:native-namestring
                        (merge-pathnames "particle_advance.compute.metal"
                                         directory))
                       "-o" (uiop:native-namestring
                             (merge-pathnames "compute.air" directory))))))
               (let ((dxc (or (uiop:getenv "LUV_DXC") "dxc")))
                 (when (tool-available-p dxc "--version")
                   (is eq nil
                       (run-tool
                        (list dxc "-HV" "2021" "-WX" "-T" "cs_6_0"
                              "-E" "particle_advance_compute"
                              "-Fo" (uiop:native-namestring
                                     (merge-pathnames "compute.dxil"
                                                      directory))
                              (uiop:native-namestring
                               (merge-pathnames
                                "particle_advance.compute.hlsl"
                                directory)))))))))
        (uiop:delete-directory-tree directory :validate t
                                              :if-does-not-exist :ignore)))))

;;; Every output of a program, through every native tool that is present.

(defun native-output-diagnostics (compiled directory)
  "Compile COMPILED's written MSL, HLSL, and header in DIRECTORY with
Metal, DXC, and the C++ compiler when present.  Return the failures."
  (let ((failures nil)
        (name (shaderc:compiled-program-name compiled))
        (metal-p (not (metal-compiler-unavailable)))
        (dxc (let ((dxc (or (uiop:getenv "LUV_DXC") "dxc")))
               (and (tool-available-p dxc "--version") dxc)))
        (compiler (let ((compiler (or (uiop:getenv "CXX") "c++")))
                    (and (tool-available-p compiler "--version") compiler))))
    (flet ((check (command)
             (let ((failure (run-tool command)))
               (when failure (push failure failures))))
           (file (name) (uiop:native-namestring
                         (merge-pathnames name directory))))
      (dolist (stage (shaderc:compiled-program-stages compiled))
        (let ((stage-name (string-downcase
                           (symbol-name (shaderc:compiled-stage-stage stage)))))
          (when metal-p
            (check (xcrun-command
                    "-sdk" "macosx" "metal" "-std=metal4.0" "-c"
                    (file (format nil "~A.~A.metal" name stage-name))
                    "-o" (file (format nil "~A.~A.air" name stage-name)))))
          (when dxc
            (check (list dxc "-HV" "2021" "-WX"
                         "-T" (luv.hlsl:hlsl-profile
                               (shaderc:compiled-stage-stage stage))
                         "-E" (shaderc:compiled-stage-entry-point stage)
                         "-Fo" (file (format nil "~A.~A.dxil" name stage-name))
                         (file (format nil "~A.~A.hlsl" name stage-name)))))))
      (when compiler
        (check (list compiler "-std=c++20" "-fsyntax-only" "-x" "c++"
                     "-I" (uiop:native-namestring
                           (merge-pathnames "hal/shaderc/fixtures/" *root*))
                     (file (format nil "~A.hh" name))))))
    failures))

(defmacro with-compiled-source ((compiled directory text) &body body)
  "Compile the shader source TEXT's one program into a fresh DIRECTORY,
bind COMPILED to it, and run BODY."
  (let ((source (gensym "SOURCE")) (stream (gensym "STREAM"))
        (scratch (gensym "SCRATCH")))
    `(uiop:with-temporary-file (:pathname ,source :type "lisp" :keep nil
                                :stream ,stream :direction :output)
       (write-string ,text ,stream)
       :close-stream
       (uiop:with-temporary-file (:pathname ,scratch :keep nil)
         (let ((,directory (uiop:ensure-directory-pathname
                            (format nil "~A.d"
                                    (uiop:native-namestring ,scratch)))))
           (unwind-protect
                (let ((,compiled
                        (first (let ((shader:*shader-programs* nil))
                                 (shaderc:compile-shader-files
                                  (list ,source) :directory ,directory)))))
                  ,@body)
             (uiop:delete-directory-tree ,directory :validate t
                                                    :if-does-not-exist
                                                    :ignore)))))))

(define-test uniform-matrices-are-four-column-lanes-in-the-header
  ;; #QEHEEE
  (with-compiled-source (compiled directory "(define-shader camera-vertex
    (:stage :vertex
     :inputs ((index :uint :built-in :vertex-index))
     :outputs ((position :vec4 :built-in :position))
     :resources ((camera :uniform-block :binding 0
                  :members ((view-projection :mat4) (eye :vec4)))
                 (corners :storage-buffer :binding 1 :element :vec4)))
  (set-output position
              (* view-projection (buffer-element corners index))))
(define-shader-program camera :vertex camera-vertex)
")
    (let ((header (uiop:read-file-string
                   (merge-pathnames "camera.hh" directory)))
          (json (uiop:read-file-string
                 (merge-pathnames "camera.json" directory))))
      (true (search "std::array<float, 16> view_projection;" header))
      (true (search "std::array<float, 4> eye;" header))
      (true (search "static_assert(sizeof(Camera) == 80);" header))
      (true (search "\"type\": \"mat4\"," json))
      (true (search "\"offset\": 64" json))
      (is equal nil (native-output-diagnostics compiled directory)))))

(defparameter *struct-example*
  (merge-pathnames "hal/shaderc/examples/particle-swarm.lisp" *root*))

(define-test storage-structures-become-asserted-cpp-structures
  ;; #V16OXI
  (uiop:with-temporary-file (:pathname scratch :keep nil)
    (let ((directory (uiop:ensure-directory-pathname
                      (format nil "~A.d" (uiop:native-namestring scratch)))))
      (unwind-protect
           (let* ((compiled
                    (first (let ((shader:*shader-programs* nil))
                             (shaderc:compile-shader-files
                              (list *struct-example*)
                              :directory directory))))
                  (header (uiop:read-file-string
                           (merge-pathnames "particle_swarm.hh" directory)))
                  (json (uiop:read-file-string
                         (merge-pathnames "particle_swarm.json" directory)))
                  (specification
                    (shader:shader-program-linkage-specification
                     (shaderc:compiled-program-linkage compiled) :compute))
                  (spir-v (merge-pathnames "particle_swarm.spv" directory)))
             (true (search "#include <cstddef>" header))
             (true (search "#include <cstdint>" header))
             (true (search "  struct Particle {
    std::array<float, 4> position;
    std::array<float, 4> velocity;
    std::array<float, 16> orientation;
    std::array<std::int32_t, 2> cell;
    float age;
    std::uint32_t flags;
  };
  static_assert(sizeof(Particle) == 112);" header))
             (true (search "static_assert(offsetof(Particle, flags) == 108);"
                           header))
             (true (search "std::array<float, 16> world;" header))
             (true (search "\"element\": \"particle\"," json))
             (true (search "\"struct\": \"Particle\"," json))
             (true (search "\"stride\": 112" json))
             (true (search "\"structs\": [" json))
             (true (search "\"alignment\": 16," json))
             (is equal nil (native-output-diagnostics compiled directory))
             ;; WGSL's own alignment rules arrive at the host's layout.
             (true (search "struct Particle {
  position: vec4<f32>,
  velocity: vec4<f32>,
  orientation: mat4x4<f32>,
  cell: vec2<i32>,
  age: f32,
  flags: u32,
}"
                           (uiop:read-file-string
                            (merge-pathnames "particle_swarm.compute.wgsl"
                                             directory))))
             (is eq nil (wgsl-program-diagnostics directory))
             ;; Vulkan reads the same layout from the same source.
             (spv:write-spir-v (spv:assemble-shader-specification
                                specification)
                               spir-v)
             (when (tool-available-p "spirv-val" "--version")
               (is eq nil (run-tool
                           (list "spirv-val" "--target-env" "vulkan1.0"
                                 (uiop:native-namestring spir-v))))))
        (uiop:delete-directory-tree directory :validate t
                                              :if-does-not-exist :ignore)))))

(define-test cpp-structure-names-must-not-collide
  (is eq :struct-name
      (handler-case
          (with-compiled-source (compiled directory
                                 "(define-shader-struct frame (origin :vec4))
(define-shader frame-compute
    (:stage :compute
     :workgroup-size (1 1 1)
     :inputs ((thread :uvec3 :built-in :global-invocation-id))
     :resources ((frame :uniform-block :binding 0 :members ((scale :vec4)))
                 (frames :storage-buffer :binding 1 :element frame
                         :access :read-write)))
  (set-buffer-element frames (swizzle thread :x)
                      (make-frame :origin scale)))
(define-shader-program framed :compute frame-compute)
")
            (declare (ignore compiled directory))
            nil)
        (shader:shader-language-error () :struct-name)
        (shaderc:shaderc-error () :struct-name))))

(defparameter *culling-example*
  (merge-pathnames "hal/shaderc/examples/instance-culling.lisp" *root*))

(define-test the-culling-example-compiles-for-every-target
  (with-scratch-directory (directory)
    (let* ((programs (shaderc:compile-shader-files (list *culling-example*)
                                                   :directory directory))
           (linkage (shaderc:compiled-program-linkage (first programs)))
           (specification (shader:shader-program-linkage-specification
                           linkage :compute))
           (header (uiop:read-file-string
                    (merge-pathnames "instance_culling.hh" directory)))
           (metal (uiop:read-file-string
                   (merge-pathnames "instance_culling.compute.metal"
                                    directory)))
           (hlsl (uiop:read-file-string
                  (merge-pathnames "instance_culling.compute.hlsl"
                                   directory)))
           (wgsl (uiop:read-file-string
                  (merge-pathnames "instance_culling.compute.wgsl"
                                   directory)))
           (spir-v (merge-pathnames "instance_culling.spv" directory)))
      (true (search ".workgroup_size = {64, 1, 1}," header))
      (true (search "{\"arguments\", ResourceKind::read_write_storage_buffer, 3,"
                    header))
      ;; The argument record is atomic in Metal, so every access to it is.
      (true (search "device atomic_uint* arguments [[buffer(3)]]" metal))
      (true (search "atomic_fetch_add_explicit(&arguments[" metal))
      (true (search "InterlockedAdd(arguments[" hlsl))
      (true (search "var<storage, read_write> arguments: array<atomic<u32>>;"
                    wgsl))
      (true (search "atomicAdd(&arguments[" wgsl))
      (is eq nil (wgsl-program-diagnostics directory))
      (is eq nil (header-diagnostics
                  (merge-pathnames "instance_culling.hh" directory)))
      (is equal nil (native-diagnostics directory "instance_culling"
                                        "compute"))
      (spv:write-spir-v (spv:assemble-shader-specification specification)
                        spir-v)
      (when (tool-available-p "spirv-val" "--version")
        (is eq nil (run-tool
                    (list "spirv-val" "--target-env" "vulkan1.0"
                          (uiop:native-namestring spir-v))))))))

(define-test texture-kinds-and-storage-textures-reach-the-reflection
  (stage-probe 'kinds-vertex :vertex
               :inputs '((index :uint :built-in :vertex-index))
               :outputs '((position :vec4 :built-in :position)
                          (uv :vec2 :location 0))
               :body '(let* ((x (float index)))
                       (shader:set-output position
                        (shader:vec4 x 0.0 0.0 1.0))
                       (shader:set-output uv (shader:vec2 x x))))
  (stage-probe 'kinds-fragment :fragment
               :inputs '((uv :vec2 :location 0))
               :outputs '((color :vec4 :location 0))
               :resources '((layers :texture-2d-array :binding 0)
                            (cascades :depth-texture-2d-array :binding 1)
                            (sky :texture-cube :binding 2)
                            (volume :texture-3d :binding 3)
                            (heat :read-write-texture-2d :binding 0
                             :format :r32f)
                            (filter :sampler :binding 0))
               :body '(let* ((layer (shader:uint 1.0))
                             (direction (shader:vec3 uv 1.0)))
                       (shader:set-texel heat (shader:uvec2 layer layer)
                        (shader:vec4 1.0 0.0 0.0 0.0))
                       (shader:set-output color
                        (+ (shader:sample layers filter uv layer)
                           (shader:sample-level cascades filter uv layer 0.0)
                           (shader:sample sky filter direction)
                           (shader:sample volume filter direction)))))
  (let* ((compiled (shaderc:compile-shader-program
                    (probe-program :vertex 'kinds-vertex
                                   :fragment 'kinds-fragment)))
         (json (shaderc:program-json compiled))
         (header (shaderc:program-header compiled))
         (fragment (find :fragment (shaderc:compiled-program-stages compiled)
                         :key #'shaderc:compiled-stage-stage)))
    ;; The storage texture is binding 0 of its own family, beside texture 0.
    (dolist (text '("\"kind\": \"texture_2d_array\""
                    "\"kind\": \"depth_texture_2d_array\""
                    "\"kind\": \"texture_cube\""
                    "\"kind\": \"texture_3d\""
                    "\"kind\": \"read_write_texture_2d\""
                    "\"family\": \"storage_texture\""
                    "\"format\": \"r32f\""
                    "\"msl\": \"[[texture(16)]]\""
                    "\"hlsl\": \"u0, space1\""
                    ;; WGSL's storage textures follow the sampled ones in
                    ;; group 1, each with the access the program needs.
                    "\"wgsl\": \"group 1, binding 16\""
                    "\"wgsl_access\": \"write\""))
      (true (search text json)))
    (dolist (text '("ResourceKind::texture_2d_array, 0,"
                    "ResourceKind::depth_texture_2d_array, 1,"
                    "ResourceKind::texture_cube, 2,"
                    "ResourceKind::texture_3d, 3,"
                    "ResourceKind::read_write_texture_2d, 0,"))
      (true (search text header)))
    (true (search "RWTexture2D<float> heat : register(u0, space1);"
                  (hlsl:hlsl-document-source
                   (shaderc:compiled-stage-hlsl fragment))))
    (true (search "@group(1) @binding(16) var heat: texture_storage_2d<r32float, write>;"
                  (wgsl:wgsl-document-source
                   (shaderc:compiled-stage-wgsl fragment))))
    (with-scratch-directory (directory)
      (shaderc:write-compiled-program compiled directory)
      (is eq nil (header-diagnostics
                  (merge-pathnames "probe_program.hh" directory)))
      (is equal nil (native-diagnostics directory "probe_program"
                                        "fragment")))))

(define-test scalar-products-scale-a-vector-in-spir-v
  ;; (* 2.0 (dot n v) n) multiplies two floats before scaling the vector;
  ;; the first step once took the whole product's vector type.
  (let ((specification
          (stage-probe 'reflect-fragment :fragment
                       :inputs '((n :vec3 :location 0)
                                 (v :vec3 :location 1))
                       :outputs '((color :vec4 :location 0))
                       :body '(shader:set-output color
                               (shader:vec4 (- (* 2.0 (shader:dot n v) n) v)
                                1.0)))))
    (with-scratch-directory (directory)
      (let ((path (ensure-directories-exist
                   (merge-pathnames "reflect.spv" directory))))
        (spv:write-spir-v (spv:assemble-shader-specification specification)
                          path)
        (when (tool-available-p "spirv-val" "--version")
          (is eq nil (run-tool
                      (list "spirv-val" "--target-env" "vulkan1.0"
                            (uiop:native-namestring path)))))))))

(define-test let-forms-bind-wherever-an-expression-goes
  ;; LET* in expression position -- an argument, a conditional's arm, and
  ;; two siblings reusing one local name, as abstractions expand to -- binds
  ;; each local once, and nested forms never collide in any target.
  (let ((specification
          (stage-probe 'let-anywhere-fragment :fragment
                       :inputs '((p :vec3 :location 0))
                       :outputs '((color :vec4 :location 0))
                       :body '(shader:set-output color
                               (shader:vec4
                                (+ (let* ((d (shader:dot p p))
                                          (s (sqrt d)))
                                     (* s s))
                                   (let* ((d (shader:dot p (shader:vec3 1.0 0.0 0.0))))
                                     d))
                                (if (> (shader:swizzle p :x) 0.0)
                                    (let* ((h (* 2.0 (shader:swizzle p :y))))
                                      (+ h h))
                                    0.0)
                                (max (let* ((q (* p 0.5)))
                                       (shader:swizzle q :z))
                                     0.25)
                                1.0)))))
    (true (typep (shader:shader-assignment-value
                  (first (shader:shader-specification-statements
                          specification)))
                 'shader:shader-expression))
    (let ((msl (luv.msl:msl-document-source
                (luv.msl:compile-msl specification)))
          (hlsl (hlsl:hlsl-document-source (hlsl:compile-hlsl specification))))
      (dolist (source (list msl hlsl))
        ;; Two locals named D, renamed apart, each declared exactly once.
        (true (search "let_1_1_d" source))
        (true (search "let_" source))
        (true (null (search "let_1_1_d =" source
                            :start2 (1+ (or (search "let_1_1_d =" source)
                                            0)))))))
    (with-scratch-directory (directory)
      (let ((path (ensure-directories-exist
                   (merge-pathnames "let.spv" directory))))
        (spv:write-spir-v (spv:assemble-shader-specification specification)
                          path)
        (when (tool-available-p "spirv-val" "--version")
          (is eq nil (run-tool
                      (list "spirv-val" "--target-env" "vulkan1.0"
                            (uiop:native-namestring path)))))))))

(define-test conditional-work-stays-in-its-arm
  ;; A value IF owns the work in both arms, including inlined function
  ;; locals. Hoisting those locals computes both materials at every pixel.
  (shader:define-shader-function guarded-root (x)
    (let* ((root (sqrt x))) (+ root root)))
  (let* ((specification
           (stage-probe 'guarded-fragment :fragment
                        :inputs '((x :float :location 0))
                        :outputs '((color :float :location 0))
                        :body '(shader:set-output color
                                (if (> x 0.0)
                                    (guarded-root x)
                                    (let* ((wave (sin x))) (* wave wave))))))
         (sources (list (luv.msl:msl-document-source
                         (luv.msl:compile-msl specification))
                        (hlsl:hlsl-document-source
                         (hlsl:compile-hlsl specification))
                        (wgsl:wgsl-document-source
                         (wgsl:compile-wgsl specification)))))
    (dolist (source sources)
      ;; Check control dependence, not generated variable names or spacing.
      (let ((branch (search "if (" source))
            (root (search "sqrt(" source))
            (alternative (search "else" source))
            (wave (search "sin(" source)))
        (true (and branch root alternative wave
                   (< branch root alternative wave)))))
    (let* ((module (spv:shader-lowering-module
                    (shader:lower-shader-specification :spir-v specification)))
           (blocks (spv:spir-v-function-basic-blocks
                    (first (spv:spir-v-module-function-definitions module)))))
      ;; The entry block must choose an arm before evaluating either root
      ;; or sine. The values join through a PHI, not an eager OpSelect.
      (false (find "EXT-INST" (spv:spir-v-basic-block-instructions
                              (first blocks))
                   :key (lambda (instruction)
                          (symbol-name (spv:instruction-name instruction)))
                   :test #'string=))
      (true (find "PHI" (loop for block in blocks append
                              (mapcar (lambda (instruction)
                                        (symbol-name (spv:instruction-name instruction)))
                                      (spv:spir-v-basic-block-instructions block)))
                  :test #'string=)))))

(define-test conditional-scopes-compose-with-folds
  ;; Conditions in count, initial, UNTIL, and update exercise distinct CFG
  ;; edges. Reusing a function argument after an IF catches cached values
  ;; escaping their defining branch into a sibling or enclosing scope.
  (shader:define-shader-function branch-reuse (x flag)
    (+ (if flag (let* ((a (* x x))) (+ a x)) x) x))
  (shader:define-shader-function fold-reuse (x)
    (+ (shader:counted-fold (i 2.0 sum 0.0) (+ sum x)) x))
  (stage-probe 'scope-vertex :vertex
               :inputs '((index :uint :built-in :vertex-index))
               :outputs '((position :vec4 :built-in :position)
                          (x :float :location 0))
               :body '(let* ((p (float index)))
                       (shader:set-output position (shader:vec4 p 0.0 0.0 1.0))
                       (shader:set-output x p)))
  (let* ((specification
           (stage-probe 'scope-fragment :fragment
                        :inputs '((x :float :location 0))
                        :outputs '((color :float :location 0))
                        :body
                        '(shader:set-output color
                          (+ (branch-reuse (let* ((r (sqrt (abs x)))) (+ r 1.0))
                                           (> x 1.0))
                             (if (> x 0.0)
                                 (fold-reuse (let* ((r (sqrt x))) (+ r 1.0)))
                                 0.0)
                             (shader:counted-fold
                                 (i (if (> x 2.0) 3.0 2.0)
                                    sum (if (> x 0.0) 1.0 4.0)
                                    :until (if (> i 0.0)
                                               (let* ((s (* sum sum))) (> s 30.0))
                                               (> sum 50.0)))
                               (if (> x i)
                                   (shader:counted-fold (j 2.0 inner sum)
                                     (+ inner j))
                                   (let* ((s (* sum 0.5))) (+ s i))))))))
         (compiled (shaderc:compile-shader-program
                    (probe-program :vertex 'scope-vertex
                                   :fragment 'scope-fragment))))
    (with-scratch-directory (directory)
      (shaderc:write-compiled-program compiled directory)
      (is equal nil (native-diagnostics directory "probe_program" "fragment"))
      (is eq nil (wgsl-program-diagnostics directory))
      (let ((path (merge-pathnames "scope.spv" directory)))
        (spv:write-spir-v (spv:assemble-shader-specification specification) path)
        (when (tool-available-p "spirv-val" "--version")
          (is eq nil (run-tool
                      (list "spirv-val" "--target-env" "vulkan1.0"
                            (uiop:native-namestring path)))))))))

(define-test scalar-splats-compile-for-each-kind-and-width
  (stage-probe 'splat-vertex :vertex
               :outputs '((position :vec4 :built-in :position))
               :body '(shader:set-output position (shader:vec4 1.0)))
  (loop for (constructors scalar)
          in '(((shader:vec2 shader:vec3 shader:vec4) (sin (shader:swizzle x :x)))
               ((shader:ivec2 shader:ivec3 shader:ivec4) (shader:int -7))
               ((shader:uvec2 shader:uvec3 shader:uvec4) (shader:uint #xffffffff))
               ((shader:bvec2 shader:bvec3 shader:bvec4) (> (shader:swizzle x :x) 0.0)))
        do (loop for constructor in constructors
                 for width from 2
                 for specification =
                   (stage-probe
                    'splat-fragment :fragment
                    :resources '((frame :uniform-block :binding 0
                                  :members ((x :vec4))))
                    :outputs '((color :vec4 :location 0))
                    :body `(shader:set-output color
                            (shader:vec4
                             (float (shader:swizzle (,constructor ,scalar) :x)))))
                 for compiled =
                   (shaderc:compile-shader-program
                    (probe-program :vertex 'splat-vertex :fragment 'splat-fragment))
                 do
                    (let* ((instructions
                             (spv:lower-spir-v (spv:shader-module specification)))
                           (constructs
                             (remove-if-not
                              (lambda (instruction)
                                (eq 'spv::composite-construct
                                    (spv:instruction-name instruction)))
                              instructions)))
                      ;; The scalar's value ID is reused, not evaluated once
                      ;; per lane. This also catches missing splat operands.
                      (true
                       (some (lambda (instruction)
                               (let ((ids (cdddr (spv:instruction-form instruction))))
                                 (and (= width (length ids))
                                      (every (lambda (id) (eq id (first ids))) ids))))
                             constructs)))
                    (with-scratch-directory (directory)
                      (shaderc:write-compiled-program compiled directory)
                      (is equal nil (native-diagnostics directory "probe_program"
                                                        "fragment"))
                      (is eq nil (wgsl-program-diagnostics directory))
                      (when (tool-available-p "spirv-val" "--version")
                        (is eq nil
                            (run-tool
                             (list "spirv-val"
                                   (uiop:native-namestring
                                    (merge-pathnames "probe_program.fragment.spv"
                                                     directory)))))))))
  ;; Splat syntax does not silently convert kinds or truncate a vector.
  (loop for (type form) in '((:uvec3 (shader:uvec3 1.0))
                             (:vec3 (shader:vec3 (shader:int 1)))
                             (:vec3 (shader:vec3 (shader:vec2 1.0))))
        do (true (failure-reason
                  (lambda ()
                    (stage-probe 'bad-splat :fragment
                                 :outputs `((color ,type :location 0))
                                 :body `(shader:set-output color ,form)))))))

(define-test shader-functions-expand-current-abstractions
  (shader:define-shader-abstraction squared-offset (x)
    `(let* ((shifted (+ ,x 1.25))) (* shifted shifted)))
  (shader:define-shader-function abstracted-square (x)
    (squared-offset x))
  (flet ((source ()
           (luv.msl:msl-document-source
            (luv.msl:compile-msl
             (stage-probe 'abstracted-fragment :fragment
                          :inputs '((x :float :location 0))
                          :outputs '((color :float :location 0))
                          :body '(shader:set-output color (abstracted-square x)))))))
    (true (search "1.25f" (source)))
    ;; Expand at specialization, not at the function's definition: live
    ;; replacement of a source abstraction changes its callers too.
    (shader:define-shader-abstraction squared-offset (x)
      `(let* ((shifted (+ ,x 2.75))) (* shifted shifted)))
    (true (search "2.75f" (source)))
    (false (search "1.25f" (source)))))

(define-test wgsl-if-guards-expression-only-memory-reads
  (let* ((specification
           (stage-probe
            'guarded-read :fragment
            :inputs '((index :uint :location 0 :interpolation :flat))
            :resources '((words :storage-buffer :binding 0 :element :uint))
            :outputs '((color :uint :location 0))
            :body '(shader:set-output color
                    (if (< index (shader:uint 8))
                        (shader:buffer-element words index)
                        (shader:uint 0)))))
         (source (wgsl:wgsl-document-source (wgsl:compile-wgsl specification)))
         (branch (search "if (" source))
         (load (search "words[" source))
         (alternative (search "else" source)))
    (true (and branch load alternative (< branch load alternative)))
    (false (search "select(" source))))

(shader:define-shader signed-mod-compute
    (:stage :compute :workgroup-size (1 1 1)
     :inputs ((id :uvec3 :built-in :global-invocation-id))
     :resources ((inputs :storage-buffer :binding 0 :element :ivec2)
                 (outputs :storage-buffer :binding 1 :element :ivec4
                          :access :read-write)))
  (let* ((i (shader:swizzle id :x))
         (pair (shader:buffer-element inputs i))
         (a (shader:swizzle pair :x))
         (b (shader:swizzle pair :y)))
    (shader:set-buffer-element
     outputs i
     (shader:ivec4 (mod a b) (rem a b)
                   (mod pair (shader:ivec2 b (if (> b (shader:int 0))
                                               (shader:int -7)
                                               (shader:int 7))))))))

(define-test signed-mod-does-not-overflow-its-correction
  (let ((compiled
          (shaderc:compile-shader-program
           (shader:make-shader-program 'signed-mod '(:compute signed-mod-compute)))))
    (with-scratch-directory (directory)
      (shaderc:write-compiled-program compiled directory)
      (is equal nil (native-diagnostics directory "signed_mod" "compute"))
      (is eq nil (wgsl-program-diagnostics directory))
      (when (apply #'tool-available-p (xcrun-command "--find" "swiftc"))
        (let ((runner (uiop:native-namestring (merge-pathnames "signed-mod" directory))))
          (is eq nil
              (run-tool
               (xcrun-command
                "swiftc" (uiop:native-namestring
                          (merge-pathnames "hal/shaderc/fixtures/signed-mod.swift" *root*))
                "-o" runner)))
          (multiple-value-bind (output errors status)
              (uiop:run-program
               (list runner (uiop:native-namestring
                             (merge-pathnames "signed_mod.compute.metal" directory)))
               :output :string :error-output :string :ignore-error-status t)
            (if (= status 77)
                (format t "~&Skipping signed MOD execution: no Metal device.~%")
                (is equal '(0 "") (list status errors) "~A" output))))))))

(shader:define-shader compute-loops-and-clz
    (:stage :compute
     :workgroup-size (64 1 1)
     :math-mode :precise
     :inputs ((id :uvec3 :built-in :global-invocation-id))
     :resources ((heights :storage-buffer :binding 0 :element :float)
                 (links :storage-buffer :binding 1 :element :uint
                        :access :read-write)
                 (best :storage-buffer :binding 2 :element :uint
                       :access :read-write)
                 (out :storage-buffer :binding 3 :element :float
                      :access :read-write)))
  (let* ((i (shader:swizzle id :x))
         (none (shader:uint #xffffffff))
         (h0 (shader:buffer-element heights i)))
    (shader:let-vars ((cur i) (acc h0))
      (shader:while (/= cur none)
        (let* ((next (shader:buffer-element links cur))
               (order (- (shader:uint 31)
                         (shader:count-leading-zeros
                          (max cur (shader:uint 1)))))
               (vec-clz (shader:count-leading-zeros
                         (shader:uvec2 cur order))))
          (if (= next cur)
              (progn
                (shader:set-var acc (+ acc (* (float (shader:swizzle vec-clz :x))
                                              0.25)))
                (break))
              (progn
                (shader:set-buffer-element links cur i)
                (shader:set-var acc (+ acc (shader:buffer-element heights next)))
                (shader:set-var cur next)))))
      ;; Unbounded CAS retry loop using (while t ... (break)).
      (shader:let-vars ((old (shader:buffer-element best (shader:uint 0))))
        (shader:while t
          (when (= old i)
            (break))
          (when (and (/= old none)
                     (< (shader:buffer-element heights old) h0))
            (break))
          (let* ((prev (shader:atomic-compare-exchange
                        best (shader:uint 0) old i)))
            (if (= prev old)
                (break)
                (shader:set-var old prev)))))
      (shader:set-buffer-element out i acc))))

(define-test compute-loops-clz-and-precise-math-compile-for-every-target
  (let* ((program (shader:make-shader-program
                   'compute-loops '(:compute compute-loops-and-clz)))
         (compiled (shaderc:compile-shader-program program))
         (json (shaderc:program-json compiled))
         (header (shaderc:program-header compiled))
         (stage (first (shaderc:compiled-program-stages compiled)))
         (msl (luv.msl:msl-document-source (shaderc:compiled-stage-msl stage)))
         (hlsl (hlsl:hlsl-document-source (shaderc:compiled-stage-hlsl stage)))
         (wgsl (wgsl:wgsl-document-source (shaderc:compiled-stage-wgsl stage)))
         (spv-module (spv:shader-lowering-module
                      (shader:lower-shader-specification
                       :spir-v (compute-loops-and-clz)))))
    (true (search "\"precise_math\": true" json))
    (true (search ".precise_math = true," header))
    (true (search "#pragma clang fp contract(off)" msl))
    (true (search "clz(" msl))
    (true (search "while (" msl))
    (true (search "else {" msl))
    (true (search "firstbithigh(" hlsl))
    (true (search "while (" hlsl))
    (true (search "countLeadingZeros(" wgsl))
    (true (search "loop {" wgsl))
    ;; Precise math decorates SPIR-V float ops with NoContraction.
    (true (some (lambda (annotation)
                  (and (consp annotation)
                       (eq 'spv::decorate (first annotation))
                       (member 'spv::no-contraction annotation)))
                (spv:spir-v-module-annotations spv-module)))
    (with-scratch-directory (directory)
      (shaderc:write-compiled-program compiled directory)
      (is eq nil (header-diagnostics
                  (merge-pathnames "compute_loops.hh" directory)))
      (is equal nil (native-diagnostics directory "compute_loops" "compute"))
      (is eq nil (wgsl-program-diagnostics directory))
      (when (tool-available-p "spirv-val" "--version")
        (is eq nil (run-tool
                    (list "spirv-val" "--target-env" "vulkan1.0"
                          (uiop:native-namestring
                           (merge-pathnames "compute_loops.compute.spv"
                                            directory)))))))))

(define-test loop-and-mutable-var-errors-are-rejected
  (fail (shader:parse-shader-specification
         'break-outside-loop
         '(:stage :compute :workgroup-size (1 1 1))
         '((break)))
        shader:shader-language-error)
  (fail (shader:parse-shader-specification
         'set-immutable-binding
         '(:stage :compute :workgroup-size (1 1 1))
         '((let* ((x (shader:uint 0)))
             (shader:set-var x (shader:uint 1)))))
        shader:shader-language-error)
  (fail (shader:parse-shader-specification
         'barrier-in-divergent-while
         '(:stage :compute :workgroup-size (64 1 1)
           :inputs ((id :uvec3 :built-in :global-invocation-id)))
         '((shader:let-vars ((k (shader:swizzle id :x)))
             (shader:while (> k (shader:uint 0))
               (shader:workgroup-barrier)
               (shader:set-var k (- k (shader:uint 1)))))))
        shader:shader-language-error))

(defun count-substring (needle haystack)
  (loop with step = (length needle)
        for position = (search needle haystack)
          then (search needle haystack :start2 (+ position step))
        while position
        count t))

(define-test reused-abstraction-arguments-invent-let-bindings
  ;; A compound argument spliced multiple times into an abstraction's
  ;; expansion must be evaluated once via an invented LET* rather than
  ;; duplicated, while single-use lazy guards and branch-local reuses keep
  ;; their control dependence intact.
  (shader:define-shader-abstraction triple-splice (v)
    `(+ (* ,v ,v) ,v))
  (shader:define-shader-abstraction guarded-double (flag v)
    `(if ,flag (+ ,v ,v) 0.0))
  (shader:define-shader-abstraction lazy-only-where (test zero body)
    `(if ,test ,body ,zero))
  (let* ((specification
           (stage-probe 'abstraction-binding-fragment :fragment
                        :inputs '((x :float :location 0))
                        :outputs '((color :float :location 0))
                        :body '(shader:set-output color
                                (+ (triple-splice (+ (sin x) 1.0))
                                   (guarded-double (> x 0.0) (sqrt x))
                                   (lazy-only-where (< x 0.0) 0.0 (cos x))))))
         (sources (list (luv.msl:msl-document-source
                         (luv.msl:compile-msl specification))
                        (hlsl:hlsl-document-source
                         (hlsl:compile-hlsl specification))
                        (wgsl:wgsl-document-source
                         (wgsl:compile-wgsl specification)))))
    (dolist (source sources)
      (is = 1 (count-substring "sin(" source))
      (is = 1 (count-substring "sqrt(" source))
      (is = 1 (count-substring "cos(" source))
      ;; guarded-double must bind (sqrt x) inside the (> x 0.0) arm.
      (let ((branch (search "if (" source))
            (root (search "sqrt(" source))
            (alternative (search "else" source)))
        (true (and branch root alternative (< branch root alternative)))))
    ;; SPIR-V also emits sin, sqrt, and cos once each.
    (let* ((module (spv:shader-lowering-module
                    (shader:lower-shader-specification :spir-v specification)))
           (instructions (spv:lower-spir-v module)))
      (is = 3 (count "EXT-INST" instructions
                     :key (lambda (instruction)
                            (symbol-name (spv:instruction-name instruction)))
                     :test #'string=)))))

(define-test nested-shader-functions-bind-reused-parameters-once
  ;; Nested calls to a multi-use shader function (like a pairwise reduction)
  ;; must bind non-trivial parameters once instead of expanding exponentially.
  (shader:define-shader-function pick-nearer (a b)
    (shader:mix a b (shader:step (shader:swizzle a :z) (shader:swizzle b :z))))
  (shader:define-shader-function fold-uses-param (v)
    (shader:counted-fold (i 3.0 acc 0.0) (+ acc v)))
  (let* ((taps (loop for k from 0 below 6
                     collect `(shader:vec3 (sin (+ x ,(float k)))
                                           (cos (+ x ,(float k)))
                                           (abs (- x ,(float k))))))
         (reduced (reduce (lambda (a b) `(pick-nearer ,a ,b)) taps))
         (specification
           (stage-probe 'nested-fn-fragment :fragment
                        :inputs '((x :float :location 0))
                        :outputs '((color :vec4 :location 0))
                        :body `(let* ((best ,reduced)
                                      (total (fold-uses-param (sqrt (abs x)))))
                                 (shader:set-output color
                                                    (shader:vec4 best total)))))
         (sources (list (luv.msl:msl-document-source
                         (luv.msl:compile-msl specification))
                        (hlsl:hlsl-document-source
                         (hlsl:compile-hlsl specification))
                        (wgsl:wgsl-document-source
                         (wgsl:compile-wgsl specification)))))
    (dolist (source sources)
      ;; Exactly 6 sin/cos calls (one per tap), never 2^5 duplicated copies.
      (is = 6 (count-substring "sin(" source))
      (is = 6 (count-substring "cos(" source))
      ;; fold-uses-param hoists (sqrt (abs x)) out of the loop.
      (let ((root (search "sqrt(" source))
            (loop-start (search "for (" source)))
        (true (and root loop-start (< root loop-start)))))
    (stage-probe 'nested-fn-vertex :vertex
                 :inputs '((index :uint :built-in :vertex-index))
                 :outputs '((position :vec4 :built-in :position)
                            (x :float :location 0))
                 :body '(let* ((p (float index)))
                          (shader:set-output position (shader:vec4 p 0.0 0.0 1.0))
                          (shader:set-output x p)))
    (let ((compiled (shaderc:compile-shader-program
                     (probe-program :vertex 'nested-fn-vertex
                                    :fragment 'nested-fn-fragment))))
      (with-scratch-directory (directory)
        (shaderc:write-compiled-program compiled directory)
        (is equal nil (native-diagnostics directory "probe_program" "fragment"))
        (is eq nil (wgsl-program-diagnostics directory))
        (let ((spv-path (merge-pathnames "probe_program.fragment.spv" directory)))
          (when (tool-available-p "spirv-val" "--version")
            (is eq nil (run-tool
                        (list "spirv-val" "--target-env" "vulkan1.0"
                              (uiop:native-namestring spv-path))))))))))

(define-test shaderc-compact-and-write-if-changed
  (let* ((shader:*emit-unannotated-comments* nil)
         (compiled (shaderc:compile-shader-program
                    (shader:make-shader-program
                     'compact-probe '(:compute compute-loops-and-clz))))
         (stage (first (shaderc:compiled-program-stages compiled)))
         (msl (luv.msl:msl-document-source (shaderc:compiled-stage-msl stage))))
    (false (search "This numeric value has no quantity annotation." msl))
    (with-scratch-directory (directory)
      (shaderc:write-compiled-program compiled directory)
      (let* ((header (merge-pathnames "compact_probe.hh" directory))
             (before (file-write-date header)))
        (sleep 1)
        (shaderc:write-compiled-program compiled directory)
        (is = before (file-write-date header))))))

(shader:define-shader-struct helper-pair
  (a :float)
  (b :float))

(define-test outlined-gpu-helper-functions-lower-across-all-backends
  ;; Repeated pure shader functions are emitted once as GPU helper functions
  ;; in callee-before-caller order across MSL, HLSL, WGSL, and SPIR-V,
  ;; supporting polymorphism, parameter shadowing, structs, branches, and folds.
  (shader:define-shader-function wave-hash-probe (p)
    (let* ((p3 (shader:fract (* (shader:vec3 (shader:swizzle p :x)
                                             (shader:swizzle p :y)
                                             (shader:swizzle p :x))
                                0.1031)))
           (d (shader:dot p3 (+ (shader:swizzle p3 :yzx)
                                (shader:vec3 33.33 33.33 33.33))))
           (p3 (+ p3 (shader:vec3 d d d))))
      (shader:fract (* (+ (shader:swizzle p3 :x) (shader:swizzle p3 :y))
                       (shader:swizzle p3 :z)))))
  (shader:define-shader-function wave-octave-probe (p)
    (let* ((cell (shader:floor p))
           (f (shader:fract p))
           (a (wave-hash-probe cell))
           (b (wave-hash-probe (+ cell (shader:vec2 1.0 0.0))))
           (c (wave-hash-probe (+ cell (shader:vec2 0.0 1.0))))
           (d (wave-hash-probe (+ cell (shader:vec2 1.0 1.0)))))
      (shader:mix (shader:mix a b (shader:swizzle f :x))
                  (shader:mix c d (shader:swizzle f :x))
                  (shader:swizzle f :y))))
  ;; Polymorphic helper called with both :float and :vec3, plus parameter rebind.
  (shader:define-shader-function poly-curve-probe (v)
    (let* ((v (abs v))
           (sq (* v v))
           (v (+ (* sq 0.75) (* v 0.25))))
      (+ (* v 0.5) (* sq 0.5))))
  ;; Struct-in / struct-out helper with a conditional and counted-fold.
  (shader:define-shader-function step-pair-probe (pair)
    (let* ((start (helper-pair-a pair))
           (limit (helper-pair-b pair))
           (sum (shader:counted-fold (i 3.0 acc start)
                  (if (< acc limit) (+ acc (* 0.25 (+ i 1.0))) acc))))
      (make-helper-pair :a sum :b (+ limit 0.5))))
  (let* ((fragment
           (stage-probe
            'outlined-helper-fragment :fragment
            :inputs '((uv :vec2 :location 0))
            :outputs '((color :vec4 :location 0))
            :body
            '(let* (;; Deliberately shadow helper name as a local variable (Lisp-2).
                    (wave-octave-probe (+ (wave-octave-probe uv)
                                          (wave-octave-probe (* uv 2.0))
                                          (wave-octave-probe (* uv 4.0))))
                    (f1 (poly-curve-probe wave-octave-probe))
                    (f2 (poly-curve-probe (* wave-octave-probe 0.5)))
                    (v1 (poly-curve-probe (shader:vec3 f1 f2 0.5)))
                    (v2 (poly-curve-probe (shader:vec3 f2 f1 0.25)))
                    (p1 (step-pair-probe (make-helper-pair :a f1 :b 1.5)))
                    (p2 (step-pair-probe p1)))
               (shader:set-output
                color
                (shader:vec4 (+ v1 v2) (helper-pair-a p2))))))
         (vertex
           (stage-probe
            'outlined-helper-vertex :vertex
            :inputs '((index :uint :built-in :vertex-index))
            :outputs '((position :vec4 :built-in :position)
                       (uv :vec2 :location 0))
            :body '(let* ((p (float index)))
                     (shader:set-output position (shader:vec4 p 0.0 0.0 1.0))
                     (shader:set-output uv (shader:vec2 p p)))))
         (msl (luv.msl:msl-document-source (luv.msl:compile-msl fragment)))
         (hlsl (hlsl:hlsl-document-source (hlsl:compile-hlsl fragment)))
         (wgsl (wgsl:wgsl-document-source (wgsl:compile-wgsl fragment)))
         (spv-module (spv:shader-lowering-module
                      (shader:lower-shader-specification :spir-v fragment))))
    (declare (ignore vertex))
    ;; Callee (wave_hash_probe) must be emitted before caller (wave_octave_probe),
    ;; and both specializations of poly_curve_probe plus step_pair_probe must exist.
    (dolist (source (list msl hlsl wgsl))
      (let ((hash-pos (search "shader_fn_wave_hash_probe(" source))
            (oct-pos (search "shader_fn_wave_octave_probe(" source)))
        (true (and hash-pos oct-pos (< hash-pos oct-pos))))
      (true (search "shader_fn_poly_curve_probe_1(" source))
      (true (search "shader_fn_poly_curve_probe_2(" source))
      (true (search "shader_fn_step_pair_probe(" source)))
    ;; SPIR-V module contains multiple OpFunction definitions (helpers + main)
    ;; and OpFunctionCall instructions.
    (true (> (length (spv:spir-v-module-function-definitions spv-module)) 4))
    (true (some (lambda (instruction)
                  (string= "FUNCTION-CALL"
                           (symbol-name (spv:instruction-name instruction))))
                (spv:lower-spir-v spv-module)))
    ;; Full backend validation (xcrun metal, wgsl-validate, spirv-val).
    (let ((compiled (shaderc:compile-shader-program
                     (probe-program :vertex 'outlined-helper-vertex
                                    :fragment 'outlined-helper-fragment))))
      (with-scratch-directory (directory)
        (shaderc:write-compiled-program compiled directory)
        (is equal nil (native-diagnostics directory "probe_program" "fragment"))
        (is eq nil (wgsl-program-diagnostics directory))
        (let ((spv-path (merge-pathnames "probe_program.fragment.spv" directory)))
          (when (tool-available-p "spirv-val" "--version")
            (is eq nil (run-tool
                        (list "spirv-val" "--target-env" "vulkan1.0"
                              (uiop:native-namestring spv-path))))))))))

(define-test non-outlineable-shader-functions-stay-inlined
  ;; Functions taking opaque resources (textures/samplers) cannot be outlined
  ;; as value helpers and must remain cleanly inlined.
  (shader:define-shader-function opaque-sample-probe (tex smp uv)
    (let* ((a (shader:sample tex smp uv))
           (b (shader:sample tex smp (+ uv (shader:vec2 0.01 0.0))))
           (c (shader:sample tex smp (+ uv (shader:vec2 0.0 0.01)))))
      (* (+ a (+ b c)) 0.3333)))
  (let* ((fragment
           (stage-probe
            'non-outlineable-fragment :fragment
            :inputs '((uv :vec2 :location 0))
            :outputs '((color :vec4 :location 0))
            :resources '((tex :texture-2d :set 0 :binding 0)
                         (smp :sampler :set 0 :binding 1))
            :body '(let* ((r1 (opaque-sample-probe tex smp uv))
                          (r2 (opaque-sample-probe tex smp (* uv 2.0))))
                     (shader:set-output color (* (+ r1 r2) 0.5)))))
         (msl (luv.msl:msl-document-source (luv.msl:compile-msl fragment))))
    (is eq nil (shader:shader-specification-helper-functions fragment))
    (false (search "shader_fn_opaque_sample_probe" msl))))

(define-test spliced-shader-specification-preserves-and-disambiguates-helpers
  ;; Manually splicing two parsed specifications (even omitting :helper-functions
  ;; and when both stages independently outlined the same shader function) must
  ;; retain every referenced helper and disambiguate colliding names cleanly.
  (shader:define-shader-function splice-curve-probe (x)
    (let* ((a (abs x))
           (b (* a a))
           (c (+ (* b 0.65) (* a 0.35))))
      (+ (* c 0.5) (* b 0.5) 0.1)))
  (let* ((part-a
           (stage-probe
            'splice-part-a :fragment
            :inputs '((uv :vec2 :location 0))
            :outputs '((color :vec4 :location 0))
            :body '(let* ((v (+ (splice-curve-probe (shader:swizzle uv :x))
                                (splice-curve-probe (shader:swizzle uv :y)))))
                     (shader:set-output color (shader:vec4 v v v 1.0)))))
         (part-b
           (stage-probe
            'splice-part-b :fragment
            :inputs '((extra-uv :vec2 :location 1))
            :outputs '((motion :vec2 :location 1))
            :body '(let* ((mx (splice-curve-probe (shader:swizzle extra-uv :x)))
                          (my (splice-curve-probe (shader:swizzle extra-uv :y))))
                     (shader:set-output motion (shader:vec2 mx my)))))
         (spliced
           (make-instance
            'shader:shader-specification
            :name 'spliced-helper-fragment :stage :fragment
            :inputs (append (shader:shader-specification-inputs part-a)
                            (shader:shader-specification-inputs part-b))
            :outputs (append (shader:shader-specification-outputs part-a)
                             (shader:shader-specification-outputs part-b))
            :bindings (append (shader:shader-specification-bindings part-a)
                              (shader:shader-specification-bindings part-b))
            :statements (append (shader:shader-specification-statements part-a)
                                (shader:shader-specification-statements part-b))))
         (vertex
           (stage-probe
            'spliced-helper-vertex :vertex
            :inputs '((index :uint :built-in :vertex-index))
            :outputs '((position :vec4 :built-in :position)
                       (uv :vec2 :location 0)
                       (extra-uv :vec2 :location 1))
            :body '(let* ((p (float index)))
                     (shader:set-output position (shader:vec4 p 0.0 0.0 1.0))
                     (shader:set-output uv (shader:vec2 p p))
                     (shader:set-output extra-uv (shader:vec2 p p)))))
         (msl (luv.msl:msl-document-source (luv.msl:compile-msl spliced)))
         (hlsl (hlsl:hlsl-document-source (hlsl:compile-hlsl spliced)))
         (wgsl (wgsl:wgsl-document-source (wgsl:compile-wgsl spliced)))
         (spv-module (spv:shader-lowering-module
                      (shader:lower-shader-specification :spir-v spliced))))
    (declare (ignore vertex))
    (setf (fdefinition 'spliced-helper-fragment) (lambda () spliced))
    (is = 2 (length (shader:shader-specification-helper-functions spliced)))
    (dolist (source (list msl hlsl wgsl))
      (true (search "shader_fn_splice_curve_probe(" source))
      (true (search "shader_fn_splice_curve_probe_2(" source)))
    (is = 3 (length (spv:spir-v-module-function-definitions spv-module)))
    (let ((compiled
            (shaderc:compile-shader-program
             (probe-program :vertex 'spliced-helper-vertex
                            :fragment 'spliced-helper-fragment))))
      (with-scratch-directory (directory)
        (shaderc:write-compiled-program compiled directory)
        (is equal nil (native-diagnostics directory "probe_program" "fragment"))
        (is eq nil (wgsl-program-diagnostics directory))
        (let ((spv-path (merge-pathnames "probe_program.fragment.spv" directory)))
          (when (tool-available-p "spirv-val" "--version")
            (is eq nil (run-tool
                        (list "spirv-val" "--target-env" "vulkan1.0"
                              (uiop:native-namestring spv-path))))))))))

(define-test shaderc-compiles-and-reflects-dimensional-shader-files
  (with-scratch-directory (directory)
    (let ((source-path (merge-pathnames "dimensional-probe.lisp" directory))
          (out-dir (merge-pathnames "out/" directory)))
      (ensure-directories-exist source-path)
      (with-open-file (stream source-path :direction :output
                                          :if-exists :supersede)
        (write-string
         "(define-quantity-kind :shaderc-rate :dimension ((:length 1) (:duration -1)))
(define-quantity-kind :shaderc-wave-number :dimension ((:length -1)))
(define-unit :shaderc-year :reference :second :magnitude 31557600
  :quantity-kind :duration)
(define-quantity :shaderc-elevation :kind :length :character :point)
(define-quantity :shaderc-spacing :kind :length)
(define-quantity :shaderc-uplift :kind :shaderc-rate)
(define-quantity :shaderc-wave-vector :kind :shaderc-wave-number
  :components (:shaderc-wave-x :shaderc-wave-y))

(define-shader-struct shaderc-budget
  (exported :float :quantity :shaderc-spacing :unit :metre)
  (drained :uint))

(define-shader dimensional-step-compute
    (:stage :compute :workgroup-size (64 1 1) :math-mode :precise
     :inputs ((gid :uvec3 :built-in :global-invocation-id))
     :resources ((params :uniform-block :binding 0
                         :members
                         ((grid :vec4
                           :components
                           ((:x :quantity :shaderc-spacing :unit :metre)
                            (:y :quantity :duration :unit :shaderc-year)
                            (:z :quantity :shaderc-uplift
                                :unit ((:metre 1) (:shaderc-year -1)))))
                          (wave :vec4
                           :components
                           ((:xy :quantity :shaderc-wave-vector
                                 :unit ((:metre -1)))
                            (:z :quantity :shaderc-elevation :unit :metre)))))
                 (heights :storage-buffer :binding 1 :element :float
                          :element-quantity :shaderc-elevation :element-unit :metre
                          :access :read-write)
                 (budgets :storage-buffer :binding 2 :element shaderc-budget
                          :access :read-write)))
  (let* ((i (swizzle gid :x))
         (dx (swizzle grid :x))
         (dt (swizzle grid :y))
         (uplift (swizzle grid :z))
         (k (swizzle wave :xy))
         (base (swizzle wave :z))
         (h0 (buffer-element heights i))
         (rise (interpret (* dt uplift)
                          :quantity :shaderc-elevation :unit :metre
                          :character :difference))
         (diag (sqrt (+ (* dx dx) (* dx dx))))
         (phase (+ (* (swizzle k :x) dx) (* (swizzle k :y) dx))))
    (let-vars ((total (quantity 0.0 :quantity :shaderc-spacing :unit :metre)))
      (set-var total (+ total (interpret diag :quantity :shaderc-spacing
                                              :unit :metre)
                        (* (sin phase) dx)))
      (set-buffer-element heights i (+ (max h0 base) rise))
      (set-buffer-element budgets i
                          (make-shaderc-budget :exported total :drained i)))))

(define-shader-program dimensional-step
  :compute dimensional-step-compute)
"
         stream))
      (multiple-value-bind (programs written)
          (let ((shader:*shader-programs* nil))
            (shaderc:compile-shader-files (list source-path) :directory out-dir))
        (is = 1 (length programs))
        (true written)
        (let ((json (uiop:read-file-string
                     (merge-pathnames "dimensional_step.json" out-dir)))
              (header (uiop:read-file-string
                       (merge-pathnames "dimensional_step.hh" out-dir)))
              (spv-path (merge-pathnames "dimensional_step.compute.spv" out-dir))
              (probe-cc (merge-pathnames "dimensional_probe.cc" out-dir)))
          (true (search "\"components\"" json))
          (true (search "\"lanes\": \"x\"" json))
          (true (search "\"lanes\": \"xy\"" json))
          (true (search "\"name\": \"shaderc-spacing\"" json))
          (true (search "\"name\": \"shaderc-elevation\"" json))
          (true (search "\"character\": \"point\"" json))
          (true (search "\"shaderc-year\"" json))
          (true (search "// The x lane holds shaderc spacing" header))
          (true (search "// Shaderc spacing is a difference-valued scalar" header))
          (true (search "pack_grid (" header))
          (true (search "set_grid (" header))
          (true (search "pack_wave (" header))
          (true (search "set_wave (" header))
          (true (search "static constexpr ShadercBudget make (" header))
          (true (search "UnitFactor<\"shaderc-year\", -1>" header))
          (true (search "QuantityCharacter::point" header))
          (is eq nil (header-diagnostics
                      (merge-pathnames "dimensional_step.hh" out-dir)))
          (is equal nil (native-diagnostics out-dir "dimensional_step" "compute"))
          (is eq nil (wgsl-program-diagnostics out-dir))
          (let ((compiler (let ((compiler (or (uiop:getenv "CXX") "c++")))
                            (and (tool-available-p compiler "--version")
                                 compiler))))
            (when compiler
              (with-open-file (stream probe-cc :direction :output
                                               :if-exists :supersede)
                (write-string
                 "#include \"dimensional_step.hh\"
#include <type_traits>

struct Metres { float v; };
struct Years { float v; };
struct MetresPerYear { float v; };
struct ElevationPoint { float v; };
struct WaveVec2 { float x; float y; };

namespace moppe::nhal {
  template <>
  struct ShaderQuantityCodec<UnitExpr<UnitFactor<\"metre\", 1>>,
                             QuantityCharacter::difference, 1> {
    static constexpr float encode (Metres m) { return m.v; }
  };
  template <>
  struct ShaderQuantityCodec<UnitExpr<UnitFactor<\"shaderc-year\", 1>>,
                             QuantityCharacter::difference, 1> {
    static constexpr float encode (Years y) { return y.v; }
  };
  template <>
  struct ShaderQuantityCodec<
      UnitExpr<UnitFactor<\"metre\", 1>, UnitFactor<\"shaderc-year\", -1>>,
      QuantityCharacter::difference, 1> {
    static constexpr float encode (MetresPerYear r) { return r.v; }
  };
  template <>
  struct ShaderQuantityCodec<UnitExpr<UnitFactor<\"metre\", 1>>,
                             QuantityCharacter::point, 1> {
    static constexpr float encode (ElevationPoint e) { return e.v; }
  };
  template <>
  struct ShaderQuantityCodec<UnitExpr<UnitFactor<\"metre\", -1>>,
                             QuantityCharacter::difference, 2> {
    static constexpr std::array<float, 2> encode (WaveVec2 k) {
      return { k.x, k.y };
    }
  };
}

using moppe::nhal::shaders::dimensional_step::Params;
using moppe::nhal::shaders::dimensional_step::ShadercBudget;

static_assert(std::is_trivially_copyable_v<Params>);
static_assert(std::is_trivially_copyable_v<ShadercBudget>);

constexpr auto packed_grid = Params::pack_grid(Metres{2.5f}, Years{100.0f}, MetresPerYear{0.01f});
static_assert(packed_grid[0] == 2.5f && packed_grid[1] == 100.0f && packed_grid[2] == 0.01f && packed_grid[3] == 0.0f);

constexpr auto packed_wave = Params::pack_wave(WaveVec2{0.25f, -0.5f}, ElevationPoint{12.0f}, 7.0f);
static_assert(packed_wave[0] == 0.25f && packed_wave[1] == -0.5f && packed_wave[2] == 12.0f && packed_wave[3] == 7.0f);

constexpr auto budget = ShadercBudget::make(Metres{3.0f}, 42u);
static_assert(budget.exported == 3.0f && budget.drained == 42u);

template <typename A, typename B, typename C>
concept CanPackGrid = requires (A a, B b, C c) { Params::pack_grid(a, b, c); };
template <typename K, typename E>
concept CanPackWave = requires (K k, E e) { Params::pack_wave(k, e); };
template <typename E>
concept CanMakeBudget = requires (E e) { ShadercBudget::make(e, 1u); };

static_assert(CanPackGrid<Metres, Years, MetresPerYear>);
static_assert(!CanPackGrid<float, Years, MetresPerYear>);
static_assert(!CanPackGrid<Years, Metres, MetresPerYear>);
static_assert(CanPackWave<WaveVec2, ElevationPoint>);
static_assert(!CanPackWave<WaveVec2, Metres>);
static_assert(CanMakeBudget<Metres>);
static_assert(!CanMakeBudget<ElevationPoint>);
"
                 stream))
              (is eq nil
                  (run-tool
                   (list compiler "-std=c++20" "-Wall" "-Wextra" "-fsyntax-only"
                         "-I" (uiop:native-namestring
                               (merge-pathnames "hal/shaderc/fixtures/" *root*))
                         "-I" (uiop:native-namestring out-dir)
                         (uiop:native-namestring probe-cc))))))
          (when (tool-available-p "spirv-val" "--version")
            (is eq nil (run-tool
                        (list "spirv-val" "--target-env" "vulkan1.0"
                              (uiop:native-namestring spv-path))))))))))
