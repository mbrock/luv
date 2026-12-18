;;; Typed mathematical shader expressions and their backend-neutral protocols.
;;;
;;; This is the pleasant source language: declarations, bindings, and every
;;; expression are CLOS objects which retain their source forms.  Sibling
;;; lowering systems implement the protocols at the bottom of this file while
;;; keeping their target products and construction state backend-owned.
;;;
;;; The language itself is a small compiled subset of Common Lisp plus a
;;; vector library.  Operators are named by ordinary symbols — CL's own where
;;; CL has the word, this package's where it does not — and each operator's
;;; parsing and typing are EQL-specialized methods.  Backend implementations
;;; add lowering methods to the shared protocol without entering this package.

(in-package #:luv.shader)

(define-condition shader-language-error (error)
  ((form
    :initarg :form
    :initform nil
    :reader shader-language-error-form)
   (reason
    :initarg :reason
    :reader shader-language-error-reason)
   (details
    :initarg :details
    :initform nil
    :reader shader-language-error-details))
  (:report
   (lambda (condition stream)
     (format stream "Cannot understand shader expression ~S: ~A~@[ (~S)~]."
             (shader-language-error-form condition)
             (shader-language-error-reason condition)
             (shader-language-error-details condition)))))

(defmacro with-shader-quantity-errors ((source-form reason) &body body)
  "Translate backend-neutral quantity failures into shader source errors."
  `(handler-case
       (progn ,@body)
     (math:undefined-unit (condition)
       (error 'shader-language-error
              :form ,source-form :reason :undefined-unit
              :details (math:undefined-unit-name condition)))
     (math:quantity-operation-error (condition)
       (error 'shader-language-error
              :form ,source-form :reason ,reason
              :details (math:quantity-operation-error-reason condition)))))

(defclass shader-type ()
  ((name
    :initarg :name
    :reader shader-type-name)
   (component-count
    :initarg :component-count
    :initform nil
    :reader shader-type-component-count)
   (scalar-kind
    :initarg :scalar-kind
    :initform nil
    :reader shader-type-scalar-kind)
   (bit-width
    :initarg :bit-width
    :initform nil
    :reader shader-type-bit-width)
   (opaque-kind
    :initarg :opaque-kind
    :initform nil
    :reader shader-type-opaque-kind)
   (sample-result-type
    :initarg :sample-result-type
    :initform nil
    :reader shader-type-sample-result-type)
   (image-depth-p
    :initarg :image-depth-p
    :initform nil
    :reader shader-type-image-depth-p)
   (column-type
    :initarg :column-type
    :initform nil
    :reader shader-type-column-type
    :documentation "A matrix's column vector type, or NIL.")
   (column-count
    :initarg :column-count
    :initform nil
    :reader shader-type-column-count
    :documentation "A matrix's number of columns, or NIL.")
   (texture-dimension
    :initarg :texture-dimension
    :initform nil
    :reader shader-type-texture-dimension
    :documentation ":2D, :2D-ARRAY, :CUBE, or :3D for a texture type.")
   (storage-format
    :initarg :storage-format
    :initform nil
    :reader shader-type-storage-format
    :documentation
    "A storage texture's texel format, such as :RGBA16F; see
*STORAGE-TEXTURE-FORMATS*.")))

(defmethod print-object ((type shader-type) stream)
  (print-unreadable-object (type stream :type t)
    (prin1 (shader-type-name type) stream)))

(defparameter *shader-types* (make-hash-table :test #'eq))

(defun register-shader-type
    (name &key component-count scalar-kind bit-width opaque-kind
               sample-result-type image-depth-p column-type column-count
               texture-dimension)
  (setf (gethash name *shader-types*)
        (make-instance 'shader-type
                       :name name
                       :component-count component-count
                       :scalar-kind scalar-kind
                       :bit-width bit-width
                       :opaque-kind opaque-kind
                       :sample-result-type sample-result-type
                       :image-depth-p image-depth-p
                       :column-type column-type
                       :column-count column-count
                       :texture-dimension texture-dimension)))

;;; Scalars and vectors: the four scalar kinds are :FLOAT, :UINT, :INT (two's
;;; complement), and :BOOL.  A boolean has one component so that comparisons
;;; and SELECT can work componentwise over BVECs, but it is not numeric: it
;;; has no arithmetic and no host representation (see SHADER-NUMERIC-TYPE-P
;;; and SHADER-HOST-LAYOUT).
(register-shader-type :float :component-count 1 :scalar-kind :float
                      :bit-width 32)
(register-shader-type :bool :component-count 1 :scalar-kind :bool)
(register-shader-type :bvec2 :component-count 2 :scalar-kind :bool)
(register-shader-type :bvec3 :component-count 3 :scalar-kind :bool)
(register-shader-type :bvec4 :component-count 4 :scalar-kind :bool)
(register-shader-type :int :component-count 1 :scalar-kind :int :bit-width 32)
(register-shader-type :ivec2 :component-count 2 :scalar-kind :int :bit-width 32)
(register-shader-type :ivec3 :component-count 3 :scalar-kind :int :bit-width 32)
(register-shader-type :ivec4 :component-count 4 :scalar-kind :int :bit-width 32)
(register-shader-type :vec2 :component-count 2 :scalar-kind :float :bit-width 32)
(register-shader-type :vec3 :component-count 3 :scalar-kind :float :bit-width 32)
(register-shader-type :vec4 :component-count 4 :scalar-kind :float :bit-width 32)
(register-shader-type :uint :component-count 1 :scalar-kind :uint :bit-width 32)
(register-shader-type :uint64 :component-count 1 :scalar-kind :uint :bit-width 64)
(register-shader-type :uvec2 :component-count 2 :scalar-kind :uint :bit-width 32)
(register-shader-type :uvec3 :component-count 3 :scalar-kind :uint :bit-width 32)
(register-shader-type :uvec4 :component-count 4 :scalar-kind :uint :bit-width 32)
;;; Square float matrices with column-major meaning, as GLSL and MSL: (MAT4
;;; C0 C1 C2 C3) is built from columns, (* M V) treats V as a column, (* V M)
;;; as a row, and (COLUMN M I) is column I.  A matrix has no component count:
;;; it is not a vector, so componentwise arithmetic does not apply.  #QEHEEE
(register-shader-type :mat2 :scalar-kind :float :bit-width 32
                      :column-type :vec2 :column-count 2)
(register-shader-type :mat3 :scalar-kind :float :bit-width 32
                      :column-type :vec3 :column-count 3)
(register-shader-type :mat4 :scalar-kind :float :bit-width 32
                      :column-type :vec4 :column-count 4)
(register-shader-type :texture-2d
                      :opaque-kind :texture :texture-dimension :2d
                      :sample-result-type :vec4)
(register-shader-type :depth-texture-2d
                      :opaque-kind :texture :texture-dimension :2d
                      :sample-result-type :vec4
                      :image-depth-p t)
(register-shader-type :uint-texture-2d
                      :opaque-kind :texture :texture-dimension :2d
                      :sample-result-type :uvec4)
(register-shader-type :texture-2d-array
                      :opaque-kind :texture :texture-dimension :2d-array
                      :sample-result-type :vec4)
(register-shader-type :depth-texture-2d-array
                      :opaque-kind :texture :texture-dimension :2d-array
                      :sample-result-type :vec4
                      :image-depth-p t)
(register-shader-type :texture-cube
                      :opaque-kind :texture :texture-dimension :cube
                      :sample-result-type :vec4)
(register-shader-type :texture-3d
                      :opaque-kind :texture :texture-dimension :3d
                      :sample-result-type :vec4)
;; A storage texture's declaration names a format, which decides its texel
;; type; STORAGE-TEXTURE-TYPE returns the resource's format-specific type.
(register-shader-type :read-write-texture-2d
                      :opaque-kind :storage-texture :texture-dimension :2d)
(register-shader-type :sampler :opaque-kind :sampler)
(register-shader-type :uniform-block :opaque-kind :uniform-block)
(register-shader-type :storage-buffer :opaque-kind :storage-buffer)

(defun find-shader-type (designator &optional source-form)
  (or (and (typep designator 'shader-type) designator)
      (gethash designator *shader-types*)
      (and (symbolp designator)
           (loop for type being the hash-values of *shader-types*
                 when (string-equal (symbol-name designator)
                                    (symbol-name (shader-type-name type)))
                   return type))
      (error 'shader-language-error
             :form source-form :reason :unknown-type :details designator)))

(defun shader-type= (left right)
  (eq (find-shader-type left) (find-shader-type right)))

(defun shader-float-type-p (type)
  (let ((type (find-shader-type type)))
    (and (eq (shader-type-scalar-kind type) :float)
         (eql (shader-type-component-count type) 1))))

(defun shader-uint-type-p (type)
  (shader-type= type :uint))

(defun shader-unsigned-type-p (type)
  (let ((type (find-shader-type type)))
    (and (eq (shader-type-scalar-kind type) :uint)
         (eql (shader-type-component-count type) 1))))

(defun shader-matrix-type-p (type)
  "Whether TYPE is a square float matrix."
  (not (null (shader-type-column-count (find-shader-type type)))))

(defun shader-type-byte-size (type)
  "The bytes one value of TYPE occupies in a host buffer: components times
their width for scalars and vectors, columns times sixteen-byte column
strides for matrices (only MAT4 is host-shareable, see SHADER-HOST-LAYOUT),
and the laid-out size of a host-shareable structure."
  (let ((type (find-shader-type type)))
    (cond ((typep type 'shader-struct-type) (shader-struct-type-size type))
          ((shader-matrix-type-p type)
           (* (shader-type-column-count type) 16))
          ((and (shader-type-component-count type)
                (shader-type-bit-width type))
           (* (shader-type-component-count type)
              (floor (shader-type-bit-width type) 8))))))

(defun shader-vector-type-p (type)
  (let ((count (shader-type-component-count (find-shader-type type))))
    (and count (> count 1))))

(defun shader-integer-type-p (type)
  "Whether TYPE is a 32-bit signed or unsigned integer scalar or vector."
  (let ((type (find-shader-type type)))
    (and (member (shader-type-scalar-kind type) '(:int :uint))
         (eql 32 (shader-type-bit-width type)))))

(defun shader-boolean-type-p (type)
  "Whether TYPE is BOOL or a BVEC."
  (eq :bool (shader-type-scalar-kind (find-shader-type type))))

(defun shader-type-scalar-type (type)
  "The scalar type of TYPE's components."
  (let ((type (find-shader-type type)))
    (vector-type-for-width 1 nil (shader-type-scalar-kind type)
                           (shader-type-bit-width type))))

(defclass shader-named-object (lang:arithmetic-named-object) ())

(defgeneric shader-object-name (object))

(defmethod shader-object-name ((object shader-named-object))
  (lang:arithmetic-object-name object))

(defmethod shader-object-name ((object lang:arithmetic-function-source))
  (lang:arithmetic-object-name object))

(defgeneric shader-object-source-form (object))

(defmethod shader-object-source-form ((object shader-named-object))
  (lang:arithmetic-object-source-form object))

(defmethod shader-object-source-form
    ((object lang:arithmetic-function-source))
  (lang:arithmetic-object-source-form object))

(defclass shader-variable-declaration (shader-named-object)
  ((type
    :initarg :type
    :reader shader-declaration-type)
   (quantity-specification
    :initarg :quantity-specification
    :initform nil
    :reader shader-declaration-quantity-specification)
   (quantity-layout
    :initarg :quantity-layout
    :initform nil
    :reader shader-declaration-quantity-layout))
  (:documentation
   "A represented shader value with optional backend-neutral semantic meaning."))

(defmethod math:declaration-representation-type
    ((declaration shader-variable-declaration))
  (shader-declaration-type declaration))

(defmethod math:declaration-quantity-specification
    ((declaration shader-variable-declaration))
  (shader-declaration-quantity-specification declaration))

(defmethod math:declaration-quantity-layout
    ((declaration shader-variable-declaration))
  (shader-declaration-quantity-layout declaration))

(defmethod math:declaration-source-form
    ((declaration shader-variable-declaration))
  (shader-object-source-form declaration))

(defclass shader-interface-variable (shader-variable-declaration)
  ((direction
    :initarg :direction
    :reader shader-interface-direction)
   (location
    :initarg :location
    :initform nil
    :reader shader-interface-location)
   (built-in
    :initarg :built-in
    :initform nil
    :reader shader-interface-built-in)
   (interpolation
    :initarg :interpolation
    :initform nil
    :reader shader-interface-interpolation)
   (clip-min
    :initarg :clip-min
    :initform nil
    :reader shader-interface-clip-min
    :documentation
    "When present, clip the primitive below this interpolated value.")
   (invariant
    :initarg :invariant
    :initform nil
    :reader shader-interface-invariant-p
    :documentation
    "Preserve identical position computations across separately compiled shaders.")))

(defclass shader-resource (shader-variable-declaration)
  ((descriptor-set
    :initarg :descriptor-set
    :initform 0
    :reader shader-resource-descriptor-set)
   (binding
    :initarg :binding
    :reader shader-resource-binding)
   (sample-quantity-specification
    :initarg :sample-quantity-specification
    :initform nil
    :reader shader-resource-sample-quantity-specification)
   (sample-quantity-layout
    :initarg :sample-quantity-layout
    :initform nil
    :reader shader-resource-sample-quantity-layout)
   (sample-transfer
    :initarg :sample-transfer
    :initform nil
    :reader shader-resource-sample-transfer))
  (:documentation
   "A descriptor resource and, for textures, the represented meaning and
colour transfer of the value returned by sampling."))

(defclass shader-uniform-block (shader-resource)
  ((members
    :initarg :members
    :initform nil
    :accessor shader-uniform-block-members))
  (:documentation
   "One descriptor-backed uniform block with ordered, inspectable members."))

(defclass shader-uniform-member (shader-variable-declaration)
  ((block
    :initarg :block
    :reader shader-uniform-member-block)
   (index
    :initarg :index
    :reader shader-uniform-member-index)
   (offset
    :initarg :offset
    :reader shader-uniform-member-offset))
  (:documentation
   "A named value inside a SHADER-UNIFORM-BLOCK, not a separate resource."))

(defclass shader-storage-buffer (shader-resource)
  ((element-type
    :initarg :element-type
    :reader shader-storage-buffer-element-type)
   (element-quantity-specification
    :initarg :element-quantity-specification
    :initform nil
    :reader shader-storage-buffer-element-quantity-specification)
   (element-quantity-layout
    :initarg :element-quantity-layout
    :initform nil
    :reader shader-storage-buffer-element-quantity-layout)
   (access
    :initarg :access
    :initform :read
    :reader shader-storage-buffer-access
    :documentation
    ":READ, or :READ-WRITE for a compute stage's SET-BUFFER-ELEMENT."))
  (:documentation
   "One descriptor-backed array of uniformly typed elements.

The array has no declared length: a shader indexes it with BUFFER-ELEMENT
and the host decides how many elements it uploads.  #HFX2LI  A :READ-WRITE
buffer may also be stored to by a compute stage with SET-BUFFER-ELEMENT."))

(defun shader-storage-buffer-writable-p (buffer)
  (and (typep buffer 'shader-storage-buffer)
       (eq :read-write (shader-storage-buffer-access buffer))))

(defun shader-storage-buffer-element-stride (buffer)
  "Return the byte distance between consecutive elements of BUFFER."
  (shader-type-byte-size (shader-storage-buffer-element-type buffer)))

(defclass shader-shared-array (shader-variable-declaration)
  ((element-count
    :initarg :element-count
    :reader shader-shared-array-element-count))
  (:documentation
   "A fixed array in workgroup memory, shared by one compute workgroup's
invocations: groupshared in HLSL, threadgroup in MSL, and the Workgroup
storage class in SPIR-V.  Its type is the element type.  It starts
undefined; invocations store into it, meet at WORKGROUP-BARRIER, and read
what the others stored."))

(defclass shader-task-payload (shader-named-object)
  ((fields
    :initarg :fields
    :initform nil
    :accessor shader-task-payload-fields))
  (:documentation
   "The named ABI shared by one task shader and its mesh shader consumers."))

(defclass shader-task-payload-field (shader-variable-declaration)
  ((payload
    :initarg :payload
    :reader shader-task-payload-field-payload)
   (index
    :initarg :index
    :reader shader-task-payload-field-index)
   (element-count
    :initarg :element-count
    :initform nil
    :reader shader-task-payload-field-element-count))
  (:documentation
   "One scalar/vector field or fixed array in a task payload ABI."))

(defgeneric task-payload-definition-for (name)
  (:documentation "Return the task-payload ABI named by NAME, or NIL."))

(defmethod task-payload-definition-for (name)
  (declare (ignore name))
  nil)

(defun parse-task-payload-field-type (form)
  (let ((designator (second form)))
    (if (and (consp designator)
             (shader-symbol= (first designator) :array)
             (= (length designator) 3))
        (destructuring-bind (array element-type element-count) designator
          (declare (ignore array))
          (unless (typep element-count '(integer 1 *))
            (error 'shader-language-error
                   :form form :reason :invalid-payload-array-size
                   :details element-count))
          (values (find-shader-type element-type form) element-count))
        (values (find-shader-type designator form) nil))))

(defun make-task-payload-definition (name field-forms source-form)
  (unless (and (listp field-forms) field-forms)
    (error 'shader-language-error
           :form source-form :reason :empty-task-payload))
  (let ((payload
          (make-instance 'shader-task-payload
                         :name name :source-form source-form)))
    (setf (shader-task-payload-fields payload)
          (loop with names = nil
                for field-form in field-forms
                for index from 0
                collect
                (destructuring-bind
                    (field-name field-type
                     &key quantity dimension unit affine-p character components)
                    field-form
                  (declare (ignore field-type))
                  (when (find field-name names :test #'shader-symbol=)
                    (error 'shader-language-error
                           :form field-form :reason :duplicate-payload-field
                           :details field-name))
                  (push field-name names)
                  (multiple-value-bind (type element-count)
                      (parse-task-payload-field-type field-form)
                    (let ((specification
                            (parse-declaration-quantity-specification
                             quantity dimension unit
                             (declared-character affine-p character)
                             type field-form)))
                      (make-instance
                       'shader-task-payload-field
                       :name field-name :type type
                       :quantity-specification specification
                       :quantity-layout
                       (parse-declaration-quantity-layout
                        components type field-form specification)
                       :payload payload :index index
                       :element-count element-count
                       :source-form field-form))))))
    payload))

(defmacro define-task-payload (name &body fields)
  "Define a durable, inspectable task-to-mesh payload ABI."
  (let* ((package (or (symbol-package name) *package*))
         (variable
           (intern (format nil "*~A-TASK-PAYLOAD*" (symbol-name name))
                   package)))
    `(progn
       (defparameter ,variable
         (make-task-payload-definition
          ',name ',fields '(define-task-payload ,name ,@fields)))
       (defmethod task-payload-definition-for ((payload-name (eql ',name)))
         (declare (ignore payload-name))
         ,variable)
       ',name)))

(defclass shader-map-definition (shader-named-object)
  ((domain-type
    :initarg :domain-type
    :reader shader-map-domain-type)
   (domain-quantity-specification
    :initarg :domain-quantity-specification
    :reader shader-map-domain-quantity-specification))
  (:documentation
   "An inspectable semantic map whose dense representation is supplied at use."))

(defclass shader-projective-map-definition (shader-map-definition)
  ((homogeneous-type
    :initarg :homogeneous-type
    :reader shader-projective-map-homogeneous-type)
   (sample-type
    :initarg :sample-type
    :reader shader-projective-map-sample-type)
   (sample-quantity-layout
    :initarg :sample-quantity-layout
    :reader shader-projective-map-sample-quantity-layout)
   (coordinate-scale
    :initarg :coordinate-scale
    :reader shader-projective-map-coordinate-scale)
   (coordinate-offset
    :initarg :coordinate-offset
    :reader shader-projective-map-coordinate-offset))
  (:documentation
   "A four-row homogeneous map with a separately checked sampling projection."))

(defgeneric shader-map-definition-for (name)
  (:documentation "Return the shader semantic map named by NAME, or NIL."))

(defmethod shader-map-definition-for (name)
  (declare (ignore name))
  nil)

(defun shader-uniform-block-byte-size (block)
  "The host byte size implied by BLOCK's shader-visible vec4-lane layout.

Hosts allocating a backing buffer should derive their size here rather than
repeating the lane arithmetic as a literal."
  (let ((members (shader-uniform-block-members block)))
    (if members
        (let ((last (car (last members))))
          (+ (shader-uniform-member-offset last)
             (shader-type-byte-size (shader-declaration-type last))))
        0)))

(defclass shader-binding
    (shader-named-object lang:arithmetic-binding)
  ())

(defclass shader-function-parameter-binding
    (shader-binding lang:arithmetic-function-parameter-binding)
  ()
  (:documentation
   "A lexical alias for one already parsed shader-function argument."))

(defgeneric shader-binding-expression (binding))

(defmethod shader-binding-expression ((binding shader-binding))
  (lang:arithmetic-binding-expression binding))

(defclass shader-expression (lang:arithmetic-expression)
  ((type
    :initarg :type
    :reader shader-expression-type)))

(defgeneric shader-expression-quantity-specification (expression))

(defmethod shader-expression-quantity-specification
    ((expression shader-expression))
  (lang:arithmetic-expression-quantity-specification expression))

(defgeneric shader-expression-quantity-layout (expression))

(defmethod shader-expression-quantity-layout ((expression shader-expression))
  (lang:arithmetic-expression-quantity-layout expression))

(defgeneric shader-expression-source-form (expression))

(defmethod shader-expression-source-form ((expression shader-expression))
  (lang:arithmetic-expression-source-form expression))

(defgeneric shader-expression-name (expression))

(defmethod shader-expression-name ((expression shader-expression))
  (lang:arithmetic-expression-name expression))

(defgeneric (setf shader-expression-name) (name expression))

(defmethod (setf shader-expression-name) (name (expression shader-expression))
  (setf (lang:arithmetic-expression-name expression) name))

(defgeneric shader-expression-quantity-checked-p (expression)
  (:documentation
   "Whether semantic quantity checking is active at EXPRESSION.

Annotations enter checked arithmetic; an explicit REPRESENTATION boundary
leaves it again while retaining the semantic operand in the expression graph."))

(defgeneric shader-expression-materialized-p (expression)
  (:documentation
   "Whether EXPRESSION directly denotes one lowerable represented value."))

(defmethod shader-expression-materialized-p ((expression shader-expression))
  (declare (ignore expression))
  t)

(defclass shader-literal
    (shader-expression lang:arithmetic-literal)
  ())

(defgeneric shader-literal-value (literal))

(defmethod shader-literal-value ((literal shader-literal))
  (lang:arithmetic-literal-value literal))

(defclass shader-reference
    (shader-expression lang:arithmetic-reference)
  ())

(defgeneric shader-reference-target (reference))

(defmethod shader-reference-target ((reference shader-reference))
  (lang:arithmetic-reference-target reference))

(defclass shader-call
    (shader-expression lang:arithmetic-call)
  ())

(defgeneric shader-call-operator (call))

(defmethod shader-call-operator ((call shader-call))
  (lang:arithmetic-call-operator call))

(defgeneric shader-call-operands (call))

(defmethod shader-call-operands ((call shader-call))
  (lang:arithmetic-call-operands call))

(defgeneric shader-call-parameters (call))

(defmethod shader-call-parameters ((call shader-call))
  (lang:arithmetic-call-parameters call))

(defclass shader-function-definition (lang:arithmetic-function-source)
  ()
  (:documentation
   "Reusable shader source parsed into the typed graph at each call site."))

(defgeneric shader-function-parameters (definition))

(defmethod shader-function-parameters
    ((definition lang:arithmetic-function-source))
  (lang:arithmetic-function-parameter-names definition))

(defgeneric shader-function-body (definition))

(defmethod shader-function-body
    ((definition lang:arithmetic-function-source))
  (lang:arithmetic-function-body definition))

(defclass shader-function-call
    (shader-expression lang:arithmetic-function-call)
  ((helper-function
    :initform nil
    :accessor shader-function-call-helper))
  (:documentation
   "An inspectable typed call inlined or outlined as a helper during lowering."))

(defclass shader-helper-parameter (shader-variable-declaration)
  ((quantity-checked-p
    :initarg :quantity-checked-p
    :initform nil
    :reader shader-helper-parameter-quantity-checked-p))
  (:documentation
   "A formal parameter of an outlined GPU helper function specialization."))

(defclass shader-helper-function (shader-named-object)
  ((helper-name
    :initarg :helper-name
    :initform nil
    :accessor shader-helper-function-name)
   (definition
    :initarg :definition
    :reader shader-helper-function-definition)
   (parameters
    :initarg :parameters
    :initform nil
    :reader shader-helper-function-parameters)
   (bindings
    :initarg :bindings
    :initform nil
    :accessor shader-helper-function-bindings)
   (result
    :initarg :result
    :reader shader-helper-function-result)
   (return-type
    :initarg :return-type
    :reader shader-helper-function-return-type)
   (quantity-specification
    :initarg :quantity-specification
    :initform nil
    :reader shader-helper-function-quantity-specification)
   (quantity-layout
    :initarg :quantity-layout
    :initform nil
    :reader shader-helper-function-quantity-layout))
  (:documentation
   "A monomorphized, closed GPU helper function emitted once per stage."))

(defmethod shader-object-name ((helper shader-helper-function))
  (or (shader-helper-function-name helper)
      (call-next-method)))

(defclass shader-let (shader-function-call)
  ()
  (:documentation
   "A LET* in expression position: an inline call with no parameters, whose
lexical bindings and result lower exactly as an inlined function's do."))

(defclass shader-conditional
    (shader-expression lang:arithmetic-conditional)
  ()
  (:documentation "A typed value conditional from the shared language."))

(defclass shader-counted-fold
    (shader-expression lang:arithmetic-counted-fold)
  ()
  (:documentation
   "A typed bounded fold lowered as structured target control flow."))

(defgeneric shader-function-call-definition (call))

(defmethod shader-function-call-definition ((call shader-function-call))
  (lang:arithmetic-function-call-definition call))

(defgeneric shader-function-call-arguments (call))

(defmethod shader-function-call-arguments ((call shader-function-call))
  (lang:arithmetic-function-call-arguments call))

(defgeneric shader-function-call-bindings (call))

(defmethod shader-function-call-bindings ((call shader-function-call))
  (lang:arithmetic-function-call-bindings call))

(defgeneric shader-function-call-result (call))

(defmethod shader-function-call-result ((call shader-function-call))
  (lang:arithmetic-function-call-result call))

(defclass shader-map-application (shader-expression)
  ((definition
    :initarg :definition
    :reader shader-map-application-definition)
   (point
    :initarg :point
    :reader shader-map-application-point)
   (rows
    :initarg :rows
    :reader shader-map-application-rows))
  (:documentation
   "The homogeneous result of applying a represented semantic map."))

(defclass shader-map-projection (shader-expression)
  ((application
    :initarg :application
    :reader shader-map-projection-application))
  (:documentation
   "A virtual sampling product projected from a homogeneous map application."))

(defclass shader-quantity-boundary
    (shader-expression lang:arithmetic-quantity-boundary)
  ())

(defgeneric shader-quantity-boundary-operand (expression))

(defmethod shader-quantity-boundary-operand
    ((expression shader-quantity-boundary))
  (lang:arithmetic-quantity-boundary-operand expression))

(defclass shader-interpretation (shader-quantity-boundary) ()
  (:documentation
   "A checked semantic name for a represented value, with no codegen effect."))

(defun shader-interpretation-operand (expression)
  (shader-quantity-boundary-operand expression))

(defclass shader-quantity-construction (shader-quantity-boundary) ()
  (:documentation
   "An explicitly meaningful value constructed from semantically raw source."))

(defun shader-quantity-construction-operand (expression)
  (shader-quantity-boundary-operand expression))

(defclass shader-quantity-assumption (shader-quantity-boundary) ()
  (:documentation
   "An explicit assumption that an opaque represented value has a meaning."))

(defun shader-quantity-assumption-operand (expression)
  (shader-quantity-boundary-operand expression))

(defclass shader-representation (shader-quantity-boundary) ()
  (:documentation
   "An explicit exposure of a semantic value's raw machine representation."))

(defun shader-representation-operand (expression)
  (shader-quantity-boundary-operand expression))

(defclass shader-unit-conversion
    (shader-expression lang:arithmetic-unit-conversion)
  ()
  (:documentation
   "An explicit linear unit conversion that may emit numerical scaling."))

(defgeneric shader-unit-conversion-operand (expression))

(defmethod shader-unit-conversion-operand
    ((expression shader-unit-conversion))
  (lang:arithmetic-unit-conversion-operand expression))

(defgeneric shader-unit-conversion-factor (expression))

(defmethod shader-unit-conversion-factor
    ((expression shader-unit-conversion))
  (lang:arithmetic-unit-conversion-factor expression))

(defmethod lang:arithmetic-reference-target-name
    ((target shader-named-object))
  (shader-object-name target))

(defmethod lang:arithmetic-reference-target-quantity-checked-p
    ((target shader-helper-parameter))
  (shader-helper-parameter-quantity-checked-p target))

(defmethod lang:arithmetic-reference-target-quantity-checked-p
    ((target shader-variable-declaration))
  (or (shader-declaration-quantity-specification target)
      (shader-declaration-quantity-layout target)))

(defmethod lang:arithmetic-reference-target-quantity-specification
    ((target shader-variable-declaration))
  (shader-declaration-quantity-specification target))

(defmethod lang:arithmetic-reference-target-quantity-layout
    ((target shader-variable-declaration))
  (shader-declaration-quantity-layout target))

(defmethod lang:arithmetic-expression-quantity-checked-p
    ((expression shader-map-application))
  (declare (ignore expression))
  t)

(defmethod lang:arithmetic-expression-quantity-checked-p
    ((expression shader-map-projection))
  (declare (ignore expression))
  t)

(defmethod lang:arithmetic-expression-quantity-checked-p
    ((expression shader-representation))
  (declare (ignore expression))
  nil)

(defmethod shader-expression-quantity-checked-p ((expression shader-literal))
  (lang:arithmetic-expression-quantity-checked-p expression))

(defmethod shader-expression-quantity-checked-p ((expression shader-reference))
  (lang:arithmetic-expression-quantity-checked-p expression))

(defmethod shader-expression-quantity-checked-p ((expression shader-call))
  (lang:arithmetic-expression-quantity-checked-p expression))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-function-call))
  (shader-expression-quantity-checked-p
   (shader-function-call-result expression)))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-conditional))
  (lang:arithmetic-expression-quantity-checked-p expression))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-counted-fold))
  (shader-expression-quantity-checked-p
   (lang:arithmetic-counted-fold-initial expression)))

(defmethod lang:arithmetic-expression-quantity-checked-p
    ((expression shader-function-call))
  (shader-expression-quantity-checked-p
   (shader-function-call-result expression)))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-map-application))
  (lang:arithmetic-expression-quantity-checked-p expression))


(defmethod shader-expression-materialized-p
    ((expression shader-map-projection))
  ;; Exact fields lower directly from cached components; no intermediate vec3
  ;; exists solely for compiler convenience.
  (declare (ignore expression))
  nil)

(defmethod shader-expression-quantity-checked-p
    ((expression shader-map-projection))
  (lang:arithmetic-expression-quantity-checked-p expression))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-quantity-boundary))
  (lang:arithmetic-expression-quantity-checked-p expression))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-representation))
  ;; This boundary is deliberately the one way for checked source to enter an
  ;; opaque representation-level calculation.  Its operand remains visible in
  ;; the graph, but arithmetic above the node is raw until meaning is assumed
  ;; again at another explicit boundary.
  (lang:arithmetic-expression-quantity-checked-p expression))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-unit-conversion))
  (lang:arithmetic-expression-quantity-checked-p expression))

(defclass shader-statement ()
  ((source-form
    :initarg :source-form
    :reader shader-statement-source-form))
  (:documentation
   "One ordered shader effect or structured group of shader effects."))

(defclass shader-output-assignment (shader-statement)
  ((output
    :initarg :output
    :reader shader-assignment-output)
   (value
    :initarg :value
    :reader shader-assignment-value)))

(defmethod shader-assignment-source-form
    ((assignment shader-output-assignment))
  (shader-statement-source-form assignment))

(defclass shader-conditional-statement (shader-statement)
  ((condition
    :initarg :condition
    :reader shader-conditional-statement-condition)
   (statements
    :initarg :statements
    :reader shader-conditional-statement-statements)
   (else-statements
    :initarg :else-statements
    :initform nil
    :reader shader-conditional-statement-else-statements)))

(defclass shader-clip-guard (shader-conditional-statement) ()
  (:documentation
   "A portable fragment discard for a rasterizer clip plane.
Backends emitting native clip distances omit this guard alone."))

(defclass shader-mutable-var (shader-variable-declaration)
  ((initial
    :initarg :initial
    :reader shader-mutable-var-initial))
  (:documentation
   "A statement-scoped mutable local variable declared by LET-VARS."))

(defclass shader-var-block-statement (shader-statement)
  ((vars
    :initarg :vars
    :reader shader-var-block-statement-vars)
   (statements
    :initarg :statements
    :reader shader-var-block-statement-statements))
  (:documentation
   "A statement-level LET-VARS declaring mutable local variables for its body."))

(defclass shader-var-assign (shader-statement)
  ((var
    :initarg :var
    :reader shader-var-assign-var)
   (value
    :initarg :value
    :reader shader-var-assign-value))
  (:documentation "An assignment (SET-VAR NAME VALUE) to a mutable local."))

(defclass shader-while-statement (shader-statement)
  ((condition
    :initarg :condition
    :reader shader-while-statement-condition)
   (statements
    :initarg :statements
    :reader shader-while-statement-statements))
  (:documentation "A structured statement loop (WHILE CONDITION BODY...)."))

(defclass shader-break-statement (shader-statement) ()
  (:documentation "Exit the innermost enclosing WHILE statement."))

(defclass shader-mesh-output-counts (shader-statement)
  ((vertex-count
    :initarg :vertex-count
    :reader shader-mesh-output-vertex-count)
   (primitive-count
    :initarg :primitive-count
    :reader shader-mesh-output-primitive-count)))

(defclass shader-mesh-vertex-store (shader-statement)
  ((index
    :initarg :index
    :reader shader-mesh-vertex-store-index)
   (values
    :initarg :values
    :reader shader-mesh-vertex-store-values)))

(defclass shader-mesh-primitive-store (shader-statement)
  ((index
    :initarg :index
    :reader shader-mesh-primitive-store-index)
   (indices
    :initarg :indices
    :reader shader-mesh-primitive-store-indices)
   (values
    :initarg :values
    :reader shader-mesh-primitive-store-values)))

(defclass shader-task-payload-store (shader-statement)
  ((field
    :initarg :field
    :reader shader-task-payload-store-field)
   (index
    :initarg :index
    :initform nil
    :reader shader-task-payload-store-index)
   (value
    :initarg :value
    :reader shader-task-payload-store-value)))

(defclass shader-buffer-store (shader-statement)
  ((buffer
    :initarg :buffer
    :reader shader-buffer-store-buffer)
   (index
    :initarg :index
    :reader shader-buffer-store-index)
   (value
    :initarg :value
    :reader shader-buffer-store-value))
  (:documentation
   "A compute stage's store of one element into a read-write storage buffer."))

(defclass shader-block-statement (shader-statement)
  ((bindings
    :initarg :bindings
    :reader shader-block-statement-bindings)
   (statements
    :initarg :statements
    :reader shader-block-statement-statements))
  (:documentation
   "A statement-level LET*: its bindings are evaluated where it stands, after
every earlier statement, and its statements follow.  This is how a stage
sequences values after effects, such as reading shared memory after a
barrier or binding the result of an atomic."))

(defclass shader-discard (shader-statement) ()
  (:documentation "A fragment stage's DISCARD: the fragment writes nothing."))

(defclass shader-barrier (shader-statement)
  ((memory
    :initarg :memory
    :reader shader-barrier-memory
    :documentation
    ":WORKGROUP for WORKGROUP-BARRIER, or :STORAGE for STORAGE-BARRIER, whose
ordering also covers storage buffers and storage textures."))
  (:documentation
   "A compute stage's workgroup execution barrier and memory ordering."))

(defclass shader-evaluation (shader-statement)
  ((expression
    :initarg :expression
    :reader shader-evaluation-expression))
  (:documentation
   "An effect expression, such as an atomic, evaluated for its effect alone."))

(defclass shader-texel-store (shader-statement)
  ((texture
    :initarg :texture
    :reader shader-texel-store-texture)
   (coordinate
    :initarg :coordinate
    :reader shader-texel-store-coordinate)
   (value
    :initarg :value
    :reader shader-texel-store-value))
  (:documentation "A store of one texel into a read-write storage texture."))

(defclass shader-shared-store (shader-statement)
  ((array
    :initarg :array
    :reader shader-shared-store-array)
   (index
    :initarg :index
    :reader shader-shared-store-index)
   (value
    :initarg :value
    :reader shader-shared-store-value))
  (:documentation "A compute stage's store into one workgroup array element."))

(defclass shader-emit-mesh-workgroups (shader-statement)
  ((workgroups
    :initarg :workgroups
    :reader shader-emit-mesh-workgroups-counts)))

(defclass shader-mesh-output ()
  ((topology
    :initarg :topology
    :reader shader-mesh-output-topology)
   (max-vertices
    :initarg :max-vertices
    :reader shader-mesh-output-max-vertices)
   (max-primitives
    :initarg :max-primitives
    :reader shader-mesh-output-max-primitives)
   (vertex-outputs
    :initarg :vertex-outputs
    :reader shader-mesh-output-vertex-outputs)
   (primitive-outputs
    :initarg :primitive-outputs
    :reader shader-mesh-output-primitive-outputs)
   (source-form
    :initarg :source-form
    :reader shader-mesh-output-source-form)))

(defclass shader-payload-element (shader-expression)
  ((field
    :initarg :field
    :reader shader-payload-element-field)
   (index
    :initarg :index
    :reader shader-payload-element-index)))

(defclass shader-buffer-element (shader-expression)
  ((buffer
    :initarg :buffer
    :reader shader-buffer-element-buffer)
   (index
    :initarg :index
    :reader shader-buffer-element-index)))

(defclass shader-bit-field-call (shader-call)
  ((size
    :initarg :size
    :reader shader-bit-field-size)
   (position
    :initarg :position
    :reader shader-bit-field-position))
  (:documentation
   "An LDB call whose byte specifier is part of the operator, not an operand."))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-payload-element))
  (or (shader-declaration-quantity-specification
       (shader-payload-element-field expression))
      (shader-declaration-quantity-layout
       (shader-payload-element-field expression))))

(defmethod shader-expression-quantity-checked-p
    ((expression shader-buffer-element))
  (or (shader-expression-quantity-specification expression)
      (shader-expression-quantity-layout expression)))

(defmethod lang:arithmetic-expression-quantity-checked-p
    ((expression shader-payload-element))
  (shader-expression-quantity-checked-p expression))

(defmethod lang:arithmetic-expression-quantity-checked-p
    ((expression shader-buffer-element))
  (shader-expression-quantity-checked-p expression))

(defclass shader-specification (shader-named-object)
  ((stage
    :initarg :stage
    :reader shader-specification-stage)
   (inputs
    :initarg :inputs
    :initform nil
    :reader shader-specification-inputs)
   (outputs
    :initarg :outputs
    :initform nil
    :reader shader-specification-outputs)
   (resources
    :initarg :resources
    :initform nil
    :reader shader-specification-resources)
   (workgroup-size
    :initarg :workgroup-size
    :initform nil
    :reader shader-specification-workgroup-size)
   (shared-arrays
    :initarg :shared-arrays
    :initform nil
    :reader shader-specification-shared-arrays
    :documentation "A compute stage's workgroup arrays, from its :SHARED.")
   (math-mode
    :initarg :math-mode
    :initform :default
    :reader shader-specification-math-mode
    :documentation ":DEFAULT or :PRECISE (no FMA contraction, strict IEEE-754).")
   (task-payload
    :initarg :task-payload
    :initform nil
    :reader shader-specification-task-payload)
   (mesh-output
    :initarg :mesh-output
    :initform nil
    :reader shader-specification-mesh-output)
   (bindings
    :initarg :bindings
    :initform nil
    :reader shader-specification-bindings)
   (helper-functions
    :initarg :helper-functions
    :initform nil
    :reader shader-specification-helper-functions)
   (statements
    :initarg :statements
    :initform nil
    :reader shader-specification-statements)))

(defgeneric shader-expression-form (expression)
  (:documentation "Reconstruct the compact mathematical form of EXPRESSION."))

(defmethod shader-expression-form ((expression shader-literal))
  (lang:arithmetic-expression-form expression))

(defmethod shader-expression-form ((expression shader-reference))
  (lang:arithmetic-expression-form expression))

(defmethod shader-expression-form ((expression shader-call))
  (lang:arithmetic-expression-form expression))

(defmethod shader-expression-form ((expression shader-function-call))
  (shader-expression-source-form expression))

(defmethod shader-expression-form ((expression shader-conditional))
  (lang:arithmetic-expression-form expression))

(defmethod shader-expression-form ((expression shader-counted-fold))
  (shader-expression-source-form expression))

(defmethod shader-expression-form ((expression shader-map-application))
  (lang:arithmetic-expression-form expression))

(defmethod shader-expression-form ((expression shader-map-projection))
  (lang:arithmetic-expression-form expression))

(defmethod shader-expression-form ((expression shader-quantity-boundary))
  (lang:arithmetic-expression-form expression))

(defmethod shader-expression-form ((expression shader-unit-conversion))
  (lang:arithmetic-expression-form expression))

(defmethod shader-expression-form ((expression shader-payload-element))
  (shader-expression-source-form expression))

(defmethod shader-expression-form ((expression shader-buffer-element))
  (shader-expression-source-form expression))

(defmethod shader-expression-form ((expression shader-bit-field-call))
  (shader-expression-source-form expression))

(defmethod lang:arithmetic-expression-form
    ((expression shader-map-application))
  (shader-expression-source-form expression))

(defmethod lang:arithmetic-expression-form
    ((expression shader-map-projection))
  (shader-expression-source-form expression))

(defmethod print-object ((expression shader-expression) stream)
  (print-unreadable-object (expression stream :type t)
    (prin1 (shader-expression-form expression) stream)
    (format stream " : ~A"
            (shader-type-name (shader-expression-type expression)))))

(defgeneric shader-expression-children (expression)
  (:documentation "The immediate subexpressions EXPRESSION computes from."))

(defmethod shader-expression-children ((expression shader-expression))
  (lang:arithmetic-expression-children expression))

(defmethod shader-expression-children ((expression shader-call))
  (lang:arithmetic-expression-children expression))

(defmethod shader-expression-children ((expression shader-function-call))
  (append (shader-function-call-arguments expression)
          (list (shader-function-call-result expression))))

(defmethod shader-expression-children ((expression shader-map-application))
  (lang:arithmetic-expression-children expression))

(defmethod shader-expression-children ((expression shader-map-projection))
  (lang:arithmetic-expression-children expression))

(defmethod shader-expression-children ((expression shader-quantity-boundary))
  (lang:arithmetic-expression-children expression))

(defmethod shader-expression-children ((expression shader-unit-conversion))
  (lang:arithmetic-expression-children expression))

(defmethod shader-expression-children ((expression shader-payload-element))
  (list (shader-payload-element-index expression)))

(defmethod shader-expression-children ((expression shader-buffer-element))
  (list (shader-buffer-element-index expression)))

(defmethod lang:arithmetic-expression-children
    ((expression shader-map-application))
  (cons (shader-map-application-point expression)
        (shader-map-application-rows expression)))

(defmethod lang:arithmetic-expression-children
    ((expression shader-map-projection))
  (list (shader-map-projection-application expression)))

;;; Virtual projective-map values retain their semantic source relationships
;;; even when a backend chooses not to materialize intermediate vectors.

(defgeneric shader-map-application-for-projection (expression)
  (:documentation
   "Return the virtual map application denoted by EXPRESSION, or NIL."))

(defmethod shader-map-application-for-projection (expression)
  (declare (ignore expression))
  nil)

(defmethod shader-map-application-for-projection
    ((expression shader-map-application))
  expression)

(defgeneric shader-map-application-from-target (target)
  (:documentation
   "Return a virtual map application carried by reference TARGET, or NIL."))

(defmethod shader-map-application-from-target (target)
  (declare (ignore target))
  nil)

(defmethod shader-map-application-from-target ((target shader-binding))
  (shader-map-application-for-projection
   (shader-binding-expression target)))

(defmethod shader-map-application-for-projection
    ((expression shader-reference))
  (shader-map-application-from-target
   (shader-reference-target expression)))

(defgeneric shader-map-projection-for-swizzle (expression)
  (:documentation
   "Return the virtual sampling projection denoted by EXPRESSION, or NIL."))

(defmethod shader-map-projection-for-swizzle (expression)
  (declare (ignore expression))
  nil)

(defmethod shader-map-projection-for-swizzle
    ((expression shader-map-projection))
  expression)

(defgeneric shader-map-projection-from-target (target))

(defmethod shader-map-projection-from-target (target)
  (declare (ignore target))
  nil)

(defmethod shader-map-projection-from-target ((target shader-binding))
  (shader-map-projection-for-swizzle (shader-binding-expression target)))

(defmethod shader-map-projection-for-swizzle
    ((expression shader-reference))
  (shader-map-projection-from-target (shader-reference-target expression)))

(defgeneric shader-statement-expressions (statement)
  (:documentation
   "Return the expressions directly or recursively owned by STATEMENT."))

(defmethod shader-statement-expressions ((statement shader-output-assignment))
  (list (shader-assignment-value statement)))

(defmethod shader-statement-expressions
    ((statement shader-conditional-statement))
  (cons (shader-conditional-statement-condition statement)
        (append (mapcan #'shader-statement-expressions
                        (shader-conditional-statement-statements statement))
                (mapcan #'shader-statement-expressions
                        (shader-conditional-statement-else-statements statement)))))

(defmethod shader-statement-expressions ((statement shader-var-block-statement))
  (append (mapcar #'shader-mutable-var-initial
                  (shader-var-block-statement-vars statement))
          (mapcan #'shader-statement-expressions
                  (shader-var-block-statement-statements statement))))

(defmethod shader-statement-expressions ((statement shader-var-assign))
  (list (shader-var-assign-value statement)))

(defmethod shader-statement-expressions ((statement shader-while-statement))
  (cons (shader-while-statement-condition statement)
        (mapcan #'shader-statement-expressions
                (shader-while-statement-statements statement))))

(defmethod shader-statement-expressions ((statement shader-break-statement))
  (declare (ignore statement))
  nil)

(defmethod shader-statement-expressions
    ((statement shader-mesh-output-counts))
  (list (shader-mesh-output-vertex-count statement)
        (shader-mesh-output-primitive-count statement)))

(defmethod shader-statement-expressions
    ((statement shader-mesh-vertex-store))
  (cons (shader-mesh-vertex-store-index statement)
        (mapcar #'cdr (shader-mesh-vertex-store-values statement))))

(defmethod shader-statement-expressions
    ((statement shader-mesh-primitive-store))
  (list* (shader-mesh-primitive-store-index statement)
         (shader-mesh-primitive-store-indices statement)
         (mapcar #'cdr (shader-mesh-primitive-store-values statement))))

(defmethod shader-statement-expressions
    ((statement shader-task-payload-store))
  (remove nil (list (shader-task-payload-store-index statement)
                    (shader-task-payload-store-value statement))))

(defmethod shader-statement-expressions ((statement shader-buffer-store))
  (list (shader-buffer-store-index statement)
        (shader-buffer-store-value statement)))

(defmethod shader-statement-expressions
    ((statement shader-emit-mesh-workgroups))
  (list (shader-emit-mesh-workgroups-counts statement)))

(defmethod shader-statement-expressions ((statement shader-block-statement))
  (append (mapcar #'shader-binding-expression
                  (shader-block-statement-bindings statement))
          (mapcan #'shader-statement-expressions
                  (shader-block-statement-statements statement))))

(defmethod shader-statement-expressions ((statement shader-discard))
  (declare (ignore statement))
  nil)

(defmethod shader-statement-expressions ((statement shader-barrier))
  (declare (ignore statement))
  nil)

(defmethod shader-statement-expressions ((statement shader-evaluation))
  (list (shader-evaluation-expression statement)))

(defmethod shader-statement-expressions ((statement shader-texel-store))
  (list (shader-texel-store-coordinate statement)
        (shader-texel-store-value statement)))

(defmethod shader-statement-expressions ((statement shader-shared-store))
  (list (shader-shared-store-index statement)
        (shader-shared-store-value statement)))

(defgeneric shader-statement-children (statement)
  (:documentation
   "Return the statements STATEMENT structurally contains, in order."))

(defmethod shader-statement-children ((statement shader-statement))
  (declare (ignore statement))
  nil)

(defmethod shader-statement-children
    ((statement shader-conditional-statement))
  (append (shader-conditional-statement-statements statement)
          (shader-conditional-statement-else-statements statement)))

(defmethod shader-statement-children ((statement shader-block-statement))
  (shader-block-statement-statements statement))

(defmethod shader-statement-children ((statement shader-var-block-statement))
  (shader-var-block-statement-statements statement))

(defmethod shader-statement-children ((statement shader-while-statement))
  (shader-while-statement-statements statement))

(defun shader-specification-expressions (specification)
  "Return the expression graph in source order, without duplicate objects."
  (let ((seen (make-hash-table :test #'eq))
        (expressions nil))
    (labels ((visit (expression)
               (unless (gethash expression seen)
                 (setf (gethash expression seen) t)
                 (push expression expressions)
                 (mapc #'visit (shader-expression-children expression)))))
      (dolist (helper (shader-specification-helper-functions specification))
        (dolist (binding (shader-helper-function-bindings helper))
          (visit (shader-binding-expression binding)))
        (visit (shader-helper-function-result helper)))
      (dolist (binding (shader-specification-bindings specification))
        (visit (shader-binding-expression binding)))
      (dolist (statement (shader-specification-statements specification))
        (mapc #'visit (shader-statement-expressions statement))))
    (nreverse expressions)))

(defgeneric shader-expression-uniformity (expression)
  (:documentation
   "Return :WORKGROUP or :INVOCATION for the expression's finest variation."))

(defun combine-shader-uniformities (&rest uniformities)
  (if (member :invocation uniformities) :invocation :workgroup))

(defmethod shader-expression-uniformity ((expression shader-literal))
  (declare (ignore expression))
  :workgroup)

(defmethod shader-expression-uniformity ((expression shader-reference))
  (let ((target (shader-reference-target expression)))
    (typecase target
      (shader-binding
       (shader-expression-uniformity (shader-binding-expression target)))
      (shader-task-payload-field :workgroup)
      (shader-uniform-member :workgroup)
      (shader-resource :workgroup)
      (shader-interface-variable
       (if (member (shader-interface-built-in target)
                   '(:workgroup-id :num-workgroups :workgroup-size
                     :wave-lane-count))
           :workgroup
           :invocation))
      (t :invocation))))

(defmethod shader-expression-uniformity ((expression shader-expression))
  (apply #'combine-shader-uniformities
         (mapcar #'shader-expression-uniformity
                 (shader-expression-children expression))))

(defun shader-expression-workgroup-uniform-p (expression)
  (eq :workgroup (shader-expression-uniformity expression)))

(defun shader-symbol= (left right)
  (and (symbolp left) (symbolp right)
       (string-equal (symbol-name left) (symbol-name right))))

(defun find-shader-environment-value (name environment)
  (loop for (candidate . value) in environment
        when (shader-symbol= name candidate)
          return value))

(defun shader-environment-value (name environment source-form)
  (or (find-shader-environment-value name environment)
      (error 'shader-language-error
             :form source-form :reason :unknown-name :details name)))

(defun make-shader-reference (name environment source-form)
  (let ((target (shader-environment-value name environment source-form)))
    (when (and (typep target 'shader-task-payload-field)
               (shader-task-payload-field-element-count target))
      (error 'shader-language-error
             :form source-form :reason :payload-array-requires-element
             :details name))
    (when (typep target 'shader-storage-buffer)
      (error 'shader-language-error
             :form source-form :reason :storage-buffer-requires-element
             :details name))
    (when (typep target 'shader-shared-array)
      (error 'shader-language-error
             :form source-form :reason :shared-array-requires-element
             :details name))
    (make-instance 'shader-reference
                   :target target
                   :type (etypecase target
                           (shader-variable-declaration
                            (shader-declaration-type target))
                           (shader-binding
                            (shader-expression-type
                             (shader-binding-expression target))))
                   :quantity-specification
                   (etypecase target
                     (shader-variable-declaration
                      (shader-declaration-quantity-specification target))
                     (shader-binding
                      (shader-expression-quantity-specification
                       (shader-binding-expression target))))
                   :quantity-layout
                   (etypecase target
                     (shader-variable-declaration
                      (shader-declaration-quantity-layout target))
                     (shader-binding
                      (shader-expression-quantity-layout
                       (shader-binding-expression target))))
                   :source-form source-form)))

(defun shader-numeric-type-p (type)
  "Whether TYPE is a scalar or vector with arithmetic: not opaque, not a
boolean, not a matrix or structure."
  (and (shader-type-component-count type)
       (not (eq :bool (shader-type-scalar-kind type)))))

(defun require-shader-types (predicate operands source-form reason)
  (unless (funcall predicate (mapcar #'shader-expression-type operands))
    (error 'shader-language-error
           :form source-form :reason reason
           :details (mapcar (lambda (operand)
                              (shader-type-name
                               (shader-expression-type operand)))
                            operands))))

(defgeneric infer-shader-call-type (operator operands source-form)
  (:documentation
   "Check OPERANDS against OPERATOR's contract and return the call's type."))

(defgeneric infer-shader-call-quantity-specification
    (operator operands source-form)
  (:documentation
   "Derive semantic meaning for one shader call once annotations enter it."))

(defgeneric infer-shader-call-quantity-layout (operator operands source-form)
  (:documentation
   "Derive a packed semantic layout for one shader call, or return NIL."))

(defmethod infer-shader-call-quantity-layout
    (operator operands source-form)
  (declare (ignore operator operands source-form))
  nil)

(defmethod infer-shader-call-quantity-specification
    (operator operands source-form)
  "Derive semantics totally once any operand descends from an annotation.

An entirely unannotated graph remains valid legacy shader source.  Once an
annotation enters a calculation, however, a missing operand specification or
an operator without a backend-neutral rule is a source error rather than a
silent loss of meaning."
  (handler-case
      (lang:infer-arithmetic-call-quantity-specification
       operator operands source-form)
    (lang:arithmetic-language-error (condition)
      (error 'shader-language-error
             :form (lang:arithmetic-language-error-form condition)
             :reason (lang:arithmetic-language-error-reason condition)
             :details (lang:arithmetic-language-error-details condition)))))

(defun require-semantic-operands (operands source-form indices)
  (loop for index in indices
        for operand = (nth index operands)
        for specification = (and operand
                                 (shader-expression-quantity-specification
                                  operand))
        unless specification
          collect (and operand (shader-expression-form operand)) into missing
        finally
           (when missing
             (error 'shader-language-error
                    :form source-form
                    :reason :missing-quantity-specification
                    :details missing))))

(defun require-dimensionless-coordinate (specification source-form)
  (unless (and (= (math:quantity-specification-tensor-order specification) 1)
               (math:dimensionless-p
                (math:quantity-specification-dimension specification))
               (math:unitless-p
                (math:quantity-specification-unit specification)))
    (error 'shader-language-error
           :form source-form :reason :invalid-sample-coordinate-quantity
           :details specification)))

(defun shader-resource-target (expression)
  "The resource EXPRESSION denotes through references and bindings, or NIL."
  (loop
    (unless (typep expression 'shader-reference)
      (return nil))
    (let ((target (shader-reference-target expression)))
      (typecase target
        (shader-resource (return target))
        (shader-binding (setf expression (shader-binding-expression target)))
        (t (return nil))))))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'sample)) operands source-form)
  (declare (ignore operator))
  (let ((coordinate (third operands)))
    (when (shader-expression-quantity-checked-p coordinate)
      (require-semantic-operands operands source-form '(2))
      (require-dimensionless-coordinate
       (shader-expression-quantity-specification coordinate) source-form)))
  (let ((texture (shader-resource-target (first operands))))
    (shader-resource-sample-quantity-specification texture)))

(defmethod infer-shader-call-quantity-layout
    ((operator (eql 'sample)) operands source-form)
  (declare (ignore operator source-form))
  (let ((texture (shader-resource-target (first operands))))
    (shader-resource-sample-quantity-layout texture)))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'texel-load)) operands source-form)
  (declare (ignore operator source-form))
  (let ((texture (shader-resource-target (first operands))))
    (shader-resource-sample-quantity-specification texture)))

(defmethod infer-shader-call-quantity-layout
    ((operator (eql 'texel-load)) operands source-form)
  (declare (ignore operator source-form))
  (let ((texture (shader-resource-target (first operands))))
    (shader-resource-sample-quantity-layout texture)))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'uint)) operands source-form)
  (declare (ignore operator operands source-form))
  nil)

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'uint64)) operands source-form)
  (declare (ignore operator operands source-form))
  nil)

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'float)) operands source-form)
  (declare (ignore operator operands source-form))
  nil)

(defmethod infer-shader-call-quantity-layout
    ((operator (eql 'uint)) operands source-form)
  (declare (ignore operator operands source-form))
  nil)

(defmethod infer-shader-call-quantity-layout
    ((operator (eql 'uint64)) operands source-form)
  (declare (ignore operator operands source-form))
  nil)

(defmethod infer-shader-call-quantity-layout
    ((operator (eql 'float)) operands source-form)
  (declare (ignore operator operands source-form))
  nil)

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'sample-compare)) operands source-form)
  (declare (ignore operator))
  (let ((coordinate (third operands))
        (reference (car (last operands))))
    (when (or (shader-expression-quantity-checked-p coordinate)
              (shader-expression-quantity-checked-p reference))
      (require-semantic-operands
       operands source-form (list 2 (1- (length operands))))
      (require-dimensionless-coordinate
       (shader-expression-quantity-specification coordinate) source-form)
      (unless (zerop (math:quantity-specification-tensor-order
                      (shader-expression-quantity-specification reference)))
        (error 'shader-language-error
               :form source-form :reason :invalid-depth-reference-quantity
               :details
               (shader-expression-quantity-specification reference)))
      (math:make-quantity-specification nil))))

(defun infer-vector-constructor-quantity-specification
    (operator operands source-form)
  (declare (ignore operator))
  (when (some #'shader-expression-quantity-checked-p operands)
    (require-semantic-operands
     operands source-form (loop for index below (length operands) collect index))
    (let* ((specifications
             (mapcar #'shader-expression-quantity-specification operands))
           (first (first specifications))
           (name (math:quantity-specification-name first)))
      (dolist (specification (rest specifications))
        (unless (and (math:dimension=
                      (math:quantity-specification-dimension specification)
                      (math:quantity-specification-dimension first))
                     (math:unit-expression=
                      (math:quantity-specification-unit specification)
                      (math:quantity-specification-unit first))
                     (eq (math:quantity-specification-character specification)
                         (math:quantity-specification-character first)))
          (error 'shader-language-error
                 :form source-form
                 :reason :invalid-quantity-operation
                 :details :incompatible-vector-constituents))
        (unless (eq (math:quantity-specification-name specification) name)
          (setf name nil)))
      (math:make-quantity-specification
       name
       :dimension (math:quantity-specification-dimension first)
       :unit (math:quantity-specification-unit first)
       :tensor-order 1
       :character (math:quantity-specification-character first)))))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'vec2)) operands source-form)
  (infer-vector-constructor-quantity-specification
   operator operands source-form))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'vec3)) operands source-form)
  (infer-vector-constructor-quantity-specification
   operator operands source-form))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'vec4)) operands source-form)
  (infer-vector-constructor-quantity-specification
   operator operands source-form))

(defun infer-difference-unary-quantity (operands source-form)
  (let ((operand (first operands)))
    (when (shader-expression-quantity-checked-p operand)
      (require-semantic-operands operands source-form '(0))
      (math:copy-quantity-specification
       (shader-expression-quantity-specification operand)
       :character :difference))))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'fract)) operands source-form)
  (declare (ignore operator))
  (infer-difference-unary-quantity operands source-form))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'derivative-x)) operands source-form)
  (declare (ignore operator))
  (infer-difference-unary-quantity operands source-form))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'derivative-y)) operands source-form)
  (declare (ignore operator))
  (infer-difference-unary-quantity operands source-form))

(defmethod infer-shader-call-type (operator operands source-form)
  (declare (ignore operands))
  (error 'shader-language-error
         :form source-form :reason :unknown-operator :details operator))

(defun require-numeric-operands (operator operands source-form)
  (unless operands
    (error 'shader-language-error
           :form source-form :reason :missing-operands :details operator))
  (require-shader-types
   (lambda (types) (every #'shader-numeric-type-p types))
   operands source-form :non-numeric-arithmetic))

(defun infer-uniform-arithmetic-type (operator operands source-form)
  "The shared + and - contract: every operand carries one common type."
  (require-numeric-operands operator operands source-form)
  (let ((types (mapcar #'shader-expression-type operands)))
    (unless (every (lambda (type) (shader-type= type (first types)))
                   (rest types))
      (error 'shader-language-error
             :form source-form :reason :incompatible-arithmetic-types
             :details (mapcar #'shader-type-name types)))
    (first types)))

(defmethod infer-shader-call-type ((operator (eql '+)) operands source-form)
  (infer-uniform-arithmetic-type operator operands source-form))

(defmethod infer-shader-call-type ((operator (eql '-)) operands source-form)
  (infer-uniform-arithmetic-type operator operands source-form))

(defun shader-product-type (left right)
  "The type of one matrix product step (* LEFT RIGHT), or NIL: matrix times
matrix, matrix times column vector, row vector times matrix, and matrix and
float scalar either way.  Matrices are square, so every vector is a column."
  (let ((left (find-shader-type left))
        (right (find-shader-type right)))
    (cond ((and (shader-matrix-type-p left) (shader-matrix-type-p right))
           (and (eq left right) left))
          ((shader-matrix-type-p left)
           (cond ((shader-float-type-p right) left)
                 ((shader-type= right (shader-type-column-type left))
                  (find-shader-type (shader-type-column-type left)))))
          ((shader-matrix-type-p right)
           (cond ((shader-float-type-p left) right)
                 ((shader-type= left (shader-type-column-type right))
                  (find-shader-type (shader-type-column-type right))))))))

(defun infer-matrix-product-type (operands source-form)
  "Fold a product that involves a matrix left to right, one step at a time."
  (let ((types (mapcar #'shader-expression-type operands)))
    (reduce (lambda (left right)
              (or (if (or (shader-matrix-type-p left)
                          (shader-matrix-type-p right))
                      (shader-product-type left right)
                      (and (every #'shader-numeric-type-p (list left right))
                           (eq :float (shader-type-scalar-kind left))
                           (eq :float (shader-type-scalar-kind right))
                           (cond ((shader-type= left right) left)
                                 ((shader-float-type-p left) right)
                                 ((shader-float-type-p right) left))))
                  (error 'shader-language-error
                         :form source-form :reason :incompatible-product-types
                         :details (mapcar #'shader-type-name types))))
            (rest types) :initial-value (first types))))

(defmethod infer-shader-call-type ((operator (eql '*)) operands source-form)
  (when (some (lambda (operand)
                (shader-matrix-type-p (shader-expression-type operand)))
              operands)
    (return-from infer-shader-call-type
      (infer-matrix-product-type operands source-form)))
  (require-numeric-operands operator operands source-form)
  (let* ((types (mapcar #'shader-expression-type operands))
         (vectors (remove-if-not #'shader-vector-type-p types)))
    (cond ((every (lambda (type) (shader-type= type (first types)))
                  (rest types))
           (first types))
          ((and vectors
                (eq :float
                    (shader-type-scalar-kind (first vectors)))
                (every (lambda (type)
                         (or (shader-float-type-p type)
                             (shader-type= type (first vectors))))
                       types))
           (first vectors))
          (t
           (error 'shader-language-error
                  :form source-form :reason :incompatible-product-types
                  :details (mapcar #'shader-type-name types))))))

(defmethod infer-shader-call-type ((operator (eql '/)) operands source-form)
  (require-numeric-operands operator operands source-form)
  (let ((types (mapcar #'shader-expression-type operands)))
    (unless (= (length types) 2)
      (error 'shader-language-error
             :form source-form :reason :division-arity))
    (cond ((shader-type= (first types) (second types)) (first types))
          ((and (shader-vector-type-p (first types))
                (eq :float
                    (shader-type-scalar-kind (first types)))
                (shader-float-type-p (second types)))
           (first types))
          (t
           (error 'shader-language-error
                  :form source-form :reason :incompatible-division-types
                  :details (mapcar #'shader-type-name types))))))

(defun infer-comparison-type (operands source-form &key equality-p)
  "Two operands of one float, signed, or unsigned scalar or vector type (or,
for equality, boolean) compare componentwise: a scalar comparison is a BOOL,
a vector comparison a BVEC of the same width.  #CAI3RP"
  (require-shader-types
   (lambda (types)
     (and (= 2 (length types))
          (shader-type-component-count (first types))
          (member (shader-type-scalar-kind (first types))
                  (if equality-p
                      '(:float :uint :int :bool)
                      '(:float :uint :int)))
          (eql 32 (or (shader-type-bit-width (first types)) 32))
          (shader-type= (first types) (second types))))
   operands source-form :invalid-comparison)
  (vector-type-for-width
   (shader-type-component-count (shader-expression-type (first operands)))
   source-form :bool))

(defmacro define-comparison-type (operator &optional equality-p)
  `(defmethod infer-shader-call-type
       ((operator (eql ',operator)) operands source-form)
     (declare (ignore operator))
     (infer-comparison-type operands source-form :equality-p ,equality-p)))

(define-comparison-type <)
(define-comparison-type <=)
(define-comparison-type >)
(define-comparison-type >=)
(define-comparison-type = t)
(define-comparison-type /= t)

(defun swizzle-components (designator source-form)
  (let* ((name (string-downcase (symbol-name designator)))
         (indices
           (loop for character across name
                 collect (or (position character "xyzw")
                             (position character "rgba")
                             (error 'shader-language-error
                                    :form source-form
                                    :reason :invalid-swizzle
                                    :details designator)))))
    (unless (<= 1 (length indices) 4)
      (error 'shader-language-error
             :form source-form :reason :invalid-swizzle-length
             :details designator))
    indices))

(defun vector-type-for-width
    (width source-form &optional (scalar-kind :float) bit-width)
  (find-shader-type
   (if (eql bit-width 64)
       (ecase scalar-kind (:uint (ecase width (1 :uint64))))
       (ecase scalar-kind
         (:float (ecase width (1 :float) (2 :vec2) (3 :vec3) (4 :vec4)))
         (:uint (ecase width (1 :uint) (2 :uvec2) (3 :uvec3) (4 :uvec4)))
         (:int (ecase width (1 :int) (2 :ivec2) (3 :ivec3) (4 :ivec4)))
         (:bool (ecase width (1 :bool) (2 :bvec2) (3 :bvec3) (4 :bvec4)))))
   source-form))

(defun vector-constructor-width (operands source-form)
  (loop for operand in operands
        for count = (shader-type-component-count
                     (shader-expression-type operand))
        unless count
          do (error 'shader-language-error
                    :form source-form :reason :opaque-vector-constituent)
        sum count))

(defmethod infer-shader-call-type ((operator (eql 'dot)) operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= (length types) 2)
          (shader-vector-type-p (first types))
          (eq :float (shader-type-scalar-kind (first types)))
          (shader-type= (first types) (second types))))
   operands source-form :invalid-dot-product)
  (find-shader-type :float))

(defun require-scalar-conversion (operands source-form reason kinds)
  (require-shader-types
   (lambda (types)
     (and (= (length types) 1)
          (eql 1 (shader-type-component-count (first types)))
          (member (shader-type-scalar-kind (first types)) kinds)))
   operands source-form reason))

;;; Scalar conversions.  Float to integer truncates toward zero, and a value
;;; out of the target's range is undefined, as in every target; signed and
;;; unsigned convert by reinterpreting the 32 bits (two's complement); a
;;; boolean converts to one or zero.  #CAI3RP
(defmethod infer-shader-call-type ((operator (eql 'uint)) operands source-form)
  (require-scalar-conversion operands source-form :invalid-uint-conversion
                             '(:float :uint :int :bool))
  (find-shader-type :uint))

(defmethod infer-shader-call-type
    ((operator (eql 'uint64)) operands source-form)
  (require-scalar-conversion operands source-form :invalid-uint64-conversion
                             '(:float :uint))
  (find-shader-type :uint64))

(defmethod infer-shader-call-type ((operator (eql 'float)) operands source-form)
  (require-scalar-conversion operands source-form :invalid-float-conversion
                             '(:float :uint :int :bool))
  (find-shader-type :float))

(defmethod infer-shader-call-type ((operator (eql 'int)) operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= (length types) 1)
          (eql 1 (shader-type-component-count (first types)))
          (member (shader-type-scalar-kind (first types))
                  '(:float :uint :int :bool))
          (eql 32 (or (shader-type-bit-width (first types)) 32))))
   operands source-form :invalid-int-conversion)
  (find-shader-type :int))

(defmethod parse-shader-operator-call ((operator (eql 'int)) form environment)
  "An integer literal names a signed constant directly; anything else is a
conversion."
  (if (and (= (length form) 2) (integerp (second form)))
      (make-shader-typed-literal (second form) :int form)
      (call-next-method)))

(defmethod parse-shader-operator-call ((operator (eql 'uint)) form environment)
  "A non-negative integer literal names an unsigned constant directly, exact
over all 32 bits (hash constants such as #x9E3779B9 do not survive a float);
anything else is a conversion."
  (if (and (= (length form) 2) (integerp (second form)))
      (make-shader-typed-literal (second form) :uint form)
      (call-next-method)))

(defun require-integer-operands (operands source-form reason)
  "Two operands of one 32-bit integer scalar or vector type."
  (require-shader-types
   (lambda (types)
     (and (= (length types) 2)
          (shader-integer-type-p (first types))
          (shader-type= (first types) (second types))))
   operands source-form reason)
  (shader-expression-type (first operands)))

(defmethod infer-shader-call-type ((operator (eql 'mod)) operands source-form)
  ;; The 64-bit unsigned scalar remainder predates the 32-bit integer family.
  (if (and (= (length operands) 2)
           (every (lambda (operand)
                    (shader-type= (shader-expression-type operand) :uint64))
                  operands))
      (find-shader-type :uint64)
      (require-integer-operands operands source-form :invalid-modulus)))

(defmethod infer-shader-call-type ((operator (eql 'rem)) operands source-form)
  (require-integer-operands operands source-form :invalid-remainder))

(defmethod infer-shader-call-type ((operator (eql 'mix)) operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= (length types) 3)
          (shader-type= (first types) (second types))
          (eq :float (shader-type-scalar-kind (first types)))
          (shader-float-type-p (third types))))
   operands source-form :invalid-mix)
  (shader-expression-type (first operands)))

;;; The extended-math family shares one componentwise contract: a fixed or
;;; open operand count, every operand carrying the same scalar or vector
;;; type, and a result of that type.  Each operator states its accepted
;;; signature explicitly instead of promising every GLSL overload.

(defun infer-uniform-extended-type
    (operator operands source-form minimum maximum &optional (kinds '(:float)))
  "Check a componentwise operation over one uniform type whose scalar kind
is among KINDS (32-bit integers only, never the 64-bit unsigned type)."
  (unless (and (<= minimum (length operands))
               (or (null maximum) (<= (length operands) maximum)))
    (error 'shader-language-error
           :form source-form :reason :wrong-operand-count
           :details (list operator (length operands))))
  (let ((type (infer-uniform-arithmetic-type
               operator operands source-form)))
    (unless (and (member (shader-type-scalar-kind type) kinds)
                 (eql 32 (shader-type-bit-width type)))
      (error 'shader-language-error
             :form source-form :reason :invalid-extended-math-type
             :details (shader-type-name type)))
    type))

;;; MIN, MAX, and CLAMP order signed and unsigned integers as well as floats;
;;; ABS and SIGNUM accept signed integers.
(defmethod infer-shader-call-type ((operator (eql 'min)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 2 nil
                               '(:float :int :uint)))

(defmethod infer-shader-call-type ((operator (eql 'max)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 2 nil
                               '(:float :int :uint)))

(defmethod infer-shader-call-type ((operator (eql 'abs)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 1 1
                               '(:float :int)))

(defmethod infer-shader-call-type
    ((operator (eql 'signum)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 1 1
                               '(:float :int)))

(defmethod infer-shader-call-type ((operator (eql 'sqrt)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 1 1))

(macrolet
    ((define-unary-extended-type (&rest operators)
       `(progn
          ,@(mapcar
             (lambda (operator)
               `(defmethod infer-shader-call-type
                    ((operator (eql ',operator)) operands source-form)
                  (infer-uniform-extended-type
                   operator operands source-form 1 1)))
             operators))))
  (define-unary-extended-type floor fract sin cos exp log))

(defmethod infer-shader-call-type
    ((operator (eql 'derivative-x)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 1 1))

(defmethod infer-shader-call-type
    ((operator (eql 'derivative-y)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 1 1))

(defmethod infer-shader-call-type ((operator (eql 'expt)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 2 2))

(defmethod infer-shader-call-type ((operator (eql 'clamp)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 3 3
                               '(:float :int :uint)))

(defmethod infer-shader-call-type
    ((operator (eql 'smoothstep)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 3 3))

(defmethod infer-shader-call-type ((operator (eql 'step)) operands source-form)
  (infer-uniform-extended-type operator operands source-form 2 2))

(defmethod infer-shader-call-type
    ((operator (eql 'normalize)) operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= (length types) 1)
          (shader-vector-type-p (first types))
          (eq :float (shader-type-scalar-kind (first types)))))
   operands source-form :invalid-normalize)
  (shader-expression-type (first operands)))

(defun infer-vector-constructor-type (type-name width operands source-form)
  "A vector constructor either converts one operand of its own width
componentwise from another scalar kind, repeats one scalar of its own kind,
or assembles constituents of its own kind whose widths sum to WIDTH."
  (let* ((type (find-shader-type type-name))
         (kind (shader-type-scalar-kind type)))
    (if (and (= 1 (length operands))
             (eql width (shader-type-component-count
                         (shader-expression-type (first operands))))
             (> width 1))
        (unless (member (shader-type-scalar-kind
                         (shader-expression-type (first operands)))
                        '(:float :uint :int :bool))
          (error 'shader-language-error
                 :form source-form :reason :invalid-vector-conversion
                 :details (shader-type-name
                           (shader-expression-type (first operands)))))
        (progn
          (unless (or (= width (vector-constructor-width operands source-form))
                      (and (= 1 (length operands))
                           (eql 1 (shader-type-component-count
                                   (shader-expression-type (first operands))))))
            (error 'shader-language-error
                   :form source-form :reason :invalid-vector-width
                   :details width))
          (unless (every (lambda (operand)
                           (let ((operand-type
                                   (shader-expression-type operand)))
                             (and (eq kind
                                      (shader-type-scalar-kind operand-type))
                                  (eql (shader-type-bit-width type)
                                       (shader-type-bit-width
                                        operand-type)))))
                         operands)
            (error 'shader-language-error
                   :form source-form
                   :reason (if (eq kind :uint)
                               :invalid-unsigned-vector-constituent
                               :invalid-vector-constituent)
                   :details (mapcar (lambda (operand)
                                      (shader-type-name
                                       (shader-expression-type operand)))
                                    operands)))))
    type))

(defun shader-vector-conversion-p (expression)
  "Whether a vector constructor call EXPRESSION converts one operand of
another scalar kind, rather than assembling constituents."
  (let ((operands (shader-call-operands expression)))
    (and (= 1 (length operands))
         (shader-vector-type-p (shader-expression-type (first operands)))
         (not (eq (shader-type-scalar-kind (shader-expression-type expression))
                  (shader-type-scalar-kind
                   (shader-expression-type (first operands))))))))

(macrolet ((constructors (&rest specs)
             `(progn
                ,@(loop for (operator type width) in specs
                        collect
                        `(defmethod infer-shader-call-type
                             ((operator (eql ',operator)) operands source-form)
                           (infer-vector-constructor-type
                            ,type ,width operands source-form))))))
  (constructors (vec2 :vec2 2) (vec3 :vec3 3) (vec4 :vec4 4)
                (uvec2 :uvec2 2) (uvec3 :uvec3 3) (uvec4 :uvec4 4)
                (ivec2 :ivec2 2) (ivec3 :ivec3 3) (ivec4 :ivec4 4)
                (bvec2 :bvec2 2) (bvec3 :bvec3 3) (bvec4 :bvec4 4)))

;;; Operators are named by ordinary symbols, treating the shader language as
;;; a small compiled subset of Common Lisp plus a vector library.  Where CL
;;; already has the word with the right meaning the operator IS that symbol:
;;; + is CL:+, exactly as SBCL's own compiler keys IR knowledge off standard
;;; names it never funcalls.  Where CL is silent (DOT, MIX, SWIZZLE, ...) the
;;; operator is an exported symbol of this package.  A SHADER-CALL stores the
;;; symbol, never a resolved behavior object, so redefining an operator's
;;; methods reaches every existing specification on its next compile.

(defvar *shader-operator-documentation* (make-hash-table :test #'eq))

(defmethod documentation ((name symbol) (type (eql 'shader-operator)))
  (gethash name *shader-operator-documentation*))

(defmethod (setf documentation)
    (new-value (name symbol) (type (eql 'shader-operator)))
  (if new-value
      (setf (gethash name *shader-operator-documentation*) new-value)
      (progn (remhash name *shader-operator-documentation*) nil)))

(defgeneric shader-operator-p (operator)
  (:documentation
   "Whether OPERATOR names an operator of the shader language.

Membership is an open set of EQL methods: DEFINE-SHADER-OPERATOR admits a
name, and the operator's behavior arrives as further EQL methods on
PARSE-SHADER-OPERATOR-CALL, INFER-SHADER-CALL-TYPE, and LOWER-SHADER-CALL."))

(defmethod shader-operator-p (operator)
  (declare (ignore operator))
  nil)

(defmacro define-shader-operator (name &optional documentation)
  "Admit NAME into the shader operator vocabulary, with its documentation.

Documentation lives under the SHADER-OPERATOR doc-type, so shader meaning
never collides with a standard symbol's function documentation:
\(DOCUMENTATION 'CL:+ 'SHADER-OPERATOR) answers for shaders alone."
  `(progn
     (defmethod shader-operator-p ((operator (eql ',name)))
       t)
     ,@(when documentation
         `((setf (documentation ',name 'shader-operator) ,documentation)))
     ',name))

(define-shader-operator +
  "Componentwise addition of uniformly typed scalar or vector values.")
(define-shader-operator -
  "Componentwise subtraction, or negation when given a single operand.")
(define-shader-operator *
  "Chained multiplication of scalars, matching vectors, and vector-scalar pairs.")
(define-shader-operator /
  "Componentwise division of matching values, or a float vector by a scalar.")
(define-shader-operator dot
  "The scalar inner product of two vectors of the same width.")
(define-shader-operator sample
  "Sample a two-dimensional texture through a sampler at a UV coordinate.")
(define-shader-operator sample-compare
  "Compare a depth reference through a comparison sampler at a UV coordinate.")
(define-shader-operator texel-load
  "Load one exact two-dimensional texel at an unsigned integer coordinate.")
(define-shader-operator payload-element
  "Read one indexed element of the task payload shared with a mesh shader.")
(define-shader-operator buffer-element
  "Read one indexed element of a storage buffer resource.")
(define-shader-operator ldb
  "Extract the unsigned bit field (BYTE SIZE POSITION) of one unsigned scalar.")
(define-shader-operator derivative-x
  "Return the horizontal screen-space derivative of a fragment value.")
(define-shader-operator derivative-y
  "Return the vertical screen-space derivative of a fragment value.")
(define-shader-operator uint
  "Convert one scalar float, integer, or boolean to a 32-bit unsigned integer,
or name an unsigned integer literal.")
(define-shader-operator int
  "Convert one scalar to a 32-bit signed integer, or name an integer literal.")
(define-shader-operator uint64
  "Convert one scalar float or unsigned value to a 64-bit unsigned integer.")
(define-shader-operator float
  "Convert one scalar float, integer, or boolean to a 32-bit float.")
(define-shader-operator mod
  "The floored integer modulus, whose sign follows the divisor, as CL:MOD.")
(define-shader-operator rem
  "The truncated integer remainder, whose sign follows the dividend (C's %).")
(define-shader-operator mix
  "Linear interpolation from one value toward another by a scalar amount.")
(define-shader-operator vec2
  "Construct a float two-vector; one float scalar fills both components.")
(define-shader-operator vec3
  "Construct a float three-vector; one float scalar fills every component.")
(define-shader-operator vec4
  "Construct a float four-vector; one float scalar fills every component.")
(define-shader-operator uvec2
  "Construct an unsigned two-vector; one uint scalar fills both components.")
(define-shader-operator uvec3
  "Construct an unsigned three-vector; one uint scalar fills every component.")
(define-shader-operator uvec4
  "Construct an unsigned four-vector; one uint scalar fills every component.")
(define-shader-operator ivec2
  "Construct or convert a signed two-vector; one int scalar fills both components.")
(define-shader-operator ivec3
  "Construct or convert a signed three-vector; one int scalar fills every component.")
(define-shader-operator ivec4
  "Construct or convert a signed four-vector; one int scalar fills every component.")
(define-shader-operator bvec2
  "Construct a boolean two-vector or test a two-vector against zero;
one boolean scalar fills both components.")
(define-shader-operator bvec3
  "Construct a boolean three-vector or test a three-vector against zero;
one boolean scalar fills every component.")
(define-shader-operator bvec4
  "Construct a boolean four-vector or test a four-vector against zero;
one boolean scalar fills every component.")
(define-shader-operator swizzle
  "Select and reorder vector components by a designator such as :XYZ or :RGB.")
(define-shader-operator min
  "The componentwise minimum of two or more uniformly typed values.")
(define-shader-operator max
  "The componentwise maximum of two or more uniformly typed values.")
(define-shader-operator abs
  "The componentwise absolute value of one scalar or vector.")
(define-shader-operator signum
  "The componentwise sign: negative one, zero, or positive one.")
(define-shader-operator sqrt
  "The componentwise square root of one scalar or vector.")
(define-shader-operator expt
  "Raise a value to a power, componentwise over one uniform type.")
;;; The transcendental and lattice family: what procedural image mathematics
;;; needs to build hashes, value noise, and periodic shaping without a table.
(define-shader-operator floor
  "The componentwise greatest integer not above one scalar or vector.")
(define-shader-operator fract
  "The componentwise fractional part: the value less its floor.")
(define-shader-operator sin
  "The componentwise sine of one scalar or vector of radians.")
(define-shader-operator cos
  "The componentwise cosine of one scalar or vector of radians.")
(define-shader-operator exp
  "The componentwise natural exponential of one scalar or vector.")
(define-shader-operator log
  "The componentwise natural logarithm of one scalar or vector.")
(define-shader-operator <
  "Componentwise less-than of two numbers or vectors: a BOOL or BVEC.")
(define-shader-operator <=
  "Componentwise less-or-equal of two numbers or vectors: a BOOL or BVEC.")
(define-shader-operator >
  "Componentwise greater-than of two numbers or vectors: a BOOL or BVEC.")
(define-shader-operator >=
  "Componentwise greater-or-equal of two numbers or vectors: a BOOL or BVEC.")
(define-shader-operator =
  "Componentwise equality of two values of one type: a BOOL or BVEC.")
(define-shader-operator /=
  "Componentwise inequality of two values of one type: a BOOL or BVEC.")
(define-shader-operator clamp
  "Constrain a value between uniformly typed lower and upper bounds.")
(define-shader-operator smoothstep
  "Hermite interpolation from zero to one across an edge pair, then a value.")
(define-shader-operator step
  "Return zero below an edge and one at or above it, componentwise.")
(define-shader-operator normalize
  "Scale one vector to unit length.")
(define-shader-operator quantity
  "Construct an explicitly meaningful scalar or vector literal.")
(define-shader-operator assume-quantity
  "State an explicit semantic assumption about an otherwise raw value.")
(define-shader-operator interpret
  "Assign a checked semantic quantity specification without emitting code.")
(define-shader-operator representation
  "Expose a semantic value's raw representation without emitting code.")
(define-shader-operator project-point
  "Apply a named projective map to a semantic affine point.")
(define-shader-operator project-sample
  "Project a homogeneous map application into its declared sampling product.")
(define-shader-operator convert-unit
  "Explicitly express a semantic quantity in another compatible unit.")
;;; Integers, booleans, and bits.  #CAI3RP
;;;
;;; Signed integers are two's complement and wrap on overflow in every
;;; target.  Integer / truncates toward zero, REM is the truncated remainder
;;; (C's %), and MOD the floored modulus (CL:MOD); division by zero is
;;; undefined.  Booleans combine with AND, OR, and NOT, and select
;;; componentwise with SELECT.  Bitwise operators keep Common Lisp's names:
;;; LOGAND, LOGIOR, LOGXOR, and LOGNOT; ASH shifts by a constant count, left
;;; when positive and right when negative; SHIFT-LEFT and SHIFT-RIGHT shift
;;; by a run-time count.  Right shifts are arithmetic for signed values and
;;; logical for unsigned ones, and every shift is within the operand's 32
;;; bits: a count of 32 or more is undefined.  BIT-CAST reinterprets 32-bit
;;; components between float, signed, and unsigned.

(define-shader-operator and
  "True when every boolean operand is: componentwise over BVECs.")
(define-shader-operator or
  "True when some boolean operand is: componentwise over BVECs.")
(define-shader-operator not
  "The boolean negation of one BOOL or BVEC, componentwise.")
(define-shader-operator any
  "True when some component of one BVEC is true.")
(define-shader-operator all
  "True when every component of one BVEC is true.")
(define-shader-operator select
  "(SELECT CONDITION THEN ELSE): componentwise choice by a BOOL or BVEC.")
(define-shader-operator logand
  "The bitwise and of integer scalars or vectors of one type.")
(define-shader-operator logior
  "The bitwise inclusive or of integer scalars or vectors of one type.")
(define-shader-operator logxor
  "The bitwise exclusive or of integer scalars or vectors of one type.")
(define-shader-operator lognot
  "The bitwise complement of one integer scalar or vector.")
(define-shader-operator ash
  "(ASH VALUE COUNT): shift by a constant, left if positive, right if not.")
(define-shader-operator shift-left
  "(SHIFT-LEFT VALUE COUNT): shift left by a run-time integer count.")
(define-shader-operator shift-right
  "(SHIFT-RIGHT VALUE COUNT): arithmetic for signed values, else logical.")
(define-shader-operator count-leading-zeros
  "(COUNT-LEADING-ZEROS VALUE): leading zero bits of a 32-bit unsigned scalar or vector.")
(define-shader-operator bit-cast
  "(BIT-CAST TYPE VALUE): reinterpret VALUE's 32-bit components as TYPE.")

(defun make-shader-typed-literal (value type-name source-form)
  "A literal of an integer or boolean TYPE-NAME holding VALUE."
  (let ((type (find-shader-type type-name source-form)))
    (unless (ecase (shader-type-scalar-kind type)
              (:int (typep value '(signed-byte 32)))
              (:uint (typep value '(unsigned-byte 32)))
              (:bool (member value '(t nil))))
      (error 'shader-language-error
             :form source-form :reason :literal-out-of-range
             :details (list value (shader-type-name type))))
    (make-instance 'shader-literal
                   :value value :type type
                   :quantity-specification nil
                   :source-form source-form)))

(defun require-boolean-operands (operator operands source-form minimum)
  (require-shader-types
   (lambda (types)
     (and (>= (length types) minimum)
          (shader-boolean-type-p (first types))
          (every (lambda (type) (shader-type= type (first types)))
                 (rest types))))
   operands source-form :invalid-boolean-operands)
  (when (and (eq operator 'not) (/= 1 (length operands)))
    (error 'shader-language-error
           :form source-form :reason :wrong-operand-count
           :details (list operator (length operands))))
  (shader-expression-type (first operands)))

(defmethod infer-shader-call-type ((operator (eql 'and)) operands source-form)
  (require-boolean-operands operator operands source-form 1))

(defmethod infer-shader-call-type ((operator (eql 'or)) operands source-form)
  (require-boolean-operands operator operands source-form 1))

(defmethod infer-shader-call-type ((operator (eql 'not)) operands source-form)
  (require-boolean-operands operator operands source-form 1))

(defun infer-boolean-reduction-type (operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= 1 (length types))
          (shader-boolean-type-p (first types))
          (shader-vector-type-p (first types))))
   operands source-form :invalid-boolean-reduction)
  (find-shader-type :bool))

(defmethod infer-shader-call-type ((operator (eql 'any)) operands source-form)
  (infer-boolean-reduction-type operands source-form))

(defmethod infer-shader-call-type ((operator (eql 'all)) operands source-form)
  (infer-boolean-reduction-type operands source-form))

(defmethod infer-shader-call-type
    ((operator (eql 'select)) operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= 3 (length types))
          (shader-boolean-type-p (first types))
          (shader-type= (second types) (third types))
          (eql (shader-type-component-count (first types))
               (shader-type-component-count (second types)))))
   operands source-form :invalid-select)
  (shader-expression-type (second operands)))

(defun infer-bitwise-type (operator operands source-form minimum maximum)
  (unless (and (<= minimum (length operands))
               (or (null maximum) (<= (length operands) maximum)))
    (error 'shader-language-error
           :form source-form :reason :wrong-operand-count
           :details (list operator (length operands))))
  (require-shader-types
   (lambda (types)
     (and (shader-integer-type-p (first types))
          (every (lambda (type) (shader-type= type (first types)))
                 (rest types))))
   operands source-form :invalid-bitwise-operands)
  (shader-expression-type (first operands)))

(defmethod infer-shader-call-type ((operator (eql 'logand)) operands source-form)
  (infer-bitwise-type operator operands source-form 2 nil))

(defmethod infer-shader-call-type ((operator (eql 'logior)) operands source-form)
  (infer-bitwise-type operator operands source-form 2 nil))

(defmethod infer-shader-call-type ((operator (eql 'logxor)) operands source-form)
  (infer-bitwise-type operator operands source-form 2 nil))

(defmethod infer-shader-call-type ((operator (eql 'lognot)) operands source-form)
  (infer-bitwise-type operator operands source-form 1 1))

(defun infer-shift-type (operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= 2 (length types))
          (shader-integer-type-p (first types))
          (shader-integer-type-p (second types))
          (member (shader-type-component-count (second types))
                  (list 1 (shader-type-component-count (first types))))))
   operands source-form :invalid-shift)
  (shader-expression-type (first operands)))

(defmethod infer-shader-call-type
    ((operator (eql 'shift-left)) operands source-form)
  (infer-shift-type operands source-form))

(defmethod infer-shader-call-type
    ((operator (eql 'shift-right)) operands source-form)
  (infer-shift-type operands source-form))

(defmethod infer-shader-call-type
    ((operator (eql 'count-leading-zeros)) operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= 1 (length types))
          (eq :uint (shader-type-scalar-kind (first types)))
          (eql 32 (shader-type-bit-width (first types)))))
   operands source-form :invalid-count-leading-zeros)
  (shader-expression-type (first operands)))

(defmethod parse-shader-operator-call ((operator (eql 'ash)) form environment)
  "Parse (ASH VALUE COUNT) with COUNT a constant integer, kept as the call's
parameter: its sign chooses the direction at compile time."
  (unless (= (length form) 3)
    (error 'shader-language-error :form form :reason :ash-arity))
  (let* ((value (parse-shader-expression (second form) environment))
         (type (shader-expression-type value))
         (count (shader-constant-integer-value (third form))))
    (unless (shader-integer-type-p type)
      (error 'shader-language-error
             :form form :reason :invalid-bitwise-operands
             :details (list (shader-type-name type))))
    (unless (and count (< (abs count) 32))
      (error 'shader-language-error
             :form form :reason :invalid-ash-count :details (third form)))
    (make-instance 'shader-call
                   :operator operator :operands (list value)
                   :parameters (list count) :type type
                   :quantity-specification nil :quantity-layout nil
                   :source-form form)))

(defmethod parse-shader-operator-call
    ((operator (eql 'bit-cast)) form environment)
  "Parse (BIT-CAST TYPE VALUE): the same 32-bit components, read as TYPE."
  (unless (= (length form) 3)
    (error 'shader-language-error :form form :reason :bit-cast-arity))
  (let* ((target (find-shader-type (second form) form))
         (value (parse-shader-expression (third form) environment))
         (type (shader-expression-type value)))
    (unless (and (member (shader-type-scalar-kind type) '(:float :int :uint))
                 (member (shader-type-scalar-kind target) '(:float :int :uint))
                 (eql 32 (shader-type-bit-width type))
                 (eql 32 (shader-type-bit-width target))
                 (eql (shader-type-component-count type)
                      (shader-type-component-count target)))
      (error 'shader-language-error
             :form form :reason :invalid-bit-cast
             :details (list (shader-type-name type)
                            (shader-type-name target))))
    (make-instance 'shader-call
                   :operator operator :operands (list value)
                   :parameters (list (shader-type-name target)) :type target
                   :quantity-specification nil :quantity-layout nil
                   :source-form form)))

;;; These results are raw representations, like the other conversions: a
;;; truth value or a bit pattern has no quantity of its own.
(macrolet ((raw (&rest operators)
             `(progn
                ,@(loop for operator in operators
                        append
                        `((defmethod infer-shader-call-quantity-specification
                              ((operator (eql ',operator)) operands source-form)
                            (declare (ignore operator operands source-form))
                            nil)
                          (defmethod infer-shader-call-quantity-layout
                              ((operator (eql ',operator)) operands source-form)
                            (declare (ignore operator operands source-form))
                            nil))))))
  (raw and or not any all logand logior logxor lognot shift-left shift-right
       count-leading-zeros int ivec2 ivec3 ivec4 bvec2 bvec3 bvec4))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql '/=)) operands source-form)
  ;; Inequality checks its operands' compatibility exactly as equality does.
  (infer-shader-call-quantity-specification '= operands source-form))

(defmethod infer-shader-call-quantity-specification
    ((operator (eql 'select)) operands source-form)
  (destructuring-bind (condition consequent alternative) operands
    (declare (ignore condition))
    (unless (lang:arithmetic-state-compatible-p consequent alternative)
      (error 'shader-language-error
             :form source-form :reason :select-branch-quantity-mismatch
             :details (list (shader-expression-form consequent)
                            (shader-expression-form alternative))))
    (shader-expression-quantity-specification consequent)))

(defmethod infer-shader-call-quantity-layout
    ((operator (eql 'select)) operands source-form)
  (declare (ignore source-form))
  (shader-expression-quantity-layout (second operands)))

;;; Matrices.  #QEHEEE

(define-shader-operator mat2
  "Construct a two-by-two matrix from two VEC2 columns.")
(define-shader-operator mat3
  "Construct a three-by-three matrix from three VEC3 columns.")
(define-shader-operator mat4
  "Construct a four-by-four matrix from four VEC4 columns.")
(define-shader-operator transpose
  "The transpose of one square matrix.")
(define-shader-operator column
  "(COLUMN MATRIX INDEX): one column of a matrix by a constant index.")

(defun infer-matrix-constructor-type (type-name operands source-form)
  (let ((type (find-shader-type type-name)))
    (require-shader-types
     (lambda (types)
       (and (= (length types) (shader-type-column-count type))
            (every (lambda (column)
                     (shader-type= column (shader-type-column-type type)))
                   types)))
     operands source-form :invalid-matrix-columns)
    type))

(defmethod infer-shader-call-type ((operator (eql 'mat2)) operands source-form)
  (infer-matrix-constructor-type :mat2 operands source-form))

(defmethod infer-shader-call-type ((operator (eql 'mat3)) operands source-form)
  (infer-matrix-constructor-type :mat3 operands source-form))

(defmethod infer-shader-call-type ((operator (eql 'mat4)) operands source-form)
  (infer-matrix-constructor-type :mat4 operands source-form))

(defmethod infer-shader-call-type
    ((operator (eql 'transpose)) operands source-form)
  (require-shader-types
   (lambda (types)
     (and (= 1 (length types)) (shader-matrix-type-p (first types))))
   operands source-form :invalid-transpose)
  (shader-expression-type (first operands)))

(defmethod parse-shader-operator-call
    ((operator (eql 'column)) form environment)
  "Parse (COLUMN MATRIX INDEX) with INDEX a constant integer, kept as the
call's parameter."
  (unless (= (length form) 3)
    (error 'shader-language-error :form form :reason :column-arity))
  (let* ((matrix (parse-shader-expression (second form) environment))
         (type (shader-expression-type matrix))
         (index (shader-constant-integer-value (third form))))
    (unless (shader-matrix-type-p type)
      (error 'shader-language-error
             :form form :reason :column-of-non-matrix
             :details (shader-type-name type)))
    (unless (and index (< -1 index (shader-type-column-count type)))
      (error 'shader-language-error
             :form form :reason :invalid-column-index :details (third form)))
    (make-instance 'shader-call
                   :operator operator :operands (list matrix)
                   :parameters (list index)
                   :type (find-shader-type (shader-type-column-type type))
                   :quantity-specification nil :quantity-layout nil
                   :source-form form)))

(macrolet ((raw (&rest operators)
             `(progn
                ,@(loop for operator in operators
                        append
                        `((defmethod infer-shader-call-quantity-specification
                              ((operator (eql ',operator)) operands source-form)
                            (declare (ignore operator operands source-form))
                            nil))))))
  ;; Matrices are raw coefficients: a semantic map (#4XAF9Z) says what one
  ;; means.
  (raw mat2 mat3 mat4 transpose))

;;; Structures.  #V16OXI
;;;
;;; DEFINE-SHADER-STRUCT names a value type of named fields, with Common
;;; Lisp's DEFSTRUCT vocabulary: (MAKE-NAME :FIELD VALUE ...) constructs one
;;; and (NAME-FIELD VALUE) reads a field.  A structure is an ordinary value
;;; -- let-bound, passed to and returned from shader functions, folded over
;;; -- and, when its layout is host-shareable, a storage-buffer element.
;;;
;;; Host-shareable means one layout in std430 SPIR-V, Metal device memory,
;;; HLSL structured buffers, and C++: every field is a 32-bit scalar (4-byte
;;; aligned), a two-component vector (8), a four-component vector or MAT4
;;; (16), or a host-shareable structure (its widest field); every field
;;; already starts at a multiple of its alignment; and the size is a multiple
;;; of the structure's alignment.  No target then inserts padding, so the
;;; offsets are the running sums of the sizes and HLSL's tightly packed
;;; structured buffers agree with the aligned layouts.  Three-component
;;; vectors, booleans, MAT2, MAT3, and 64-bit scalars are not host-shareable;
;;; pad with explicit fields instead.

(defclass shader-struct-type (shader-type)
  ((fields
    :initarg :fields
    :accessor shader-struct-type-fields)
   (constructor
    :initarg :constructor
    :reader shader-struct-type-constructor)
   (size
    :initarg :size
    :initform nil
    :accessor shader-struct-type-size
    :documentation "The host byte size, or NIL when not host-shareable.")
   (alignment
    :initarg :alignment
    :initform nil
    :accessor shader-struct-type-alignment)
   (layout-error
    :initarg :layout-error
    :initform nil
    :accessor shader-struct-type-layout-error
    :documentation "Why the layout is not host-shareable: (REASON DETAILS).")
   (source-form
    :initarg :source-form
    :reader shader-struct-type-source-form))
  (:documentation
   "A named structure of typed fields, with its host layout when it has one."))

(defclass shader-struct-field (shader-named-object)
  ((struct
    :initarg :struct
    :reader shader-struct-field-struct)
   (type
    :initarg :type
    :reader shader-struct-field-type)
   (quantity-specification
    :initarg :quantity-specification
    :initform nil
    :reader shader-struct-field-quantity-specification)
   (quantity-layout
    :initarg :quantity-layout
    :initform nil
    :reader shader-struct-field-quantity-layout)
   (index
    :initarg :index
    :reader shader-struct-field-index)
   (offset
    :initarg :offset
    :initform nil
    :accessor shader-struct-field-offset)
   (accessor
    :initarg :accessor
    :reader shader-struct-field-accessor))
  (:documentation "One field of a SHADER-STRUCT-TYPE."))

(defun shader-struct-type-p (type)
  (typep (find-shader-type type) 'shader-struct-type))

(defun shader-host-layout (type &optional source-form)
  "Return the host byte size and alignment of TYPE, or signal why it has no
layout shared by every target (see DEFINE-SHADER-STRUCT)."
  (let ((type (find-shader-type type source-form)))
    (flet ((reject (reason)
             (error 'shader-language-error
                    :form source-form :reason reason
                    :details (shader-type-name type))))
      (cond
        ((typep type 'shader-struct-type)
         (if (shader-struct-type-size type)
             (values (shader-struct-type-size type)
                     (shader-struct-type-alignment type))
             (destructuring-bind (reason details)
                 (shader-struct-type-layout-error type)
               (error 'shader-language-error
                      :form source-form :reason reason :details details))))
        ((shader-type= type :mat4) (values 64 16))
        ((shader-matrix-type-p type) (reject :host-layout-matrix))
        ((shader-type-opaque-kind type) (reject :host-layout-opaque))
        ((eq :bool (shader-type-scalar-kind type)) (reject :host-layout-bool))
        ((not (eql 32 (shader-type-bit-width type)))
         (reject :host-layout-wide-scalar))
        (t
         (case (shader-type-component-count type)
           (1 (values 4 4))
           (2 (values 8 8))
           (4 (values 16 16))
           (otherwise (reject :host-layout-vec3))))))))

(defun shader-host-shareable-p (type)
  (ignore-errors (shader-host-layout type) t))

(defun compute-shader-struct-layout (struct)
  "Set STRUCT's offsets, size, and alignment, or record why it has none."
  (handler-case
      (let ((offset 0) (alignment 1))
        (dolist (field (shader-struct-type-fields struct))
          (multiple-value-bind (size field-alignment)
              (shader-host-layout (shader-struct-field-type field)
                                  (shader-object-source-form field))
            (unless (zerop (mod offset field-alignment))
              (error 'shader-language-error
                     :form (shader-object-source-form field)
                     :reason :unaligned-struct-field
                     :details (list (shader-object-name field)
                                    :offset offset
                                    :alignment field-alignment)))
            (setf (shader-struct-field-offset field) offset
                  alignment (max alignment field-alignment))
            (incf offset size)))
        (unless (zerop (mod offset alignment))
          (error 'shader-language-error
                 :form (shader-struct-type-source-form struct)
                 :reason :unpadded-struct-size
                 :details (list :size offset :alignment alignment)))
        (setf (shader-struct-type-size struct) offset
              (shader-struct-type-alignment struct) alignment
              (shader-struct-type-layout-error struct) nil))
    (shader-language-error (condition)
      (dolist (field (shader-struct-type-fields struct))
        (setf (shader-struct-field-offset field) nil))
      (setf (shader-struct-type-size struct) nil
            (shader-struct-type-alignment struct) nil
            (shader-struct-type-layout-error struct)
            (list (shader-language-error-reason condition)
                  (shader-language-error-details condition))))))

(defvar *shader-struct-operations* (make-hash-table :test #'eq)
  "Constructor and accessor symbols of the defined structures:
SYMBOL -> (STRUCT . FIELD), with FIELD :CONSTRUCTOR for the constructor.")

(defun shader-struct-operation (symbol)
  "Return the structure and field (or :CONSTRUCTOR) SYMBOL operates on."
  (let ((entry (and (symbolp symbol)
                    (gethash symbol *shader-struct-operations*))))
    (values (car entry) (cdr entry))))

(defun make-shader-struct-type (name field-forms source-form)
  (when (and (symbolp name)
             (let ((existing (gethash name *shader-types*)))
               (and existing (not (typep existing 'shader-struct-type)))))
    (error 'shader-language-error
           :form source-form :reason :struct-name-is-a-type :details name))
  (unless (and (symbolp name) (listp field-forms) field-forms)
    (error 'shader-language-error
           :form source-form :reason :empty-struct :details name))
  (let* ((package (or (symbol-package name) *package*))
         (struct
           (make-instance
            'shader-struct-type
            :name name :source-form source-form
            :constructor (intern (format nil "MAKE-~A" (symbol-name name))
                                 package))))
    (setf (shader-struct-type-fields struct)
          (loop with names = nil
                for field-form in field-forms
                for index from 0
                collect
                (destructuring-bind
                    (field-name field-type
                     &key quantity dimension unit affine-p character components)
                    field-form
                  (unless (symbolp field-name)
                    (error 'shader-language-error
                           :form field-form :reason :invalid-struct-field))
                  (when (find field-name names :test #'shader-symbol=)
                    (error 'shader-language-error
                           :form field-form :reason :duplicate-struct-field
                           :details field-name))
                  (push field-name names)
                  (let ((type (find-shader-type field-type field-form)))
                    (when (shader-type-opaque-kind type)
                      (error 'shader-language-error
                             :form field-form :reason :opaque-struct-field
                             :details field-type))
                    (let ((specification
                            (parse-declaration-quantity-specification
                             quantity dimension unit
                             (declared-character affine-p character)
                             type field-form)))
                      (make-instance
                       'shader-struct-field
                       :name field-name :struct struct :type type :index index
                       :quantity-specification specification
                       :quantity-layout
                       (parse-declaration-quantity-layout
                        components type field-form specification)
                       :accessor (intern (format nil "~A-~A" (symbol-name name)
                                                 (symbol-name field-name))
                                         package)
                       :source-form field-form))))))
    (compute-shader-struct-layout struct)
    struct))

(defun register-shader-struct-type (struct)
  "Install STRUCT's type, constructor, and accessors, replacing any older
definition of the same name."
  (let ((old (gethash (shader-type-name struct) *shader-types*)))
    (when (typep old 'shader-struct-type)
      (remhash (shader-struct-type-constructor old) *shader-struct-operations*)
      (dolist (field (shader-struct-type-fields old))
        (remhash (shader-struct-field-accessor field)
                 *shader-struct-operations*))))
  (dolist (symbol (cons (shader-struct-type-constructor struct)
                        (mapcar #'shader-struct-field-accessor
                                (shader-struct-type-fields struct))))
    (when (or (shader-operator-p symbol)
              (shader-function-definition-for symbol))
      (error 'shader-language-error
             :form (shader-struct-type-source-form struct)
             :reason :struct-operation-name-taken :details symbol)))
  (setf (gethash (shader-type-name struct) *shader-types*) struct
        (gethash (shader-struct-type-constructor struct)
                 *shader-struct-operations*)
        (cons struct :constructor))
  (dolist (field (shader-struct-type-fields struct))
    (setf (gethash (shader-struct-field-accessor field)
                   *shader-struct-operations*)
          (cons struct field)))
  struct)

(defmacro define-shader-struct (name &body fields)
  "Define NAME as a shader structure of FIELDS, each (FIELD-NAME TYPE),
with a constructor MAKE-NAME taking every field by keyword and an accessor
NAME-FIELD-NAME for each field, as DEFSTRUCT names them.  #V16OXI"
  (let* ((documentation (and (stringp (first fields)) (first fields)))
         (fields (if documentation (rest fields) fields)))
    `(progn
       (register-shader-struct-type
        (make-shader-struct-type
         ',name ',fields '(define-shader-struct ,name ,@fields)))
       ,@(when documentation
           `((setf (documentation ',name 'shader-struct) ,documentation)))
       (note-shader-source-redefinition ',name)
       ',name)))

(defvar *shader-struct-documentation* (make-hash-table :test #'eq))

(defmethod documentation ((name symbol) (type (eql 'shader-struct)))
  (gethash name *shader-struct-documentation*))

(defmethod (setf documentation)
    (new-value (name symbol) (type (eql 'shader-struct)))
  (if new-value
      (setf (gethash name *shader-struct-documentation*) new-value)
      (progn (remhash name *shader-struct-documentation*) nil)))

(defclass shader-struct-construction (shader-expression)
  ((values
    :initarg :values
    :reader shader-struct-construction-values
    :documentation "One expression per field, in field order."))
  (:documentation "A structure value built from one value per field."))

(defclass shader-struct-field-read (shader-expression)
  ((operand
    :initarg :operand
    :reader shader-struct-field-read-operand)
   (field
    :initarg :field
    :reader shader-struct-field-read-field))
  (:documentation "One field of a structure value."))

(defmethod shader-expression-children ((expression shader-struct-construction))
  (shader-struct-construction-values expression))

(defmethod shader-expression-children ((expression shader-struct-field-read))
  (list (shader-struct-field-read-operand expression)))

(defmethod lang:arithmetic-expression-children
    ((expression shader-struct-construction))
  (shader-struct-construction-values expression))

(defmethod lang:arithmetic-expression-children
    ((expression shader-struct-field-read))
  (list (shader-struct-field-read-operand expression)))

(defmethod shader-expression-form ((expression shader-struct-construction))
  (shader-expression-source-form expression))

(defmethod shader-expression-form ((expression shader-struct-field-read))
  (shader-expression-source-form expression))

(defmethod lang:arithmetic-expression-form
    ((expression shader-struct-construction))
  (shader-expression-source-form expression))

(defmethod lang:arithmetic-expression-form
    ((expression shader-struct-field-read))
  (shader-expression-source-form expression))

;;; Structure values are aggregate records; individual fields carry whatever
;;; quantity specification or layout the structure declared for them.
(defmethod shader-expression-quantity-checked-p
    ((expression shader-struct-construction))
  (declare (ignore expression))
  nil)

(defmethod shader-expression-quantity-checked-p
    ((expression shader-struct-field-read))
  (or (shader-expression-quantity-specification expression)
      (shader-expression-quantity-layout expression)))

(defmethod lang:arithmetic-expression-quantity-checked-p
    ((expression shader-struct-construction))
  (declare (ignore expression))
  nil)

(defmethod lang:arithmetic-expression-quantity-checked-p
    ((expression shader-struct-field-read))
  (shader-expression-quantity-checked-p expression))

(defun parse-shader-struct-operation (struct field form environment)
  (if (eq field :constructor)
      (let ((arguments (rest form))
            (values nil))
        (unless (evenp (length arguments))
          (error 'shader-language-error
                 :form form :reason :odd-struct-constructor-arguments))
        (loop for (keyword value) on arguments by #'cddr
              for field = (find keyword (shader-struct-type-fields struct)
                                :key #'shader-object-name
                                :test #'shader-symbol=)
              do (unless field
                   (error 'shader-language-error
                          :form form :reason :unknown-struct-field
                          :details keyword))
                 (when (assoc field values)
                   (error 'shader-language-error
                          :form form :reason :duplicate-struct-field
                          :details keyword))
                 (let ((expression (parse-shader-expression value environment)))
                   (unless (shader-type= (shader-struct-field-type field)
                                         (shader-expression-type expression))
                     (error 'shader-language-error
                            :form form :reason :struct-field-type-mismatch
                            :details
                            (list (shader-object-name field)
                                  (shader-type-name
                                   (shader-struct-field-type field))
                                  (shader-type-name
                                   (shader-expression-type expression)))))
                   (let ((expected
                           (shader-struct-field-quantity-specification field))
                         (actual
                           (shader-expression-quantity-specification expression))
                         (expected-layout
                           (shader-struct-field-quantity-layout field))
                         (actual-layout
                           (shader-expression-quantity-layout expression)))
                     (when (and expected
                                (or (not (shader-expression-quantity-checked-p
                                          expression))
                                    (null actual)
                                    (not (math:quantity-specification=
                                          expected actual))))
                       (error 'shader-language-error
                              :form form :reason :struct-field-quantity-mismatch
                              :details (list (shader-object-name field)
                                             expected actual)))
                     (when (and expected-layout
                                (or (not (shader-expression-quantity-checked-p
                                          expression))
                                    (null actual-layout)
                                    (not (math:quantity-layout=
                                          expected-layout actual-layout))))
                       (error 'shader-language-error
                              :form form
                              :reason :struct-field-quantity-layout-mismatch
                              :details (list (shader-object-name field)
                                             expected-layout actual-layout))))
                   (push (cons field expression) values)))
        (let ((missing (remove-if (lambda (field) (assoc field values))
                                  (shader-struct-type-fields struct))))
          (when missing
            (error 'shader-language-error
                   :form form :reason :missing-struct-fields
                   :details (mapcar #'shader-object-name missing))))
        (make-instance 'shader-struct-construction
                       :values (mapcar (lambda (field)
                                         (cdr (assoc field values)))
                                       (shader-struct-type-fields struct))
                       :type struct
                       :quantity-specification nil :quantity-layout nil
                       :source-form form))
      (progn
        (unless (= (length form) 2)
          (error 'shader-language-error
                 :form form :reason :struct-accessor-arity))
        (let ((operand (parse-shader-expression (second form) environment)))
          (unless (eq struct (find-shader-type
                              (shader-expression-type operand)))
            (error 'shader-language-error
                   :form form :reason :struct-accessor-type-mismatch
                   :details (list (shader-type-name struct)
                                  (shader-type-name
                                   (shader-expression-type operand)))))
          (make-instance 'shader-struct-field-read
                         :operand operand :field field
                         :type (shader-struct-field-type field)
                         :quantity-specification
                         (shader-struct-field-quantity-specification field)
                         :quantity-layout
                         (shader-struct-field-quantity-layout field)
                         :source-form form)))))

(defun shader-specification-struct-types (specification)
  "Every structure type SPECIFICATION's values and buffers use, each after
the structures it contains, so a target can declare them in order."
  (let ((seen (make-hash-table :test #'eq))
        (types nil))
    (labels ((note-type (type)
               (let ((type (find-shader-type type)))
                 (when (and (typep type 'shader-struct-type)
                            (not (member type types)))
                   (dolist (field (shader-struct-type-fields type))
                     (note-type (shader-struct-field-type field)))
                   (unless (member type types)
                     (push type types)))))
             (visit (expression)
               (unless (gethash expression seen)
                 (setf (gethash expression seen) t)
                 (note-type (shader-expression-type expression))
                 (typecase expression
                   (shader-reference
                    (let ((target (shader-reference-target expression)))
                      (when (typep target 'shader-binding)
                        (visit (shader-binding-expression target)))))
                   (shader-function-call
                    (mapc #'visit (shader-function-call-arguments expression))
                    (dolist (binding
                             (shader-function-call-bindings expression))
                      (visit (shader-binding-expression binding)))
                    (visit (shader-function-call-result expression)))
                   (t
                    (mapc #'visit (shader-expression-children expression)))))))
      (dolist (resource (shader-specification-resources specification))
        (when (typep resource 'shader-storage-buffer)
          (note-type (shader-storage-buffer-element-type resource))))
      (dolist (helper (shader-specification-helper-functions specification))
        (dolist (parameter (shader-helper-function-parameters helper))
          (note-type (shader-declaration-type parameter)))
        (note-type (shader-helper-function-return-type helper))
        (dolist (binding (shader-helper-function-bindings helper))
          (visit (shader-binding-expression binding)))
        (visit (shader-helper-function-result helper)))
      (dolist (binding (shader-specification-bindings specification))
        (visit (shader-binding-expression binding)))
      (dolist (statement (shader-specification-statements specification))
        (mapc #'visit (shader-statement-expressions statement))))
    (nreverse types)))

;;; Shader functions are typed source composition.  Authors write an ordinary
;;; expression body, including lexical LET*, and every call is parsed against
;;; its actual arguments into an inspectable SHADER-FUNCTION-CALL.  Backends
;;; inline the resulting expression graph; no shader author constructs forms.

(defvar *shader-function-documentation* (make-hash-table :test #'eq))

(defmethod documentation ((name symbol) (type (eql 'shader-function)))
  (gethash name *shader-function-documentation*))

(defmethod (setf documentation)
    (new-value (name symbol) (type (eql 'shader-function)))
  (if new-value
      (setf (gethash name *shader-function-documentation*) new-value)
      (progn (remhash name *shader-function-documentation*) nil)))

(defgeneric shader-function-definition-for (name)
  (:documentation "Return the live typed shader function named by NAME, or NIL."))

(defmethod shader-function-definition-for (name)
  (declare (ignore name))
  nil)

(defun make-shader-function-definition (name parameters body)
  (unless (and (symbolp name)
               (listp parameters)
               (every #'symbolp parameters)
               (= (length parameters)
                  (length (remove-duplicates parameters :test #'eq))))
    (error 'shader-language-error
           :form (list* 'define-shader-function name parameters body)
           :reason :invalid-shader-function-parameters
           :details parameters))
  (unless (= (length body) 1)
    (error 'shader-language-error
           :form (list* 'define-shader-function name parameters body)
           :reason :expected-single-shader-function-body))
  (make-instance 'shader-function-definition
                 :name name
                 :parameter-forms parameters
                 :parameter-names parameters
                 :body body
                 :source-form
                 (list* 'define-shader-function name parameters body)))

(defmacro define-shader-function (name parameters &body body)
  "Define a reusable typed shader expression with ordinary source syntax.

The body is parsed at each call site, so argument types and quantity meanings
flow through the same operator protocol as handwritten shader expressions.
LET* is lexical inside the function.  The definition macro records source; its
body does not execute as Lisp and does not return generated S-expressions.
#RO74NL"
  (let* ((function-name (gensym "FUNCTION-NAME"))
         (documentation (and (stringp (first body)) (first body)))
         (forms (if documentation (rest body) body)))
    `(progn
       (forget-shader-abstraction ',name)
       (defmethod shader-function-definition-for
           ((,function-name (eql ',name)))
         (declare (ignore ,function-name))
         (load-time-value
          (make-shader-function-definition ',name ',parameters ',forms)))
       ,@(when documentation
           `((setf (documentation ',name 'shader-function)
                   ,documentation)))
       (note-shader-source-redefinition ',name)
       ',name)))

;;; Abstractions are source vocabulary, not core operators.  They rewrite into
;;; ordinary shader forms before parsing.  Keep them for genuinely syntactic
;;; generation, such as unrolling host-known data; ordinary reusable
;;; calculations belong in DEFINE-SHADER-FUNCTION above.

(defvar *shader-abstraction-documentation* (make-hash-table :test #'eq))

(defvar *shader-source-revision* 0)
(defvar *shader-source-revision-lock*
  (sb-thread:make-mutex :name "luv shader source revision"))

(defun shader-source-revision ()
  "Return the revision of reusable shader functions and source abstractions."
  (sb-thread:with-mutex (*shader-source-revision-lock*)
    *shader-source-revision*))

(defun note-shader-source-redefinition (name)
  "Record that reusable shader source named by NAME may have changed."
  (declare (ignore name))
  (sb-thread:with-mutex (*shader-source-revision-lock*)
    (incf *shader-source-revision*)))

(defmethod lang:note-arithmetic-function-redefinition ((name symbol))
  "Prefer newly shared source over any shader-only source of the same name."
  (when (fboundp 'forget-shader-function)
    (forget-shader-function name))
  (note-shader-source-redefinition name))

(defmethod documentation ((name symbol) (type (eql 'shader-abstraction)))
  (gethash name *shader-abstraction-documentation*))

(defmethod (setf documentation)
    (new-value (name symbol) (type (eql 'shader-abstraction)))
  (if new-value
      (setf (gethash name *shader-abstraction-documentation*) new-value)
      (progn (remhash name *shader-abstraction-documentation*) nil)))

(defgeneric shader-abstraction-p (operator)
  (:documentation
   "Whether OPERATOR names source vocabulary expanded before shader parsing."))

(defmethod shader-abstraction-p (operator)
  (declare (ignore operator))
  nil)

(defgeneric expand-shader-abstraction-call (operator form)
  (:documentation
   "Expand one source abstraction call into core shader-language forms."))

(defmethod expand-shader-abstraction-call (operator form)
  (declare (ignore operator))
  (error 'shader-language-error
         :form form :reason :unknown-abstraction :details (first form)))

(defun remove-shader-eql-methods (generic-function-name name)
  (when (fboundp generic-function-name)
    (let ((generic-function (fdefinition generic-function-name)))
      (when (typep generic-function 'generic-function)
        (dolist (method
                 (copy-list
                  (closer-mop:generic-function-methods generic-function)))
          (let ((specializer
                  (first (closer-mop:method-specializers method))))
            (when (and (typep specializer 'closer-mop:eql-specializer)
                       (eq name
                           (closer-mop:eql-specializer-object specializer)))
              (remove-method generic-function method))))))))

(defun forget-shader-abstraction (name)
  "Remove an old source-rewriter definition when NAME becomes a function."
  (remove-shader-eql-methods 'shader-abstraction-p name)
  (remove-shader-eql-methods 'expand-shader-abstraction-call name)
  (remhash name *shader-abstraction-documentation*)
  name)

(defun forget-shader-function (name)
  "Remove an old typed-function definition when NAME becomes an abstraction."
  (remove-shader-eql-methods 'shader-function-definition-for name)
  (remhash name *shader-function-documentation*)
  name)

(defmacro define-shader-abstraction (name lambda-list &body body)
  "Define NAME as a source-level shader abstraction.

The expansion body receives the destructured call operands and returns a raw
shader source form made from core operators or other abstractions."
  (let* ((form (gensym "FORM"))
         (operator (gensym "OPERATOR"))
         (documentation (and (stringp (first body)) (first body)))
         (forms (if documentation (rest body) body)))
    `(progn
       (forget-shader-function ',name)
       (defmethod shader-abstraction-p ((,operator (eql ',name)))
         t)
       (defmethod expand-shader-abstraction-call
           ((,operator (eql ',name)) ,form)
         (destructuring-bind (,operator ,@lambda-list) ,form
           (declare (ignore ,operator))
           ,@forms))
       ,@(when documentation
           `((setf (documentation ',name 'shader-abstraction)
                   ,documentation)))
       (note-shader-source-redefinition ',name)
       ',name)))

(defvar *shader-abstraction-arg-counter* nil
  "Per-parse counter for deterministic LET* bindings invented around reused
shader abstraction arguments.")

(defparameter *shader-non-value-operators*
  '(set-output set-mesh-output-counts set-mesh-vertex set-mesh-primitive
    set-payload set-payload-element set-buffer-element set-shared-element
    emit-mesh-workgroups when progn set-var while break discard
    workgroup-barrier storage-barrier let-vars atomic-add atomic-min
    atomic-max atomic-and atomic-or atomic-xor atomic-exchange
    atomic-compare-exchange quote function lambda byte)
  "Head operators that cannot stand as pure value initializers in an invented
LET* binding.")

(defparameter *shader-mutating-operators*
  '(set-var set-buffer-element set-shared-element set-payload
    set-payload-element while atomic-add atomic-min atomic-max atomic-and
    atomic-or atomic-xor atomic-exchange atomic-compare-exchange)
  "Operators that mutate state or loop over state mutations.")

(defparameter *shader-memory-read-operators*
  '(buffer-element shared-element payload-element)
  "Operators that read mutable storage or workgroup memory.")

(defparameter *shader-memory-write-operators*
  '(set-buffer-element set-shared-element set-payload set-payload-element
    atomic-add atomic-min atomic-max atomic-and atomic-or atomic-xor
    atomic-exchange atomic-compare-exchange)
  "Operators that write mutable storage or workgroup memory.")

(defun shader-form-contains-operator-p (form operators)
  (and (consp form)
       (or (and (symbolp (first form))
                (member (first form) operators :test #'eq)
                t)
           (some (lambda (item) (shader-form-contains-operator-p item operators))
                 (rest form)))))

(defun shader-form-referenced-symbols (form)
  "Collect symbols that may name lexical or mutable variables inside FORM."
  (let ((symbols nil))
    (labels ((walk (node)
               (cond ((symbolp node)
                      (unless (or (keywordp node) (member node '(t nil)))
                        (pushnew node symbols :test #'eq)))
                     ((consp node)
                      (dolist (item (rest node))
                        (walk item))))))
      (walk form))
    symbols))

(defun shader-form-mutated-variables (form)
  "Collect variable names targeted by SET-VAR inside FORM."
  (let ((names nil))
    (labels ((walk (node)
               (when (consp node)
                 (when (and (eq (first node) 'set-var)
                            (consp (rest node))
                            (symbolp (second node)))
                   (pushnew (second node) names :test #'eq))
                 (dolist (item (rest node))
                   (walk item)))))
      (walk form))
    names))

(defun shader-abstraction-bindable-argument-p (form)
  "Whether compound abstraction operand FORM is worth binding once in a LET*
when spliced multiple times into an expansion."
  (and (consp form)
       (symbolp (first form))
       (not (member (first form) *shader-non-value-operators* :test #'eq))
       (not (and (eq (first form) 'swizzle)
                 (= (length form) 3)
                 (atom (second form))))
       (not (shader-form-contains-operator-p form *shader-mutating-operators*))))

(defun longest-common-eq-prefix (paths)
  (when paths
    (let ((prefix (first paths)))
      (dolist (path (rest paths) prefix)
        (setf prefix
              (loop for left in prefix
                    for right in path
                    while (eq left right)
                    collect left))))))

(defun analyze-abstraction-expansion (expanded candidates)
  "Locate EQ occurrences of CANDIDATES inside EXPANDED along with ancestor
paths, position kinds, and lexically shadowed names."
  (let ((occurrences (make-hash-table :test #'eq))
        (wrap-safe (make-hash-table :test #'eq)))
    (labels ((walk (node path position bound)
               (when (and (consp node) (member position '(:value :statement)))
                 (setf (gethash node wrap-safe) position))
               (cond
                 ((and (consp node) (member node candidates :test #'eq))
                  (push (list (reverse path) position bound)
                        (gethash node occurrences)))
                 ((consp node)
                  (let ((op (first node))
                        (next-path (cons node path)))
                    (case op
                      ((let* let-vars)
                       (when (and (consp (rest node)) (listp (second node)))
                         (let ((inner-bound bound)
                               (body-position (if (eq op 'let-vars)
                                                  :statement
                                                  position)))
                           (dolist (binding (second node))
                             (when (and (consp binding)
                                        (consp (rest binding))
                                        (symbolp (first binding)))
                               (walk (second binding) next-path :value inner-bound)
                               (push (first binding) inner-bound)))
                           (dolist (form (cddr node))
                             (walk form next-path body-position inner-bound)))))
                      (counted-fold
                       (when (and (consp (rest node)) (listp (second node)))
                         (let* ((header (second node))
                                (index-name (first header))
                                (count-form (second header))
                                (state-name (third header))
                                (init-form (fourth header))
                                (tail (cddddr header))
                                (inner-bound bound))
                           (walk count-form next-path :value bound)
                           (walk init-form next-path :value bound)
                           (when (symbolp index-name) (push index-name inner-bound))
                           (when (symbolp state-name) (push state-name inner-bound))
                           (when (and (consp tail) (eq (first tail) :until)
                                      (consp (rest tail)))
                             (walk (second tail) next-path :value inner-bound))
                           (dolist (body (cddr node))
                             (walk body next-path :value inner-bound)))))
                      (if
                       (when (consp (rest node))
                         (walk (second node) next-path :value bound)
                         (dolist (arm (cddr node))
                           (walk arm next-path position bound))))
                      ((when while)
                       (when (consp (rest node))
                         (walk (second node) next-path :value bound)
                         (dolist (body (cddr node))
                           (walk body next-path :statement bound))))
                      (progn
                       (dolist (body (rest node))
                         (walk body next-path position bound)))
                      ((set-var set-output set-payload)
                       (when (consp (cddr node))
                         (walk (third node) next-path :value bound)))
                      ((set-buffer-element set-shared-element set-payload-element)
                       (when (consp (cddr node))
                         (walk (third node) next-path :value bound))
                       (when (consp (cdddr node))
                         (walk (fourth node) next-path :value bound)))
                      ((set-mesh-vertex set-mesh-primitive)
                       (when (consp (rest node))
                         (walk (second node) next-path :value bound)
                         (dolist (pair (cddr node))
                           (when (and (consp pair) (consp (rest pair)))
                             (walk (second pair) next-path :value bound)))))
                      ((swizzle ash column interpret convert-unit quantity
                        assume-quantity representation)
                       (when (consp (rest node))
                         (walk (second node) next-path :value bound)))
                      ((bit-cast ldb buffer-element shared-element payload-element)
                       (when (consp (cddr node))
                         (walk (third node) next-path :value bound)))
                      (project-point
                       (dolist (arg (cddr node))
                         (walk arg next-path :value bound)))
                      (otherwise
                       (dolist (arg (rest node))
                         (walk arg next-path :value bound)))))))))
      (walk expanded nil :value nil))
    (values occurrences wrap-safe)))

(defun wrap-form-with-let* (bindings form)
  (if (and (consp form) (eq (first form) 'let*))
      (list* 'let* (append bindings (second form)) (cddr form))
      (list 'let* bindings form)))

(defun bind-reused-abstraction-arguments (operator arguments expanded)
  "Invent LET* bindings for compound value arguments spliced multiple times
into EXPANDED, anchored at each argument's lowest safe common ancestor."
  (let ((candidates
          (remove-duplicates
           (remove-if-not #'shader-abstraction-bindable-argument-p arguments)
           :test #'eq :from-end t)))
    (if (or (null candidates) (atom expanded))
        expanded
        (multiple-value-bind (occurrences wrap-safe)
            (analyze-abstraction-expansion expanded candidates)
          (let ((lca-bindings (make-hash-table :test #'eq))
                (any-hoisted-p nil))
            (dolist (arg candidates)
              (let ((occs (gethash arg occurrences)))
                (when (>= (length occs) 2)
                  (let ((arg-symbols (shader-form-referenced-symbols arg)))
                    (when (every (lambda (occ)
                                   (and (eq (second occ) :value)
                                        (null (intersection arg-symbols
                                                            (third occ)
                                                            :test #'eq))))
                                 occs)
                      (let* ((prefix (longest-common-eq-prefix
                                      (mapcar #'first occs)))
                             (lca (find-if (lambda (node)
                                             (gethash node wrap-safe))
                                           prefix :from-end t)))
                        (when (and lca
                                   (not (and (consp lca)
                                             (member (first lca) '(when while)
                                                     :test #'eq)
                                             (not (some (lambda (occ)
                                                          (member (second lca)
                                                                  (first occ)
                                                                  :test #'eq))
                                                        occs))))
                                   (null (intersection
                                          arg-symbols
                                          (shader-form-mutated-variables lca)
                                          :test #'eq))
                                   (not (and (shader-form-contains-operator-p
                                              arg *shader-memory-read-operators*)
                                             (shader-form-contains-operator-p
                                              lca *shader-memory-write-operators*))))
                          (let ((name
                                  (make-symbol
                                   (format nil "~A-ARG-~D"
                                           (symbol-name operator)
                                           (incf *shader-abstraction-arg-counter*)))))
                            (push (cons arg name) (gethash lca lca-bindings))
                            (setf any-hoisted-p t)))))))))
            (if (not any-hoisted-p)
                expanded
                (labels ((rewrite (node replacements)
                           (let ((hit (assoc node replacements :test #'eq)))
                             (cond
                               (hit (cdr hit))
                               ((atom node) node)
                               (t
                                (let ((hoisted
                                        (nreverse
                                         (copy-list (gethash node lca-bindings)))))
                                  (if hoisted
                                      (let* ((new-bindings
                                               (loop for (arg . name) in hoisted
                                                     collect
                                                     (list name
                                                           (rewrite arg
                                                                    replacements))))
                                             (inner-replacements
                                               (append hoisted replacements))
                                             (rewritten-node
                                               (rewrite-children
                                                node inner-replacements)))
                                        (wrap-form-with-let*
                                         new-bindings rewritten-node))
                                      (rewrite-children node replacements)))))))
                         (rewrite-children (node replacements)
                           (let ((op (first node)))
                             (case op
                               ((let* let-vars)
                                (if (and (consp (rest node)) (listp (second node)))
                                    (list* op
                                           (loop for binding in (second node)
                                                 collect
                                                 (if (and (consp binding)
                                                          (consp (rest binding)))
                                                     (list (first binding)
                                                           (rewrite (second binding)
                                                                    replacements))
                                                     binding))
                                           (mapcar (lambda (form)
                                                     (rewrite form replacements))
                                                   (cddr node)))
                                    node))
                               (counted-fold
                                (if (and (consp (rest node)) (listp (second node)))
                                    (let* ((header (second node))
                                           (tail (cddddr header))
                                           (new-tail
                                             (if (and (consp tail)
                                                      (eq (first tail) :until)
                                                      (consp (rest tail)))
                                                 (list :until
                                                       (rewrite (second tail)
                                                                replacements))
                                                 tail)))
                                      (list* op
                                             (list* (first header)
                                                    (rewrite (second header)
                                                             replacements)
                                                    (third header)
                                                    (rewrite (fourth header)
                                                             replacements)
                                                    new-tail)
                                             (mapcar (lambda (body)
                                                       (rewrite body replacements))
                                                     (cddr node))))
                                    node))
                               (otherwise
                                (cons op
                                      (mapcar (lambda (item)
                                                (rewrite item replacements))
                                              (rest node))))))))
                  (rewrite expanded nil))))))))

(defvar *shader-source-lines* nil
  "When bound, maps source lists by identity to their file and line.
Generated forms inherit the abstraction call site, except for arguments
whose own source position is known.")

(defun expand-shader-source-form (form &optional call-site)
  "Expand all shader abstraction calls nested inside FORM."
  (unless *shader-abstraction-arg-counter*
    (let ((*shader-abstraction-arg-counter* 0))
      (return-from expand-shader-source-form (expand-shader-source-form form))))
  (let ((site (and *shader-source-lines*
                   (or (gethash form *shader-source-lines*) call-site))))
    (cond ((atom form) form)
          ((and (symbolp (first form)) (shader-abstraction-p (first form)))
           (let* ((operator (first form))
                  (expanded (expand-shader-abstraction-call operator form))
                  (bound (bind-reused-abstraction-arguments
                          operator (rest form) expanded)))
             (expand-shader-source-form bound site)))
          (site
           (let ((result (mapcar (lambda (child)
                                   (expand-shader-source-form child site))
                                 form)))
             (setf (gethash result *shader-source-lines*) site)
             result))
          (t (mapcar #'expand-shader-source-form form)))))

(define-shader-abstraction shadow-depth-test
    (depth-texture sampler coordinate receiver-depth bias)
  "One receiver-versus-depth-map comparison, filterable after comparison."
  `(sample-compare ,depth-texture ,sampler ,coordinate
                   (- ,receiver-depth ,bias)))

(define-shader-abstraction shadow-visibility
    (depth-texture sampler coordinate receiver-depth receiver-depth-gradient
     texel-size bias radius)
  "Weighted disk PCF with receiver-plane depth correction at every tap."
  (flet ((tap (x y weight)
           `(let* ((offset
                     (interpret
                      (* ,texel-size
                         (vec2 (* ,radius ,x) (* ,radius ,y)))
                      :quantity :shadow-uv :character :difference)))
              (* ,weight
                 (shadow-depth-test
                  ,depth-texture ,sampler
                  (+ ,coordinate offset)
                  (+ ,receiver-depth
                     (interpret
                      (dot ,receiver-depth-gradient offset)
                      :quantity :shadow-depth :character :difference))
                  ,bias)))))
    `(/ (+
         ,(tap 0.0 0.0 4.0)
         ;; An inner, heavier ring gives the footprint a Gaussian-like core.
         ,@(loop for (x y) in '((0.45 0.0) (0.3182 0.3182)
                                (0.0 0.45) (-0.3182 0.3182)
                                (-0.45 0.0) (-0.3182 -0.3182)
                                (0.0 -0.45) (0.3182 -0.3182))
                 collect (tap x y 2.0))
         ;; Rotate the outer ring by half a sector so no square sample border
         ;; is reinforced along the light-space axes.
         ,@(loop for (x y) in '((0.9239 0.3827) (0.3827 0.9239)
                                (-0.3827 0.9239) (-0.9239 0.3827)
                                (-0.9239 -0.3827) (-0.3827 -0.9239)
                                (0.3827 -0.9239) (0.9239 -0.3827))
                 collect (tap x y 1.0)))
        28.0)))

(defgeneric parse-shader-operator-call (operator form environment)
  (:documentation
   "Parse one (OPERATOR . ARGUMENTS) form into a typed SHADER-CALL.

The default method parses every argument as an expression and asks
INFER-SHADER-CALL-TYPE for the result type; an operator with special
syntax, such as SWIZZLE's component designator, replaces parsing wholesale."))

(defmethod parse-shader-operator-call (operator form environment)
  (let ((operands (mapcar (lambda (operand)
                            (parse-shader-expression operand environment))
                          (rest form))))
    (make-instance 'shader-call
                   :operator operator
                   :operands operands
                   :type (infer-shader-call-type operator operands form)
                   :quantity-specification
                   (infer-shader-call-quantity-specification
                    operator operands form)
                   :quantity-layout
                   (infer-shader-call-quantity-layout
                    operator operands form)
                   :source-form form)))

(defmethod parse-shader-operator-call ((operator (eql 'swizzle)) form environment)
  (unless (= (length (rest form)) 2)
    (error 'shader-language-error :form form :reason :swizzle-arity))
  (let* ((operand (parse-shader-expression (second form) environment))
         (designator (third form))
         (indices (swizzle-components designator form))
         (input-width
           (shader-type-component-count (shader-expression-type operand))))
    (unless (and input-width (every (lambda (index) (< index input-width))
                                    indices))
      (error 'shader-language-error
             :form form :reason :swizzle-out-of-range
             :details designator))
    (let* ((specification
             (shader-expression-quantity-specification operand))
           (layout (shader-expression-quantity-layout operand))
           (projected
             (or (and layout
                      (math:project-quantity-layout layout indices))
                 (and specification
                      (with-shader-quantity-errors
                          (form :invalid-quantity-projection)
                        (math:project-quantity-specification
                         specification indices input-width))))))
      (when (and (shader-expression-quantity-checked-p operand)
                 (null projected))
        (error 'shader-language-error
               :form form :reason :undeclared-quantity-projection
               :details designator))
      (make-instance 'shader-call
                     :operator 'swizzle
                     :operands (list operand)
                     :parameters (list designator)
                     :type (vector-type-for-width
                            (length indices) form
                            (shader-type-scalar-kind
                             (shader-expression-type operand)))
                     :quantity-specification projected
                     :source-form form))))

(defmethod parse-shader-operator-call
    ((operator (eql 'payload-element)) form environment)
  (declare (ignore operator))
  (unless (= (length form) 3)
    (error 'shader-language-error
           :form form :reason :payload-element-arity))
  (let* ((field-name (second form))
         (field (shader-environment-value field-name environment form))
         (index (parse-shader-expression (third form) environment)))
    (unless (and (typep field 'shader-task-payload-field)
                 (shader-task-payload-field-element-count field))
      (error 'shader-language-error
             :form form :reason :not-payload-array :details field-name))
    (unless (shader-uint-type-p (shader-expression-type index))
      (error 'shader-language-error
             :form form :reason :payload-index-type
             :details (shader-type-name (shader-expression-type index))))
    (multiple-value-bind (constant-index constant-p)
        (shader-constant-uint-value index)
      (when (and constant-p
                 (>= constant-index
                     (shader-task-payload-field-element-count field)))
        (error 'shader-language-error
               :form form :reason :payload-index-out-of-bounds
               :details
               (list constant-index
                     (shader-task-payload-field-element-count field)))))
    (make-instance 'shader-payload-element
                   :field field :index index
                   :type (shader-declaration-type field)
                   :quantity-specification
                   (shader-declaration-quantity-specification field)
                   :quantity-layout (shader-declaration-quantity-layout field)
                   :source-form form)))

(defmethod parse-shader-operator-call
    ((operator (eql 'buffer-element)) form environment)
  (declare (ignore operator))
  (unless (= (length form) 3)
    (error 'shader-language-error
           :form form :reason :buffer-element-arity))
  (let* ((buffer-name (second form))
         (buffer (shader-environment-value buffer-name environment form))
         (index (parse-shader-expression (third form) environment)))
    (unless (typep buffer 'shader-storage-buffer)
      (error 'shader-language-error
             :form form :reason :not-storage-buffer :details buffer-name))
    (unless (shader-uint-type-p (shader-expression-type index))
      (error 'shader-language-error
             :form form :reason :buffer-index-type
             :details (shader-type-name (shader-expression-type index))))
    (make-instance 'shader-buffer-element
                   :buffer buffer :index index
                   :type (shader-storage-buffer-element-type buffer)
                   :quantity-specification
                   (shader-storage-buffer-element-quantity-specification buffer)
                   :quantity-layout
                   (shader-storage-buffer-element-quantity-layout buffer)
                   :source-form form)))

(defun shader-constant-integer-value (form)
  "Return FORM's integer value when it is an integer literal or a constant
symbol naming one, else NIL."
  (cond ((integerp form) form)
        ((and (symbolp form) (constantp form) (boundp form)
              (integerp (symbol-value form)))
         (symbol-value form))
        (t nil)))

(defmethod parse-shader-operator-call
    ((operator (eql 'ldb)) form environment)
  "Parse (LDB (BYTE SIZE POSITION) VALUE).

SIZE is a positive integer.  POSITION is an integer, or a 32-bit unsigned
expression for a field whose place is only known at run time; then the field
must still fit the operand's width, which is checked by the caller's data
rather than the language."
  (unless (= (length form) 3)
    (error 'shader-language-error :form form :reason :ldb-arity))
  (let* ((specifier (second form))
         (size (and (consp specifier) (= (length specifier) 3)
                    (shader-symbol= (first specifier) 'byte)
                    (shader-constant-integer-value (second specifier))))
         (position (and size
                        (shader-constant-integer-value (third specifier))))
         (position-expression
           (and size (null position)
                (parse-shader-expression (third specifier) environment)))
         (value (parse-shader-expression (third form) environment))
         (type (shader-expression-type value)))
    (unless (and size (plusp size)
                 (or (and position (>= position 0))
                     position-expression))
      (error 'shader-language-error
             :form form :reason :invalid-byte-specifier :details specifier))
    (unless (shader-unsigned-type-p type)
      (error 'shader-language-error
             :form form :reason :invalid-bit-field-operand
             :details (shader-type-name type)))
    (when (and position-expression
               (not (shader-uint-type-p
                     (shader-expression-type position-expression))))
      (error 'shader-language-error
             :form form :reason :byte-position-type
             :details (shader-type-name
                       (shader-expression-type position-expression))))
    (unless (<= (+ size (or position 0)) (shader-type-bit-width type))
      (error 'shader-language-error
             :form form :reason :byte-specifier-exceeds-width
             :details (list specifier (shader-type-bit-width type))))
    (make-instance 'shader-bit-field-call
                   :operator operator
                   :operands (if position-expression
                                 (list value position-expression)
                                 (list value))
                   :size size :position position
                   :type type
                   :quantity-specification nil
                   :quantity-layout nil
                   :source-form form)))

(defvar *shader-function-call-counter* 0)
(defvar *shader-function-call-stack* nil)

(defun shader-function-binding-name
    (definition call-index role name &optional ordinal)
  (let ((function-name (symbol-name (shader-object-name definition)))
        (binding-name (symbol-name name)))
    (make-symbol
     (if ordinal
         (format nil "~A-~D-~A-~D-~A"
                 function-name call-index role ordinal binding-name)
         (format nil "~A-~D-~A-~A"
                 function-name call-index role binding-name)))))

(defun parse-shader-expression-body
    (body environment &key binding-name-function)
  "Parse one expression body, optionally beginning with lexical LET*."
  (unless (= (length body) 1)
    (error 'shader-language-error
           :form body :reason :expected-single-shader-function-body))
  (let ((form (first body)))
    (if (and (consp form) (eq (first form) 'let*))
        (destructuring-bind (operator raw-bindings &rest results) form
          (declare (ignore operator))
          (unless (= (length results) 1)
            (error 'shader-language-error
                   :form form :reason :expected-single-shader-function-result))
          (let ((bindings nil)
                (lexical-environment environment))
            (dolist (raw-binding raw-bindings)
              (unless (and (consp raw-binding) (= (length raw-binding) 2)
                           (symbolp (first raw-binding)))
                (error 'shader-language-error
                       :form raw-binding :reason :invalid-binding))
              (let* ((source-name (first raw-binding))
                     (name (if binding-name-function
                               (funcall binding-name-function source-name)
                               source-name))
                     (expression
                       (parse-shader-expression
                        (second raw-binding) lexical-environment))
                     (binding
                       (make-instance 'shader-binding
                                      :name name :expression expression
                                      :source-form raw-binding)))
                (setf (shader-expression-name expression) name)
                (push binding bindings)
                (push (cons source-name binding) lexical-environment)))
            (values (nreverse bindings)
                    (parse-shader-expression
                     (first results) lexical-environment))))
        (values nil (parse-shader-expression form environment)))))

(defun parse-shader-function-call (definition form environment)
  (let* ((name (shader-object-name definition))
         (parameters (shader-function-parameters definition))
         (argument-forms (rest form)))
    (unless (= (length parameters) (length argument-forms))
      (error 'shader-language-error
             :form form :reason :shader-function-arity
             :details (list :expected (length parameters)
                            :actual (length argument-forms))))
    (when (member name *shader-function-call-stack* :test #'eq)
      (error 'shader-language-error
             :form form :reason :recursive-shader-function
             :details (reverse (cons name *shader-function-call-stack*))))
    (let* ((arguments
             (mapcar (lambda (argument)
                       (parse-shader-expression argument environment))
                     argument-forms))
           (call-index (incf *shader-function-call-counter*))
           (parameter-bindings
             (loop for parameter in parameters
                   for argument in arguments
                   collect
                   (make-instance
                    'shader-function-parameter-binding
                    :name (shader-function-binding-name
                           definition call-index "PARAMETER" parameter)
                    :expression argument
                    :source-form (list parameter argument))))
           (function-environment
             (loop for parameter in parameters
                   for binding in parameter-bindings
                   collect (cons parameter binding))))
      (let ((*shader-function-call-stack*
              (cons name *shader-function-call-stack*))
            (local-index 0))
        (multiple-value-bind (body-bindings result)
            (parse-shader-expression-body
             (mapcar #'expand-shader-source-form (shader-function-body definition))
             function-environment
             :binding-name-function
             (lambda (local-name)
               (shader-function-binding-name
                definition call-index "LOCAL" local-name
                (incf local-index))))
          (make-instance
           'shader-function-call
           :definition definition :arguments arguments
           :bindings (append parameter-bindings body-bindings)
           :result result
           :type (shader-expression-type result)
           :quantity-specification
           (shader-expression-quantity-specification result)
           :quantity-layout (shader-expression-quantity-layout result)
           :source-form form))))))

(defun parse-shader-let (form environment)
  "Parse LET* where an expression is expected, as in an abstraction's
expansion or an argument.  Each binding is renamed apart, so nested and
repeated forms never collide in the lowered target."
  (let ((let-index (incf *shader-function-call-counter*))
        (local-index 0))
    (multiple-value-bind (bindings result)
        (parse-shader-expression-body
         (list form) environment
         :binding-name-function
         (lambda (local-name)
           (make-symbol (format nil "LET-~D-~D-~A" let-index
                                (incf local-index)
                                (symbol-name local-name)))))
      (make-instance 'shader-let
                     :definition nil :arguments nil
                     :bindings bindings :result result
                     :type (shader-expression-type result)
                     :quantity-specification
                     (shader-expression-quantity-specification result)
                     :quantity-layout (shader-expression-quantity-layout result)
                     :source-form form))))

(defun parse-shader-counted-fold (form environment)
  (multiple-value-bind (index-name count-form state-name initial-form
                        update-form until-form valid-p)
      (lang:counted-fold-form-parts form)
    (unless valid-p
      (error 'shader-language-error
             :form form :reason :invalid-counted-fold))
    (unless (and (symbolp index-name) (symbolp state-name)
                 (not (eq index-name state-name)))
      (error 'shader-language-error
             :form form :reason :invalid-counted-fold-bindings))
    (let* ((count (parse-shader-expression count-form environment))
           (initial (parse-shader-expression initial-form environment))
           (count-type (shader-expression-type count))
           (index-binding
             (make-instance 'shader-binding
                            :name index-name
                            :expression
                            (make-instance
                             'shader-literal
                             :value (if (shader-uint-type-p count-type) 0 0.0)
                             :type count-type
                             :quantity-specification
                             (and (shader-float-type-p count-type)
                                  (math:make-quantity-specification nil))
                             :source-form (list index-name 0))
                            :source-form (list index-name 0)))
           (state-binding
             (make-instance 'shader-binding
                            :name state-name :expression initial
                            :source-form (list state-name initial-form)))
           (fold-environment
             (list* (cons index-name index-binding)
                    (cons state-name state-binding)
                    environment)))
      (multiple-value-bind (update-bindings update)
          (parse-shader-expression-body (list update-form) fold-environment)
        (unless (or (shader-float-type-p count-type)
                    (shader-uint-type-p count-type))
          (error 'shader-language-error
                 :form count-form :reason :counted-fold-count-type))
        (unless (and (shader-type=
                      (shader-expression-type initial)
                      (shader-expression-type update))
                     (lang:arithmetic-state-compatible-p initial update))
          (error 'shader-language-error
                 :form form :reason :counted-fold-state-mismatch))
        (make-instance
         'shader-counted-fold
         :count count :initial initial
         :index-binding index-binding :state-binding state-binding
         :bindings update-bindings :update update
         :until (parse-shader-counted-fold-until until-form fold-environment)
         :type (shader-expression-type initial)
         :quantity-specification
         (shader-expression-quantity-specification initial)
         :quantity-layout (shader-expression-quantity-layout initial)
         :source-form form)))))

(defun parse-shader-counted-fold-until (form environment)
  "Parse a COUNTED-FOLD's :UNTIL test in the fold's ENVIRONMENT.

The test is evaluated at the head of every iteration, seeing the index and
the carried state, and must be a straight-line boolean: it lowers into the
loop header, so it may not itself fold."
  (when form
    (let ((until (parse-shader-expression form environment)))
      (unless (shader-type= (shader-expression-type until) :bool)
        (error 'shader-language-error
               :form form :reason :counted-fold-until-type
               :details (shader-type-name (shader-expression-type until))))
      until)))

(defun parse-shader-conditional (form environment)
  (unless (= 4 (length form))
    (error 'shader-language-error :form form :reason :conditional-arity))
  (let ((condition (parse-shader-expression (second form) environment))
        (consequent (parse-shader-expression (third form) environment))
        (alternative (parse-shader-expression (fourth form) environment)))
    (unless (shader-type= (shader-expression-type condition) :bool)
      (error 'shader-language-error
             :form (second form) :reason :conditional-condition-type
             :details (shader-type-name (shader-expression-type condition))))
    (unless (and (shader-type= (shader-expression-type consequent)
                               (shader-expression-type alternative))
                 (lang:arithmetic-state-compatible-p consequent alternative))
      (error 'shader-language-error
             :form form :reason :conditional-branch-mismatch
             :details (list (shader-expression-form consequent)
                            (shader-expression-form alternative))))
    ;; SPIR-V 1.0 selects only scalars and vectors; choose a matrix's or a
    ;; structure's parts instead.
    (unless (shader-type-component-count (shader-expression-type consequent))
      (error 'shader-language-error
             :form form :reason :conditional-composite-type
             :details (shader-type-name (shader-expression-type consequent))))
    (make-instance
     'shader-conditional
     :condition condition :consequent consequent :alternative alternative
     :type (shader-expression-type consequent)
     :quantity-specification
     (shader-expression-quantity-specification consequent)
     :quantity-layout (shader-expression-quantity-layout consequent)
     :source-form form)))

(defun parse-shader-call (form environment)
  (let* ((operator (first form))
         (function (and (symbolp operator)
                        (or (shader-function-definition-for operator)
                            (lang:arithmetic-function-definition-for
                             operator)))))
    (cond ((eq operator 'counted-fold)
           (parse-shader-counted-fold form environment))
          ((eq operator 'let*)
           (parse-shader-let form environment))
          ((eq operator 'if)
           (parse-shader-conditional form environment))
          ((shader-struct-operation operator)
           (multiple-value-bind (struct field)
               (shader-struct-operation operator)
             (parse-shader-struct-operation struct field form environment)))
          ((shader-operator-p operator)
           (parse-shader-operator-call operator form environment))
          (function
           (parse-shader-function-call function form environment))
          (t
           (error 'shader-language-error
                  :form form :reason :unknown-operator :details operator)))))

;;; A live named value -- a knob, in the application's word -- may stand in
;;; shader source as a symbol.  It folds to a literal at parse time, and the
;;; parse records what was folded, so a live pipeline can tell when the
;;; source it was built from has quietly moved.

(defgeneric shader-source-value (name)
  (:documentation
   "The live value NAME stands for in shader source, or NIL when NAME names
none.  Returns (VALUES VALUE DECLARATION FOUND-P): VALUE is a real, and
DECLARATION, when given, is a represented-value declaration whose quantity
the literal takes on."))

(defmethod shader-source-value ((name t))
  (declare (ignore name))
  (values nil nil nil))

(defvar *shader-source-value-references* nil
  "When bound to a cons cell, its car collects (NAME . VALUE) for every live
named value folded while parsing, so the parser's caller can remember what
its artifact depends on.")

(defun shader-source-value-literal (form)
  "FORM as a folded literal when it names a live shader source value."
  (multiple-value-bind (value declaration found-p) (shader-source-value form)
    (when found-p
      (when *shader-source-value-references*
        (push (cons form value) (car *shader-source-value-references*)))
      (make-instance 'shader-literal
                     :value (coerce value 'single-float)
                     :type (find-shader-type :float)
                     :quantity-specification
                     (or (and declaration
                              (math:declaration-quantity-specification
                               declaration))
                         (math:make-quantity-specification nil))
                     :source-form form))))

(defun shader-source-value-references-current-p (references)
  "Whether every (NAME . VALUE) in REFERENCES still names that value."
  (every (lambda (reference)
           (multiple-value-bind (value declaration found-p)
               (shader-source-value (car reference))
             (declare (ignore declaration))
             (and found-p (eql value (cdr reference)))))
         references))

(defun parse-shader-expression (form environment)
  (cond ((member form '(t nil))
         ;; T and NIL are the boolean constants, as in Common Lisp.
         (make-shader-typed-literal form :bool form))
        ((realp form)
         (make-instance 'shader-literal
                        :value (coerce form 'single-float)
                        :type (find-shader-type :float)
                        :quantity-specification
                        (math:make-quantity-specification nil)
                        :source-form form))
        ((symbolp form)
         (cond ((find-shader-environment-value form environment)
                (make-shader-reference form environment form))
               ((shader-source-value-literal form))
               ((and (constantp form) (boundp form)
                     (realp (symbol-value form)))
                (make-instance 'shader-literal
                               :value (coerce (symbol-value form) 'single-float)
                               :type (find-shader-type :float)
                               :quantity-specification
                               (math:make-quantity-specification nil)
                               :source-form form))
               (t
                (make-shader-reference form environment form))))
        ((consp form) (parse-shader-call form environment))
        (t
         (error 'shader-language-error
                :form form :reason :unsupported-expression))))

(defun shader-type-tensor-order (type source-form)
  (let ((count (shader-type-component-count type)))
    (unless count
      (error 'shader-language-error
             :form source-form
             :reason :quantity-on-opaque-type
             :details (shader-type-name type)))
    (if (= count 1) 0 1)))

(defun declared-character (affine-p character)
  "Merge the historical :AFFINE-P and the general :CHARACTER source keywords
into one designator for PARSE-DECLARATION-QUANTITY-SPECIFICATION."
  (or character (and affine-p t)))

(defun declared-character-options (character)
  "Translate a source character designator into constructor options.

NIL leaves the character to the named definition; T is the historical
:AFFINE-P spelling of a point; a keyword names the character directly."
  (cond ((null character) nil)
        ((eq character t) (list :character :point))
        (t (list :character character))))

(defun parse-declaration-quantity-specification
    (quantity dimension unit character type source-form)
  (when (or quantity dimension unit character)
    (with-shader-quantity-errors
        (source-form :invalid-quantity-declaration)
      (math:make-declared-quantity-specification
       (append
        (and quantity (list :quantity quantity))
        (and dimension (list :dimension dimension))
        (and unit (list :unit unit))
        (list :tensor-order (shader-type-tensor-order type source-form))
        (declared-character-options character))))))

(defun parse-declaration-quantity-layout
    (components type source-form &optional whole)
  (when components
    (let ((extent (shader-type-component-count type)))
      (unless (and extent (> extent 1))
        (error 'shader-language-error
               :form source-form :reason :quantity-components-on-non-vector
               :details (shader-type-name type)))
      (let ((occupied nil)
            (projections nil))
        (dolist (component-form components)
          (destructuring-bind
              (selector &key quantity
                        (dimension nil dimension-supplied-p)
                        (unit nil unit-supplied-p)
                        (affine-p nil affine-supplied-p)
                        (character nil character-supplied-p))
              component-form
            (unless quantity
              (error 'shader-language-error
                     :form component-form
                     :reason :missing-component-quantity))
            (let ((positions (swizzle-components selector component-form)))
              (unless (every (lambda (position) (< position extent)) positions)
                (error 'shader-language-error
                       :form component-form :reason :swizzle-out-of-range
                       :details selector))
              (let ((overlap (intersection positions occupied)))
                (when overlap
                  (error 'shader-language-error
                         :form component-form
                         :reason :overlapping-quantity-components
                         :details overlap)))
              (setf occupied (append positions occupied))
              (let ((projection-type
                      (vector-type-for-width
                       (length positions) component-form
                       (shader-type-scalar-kind type))))
                (push
                 (math:make-quantity-projection
                  positions
                  (parse-declaration-quantity-specification
                   quantity
                   (if dimension-supplied-p
                       dimension
                       (and whole
                            (math:quantity-specification-dimension whole)))
                   (if unit-supplied-p
                       unit
                       (and whole
                            (math:quantity-specification-unit whole)))
                   (cond (character-supplied-p character)
                         (affine-supplied-p (and affine-p :point))
                         (whole (math:quantity-specification-character whole))
                         (t nil))
                   projection-type component-form))
                 projections)))))
        (math:make-quantity-layout extent (nreverse projections))))))

(defun make-projective-shader-map-definition
    (name &key domain-type domain-quantity domain-dimension domain-unit
               domain-affine-p sample-type sample-components
               coordinate-scale coordinate-offset source-form)
  "Construct a checked projective map definition from declarative semantics."
  (let* ((domain-type (find-shader-type domain-type source-form))
         (homogeneous-type (find-shader-type :vec4 source-form))
         (sample-type (find-shader-type sample-type source-form))
         (domain-component-count
           (shader-type-component-count domain-type))
         (component-count (shader-type-component-count sample-type)))
    (unless (and domain-component-count
                 component-count
                 (= domain-component-count 3)
                 (= component-count 3)
                 (listp coordinate-scale)
                 (listp coordinate-offset)
                 (= (length coordinate-scale) component-count)
                 (= (length coordinate-offset) component-count)
                 (every #'realp coordinate-scale)
                 (every #'realp coordinate-offset))
      (error 'shader-language-error
             :form source-form :reason :invalid-projective-map-shape))
    (let ((domain
            (parse-declaration-quantity-specification
             domain-quantity domain-dimension domain-unit domain-affine-p
             domain-type source-form))
          (sample-layout
            (parse-declaration-quantity-layout
             sample-components sample-type source-form)))
      (unless (and domain
                   (math:quantity-specification-affine-p domain)
                   sample-layout)
        (error 'shader-language-error
               :form source-form :reason :invalid-projective-map-semantics))
      (make-instance
       'shader-projective-map-definition
       :name name
       :source-form source-form
       :domain-type domain-type
       :domain-quantity-specification domain
       :homogeneous-type homogeneous-type
       :sample-type sample-type
       :sample-quantity-layout sample-layout
       :coordinate-scale coordinate-scale
       :coordinate-offset coordinate-offset))))

(defmacro define-projective-shader-map
    (name &key domain-type domain-quantity domain-dimension domain-unit
               domain-affine-p sample-type sample-components
               coordinate-scale coordinate-offset)
  "Define an inspectable projective map behind an EQL-specialized protocol."
  (let ((storage
          (intern (format nil "*~A-SHADER-MAP*" (symbol-name name))
                  *package*))
        (source
          `(define-projective-shader-map ,name
             :domain-type ,domain-type
             :domain-quantity ,domain-quantity
             :domain-dimension ,domain-dimension
             :domain-unit ,domain-unit
             :domain-affine-p ,domain-affine-p
             :sample-type ,sample-type
             :sample-components ,sample-components
             :coordinate-scale ,coordinate-scale
             :coordinate-offset ,coordinate-offset)))
    `(progn
       (defparameter ,storage
         (make-projective-shader-map-definition
          ',name
          :domain-type ',domain-type
          :domain-quantity ',domain-quantity
          :domain-dimension ',domain-dimension
          :domain-unit ',domain-unit
          :domain-affine-p ',domain-affine-p
          :sample-type ',sample-type
          :sample-components ',sample-components
          :coordinate-scale ',coordinate-scale
          :coordinate-offset ',coordinate-offset
          :source-form ',source))
       (defmethod shader-map-definition-for ((map-name (eql ',name)))
         (declare (ignore map-name))
         ,storage)
       ',name)))

(defmethod parse-shader-operator-call
    ((operator (eql 'project-point)) form environment)
  (declare (ignore operator))
  (destructuring-bind (name map-name point-form &rest row-forms) form
    (declare (ignore name))
    (unless (symbolp map-name)
      (error 'shader-language-error
             :form form :reason :invalid-shader-map-name
             :details map-name))
    (let ((definition (shader-map-definition-for map-name)))
      (unless definition
        (error 'shader-language-error
               :form form :reason :undefined-shader-map :details map-name))
      (unless (= (length row-forms) 4)
        (error 'shader-language-error
               :form form :reason :projective-map-row-count
               :details (length row-forms)))
      (let* ((point (parse-shader-expression point-form environment))
             (rows
               (mapcar (lambda (row)
                         (parse-shader-expression row environment))
                       row-forms))
             (point-quantity
               (shader-expression-quantity-specification point)))
        (unless (and (shader-type=
                      (shader-expression-type point)
                      (shader-map-domain-type definition))
                     (shader-expression-quantity-checked-p point)
                     point-quantity
                     (math:quantity-specification=
                      point-quantity
                      (shader-map-domain-quantity-specification definition)))
          (error 'shader-language-error
                 :form form :reason :projective-map-domain-mismatch
                 :details (shader-expression-form point)))
        (unless (every
                 (lambda (row)
                   (and (shader-type= (shader-expression-type row) :vec4)
                        (not (shader-expression-quantity-checked-p row))))
                 rows)
          (error 'shader-language-error
                 :form form :reason :invalid-projective-map-rows
                 :details (mapcar #'shader-expression-form rows)))
        (make-instance
         'shader-map-application
         :definition definition
         :point point
         :rows rows
         :type (shader-projective-map-homogeneous-type definition)
         :source-form form)))))

(defmethod parse-shader-operator-call
    ((operator (eql 'project-sample)) form environment)
  (declare (ignore operator))
  (destructuring-bind (name application-form) form
    (declare (ignore name))
    (let* ((operand (parse-shader-expression application-form environment))
           (application (shader-map-application-for-projection operand)))
      (unless application
        (error 'shader-language-error
               :form form :reason :sampling-projection-requires-map-application
               :details (shader-expression-form operand)))
      (let ((definition (shader-map-application-definition application)))
        (unless (typep definition 'shader-projective-map-definition)
          (error 'shader-language-error
                 :form form :reason :unsupported-sampling-projection
                 :details (class-name (class-of definition))))
        (make-instance
         'shader-map-projection
         :application application
         :type (shader-projective-map-sample-type definition)
         :quantity-layout
         (shader-projective-map-sample-quantity-layout definition)
         :source-form form)))))

(defmethod parse-shader-operator-call
    ((operator (eql 'interpret)) form environment)
  (declare (ignore operator))
  (destructuring-bind
      (name operand-form &key quantity dimension unit affine-p character) form
    (declare (ignore name))
    (unless (or quantity dimension unit affine-p character)
      (error 'shader-language-error
             :form form :reason :missing-quantity-interpretation))
    (let* ((operand (parse-shader-expression operand-form environment))
           (type (shader-expression-type operand))
           (interpretation
             (parse-declaration-quantity-specification
              quantity dimension unit (declared-character affine-p character)
              type form)))
      (with-shader-quantity-errors
          (form :invalid-quantity-interpretation)
        (math:interpret-quantity-specification
         (and (shader-expression-quantity-checked-p operand)
              (shader-expression-quantity-specification operand))
         interpretation))
      (make-instance 'shader-interpretation
                     :operand operand
                     :type type
                     :quantity-specification interpretation
                     :source-form form))))

(defmethod parse-shader-operator-call
    ((operator (eql 'convert-unit)) form environment)
  (declare (ignore operator))
  (destructuring-bind
      (name operand-form &key (unit nil unit-supplied-p)) form
    (declare (ignore name))
    (unless unit-supplied-p
      (error 'shader-language-error
             :form form :reason :missing-target-unit))
    (let* ((operand (parse-shader-expression operand-form environment))
           (source (and (shader-expression-quantity-checked-p operand)
                        (shader-expression-quantity-specification operand))))
      (unless source
        (error 'shader-language-error
               :form form :reason :unit-conversion-requires-quantity))
      (with-shader-quantity-errors (form :invalid-unit-conversion)
        (multiple-value-bind (target factor)
            (math:convert-quantity-specification-unit source unit)
          (make-instance
           'shader-unit-conversion
           :operand operand
           :factor factor
           :type (shader-expression-type operand)
           :quantity-specification target
           :source-form form))))))

(defun shader-constant-expression-p (expression)
  (typecase expression
    (shader-literal t)
    (shader-call
     (and (member (shader-call-operator expression) '(vec2 vec3 vec4))
          (every #'shader-constant-expression-p
                 (shader-call-operands expression))))
    (t nil)))

(defun shader-constant-uint-value (expression)
  "Return a compile-time unsigned value and true, or NIL and false."
  (typecase expression
    (shader-reference
     (let ((target (shader-reference-target expression)))
       (if (typep target 'shader-binding)
           (shader-constant-uint-value (shader-binding-expression target))
           (values nil nil))))
    (shader-call
     (if (and (eq 'uint (shader-call-operator expression))
              (= 1 (length (shader-call-operands expression)))
              (typep (first (shader-call-operands expression))
                     'shader-literal)
              (realp (shader-literal-value
                      (first (shader-call-operands expression)))))
         (values (truncate
                  (shader-literal-value
                   (first (shader-call-operands expression))))
                 t)
         (values nil nil)))
    (t (values nil nil))))

(defun parse-raw-quantity-boundary
    (class form environment &key constant-only-p)
  (destructuring-bind
      (name operand-form &key quantity dimension unit affine-p character components) form
    (declare (ignore name))
    (unless (or quantity dimension unit affine-p character components)
      (error 'shader-language-error
             :form form :reason :missing-quantity-interpretation))
    (let* ((operand (parse-shader-expression operand-form environment))
           (type (shader-expression-type operand)))
      (when (or (shader-expression-quantity-checked-p operand)
                (shader-expression-quantity-layout operand))
        (error 'shader-language-error
               :form form :reason :quantity-already-has-semantics
               :details (shader-expression-form operand)))
      (when (and constant-only-p
                 (not (shader-constant-expression-p operand)))
        (error 'shader-language-error
               :form form :reason :quantity-requires-literal-construction
               :details (shader-expression-form operand)))
      (make-instance
       class
       :operand operand
       :type type
       :quantity-specification
       (parse-declaration-quantity-specification
        quantity dimension unit (declared-character affine-p character)
        type form)
       :quantity-layout
       (parse-declaration-quantity-layout components type form)
       :source-form form))))

(defmethod parse-shader-operator-call
    ((operator (eql 'quantity)) form environment)
  (declare (ignore operator))
  (parse-raw-quantity-boundary
   'shader-quantity-construction form environment :constant-only-p t))

(defmethod parse-shader-operator-call
    ((operator (eql 'assume-quantity)) form environment)
  (declare (ignore operator))
  (parse-raw-quantity-boundary
   'shader-quantity-assumption form environment))

(defmethod parse-shader-operator-call
    ((operator (eql 'representation)) form environment)
  (declare (ignore operator))
  (unless (= (length form) 2)
    (error 'shader-language-error
           :form form :reason :representation-arity))
  (let ((operand (parse-shader-expression (second form) environment)))
    (unless (shader-expression-quantity-checked-p operand)
      (error 'shader-language-error
             :form form :reason :representation-requires-quantity
             :details (shader-expression-form operand)))
    (make-instance 'shader-representation
                   :operand operand
                   :type (shader-expression-type operand)
                   :source-form form)))

(defun parse-interface-declaration (form direction &optional stage)
  (destructuring-bind
      (name type &key location built-in quantity dimension unit affine-p
                       character components interpolation invariant clip-min)
      form
    (unless (or (and (typep location '(integer 0 *)) (null built-in))
                (and (null location) built-in))
      (error 'shader-language-error
             :form form :reason :invalid-interface-decoration
             :details (list :location location :built-in built-in)))
    (unless (member interpolation '(nil :flat))
      (error 'shader-language-error
             :form form :reason :invalid-interface-interpolation
             :details interpolation))
    (when (and interpolation built-in)
      (error 'shader-language-error
             :form form :reason :interpolation-on-built-in
             :details built-in))
    ;; The threshold and the varying are raw numbers in the same space.
    ;; Flat or non-scalar data cannot define a perspective clip plane.
    (when (and clip-min
               (not (and (typep clip-min 'single-float)
                         location (eq type :float) (null interpolation)
                         (not (or quantity dimension unit components))
                         (or (and (eq stage :vertex) (eq direction :output))
                             (and (eq stage :fragment) (eq direction :input))))))
      (error 'shader-language-error
             :form form :reason :invalid-clip-plane :details clip-min))
    (unless (member invariant '(nil t))
      (error 'shader-language-error
             :form form :reason :invalid-interface-invariance
             :details invariant))
    (when (and invariant
               (not (and (eq direction :output) (eq built-in :position))))
      (error 'shader-language-error
             :form form :reason :invariance-requires-position-output
             :details (list direction built-in)))
    (let* ((resolved-type (find-shader-type type form))
           (specification
             (parse-declaration-quantity-specification
              quantity dimension unit (declared-character affine-p character)
              resolved-type form)))
      ;; Stages exchange numbers: no booleans, matrices, or opaque values.
      ;; A boolean built-in, such as :FRONT-FACING, comes from the system.
      (unless (or (shader-numeric-type-p resolved-type)
                  (and built-in (shader-type= resolved-type :bool)))
        (error 'shader-language-error
               :form form :reason :invalid-interface-type :details type))
      (make-instance 'shader-interface-variable
                     :name name
                     :type resolved-type
                     :quantity-specification specification
                     :quantity-layout
                     (parse-declaration-quantity-layout
                      components resolved-type form specification)
                     :direction direction
                     :location location
                     :built-in built-in
                     :interpolation interpolation
                     :clip-min clip-min
                     :invariant invariant
                     :source-form form))))

(defun parse-resource-declaration (form)
  (destructuring-bind
      (name type &key (set 0) binding members element (access nil access-p)
                       format
                       element-quantity element-dimension element-unit
                       element-affine-p element-character element-components
                       sample-quantity sample-dimension sample-unit
                       sample-affine-p sample-character sample-components
                       sample-transfer)
      form
    (unless (and (typep set '(integer 0 *))
                 (typep binding '(integer 0 *)))
      (error 'shader-language-error
             :form form :reason :invalid-resource-location
             :details (list set binding)))
    (when (and element (not (shader-symbol= type :storage-buffer)))
      (error 'shader-language-error
             :form form :reason :element-on-non-storage-buffer))
    (when (and (or element-quantity element-dimension element-unit
                   element-affine-p element-character element-components)
               (not (shader-symbol= type :storage-buffer)))
      (error 'shader-language-error
             :form form :reason :element-semantics-on-non-storage-buffer))
    (when (and access-p (not (shader-symbol= type :storage-buffer)))
      (error 'shader-language-error
             :form form :reason :access-on-non-storage-buffer))
    (unless (member access '(nil :read :read-write))
      (error 'shader-language-error
             :form form :reason :invalid-storage-buffer-access
             :details access))
    (when (and format
               (not (eq :storage-texture
                        (shader-type-opaque-kind
                         (find-shader-type type form)))))
      (error 'shader-language-error
             :form form :reason :format-on-non-storage-texture))
    (cond
      ((shader-symbol= type :storage-buffer)
       (let ((element-type (and element (find-shader-type element form))))
         (unless (and element-type
                      (or (and (shader-numeric-type-p element-type)
                               (member (shader-type-component-count
                                        element-type)
                                       '(1 2 4)))
                          (shader-type= element-type :mat4)
                          (shader-struct-type-p element-type)))
           (error 'shader-language-error
                  :form form :reason :invalid-storage-buffer-element
                  :details element))
         (when (shader-struct-type-p element-type)
           ;; Signals the structure's own layout complaint.
           (shader-host-layout element-type form))
         (when members
           (error 'shader-language-error
                  :form form :reason :members-on-opaque-resource))
         (when (and (or element-quantity element-dimension element-unit
                        element-affine-p element-character element-components)
                    (not (shader-numeric-type-p element-type)))
           (error 'shader-language-error
                  :form form :reason :element-semantics-on-composite-buffer
                  :details element))
         (let ((element-specification
                 (parse-declaration-quantity-specification
                  element-quantity element-dimension element-unit
                  (declared-character element-affine-p element-character)
                  element-type form)))
           (make-instance 'shader-storage-buffer
                          :name name
                          :type (find-shader-type :storage-buffer form)
                          :element-type element-type
                          :element-quantity-specification element-specification
                          :element-quantity-layout
                          (parse-declaration-quantity-layout
                           element-components element-type form
                           element-specification)
                          :access (or access :read)
                          :descriptor-set set :binding binding
                          :source-form form))))
      ((shader-symbol= type :uniform-block)
       (let ((block
               (make-instance 'shader-uniform-block
                              :name name
                              :type (find-shader-type :uniform-block form)
                              :descriptor-set set :binding binding
                              :source-form form)))
         (unless (and (listp members) members)
           (error 'shader-language-error
                  :form form :reason :empty-uniform-block))
         (setf (shader-uniform-block-members block)
               (loop with offset = 0
                     for member-form in members
                     for index from 0
                     collect
                     (destructuring-bind
                         (member-name member-type
                          &key quantity dimension unit affine-p character
                            components)
                         member-form
                       (let ((resolved-type
                               (find-shader-type member-type member-form)))
                         ;; This intentionally models the renderer's current
                         ;; camera ABI: an aggregate of aligned vec4 lanes,
                         ;; where a mat4 is four consecutive lanes, its
                         ;; columns.  Do not imply general std140 packing
                         ;; until the language owns that calculation.
                         (unless (member resolved-type
                                         (list (find-shader-type :vec4)
                                               (find-shader-type :mat4)))
                           (error 'shader-language-error
                                  :form member-form
                                  :reason :unsupported-uniform-member-type
                                  :details member-type))
                         (let ((specification
                                 (parse-declaration-quantity-specification
                                  quantity dimension unit
                                  (declared-character affine-p character)
                                  resolved-type member-form)))
                           (make-instance
                            'shader-uniform-member
                            :name member-name :type resolved-type
                            :quantity-specification specification
                            :quantity-layout
                            (parse-declaration-quantity-layout
                             components resolved-type member-form
                             specification)
                            :block block :index index
                            :offset (prog1 offset
                                      (incf offset (shader-type-byte-size
                                                    resolved-type)))
                            :source-form member-form))))))
         block))
      (t
       (let* ((resolved-type
                (let ((declared (find-shader-type type form)))
                  (if (eq :storage-texture (shader-type-opaque-kind declared))
                      (storage-texture-type declared format form)
                      declared)))
              (sample-type
                (and (shader-type-sample-result-type resolved-type)
                     (find-shader-type
                      (shader-type-sample-result-type resolved-type)
                      form)))
              (sample-specification
                (and sample-type
                     (parse-declaration-quantity-specification
                      sample-quantity sample-dimension sample-unit
                      (declared-character sample-affine-p sample-character)
                      sample-type form))))
         (unless (and (shader-type-opaque-kind resolved-type)
                      (not (eq (shader-type-opaque-kind resolved-type)
                               :uniform-block)))
           (error 'shader-language-error
                  :form form :reason :non-resource-type :details type))
         (when members
           (error 'shader-language-error
                  :form form :reason :members-on-opaque-resource))
         (unless (member sample-transfer '(nil :identity :srgb-to-linear))
           (error 'shader-language-error
                  :form form :reason :invalid-sample-transfer
                  :details sample-transfer))
         (when (and (or sample-quantity sample-dimension sample-unit
                        sample-affine-p sample-character sample-components
                        sample-transfer)
                    (null sample-type))
           (error 'shader-language-error
                  :form form :reason :sample-semantics-on-non-texture))
         (make-instance 'shader-resource
                        :name name :type resolved-type
                        :sample-quantity-specification sample-specification
                        :sample-quantity-layout
                        (and sample-type
                             (parse-declaration-quantity-layout
                              sample-components sample-type form
                              sample-specification))
                        :sample-transfer sample-transfer
                        :descriptor-set set :binding binding
                        :source-form form))))))

(defun parse-output-assignment (form environment outputs)
  (unless (and (consp form) (eq (first form) 'set-output)
               (= (length form) 3))
    (error 'shader-language-error
           :form form :reason :expected-output-assignment))
  (let* ((output-name (second form))
         (output (shader-environment-value output-name
                                           (mapcar (lambda (item)
                                                     (cons (shader-object-name item)
                                                           item))
                                                   outputs)
                                           form))
         (value (parse-shader-expression (third form) environment)))
    (unless (shader-type= (shader-declaration-type output)
                          (shader-expression-type value))
      (error 'shader-language-error
             :form form :reason :output-type-mismatch
             :details (list (shader-type-name (shader-declaration-type output))
                            (shader-type-name (shader-expression-type value)))))
    (let ((expected
            (shader-declaration-quantity-specification output))
          (actual
            (shader-expression-quantity-specification value))
          (expected-layout
            (shader-declaration-quantity-layout output))
          (actual-layout
            (shader-expression-quantity-layout value)))
      (when (and expected
                 (or (null actual)
                     (not (math:quantity-specification= expected actual))))
        (error 'shader-language-error
               :form form :reason :output-quantity-mismatch
               :details (list expected actual)))
      (when (and expected-layout
                 (or (null actual-layout)
                     (not (math:quantity-layout=
                           expected-layout actual-layout))))
        (error 'shader-language-error
               :form form :reason :output-quantity-layout-mismatch
               :details (list expected-layout actual-layout))))
    (make-instance 'shader-output-assignment
                   :output output :value value :source-form form)))

(defclass shader-parsing-context ()
  ((stage
    :initarg :stage
    :reader shader-parsing-context-stage)
   (outputs
    :initarg :outputs
    :initform nil
    :reader shader-parsing-context-outputs)
   (task-payload
    :initarg :task-payload
    :initform nil
    :reader shader-parsing-context-task-payload)
   (mesh-output
    :initarg :mesh-output
    :initform nil
    :reader shader-parsing-context-mesh-output)))

(defun check-shader-store-value
    (declaration value form type-reason quantity-reason layout-reason)
  (unless (shader-type= (shader-declaration-type declaration)
                        (shader-expression-type value))
    (error 'shader-language-error
           :form form :reason type-reason
           :details (list (shader-type-name (shader-declaration-type declaration))
                          (shader-type-name (shader-expression-type value)))))
  (let ((expected (shader-declaration-quantity-specification declaration))
        (actual (shader-expression-quantity-specification value))
        (expected-layout (shader-declaration-quantity-layout declaration))
        (actual-layout (shader-expression-quantity-layout value)))
    (when (and expected
               (or (null actual)
                   (not (math:quantity-specification= expected actual))))
      (error 'shader-language-error
             :form form :reason quantity-reason
             :details (list expected actual)))
    (when (and expected-layout
               (or (null actual-layout)
                   (not (math:quantity-layout=
                         expected-layout actual-layout))))
      (error 'shader-language-error
             :form form :reason layout-reason
             :details (list expected-layout actual-layout))))
  value)

(defgeneric parse-shader-statement
    (operator stage form environment context)
  (:documentation
   "Parse one stage effect, dispatching on its source operator and stage."))

(defmethod parse-shader-statement
    (operator stage form environment context)
  (declare (ignore environment context))
  (error 'shader-language-error
         :form form :reason :invalid-statement-for-stage
         :details (list operator stage)))

(defmethod parse-shader-statement
    ((operator (eql 'set-output)) stage form environment context)
  (declare (ignore operator))
  (unless (member stage '(:vertex :fragment :compute))
    (error 'shader-language-error
           :form form :reason :invalid-statement-for-stage
           :details (list 'set-output stage)))
  (parse-output-assignment
   form environment (shader-parsing-context-outputs context)))

(defun parse-complete-mesh-output-values
    (forms declarations environment source-form)
  (let ((seen nil)
        (parsed nil))
    (dolist (form forms)
      (unless (and (consp form) (= (length form) 2) (symbolp (first form)))
        (error 'shader-language-error
               :form form :reason :invalid-mesh-output-value))
      (let* ((name (first form))
             (declaration
               (find name declarations :key #'shader-object-name
                                       :test #'shader-symbol=)))
        (unless declaration
          (error 'shader-language-error
                 :form form :reason :unknown-mesh-output :details name))
        (when (member declaration seen)
          (error 'shader-language-error
                 :form form :reason :duplicate-mesh-output :details name))
        (let ((value (parse-shader-expression (second form) environment)))
          (check-shader-store-value
           declaration value form
           :mesh-output-type-mismatch
           :mesh-output-quantity-mismatch
           :mesh-output-quantity-layout-mismatch)
          (push declaration seen)
          (push (cons declaration value) parsed))))
    (let ((missing (set-difference declarations seen)))
      (when missing
        (error 'shader-language-error
               :form source-form :reason :missing-mesh-output-values
               :details (mapcar #'shader-object-name missing))))
    (loop for declaration in declarations
          collect (assoc declaration parsed))))

(defmethod parse-shader-statement
    ((operator (eql 'set-mesh-output-counts)) (stage (eql :mesh))
     form environment context)
  (declare (ignore operator context))
  (unless (= (length form) 3)
    (error 'shader-language-error
           :form form :reason :mesh-output-counts-arity))
  (let ((vertex-count (parse-shader-expression (second form) environment))
        (primitive-count (parse-shader-expression (third form) environment)))
    (unless (and (shader-uint-type-p (shader-expression-type vertex-count))
                 (shader-uint-type-p (shader-expression-type primitive-count)))
      (error 'shader-language-error
             :form form :reason :mesh-output-count-type))
    (make-instance 'shader-mesh-output-counts
                   :vertex-count vertex-count :primitive-count primitive-count
                   :source-form form)))

(defmethod parse-shader-statement
    ((operator (eql 'set-mesh-vertex)) (stage (eql :mesh))
     form environment context)
  (declare (ignore operator))
  (unless (>= (length form) 3)
    (error 'shader-language-error
           :form form :reason :mesh-vertex-arity))
  (let* ((index (parse-shader-expression (second form) environment))
         (mesh-output (shader-parsing-context-mesh-output context)))
    (unless (shader-uint-type-p (shader-expression-type index))
      (error 'shader-language-error
             :form form :reason :mesh-output-index-type))
    (make-instance
     'shader-mesh-vertex-store
     :index index
     :values
     (parse-complete-mesh-output-values
      (cddr form) (shader-mesh-output-vertex-outputs mesh-output)
      environment form)
     :source-form form)))

(defun mesh-topology-index-type (topology)
  (ecase topology
    (:points :uint)
    (:lines :uvec2)
    (:triangles :uvec3)))

(defmethod parse-shader-statement
    ((operator (eql 'set-mesh-primitive)) (stage (eql :mesh))
     form environment context)
  (declare (ignore operator))
  (unless (>= (length form) 3)
    (error 'shader-language-error
           :form form :reason :mesh-primitive-arity))
  (let* ((index (parse-shader-expression (second form) environment))
         (indices (parse-shader-expression (third form) environment))
         (mesh-output (shader-parsing-context-mesh-output context))
         (expected-index-type
           (mesh-topology-index-type
            (shader-mesh-output-topology mesh-output))))
    (unless (shader-uint-type-p (shader-expression-type index))
      (error 'shader-language-error
             :form form :reason :mesh-output-index-type))
    (unless (shader-type= expected-index-type
                          (shader-expression-type indices))
      (error 'shader-language-error
             :form form :reason :mesh-primitive-indices-type
             :details (list expected-index-type
                            (shader-type-name
                             (shader-expression-type indices)))))
    (make-instance
     'shader-mesh-primitive-store
     :index index :indices indices
     :values
     (parse-complete-mesh-output-values
      (cdddr form) (shader-mesh-output-primitive-outputs mesh-output)
      environment form)
     :source-form form)))

(defun shader-payload-field-named (name payload source-form)
  (or (and payload
           (find name (shader-task-payload-fields payload)
                      :key #'shader-object-name :test #'shader-symbol=))
      (error 'shader-language-error
             :form source-form :reason :unknown-payload-field :details name)))

(defmethod parse-shader-statement
    ((operator (eql 'set-payload)) (stage (eql :task))
     form environment context)
  (declare (ignore operator))
  (unless (= (length form) 3)
    (error 'shader-language-error
           :form form :reason :set-payload-arity))
  (let* ((field
           (shader-payload-field-named
            (second form) (shader-parsing-context-task-payload context) form))
         (value (parse-shader-expression (third form) environment)))
    (when (shader-task-payload-field-element-count field)
      (error 'shader-language-error
             :form form :reason :payload-array-requires-element
             :details (shader-object-name field)))
    (check-shader-store-value
     field value form
     :payload-type-mismatch :payload-quantity-mismatch
     :payload-quantity-layout-mismatch)
    (make-instance 'shader-task-payload-store
                   :field field :value value :source-form form)))

(defmethod parse-shader-statement
    ((operator (eql 'set-payload-element)) (stage (eql :task))
     form environment context)
  (declare (ignore operator))
  (unless (= (length form) 4)
    (error 'shader-language-error
           :form form :reason :set-payload-element-arity))
  (let* ((field
           (shader-payload-field-named
            (second form) (shader-parsing-context-task-payload context) form))
         (index (parse-shader-expression (third form) environment))
         (value (parse-shader-expression (fourth form) environment)))
    (unless (shader-task-payload-field-element-count field)
      (error 'shader-language-error
             :form form :reason :not-payload-array
             :details (shader-object-name field)))
    (unless (shader-uint-type-p (shader-expression-type index))
      (error 'shader-language-error
             :form form :reason :payload-index-type))
    (multiple-value-bind (constant-index constant-p)
        (shader-constant-uint-value index)
      (when (and constant-p
                 (>= constant-index
                     (shader-task-payload-field-element-count field)))
        (error 'shader-language-error
               :form form :reason :payload-index-out-of-bounds
               :details
               (list constant-index
                     (shader-task-payload-field-element-count field)))))
    (check-shader-store-value
     field value form
     :payload-type-mismatch :payload-quantity-mismatch
     :payload-quantity-layout-mismatch)
    (make-instance 'shader-task-payload-store
                   :field field :index index :value value :source-form form)))

(defmethod parse-shader-statement
    ((operator (eql 'set-buffer-element)) (stage (eql :compute))
     form environment context)
  (declare (ignore operator context))
  (unless (= (length form) 4)
    (error 'shader-language-error
           :form form :reason :set-buffer-element-arity))
  (let* ((buffer-name (second form))
         (buffer (shader-environment-value buffer-name environment form))
         (index (parse-shader-expression (third form) environment))
         (value (parse-shader-expression (fourth form) environment)))
    (unless (typep buffer 'shader-storage-buffer)
      (error 'shader-language-error
             :form form :reason :not-storage-buffer :details buffer-name))
    (unless (shader-storage-buffer-writable-p buffer)
      (error 'shader-language-error
             :form form :reason :read-only-storage-buffer
             :details buffer-name))
    (unless (shader-uint-type-p (shader-expression-type index))
      (error 'shader-language-error
             :form form :reason :buffer-index-type
             :details (shader-type-name (shader-expression-type index))))
    (unless (shader-type= (shader-storage-buffer-element-type buffer)
                          (shader-expression-type value))
      (error 'shader-language-error
             :form form :reason :buffer-element-type-mismatch
             :details (list (shader-type-name
                             (shader-storage-buffer-element-type buffer))
                            (shader-type-name
                             (shader-expression-type value)))))
    (let ((expected
            (shader-storage-buffer-element-quantity-specification buffer))
          (actual (shader-expression-quantity-specification value))
          (expected-layout
            (shader-storage-buffer-element-quantity-layout buffer))
          (actual-layout (shader-expression-quantity-layout value)))
      (when (and expected
                 (or (not (shader-expression-quantity-checked-p value))
                     (null actual)
                     (not (math:quantity-specification= expected actual))))
        (error 'shader-language-error
               :form form :reason :buffer-element-quantity-mismatch
               :details (list expected actual)))
      (when (and expected-layout
                 (or (not (shader-expression-quantity-checked-p value))
                     (null actual-layout)
                     (not (math:quantity-layout=
                           expected-layout actual-layout))))
        (error 'shader-language-error
               :form form :reason :buffer-element-quantity-layout-mismatch
               :details (list expected-layout actual-layout))))
    (make-instance 'shader-buffer-store
                   :buffer buffer :index index :value value
                   :source-form form)))

(defmethod parse-shader-statement
    ((operator (eql 'emit-mesh-workgroups)) (stage (eql :task))
     form environment context)
  (declare (ignore operator context))
  (unless (= (length form) 2)
    (error 'shader-language-error
           :form form :reason :emit-mesh-workgroups-arity))
  (let ((workgroups (parse-shader-expression (second form) environment)))
    (unless (shader-type= :uvec3 (shader-expression-type workgroups))
      (error 'shader-language-error
             :form form :reason :mesh-workgroups-type
             :details (shader-type-name
                       (shader-expression-type workgroups))))
    (make-instance 'shader-emit-mesh-workgroups
                   :workgroups workgroups :source-form form)))

(defmethod parse-shader-statement
    ((operator (eql 'when)) stage form environment context)
  (declare (ignore operator))
  (unless (>= (length form) 3)
    (error 'shader-language-error
           :form form :reason :shader-when-arity))
  (let ((condition (parse-shader-expression (second form) environment)))
    (unless (shader-type= :bool (shader-expression-type condition))
      (error 'shader-language-error
             :form form :reason :shader-when-condition-type))
    (make-instance
     'shader-conditional-statement
     :condition condition
     :statements
     (mapcar (lambda (statement)
               (parse-shader-statement-form
                statement stage environment context))
             (cddr form))
     :source-form form)))

(defmethod parse-shader-statement
    ((operator (eql 'if)) stage form environment context)
  (declare (ignore operator))
  (unless (<= 3 (length form) 4)
    (error 'shader-language-error
           :form form :reason :shader-if-statement-arity))
  (let ((condition (parse-shader-expression (second form) environment)))
    (unless (shader-type= :bool (shader-expression-type condition))
      (error 'shader-language-error
             :form form :reason :shader-if-condition-type))
    (make-instance
     'shader-conditional-statement
     :condition condition
     :statements (list (parse-shader-statement-form
                        (third form) stage environment context))
     :else-statements (when (= (length form) 4)
                        (list (parse-shader-statement-form
                               (fourth form) stage environment context)))
     :source-form form)))

(defmethod parse-shader-statement
    ((operator (eql 'progn)) stage form environment context)
  (declare (ignore operator))
  (make-instance
   'shader-block-statement
   :bindings nil
   :statements
   (mapcar (lambda (statement)
             (parse-shader-statement-form statement stage environment context))
           (rest form))
   :source-form form))

(defun parse-shader-statement-form (form stage environment context)
  (unless (and (consp form) (symbolp (first form)))
    (error 'shader-language-error
           :form form :reason :invalid-shader-statement))
  (parse-shader-statement (first form) stage form environment context))

(defun parse-shader-body (body environment context)
  (unless (= (length body) 1)
    (error 'shader-language-error
           :form body :reason :expected-single-shader-body))
  (let ((form (first body)))
    ;; LET* is CL:LET* by identity: the language is a compiled subset of CL,
    ;; and its binding form is the standard symbol, not a look-alike.
    (if (and (consp form) (eq (first form) 'let*))
        (destructuring-bind (operator raw-bindings &rest statements) form
          (declare (ignore operator))
          (multiple-value-bind (bindings lexical-environment)
              (parse-shader-statement-bindings raw-bindings environment)
            (values bindings
                    (mapcar (lambda (statement)
                              (parse-shader-statement-form
                               statement
                               (shader-parsing-context-stage context)
                               lexical-environment context))
                            statements))))
        (values nil
                (list
                 (parse-shader-statement-form
                  form (shader-parsing-context-stage context)
                  environment context))))))

(defun shader-expression-trivial-argument-p (expression &optional bound-table)
  "Whether EXPRESSION is already cheap and compact enough to substitute
directly at every parameter reference (a literal, a direct reference to a
non-parameter or already-bound binding/input/uniform, or a swizzle of one)."
  (typecase expression
    (shader-literal t)
    (shader-reference
     (let ((target (shader-reference-target expression)))
       (cond ((and bound-table (nth-value 1 (gethash target bound-table))) t)
             ((typep target 'shader-function-parameter-binding)
              (shader-expression-trivial-argument-p
               (shader-binding-expression target) bound-table))
             (t t))))
    (shader-call
     (and (eq (shader-call-operator expression) 'swizzle)
          (shader-expression-trivial-argument-p
           (first (shader-call-operands expression)) bound-table)))
    (t nil)))

(defun shader-parameter-binding-needs-local-p
    (binding call &optional bound-table)
  "Whether shader-function parameter BINDING in CALL should be bound once to a
local variable instead of substituting its argument expression at every use."
  (let ((argument (shader-binding-expression binding)))
    (and (not (shader-type-opaque-kind (shader-expression-type argument)))
         (not (shader-expression-trivial-argument-p argument bound-table))
         (let ((uses 0)
               (in-loop-p nil))
           (labels ((walk (expression inside-loop-p)
                      (typecase expression
                        (shader-reference
                         (when (eq (shader-reference-target expression) binding)
                           (incf uses)
                           (when inside-loop-p
                             (setf in-loop-p t))))
                        (shader-counted-fold
                         (walk (lang:arithmetic-counted-fold-count expression)
                               inside-loop-p)
                         (walk (lang:arithmetic-counted-fold-initial expression)
                               inside-loop-p)
                         (when (lang:arithmetic-counted-fold-until expression)
                           (walk (lang:arithmetic-counted-fold-until expression) t))
                         (walk (lang:arithmetic-counted-fold-update expression) t))
                        (shader-let
                         (dolist (local (shader-function-call-bindings expression))
                           (walk (shader-binding-expression local) inside-loop-p))
                         (walk (shader-function-call-result expression)
                               inside-loop-p))
                        (shader-function-call
                         (dolist (arg (shader-function-call-arguments expression))
                           (walk arg inside-loop-p)))
                        (t
                         (dolist (child (shader-expression-children expression))
                           (walk child inside-loop-p))))))
             (dolist (local (shader-function-call-bindings call))
               (unless (typep local 'shader-function-parameter-binding)
                 (walk (shader-binding-expression local) nil)))
             (walk (shader-function-call-result call) nil))
           (or (>= uses 2)
               (and (>= uses 1) in-loop-p))))))

(defun collect-shader-bindings (bindings statements &optional expressions)
  "Hoist inline-function lexical bindings in dependency order.

The bindings remain typed objects owned by each SHADER-FUNCTION-CALL.  Values
needed by the entry block are flattened there, while expressions inside a
structured conditional remain owned by that arm so backends do not eagerly
evaluate work which the condition excludes."
  (let ((seen (make-hash-table :test #'eq))
        (ordered nil))
    (labels ((add-binding (binding hoist-p)
               (unless (or (not hoist-p) (gethash binding seen))
                 (visit (shader-binding-expression binding) hoist-p)
                 (setf (gethash binding seen) t)
                 (push binding ordered)))
             (visit (expression hoist-p)
               (typecase expression
                 (shader-conditional
                  ;; The selector belongs to the enclosing block; neither
                  ;; arm may publish its local work there. Backends lower
                  ;; those owned expressions inside their selected branch.
                  (visit (lang:arithmetic-conditional-condition expression)
                         hoist-p))
                 (shader-counted-fold
                  ;; COUNT and INITIAL belong to the preheader.  UPDATE owns
                  ;; its lexical work inside the loop body.
                  (visit (lang:arithmetic-counted-fold-count expression) hoist-p)
                  (visit (lang:arithmetic-counted-fold-initial expression) hoist-p))
                 (shader-function-call
                  ;; A non-hoisted call is lowered where it occurs; its owned
                  ;; bindings and any nested calls travel with it.  An outlined
                  ;; helper call evaluates only its arguments at the call site.
                  (when hoist-p
                    (dolist (argument
                             (shader-function-call-arguments expression))
                      (visit argument hoist-p))
                    (unless (shader-function-call-helper expression)
                      (dolist (binding (shader-function-call-bindings expression))
                        (if (and (typep binding 'shader-function-parameter-binding)
                                 (not (shader-parameter-binding-needs-local-p
                                       binding expression seen)))
                            (visit (shader-binding-expression binding) hoist-p)
                            (add-binding binding hoist-p)))
                      (visit (shader-function-call-result expression) hoist-p))))
                 (t
                  (dolist (child (shader-expression-children expression))
                    (visit child hoist-p)))))
             (visit-statement (statement hoist-p)
               (typecase statement
                 (shader-conditional-statement
                  (visit (shader-conditional-statement-condition statement)
                         hoist-p)
                  (dolist (child (shader-statement-children statement))
                    (visit-statement child nil)))
                 ;; Statement-level LET*, LET-VARS, SET-VAR, WHILE, and BREAK
                 ;; stay sequenced at their own positions, like conditional arms.
                 ((or shader-block-statement shader-var-block-statement
                      shader-var-assign shader-while-statement
                      shader-break-statement)
                  nil)
                 (t
                  (dolist (expression (shader-statement-expressions statement))
                    (visit expression hoist-p))))))
      (dolist (binding bindings)
        (add-binding binding t))
      (dolist (statement statements)
        (visit-statement statement t))
      (dolist (expression expressions)
        (visit expression t)))
    (nreverse ordered)))

(defun shader-quantity-specification-key (specification)
  (when specification
    (list (math:quantity-specification-name specification)
          (math:quantity-specification-kind specification)
          (math:quantity-specification-character specification)
          (math:quantity-specification-non-negative-p specification)
          (math:quantity-specification-tensor-order specification)
          (math:unit-expression-factors
           (math:quantity-specification-unit specification))
          (math:dimension-factors
           (math:quantity-specification-dimension specification)))))

(defun shader-quantity-layout-key (layout)
  (when layout
    (mapcar (lambda (projection)
              (list (math:quantity-projection-positions projection)
                    (shader-quantity-specification-key
                     (math:quantity-projection-specification projection))))
            (math:quantity-layout-projections layout))))

(defun shader-helper-argument-key (argument)
  (list (shader-type-name (shader-expression-type argument))
        (not (null (shader-expression-quantity-checked-p argument)))
        (shader-quantity-specification-key
         (shader-expression-quantity-specification argument))
        (shader-quantity-layout-key
         (shader-expression-quantity-layout argument))))

(defun shader-call-helper-eligible-p (expression)
  "Whether EXPRESSION is a closed value-typed shader-function call that can be
specialized as a GPU helper function."
  (and (typep expression 'shader-function-call)
       (not (typep expression 'shader-let))
       (typep (shader-function-call-definition expression)
              'lang:arithmetic-function-source)
       (shader-expression-materialized-p expression)
       (let ((return-type (shader-expression-type expression)))
         (and (not (shader-type-opaque-kind return-type))
              (not (eq (shader-type-name return-type) :void))))
       (every (lambda (argument)
                (and (shader-expression-materialized-p argument)
                     (not (shader-type-opaque-kind
                           (shader-expression-type argument)))))
              (shader-function-call-arguments expression))))

(defun shader-helper-specialization-key (call)
  (cons (shader-function-call-definition call)
        (mapcar #'shader-helper-argument-key
                (shader-function-call-arguments call))))

(defun build-shader-helper-candidate (sample-call)
  "Parse SAMPLE-CALL's function body once against formal value parameters.
Returns a SHADER-HELPER-FUNCTION or NIL if the body relies on compile-time
literal arguments or does not match SAMPLE-CALL's result semantics."
  (let* ((definition (shader-function-call-definition sample-call))
         (parameters
           (loop for parameter in (shader-function-parameters definition)
                 for argument in (shader-function-call-arguments sample-call)
                 collect (make-instance
                          'shader-helper-parameter
                          :name parameter
                          :type (shader-expression-type argument)
                          :quantity-checked-p
                          (not (null (shader-expression-quantity-checked-p argument)))
                          :quantity-specification
                          (shader-expression-quantity-specification argument)
                          :quantity-layout
                          (shader-expression-quantity-layout argument)
                          :source-form parameter)))
         (environment
           (loop for parameter in (shader-function-parameters definition)
                 for declaration in parameters
                 collect (cons parameter declaration))))
    (handler-case
        (let ((*shader-function-call-stack*
                (list (shader-object-name definition))))
          (multiple-value-bind (raw-bindings result)
              (parse-shader-expression-body
               (mapcar #'expand-shader-source-form
                       (shader-function-body definition))
               environment)
            (when (and (shader-expression-materialized-p result)
                       (shader-type= (shader-expression-type result)
                                     (shader-expression-type sample-call))
                       (equal (shader-quantity-specification-key
                               (shader-expression-quantity-specification result))
                              (shader-quantity-specification-key
                               (shader-expression-quantity-specification sample-call)))
                       (equal (shader-quantity-layout-key
                               (shader-expression-quantity-layout result))
                              (shader-quantity-layout-key
                               (shader-expression-quantity-layout sample-call))))
              (make-instance
               'shader-helper-function
               :name (shader-object-name definition)
               :definition definition
               :parameters parameters
               :bindings raw-bindings
               :result result
               :return-type (shader-expression-type result)
               :quantity-specification
               (shader-expression-quantity-specification result)
               :quantity-layout (shader-expression-quantity-layout result)
               :source-form (shader-object-source-form definition)))))
      (shader-language-error () nil))))

(defun walk-shader-expression-for-helpers (expression visitor &key selected-table)
  "Walk EXPRESSION in source order, calling VISITOR on each expression.
When SELECTED-TABLE is non-nil, stop recursing into the body of calls whose
specialization key is present in SELECTED-TABLE (visiting only arguments)."
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((visit (node)
               (unless (gethash node seen)
                 (setf (gethash node seen) t)
                 (funcall visitor node)
                 (typecase node
                   (shader-let
                    (dolist (binding (shader-function-call-bindings node))
                      (visit (shader-binding-expression binding)))
                    (visit (shader-function-call-result node)))
                   (shader-function-call
                    (dolist (argument (shader-function-call-arguments node))
                      (visit argument))
                    (unless (and selected-table
                                 (shader-call-helper-eligible-p node)
                                 (gethash (shader-helper-specialization-key node)
                                          selected-table))
                      (dolist (binding (shader-function-call-bindings node))
                        (unless (typep binding 'shader-function-parameter-binding)
                          (visit (shader-binding-expression binding))))
                      (visit (shader-function-call-result node))))
                   (t
                    (dolist (child (shader-expression-children node))
                      (visit child)))))))
      (visit expression))))

(defun shader-helper-body-operation-count (helper selected-table)
  "Count meaningful GPU operations in HELPER's canonical body, treating calls
to other selected helpers as one operation each."
  (let ((count 0)
        (seen (make-hash-table :test #'eq)))
    (labels ((visit (node)
               (unless (gethash node seen)
                 (setf (gethash node seen) t)
                 (typecase node
                   (shader-call
                    (incf count)
                    (dolist (child (shader-expression-children node))
                      (visit child)))
                   (shader-conditional
                    (incf count 3)
                    (dolist (child (shader-expression-children node))
                      (visit child)))
                   (shader-counted-fold
                    (incf count 4)
                    (dolist (child (shader-expression-children node))
                      (visit child)))
                   (shader-map-application
                    (incf count 3)
                    (dolist (child (shader-expression-children node))
                      (visit child)))
                   (shader-struct-construction
                    (incf count)
                    (dolist (child (shader-expression-children node))
                      (visit child)))
                   (shader-let
                    (dolist (binding (shader-function-call-bindings node))
                      (visit (shader-binding-expression binding)))
                    (visit (shader-function-call-result node)))
                   (shader-function-call
                    (incf count)
                    (dolist (argument (shader-function-call-arguments node))
                      (visit argument))
                    (unless (and (shader-call-helper-eligible-p node)
                                 (gethash (shader-helper-specialization-key node)
                                          selected-table))
                      (dolist (binding (shader-function-call-bindings node))
                        (unless (typep binding 'shader-function-parameter-binding)
                          (visit (shader-binding-expression binding))))
                      (visit (shader-function-call-result node))))
                   (t
                    (dolist (child (shader-expression-children node))
                      (visit child)))))))
      (dolist (binding (shader-helper-function-bindings helper))
        (visit (shader-binding-expression binding)))
      (visit (shader-helper-function-result helper)))
    count))

(defun shader-helper-worth-outlining-p (call-count body-ops)
  (and (>= call-count 2)
       (or (>= body-ops 6)
           (and (>= call-count 4) (>= body-ops 3)))))

(defun outline-shader-helpers (bindings statements)
  "Select reusable pure SHADER-FUNCTION-CALL specializations to emit once as
GPU helper functions, link their call sites, finalize each helper's bindings,
and return the helpers in callee-before-caller topological order."
  (let ((candidates (make-hash-table :test #'equal))
        (order nil)
        (stage-roots
          (append (mapcar #'shader-binding-expression bindings)
                  (mapcan #'shader-statement-expressions statements))))
    ;; 1. Discover every eligible specialization and build its canonical body.
    (labels ((discover (root)
               (walk-shader-expression-for-helpers
                root
                (lambda (node)
                  (when (shader-call-helper-eligible-p node)
                    (let ((key (shader-helper-specialization-key node)))
                      (unless (nth-value 1 (gethash key candidates))
                        (let ((helper (build-shader-helper-candidate node)))
                          (setf (gethash key candidates) helper)
                          (when helper
                            (push key order)
                            (dolist (b (shader-helper-function-bindings helper))
                              (discover (shader-binding-expression b)))
                            (discover (shader-helper-function-result helper)))))))))))
      (dolist (root stage-roots)
        (discover root)))
    (setf order (nreverse order))
    (unless order
      (return-from outline-shader-helpers nil))
    ;; 2. Fixed-point selection: keep only helpers meeting the size/call threshold.
    (let ((selected (make-hash-table :test #'equal)))
      (dolist (key order)
        (setf (gethash key selected) (gethash key candidates)))
      (loop
        (let ((counts (make-hash-table :test #'equal))
              (removed nil))
          (flet ((count-root (root)
                   (walk-shader-expression-for-helpers
                    root
                    (lambda (node)
                      (when (shader-call-helper-eligible-p node)
                        (let ((key (shader-helper-specialization-key node)))
                          (when (gethash key selected)
                            (incf (gethash key counts 0))))))
                    :selected-table selected)))
            (dolist (root stage-roots)
              (count-root root))
            (dolist (key order)
              (let ((helper (gethash key selected)))
                (when helper
                  (dolist (b (shader-helper-function-bindings helper))
                    (count-root (shader-binding-expression b)))
                  (count-root (shader-helper-function-result helper))))))
          (dolist (key order)
            (let ((helper (gethash key selected)))
              (when helper
                (let ((calls (gethash key counts 0))
                      (ops (shader-helper-body-operation-count helper selected)))
                  (unless (shader-helper-worth-outlining-p calls ops)
                    (remhash key selected)
                    (setf removed t))))))
          (unless removed
            (return))))
      (let ((surviving-keys
              (remove-if-not (lambda (key) (gethash key selected)) order)))
        (unless surviving-keys
          (return-from outline-shader-helpers nil))
        ;; 3. Assign collision-free deterministic helper names.
        (let ((name-counts (make-hash-table :test #'equal))
              (name-ordinals (make-hash-table :test #'equal)))
          (dolist (key surviving-keys)
            (let* ((helper (gethash key selected))
                   (base (symbol-name
                          (shader-object-name
                           (shader-helper-function-definition helper)))))
              (incf (gethash base name-counts 0))))
          (dolist (key surviving-keys)
            (let* ((helper (gethash key selected))
                   (base (symbol-name
                          (shader-object-name
                           (shader-helper-function-definition helper))))
                   (total (gethash base name-counts))
                   (name (if (= total 1)
                             (make-symbol (format nil "SHADER-FN-~A" base))
                             (make-symbol
                              (format nil "SHADER-FN-~A-~D"
                                      base
                                      (incf (gethash base name-ordinals 0)))))))
              (setf (shader-helper-function-name helper) name))))
        ;; 4. Link live call sites in the stage and inside selected helpers.
        (flet ((link-root (root)
                 (walk-shader-expression-for-helpers
                  root
                  (lambda (node)
                    (when (shader-call-helper-eligible-p node)
                      (let ((helper (gethash (shader-helper-specialization-key node)
                                             selected)))
                        (when helper
                          (setf (shader-function-call-helper node) helper)))))
                  :selected-table selected)))
          (dolist (root stage-roots)
            (link-root root))
          (dolist (key surviving-keys)
            (let ((helper (gethash key selected)))
              (dolist (b (shader-helper-function-bindings helper))
                (link-root (shader-binding-expression b)))
              (link-root (shader-helper-function-result helper)))))
        ;; 5. Finalize each helper's hoisted bindings.
        (dolist (key surviving-keys)
          (let ((helper (gethash key selected)))
            (setf (shader-helper-function-bindings helper)
                  (collect-shader-bindings
                   (shader-helper-function-bindings helper)
                   nil
                   (list (shader-helper-function-result helper))))))
        ;; 6. Topological sort: callees before callers (deterministic order).
        (let ((visited (make-hash-table :test #'eq))
              (sorted nil))
          (labels ((visit-helper (helper)
                     (unless (gethash helper visited)
                       (setf (gethash helper visited) t)
                       (flet ((visit-deps (root)
                                (walk-shader-expression-for-helpers
                                 root
                                 (lambda (node)
                                   (when (typep node 'shader-function-call)
                                     (let ((callee (shader-function-call-helper node)))
                                       (when (and callee (not (eq callee helper)))
                                         (visit-helper callee)))))
                                 :selected-table selected)))
                         (dolist (b (shader-helper-function-bindings helper))
                           (visit-deps (shader-binding-expression b)))
                         (visit-deps (shader-helper-function-result helper)))
                       (push helper sorted))))
            (dolist (key surviving-keys)
              (visit-helper (gethash key selected))))
          (nreverse sorted))))))

(defun collect-referenced-shader-helpers (bindings statements)
  "Collect every SHADER-HELPER-FUNCTION referenced by calls reachable from
BINDINGS and STATEMENTS, returned in callee-before-caller topological order."
  (let ((seen (make-hash-table :test #'eq))
        (visited (make-hash-table :test #'eq))
        (sorted nil))
    (labels ((walk (node)
               (unless (gethash node seen)
                 (setf (gethash node seen) t)
                 (typecase node
                   (shader-reference
                    (let ((target (shader-reference-target node)))
                      (when (typep target 'shader-binding)
                        (walk (shader-binding-expression target)))))
                   (shader-let
                    (dolist (binding (shader-function-call-bindings node))
                      (walk (shader-binding-expression binding)))
                    (walk (shader-function-call-result node)))
                   (shader-function-call
                    (dolist (argument (shader-function-call-arguments node))
                      (walk argument))
                    (let ((helper (shader-function-call-helper node)))
                      (if helper
                          (visit-helper helper)
                          (progn
                            (dolist (binding (shader-function-call-bindings node))
                              (unless (typep binding 'shader-function-parameter-binding)
                                (walk (shader-binding-expression binding))))
                            (walk (shader-function-call-result node))))))
                   (t
                    (dolist (child (shader-expression-children node))
                      (walk child))))))
             (visit-helper (helper)
               (unless (gethash helper visited)
                 (setf (gethash helper visited) t)
                 (dolist (binding (shader-helper-function-bindings helper))
                   (walk (shader-binding-expression binding)))
                 (walk (shader-helper-function-result helper))
                 (push helper sorted))))
      (dolist (binding bindings)
        (walk (shader-binding-expression binding)))
      (dolist (statement statements)
        (dolist (expression (shader-statement-expressions statement))
          (walk expression))))
    (nreverse sorted)))

(defmethod initialize-instance :after
    ((specification shader-specification)
     &key (helper-functions nil helper-functions-supplied-p))
  (declare (ignore helper-functions))
  (unless helper-functions-supplied-p
    (setf (slot-value specification 'helper-functions)
          (collect-referenced-shader-helpers
           (shader-specification-bindings specification)
           (shader-specification-statements specification)))))

(defun parse-workgroup-size (form options)
  (unless (and (listp form) (= (length form) 3)
               (every (lambda (value) (typep value '(integer 1 *))) form))
    (error 'shader-language-error
           :form options :reason :invalid-workgroup-size :details form))
  form)

(defun parse-mesh-output-declaration (form)
  (unless (listp form)
    (error 'shader-language-error
           :form form :reason :invalid-mesh-output))
  (let ((topology (getf form :topology))
        (max-vertices (getf form :max-vertices))
        (max-primitives (getf form :max-primitives)))
    (unless (member topology '(:points :lines :triangles))
      (error 'shader-language-error
             :form form :reason :invalid-mesh-topology :details topology))
    (unless (and (typep max-vertices '(integer 1 *))
                 (typep max-primitives '(integer 1 *)))
      (error 'shader-language-error
             :form form :reason :invalid-mesh-output-limits
             :details (list max-vertices max-primitives)))
    (let ((vertex-outputs
            (mapcar (lambda (declaration)
                      (parse-interface-declaration declaration :output))
                    (getf form :vertex)))
          (primitive-outputs
            (mapcar (lambda (declaration)
                      (parse-interface-declaration declaration :output))
                    (getf form :primitive))))
      (unless vertex-outputs
        (error 'shader-language-error
               :form form :reason :empty-mesh-vertex-output))
      (unless (= 1 (count :position vertex-outputs
                          :key #'shader-interface-built-in))
        (error 'shader-language-error
               :form form :reason :mesh-position-output-count))
      (make-instance 'shader-mesh-output
                     :topology topology
                     :max-vertices max-vertices
                     :max-primitives max-primitives
                     :vertex-outputs vertex-outputs
                     :primitive-outputs primitive-outputs
                     :source-form form))))

(defun workgroup-built-in-type (built-in)
  (case built-in
    (:local-invocation-index :uint)
    ((:local-invocation-id :global-invocation-id :workgroup-id
      :num-workgroups :workgroup-size)
     :uvec3)
    (otherwise nil)))

(defun validate-workgroup-inputs
    (inputs options &key (require-local-invocation-index t) stage)
  (let ((seen nil))
    (dolist (input inputs)
      (let* ((built-in (shader-interface-built-in input))
             (expected (or (workgroup-built-in-type built-in)
                           (stage-built-in-type stage :input built-in))))
        (unless expected
          (error 'shader-language-error
                 :form (shader-object-source-form input)
                 :reason :invalid-workgroup-input :details built-in))
        (unless (shader-type= expected (shader-declaration-type input))
          (error 'shader-language-error
                 :form (shader-object-source-form input)
                 :reason :workgroup-built-in-type
                 :details (list built-in expected)))
        (when (member built-in seen)
          (error 'shader-language-error
                 :form options :reason :duplicate-workgroup-built-in
                 :details built-in))
        (push built-in seen)))
    (when (and require-local-invocation-index
               (not (member :local-invocation-index seen)))
      (error 'shader-language-error
             :form options :reason :missing-local-invocation-index))))

(defun statement-tree-occurrences (statements class)
  (loop for statement in statements
        append
        (append (when (typep statement class) (list statement))
                (statement-tree-occurrences
                 (shader-statement-children statement) class))))

(defun validate-stage-statements
    (stage statements source-form &optional mesh-output)
  (ecase stage
    ((:vertex :fragment :compute) nil)
    (:mesh
     (let ((counts
             (statement-tree-occurrences
              statements 'shader-mesh-output-counts))
           (stores
             (append
              (statement-tree-occurrences statements 'shader-mesh-vertex-store)
              (statement-tree-occurrences
               statements 'shader-mesh-primitive-store))))
       (unless (= (length counts) 1)
         (error 'shader-language-error
                :form source-form :reason :mesh-output-counts-count
                :details (length counts)))
       (unless (eq (first statements) (first counts))
         (error 'shader-language-error
                :form (shader-statement-source-form (first counts))
                :reason :mesh-output-counts-must-be-first))
       (unless (every #'shader-expression-workgroup-uniform-p
                      (shader-statement-expressions (first counts)))
         (error 'shader-language-error
                :form (shader-statement-source-form (first counts))
                :reason :mesh-output-counts-not-uniform))
       (loop for expression
               in (shader-statement-expressions (first counts))
             for limit in (list (shader-mesh-output-max-vertices mesh-output)
                                (shader-mesh-output-max-primitives mesh-output))
             do (multiple-value-bind (constant constant-p)
                    (shader-constant-uint-value expression)
                  (when (and constant-p (> constant limit))
                    (error 'shader-language-error
                           :form (shader-statement-source-form (first counts))
                           :reason :mesh-output-count-exceeds-limit
                           :details (list constant limit)))))
       (unless stores
         (error 'shader-language-error
                :form source-form :reason :empty-mesh-output-body))))
    (:task
     (let ((emissions
             (statement-tree-occurrences
              statements 'shader-emit-mesh-workgroups)))
       (unless (= (length emissions) 1)
         (error 'shader-language-error
                :form source-form :reason :mesh-workgroups-emission-count
                :details (length emissions)))
       (unless (eq (car (last statements)) (first emissions))
         (error 'shader-language-error
                :form (shader-statement-source-form (first emissions))
                :reason :mesh-workgroups-emission-must-be-last))
       (unless (shader-expression-workgroup-uniform-p
                (shader-emit-mesh-workgroups-counts (first emissions)))
         (error 'shader-language-error
                :form (shader-statement-source-form (first emissions))
                :reason :mesh-workgroups-not-uniform))))))

(defun parse-clipped-shader-body (body inputs environment context)
  ;; Keep guards outside the body, even when its first binding has effects
  ;; or shadows a varying. Other backends see ordinary conditional discards.
  (let ((planes (remove-if-not #'shader-interface-clip-min inputs)))
    (unless planes
      (return-from parse-clipped-shader-body
        (parse-shader-body body environment context)))
    (unless (= (length body) 1)
      (error 'shader-language-error
             :form body :reason :expected-single-shader-body))
    (values
     nil
     (append
      (loop for input in planes
            for test = `(< ,(shader-object-name input)
                           ,(shader-interface-clip-min input))
            collect (make-instance
                     'shader-clip-guard
                     :condition (parse-shader-expression test environment)
                     :statements (list (make-instance 'shader-discard
                                                      :source-form '(discard)))
                     :source-form `(when ,test (discard))))
      (list (parse-shader-statement-form
             (first body) :fragment environment context))))))

(defun parse-shader-specification (name options body)
  (let* ((*shader-abstraction-arg-counter* 0)
         (stage (getf options :stage))
         (expanded-body (mapcar #'expand-shader-source-form body))
         (inputs (mapcar (lambda (form)
                           (parse-interface-declaration form :input stage))
                         (getf options :inputs)))
         (outputs (mapcar (lambda (form)
                            (parse-interface-declaration form :output stage))
                          (getf options :outputs)))
         (resources (mapcar #'parse-resource-declaration
                            (getf options :resources)))
         (workgroup-size
           (and (member stage '(:task :mesh :compute))
                (parse-workgroup-size (getf options :workgroup-size) options)))
         (shared-arrays
           (parse-shared-array-declarations stage (getf options :shared)
                                            options))
         (math-mode (or (getf options :math-mode) :default))
         (payload-name (getf options :payload))
         (payload
           (and payload-name
                (or (task-payload-definition-for payload-name)
                    (error 'shader-language-error
                           :form options :reason :undefined-task-payload
                           :details payload-name))))
         (mesh-output
           (and (eq stage :mesh)
                (parse-mesh-output-declaration (getf options :mesh-output))))
         (environment-items
           (append inputs
                   (loop for resource in resources
                         if (typep resource 'shader-uniform-block)
                           append (shader-uniform-block-members resource)
                         else collect resource)
                   (and payload (shader-task-payload-fields payload))
                   shared-arrays))
         (environment
           (mapcar (lambda (item) (cons (shader-object-name item) item))
                   environment-items)))
    (unless (member math-mode '(:default :precise))
      (error 'shader-language-error
             :form options :reason :invalid-math-mode :details math-mode))
    (unless (member stage '(:vertex :fragment :compute :task :mesh))
      (error 'shader-language-error
             :form options :reason :invalid-stage :details stage))
    (validate-stage-built-ins stage inputs outputs)
    (when (> (count-if #'shader-interface-clip-min (append inputs outputs)) 8)
      (error 'shader-language-error :form options :reason :too-many-clip-planes))
    (when (member stage '(:task :mesh :compute))
      (validate-workgroup-inputs
       inputs options
       :require-local-invocation-index (not (eq stage :compute))
       :stage stage)
      (when outputs
        (error 'shader-language-error
               :form options :reason :ordinary-outputs-on-workgroup-stage)))
    (when (and (eq stage :task) (getf options :mesh-output))
      (error 'shader-language-error
             :form options :reason :mesh-output-on-task-stage))
    (when (and (not (member stage '(:task :mesh)))
               (or payload-name (getf options :mesh-output)))
      (error 'shader-language-error
             :form options :reason :workgroup-contract-on-ordinary-stage))
    (let ((*shader-function-call-counter* 0)
          (*shader-function-call-stack* nil))
      (let ((context
              (make-instance 'shader-parsing-context
                             :stage stage :outputs outputs
                             :task-payload payload :mesh-output mesh-output)))
        (multiple-value-bind (bindings statements)
            (parse-clipped-shader-body expanded-body inputs environment context)
          (validate-stage-statements
           stage statements (list* 'define-shader name options body)
           mesh-output)
          (validate-stage-effects stage bindings statements)
          (let ((helper-functions (outline-shader-helpers bindings statements)))
            (make-instance
             'shader-specification
             :name name :stage stage
             :inputs inputs :outputs outputs :resources resources
             :workgroup-size workgroup-size
             :shared-arrays shared-arrays
             :math-mode math-mode
             :task-payload payload :mesh-output mesh-output
             :helper-functions helper-functions
             :bindings (collect-shader-bindings bindings statements)
             :statements statements
             :source-form (list* 'define-shader name options body))))))))

(defmacro define-shader (name options &body body)
  "Define NAME as a function returning a durable, inspectable shader graph."
  (let* ((package (or (symbol-package name) *package*))
         (variable (intern (format nil "*~A*" (symbol-name name)) package)))
    `(progn
       (defparameter ,variable
         (parse-shader-specification ',name ',options ',body))
       (defun ,name () ,variable)
       ;; A whole-renderer live artifact cannot subscribe narrowly to a
       ;; standalone shader function through the method MOP.  Publish the
       ;; same source revision used by shared shader functions so replacing a
       ;; top-level stage also invalidates its owning cohort.
       (note-shader-source-redefinition ',name)
       ',name)))

(defmacro define-live-shader (name options &body body)
  "Define NAME as a function that reparses its shader source on every call.

Where DEFINE-SHADER parses once at load, this parses each time it is asked,
so live named values (SHADER-SOURCE-VALUE) folded into the body are read
afresh -- and noted in *SHADER-SOURCE-VALUE-REFERENCES* -- by every pipeline
build, exactly as a DEFINE-SHADER-METHOD's body is.  Parsing at load still
happens once, to fail early on a broken source."
  `(progn
     (parse-shader-specification ',name ',options ',body)
     (defun ,name ()
       (parse-shader-specification ',name ',options ',body))
     (note-shader-source-redefinition ',name)
     ',name))

;;; Live definitions ---------------------------------------------------------

(defgeneric shader-specification-for (role stage)
  (:documentation
   "Return the current durable shader specification for ROLE and STAGE."))

(defmacro define-shader-method
    (generic-function name specialized-lambda-list options &body body)
  "Define a shader-producing method with ordinary DEFMETHOD identity.

Calling the method reparses its small source form so changes to source-level
abstractions participate in live rebuilding.  Method replacement remains the
role/stage identity watched by the MOP; abstraction revisions are tracked
separately by live artifacts."
  `(defmethod ,generic-function ,specialized-lambda-list
     (parse-shader-specification ',name ',options ',body)))

(defclass shader-definition-dependent ()
  ((generic-function
    :initarg :generic-function
    :reader shader-definition-dependent-generic-function)
   (arguments
    :initarg :arguments
    :reader shader-definition-dependent-arguments)
   (lock
    :initform (sb-thread:make-mutex :name "luv shader definition dependent")
    :reader shader-definition-dependent-lock)
   (revision
    :initform 0
    :accessor shader-definition-dependent-revision)
   (attempted-revision
    :initform 0
    :accessor shader-definition-dependent-attempted-revision)
   (last-event
    :initform nil
    :accessor shader-definition-dependent-last-event)
   (subscribed-p
    :initform nil
    :accessor shader-definition-dependent-subscribed-p))
  (:documentation
   "A narrow MOP subscription for one generic-function argument tuple.

UPDATE-DEPENDENT only records a monotonically increasing revision.  Consumers
perform compilation, GPU work, and calls back into the generic function after
the method mutation has completed and outside the generic function's lock."))

(defun shader-method-specializer-accepts-p (specializer argument)
  (if (typep specializer 'closer-mop:eql-specializer)
      (eql argument (closer-mop:eql-specializer-object specializer))
      (typep argument specializer)))

(defun shader-method-accepts-arguments-p (method arguments)
  (let ((specializers (closer-mop:method-specializers method)))
    (and (= (length specializers) (length arguments))
         (every #'shader-method-specializer-accepts-p
                specializers arguments))))

(defmethod closer-mop:update-dependent
    ((generic-function standard-generic-function)
     (dependent shader-definition-dependent)
     &rest event)
  (declare (ignore generic-function))
  ;; SBCL/Closer-MOP may also announce generic-function reinitialization with
  ;; no event arguments.  ADD-METHOD and REMOVE-METHOD contain the affected
  ;; method and are sufficient; replacement naturally coalesces to one pending
  ;; revision before the next consumer turn.
  (when (and (= (length event) 2)
             (member (first event)
                     '(add-method remove-method))
             (shader-method-accepts-arguments-p
              (second event)
              (shader-definition-dependent-arguments dependent)))
    (sb-thread:with-mutex ((shader-definition-dependent-lock dependent))
      (incf (shader-definition-dependent-revision dependent))
      (setf (shader-definition-dependent-last-event dependent) event)))
  nil)

(defun make-shader-definition-dependent (generic-function arguments)
  "Subscribe a revision source to GENERIC-FUNCTION changes for ARGUMENTS."
  (check-type generic-function standard-generic-function)
  (let ((dependent
          (make-instance 'shader-definition-dependent
                         :generic-function generic-function
                         :arguments (copy-list arguments))))
    (closer-mop:add-dependent generic-function dependent)
    (setf (shader-definition-dependent-subscribed-p dependent) t)
    dependent))

(defun shader-definition-change-pending-p (dependent)
  (sb-thread:with-mutex ((shader-definition-dependent-lock dependent))
    (> (shader-definition-dependent-revision dependent)
       (shader-definition-dependent-attempted-revision dependent))))

(defun shader-definition-change-snapshot (dependent)
  "Return the current definition revision and its most recent MOP event."
  (sb-thread:with-mutex ((shader-definition-dependent-lock dependent))
    (values (shader-definition-dependent-revision dependent)
            (copy-list (shader-definition-dependent-last-event dependent)))))

(defun acknowledge-shader-definition-change (dependent revision)
  "Record that the consumer finished attempting REVISION.

A newer concurrent notification remains pending."
  (sb-thread:with-mutex ((shader-definition-dependent-lock dependent))
    (setf (shader-definition-dependent-attempted-revision dependent)
          (max (shader-definition-dependent-attempted-revision dependent)
               (min revision
                    (shader-definition-dependent-revision dependent)))))
  dependent)

(defun release-shader-definition-dependent (dependent)
  "Remove DEPENDENT from its generic function.  This operation is idempotent."
  (when (shader-definition-dependent-subscribed-p dependent)
    (closer-mop:remove-dependent
     (shader-definition-dependent-generic-function dependent)
     dependent)
    (setf (shader-definition-dependent-subscribed-p dependent) nil))
  nil)

;;; Lowering protocols -------------------------------------------------------

(defgeneric lower-shader-specification (target specification)
  (:documentation
   "Lower SPECIFICATION for TARGET without changing its source graph.

TARGET participates in ordinary CLOS dispatch so each backend can own its
structured product and source provenance.  #JDLQPN"))

(defgeneric lower-shader-call (operator context expression)
  (:argument-precedence-order context operator expression)
  (:documentation
   "Lower EXPRESSION into CONTEXT's target product and return its value.

Target context deliberately precedes operator identity in method selection:
an operator implemented only for one backend must not capture another
backend's context before its source-located unsupported-operation method."))

(defmethod lower-shader-call (operator context expression)
  (declare (ignore context))
  (error 'shader-language-error
         :form (shader-expression-source-form expression)
         :reason :unknown-operator :details operator))
