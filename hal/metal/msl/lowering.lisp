;;; Direct Metal Shading Language lowering for luv's mathematical shaders.
;;;
;;; The source shader graph stays unchanged.  This sibling compiler produces a
;;; small structured document and records every rendered expression occurrence,
;;; rather than routing Metal through SPIR-V or accumulating one opaque string.

(in-package #:luv.msl)

(defclass msl-target ()
  ((language-version
    :initarg :language-version
    :initform "4.0"
    :reader msl-target-language-version)
   (entry-point-name
    :initarg :entry-point-name
    :initform nil
    :reader msl-target-entry-point-name
    :documentation
    "The entry function's name, or NIL to name it after the specification.
A program compiler gives every stage a stable name of its own."))
  (:documentation
   "The Metal language policy selected for one direct shader lowering."))

(defparameter *metal-4-target*
  (make-instance 'msl-target :language-version "4.0"))

(defparameter *storage-texture-index-offset* 16
  "Metal texture index of storage texture binding 0: storage textures
follow the sixteen sampled texture bindings in one texture index space.")

(defclass msl-source-occurrence ()
  ((expression
    :initarg :expression
    :reader msl-source-occurrence-expression)
   (text
    :initarg :text
    :reader msl-source-occurrence-text))
  (:documentation
   "One rendered occurrence retaining its originating shader expression."))

(defclass msl-field ()
  ((type :initarg :type :reader msl-field-type)
   (name :initarg :name :reader msl-field-name)
   (attribute :initarg :attribute :reader msl-field-attribute)
   (origin :initarg :origin :reader msl-field-origin)
   (array-length
    :initarg :array-length
    :initform nil
    :reader msl-field-array-length))
  (:documentation
   "One rendered structure field retaining its shader declaration for
#YA4KDP."))

(defclass msl-structure-declaration ()
  ((name :initarg :name :reader msl-structure-name)
   (fields :initarg :fields :reader msl-structure-fields)))

(defclass msl-parameter ()
  ((type :initarg :type :reader msl-parameter-type)
   (name :initarg :name :reader msl-parameter-name)
   (attribute :initarg :attribute :reader msl-parameter-attribute)
   (origin :initarg :origin :initform nil :reader msl-parameter-origin))
  (:documentation
   "One entry-point parameter and the resource, if any, which produced it."))

(defclass msl-variable-statement ()
  ((type :initarg :type :reader msl-variable-statement-type)
   (name :initarg :name :reader msl-variable-statement-name)
   (value :initarg :value :reader msl-variable-statement-value)
   (origin :initarg :origin :reader msl-variable-statement-origin))
  (:documentation
   "One local declaration retaining its semantic shader binding."))

(defclass msl-output-statement ()
  ((field :initarg :field :reader msl-output-statement-field)
   (value :initarg :value :reader msl-output-statement-value)
   (origin :initarg :origin :reader msl-output-statement-origin))
  (:documentation
   "One output assignment retaining its semantic shader assignment."))

(defclass msl-if-statement ()
  ((condition :initarg :condition :reader msl-if-statement-condition)
   (statements :initarg :statements :reader msl-if-statement-statements)
   (else-statements
    :initarg :else-statements :initform nil
    :reader msl-if-statement-else-statements)
   (origin :initarg :origin :reader msl-if-statement-origin)))

(defclass msl-while-statement ()
  ((condition :initarg :condition :reader msl-while-statement-condition)
   (condition-pending
    :initarg :condition-pending :initform nil
    :reader msl-while-statement-condition-pending)
   (infinite-p
    :initarg :infinite-p :initform nil
    :reader msl-while-statement-infinite-p)
   (statements :initarg :statements :reader msl-while-statement-statements)
   (origin :initarg :origin :reader msl-while-statement-origin)))

(defclass msl-conditional-value-statement ()
  ((type :initarg :type :reader msl-conditional-value-type)
   (name :initarg :name :reader msl-conditional-value-name)
   (condition :initarg :condition :reader msl-conditional-value-condition)
   (consequent-bindings :initarg :consequent-bindings
                        :reader msl-conditional-value-consequent-bindings)
   (consequent :initarg :consequent :reader msl-conditional-value-consequent)
   (alternative-bindings :initarg :alternative-bindings
                         :reader msl-conditional-value-alternative-bindings)
   (alternative :initarg :alternative :reader msl-conditional-value-alternative)))

(defclass msl-mesh-output-counts-statement ()
  ((lane :initarg :lane :reader msl-mesh-output-counts-lane)
   (vertex-count
    :initarg :vertex-count
    :reader msl-mesh-output-counts-vertex-count)
   (primitive-count
    :initarg :primitive-count
    :reader msl-mesh-output-counts-primitive-count)
   (origin :initarg :origin :reader msl-mesh-output-counts-origin)))

(defclass msl-mesh-vertex-statement ()
  ((index :initarg :index :reader msl-mesh-vertex-index)
   (vertex-type :initarg :vertex-type :reader msl-mesh-vertex-type)
   (values :initarg :values :reader msl-mesh-vertex-values)
   (origin :initarg :origin :reader msl-mesh-vertex-origin)))

(defclass msl-mesh-primitive-statement ()
  ((index :initarg :index :reader msl-mesh-primitive-index)
   (indices :initarg :indices :reader msl-mesh-primitive-indices)
   (topology :initarg :topology :reader msl-mesh-primitive-topology)
   (primitive-type
    :initarg :primitive-type
    :initform nil
    :reader msl-mesh-primitive-type)
   (values
    :initarg :values
    :initform nil
    :reader msl-mesh-primitive-values)
   (origin :initarg :origin :reader msl-mesh-primitive-origin)))

(defclass msl-task-payload-store-statement ()
  ((field :initarg :field :reader msl-task-payload-store-field)
   (index
    :initarg :index
    :initform nil
    :reader msl-task-payload-store-index)
   (value :initarg :value :reader msl-task-payload-store-value)
   (origin :initarg :origin :reader msl-task-payload-store-origin)))

(defclass msl-buffer-store-statement ()
  ((buffer :initarg :buffer :reader msl-buffer-store-buffer)
   (index :initarg :index :reader msl-buffer-store-index)
   (value :initarg :value :reader msl-buffer-store-value)
   (atomic-p :initarg :atomic-p :initform nil
             :reader msl-buffer-store-atomic-p)
   (origin :initarg :origin :reader msl-buffer-store-origin))
  (:documentation "One compute store into a read-write storage buffer."))

(defclass msl-emit-mesh-workgroups-statement ()
  ((lane :initarg :lane :reader msl-emit-mesh-workgroups-lane)
   (workgroups
    :initarg :workgroups
    :reader msl-emit-mesh-workgroups-counts)
   (origin :initarg :origin :reader msl-emit-mesh-workgroups-origin)))

(defclass msl-counted-fold-statement ()
  ((type :initarg :type :reader msl-counted-fold-statement-type)
   (state-name
    :initarg :state-name :reader msl-counted-fold-statement-state-name)
   (initial :initarg :initial :reader msl-counted-fold-statement-initial)
   (index-name
    :initarg :index-name :reader msl-counted-fold-statement-index-name)
   (index-type
    :initarg :index-type :reader msl-counted-fold-statement-index-type)
   (count :initarg :count :reader msl-counted-fold-statement-count)
   (bindings
    :initarg :bindings :initform nil
    :reader msl-counted-fold-statement-bindings)
   (update :initarg :update :reader msl-counted-fold-statement-update)
   (until-bindings
    :initarg :until-bindings :initform nil
    :reader msl-counted-fold-statement-until-bindings)
   (until :initarg :until :initform nil
          :reader msl-counted-fold-statement-until)
   (origin :initarg :origin :reader msl-counted-fold-statement-origin)))

(defclass msl-helper-function-declaration ()
  ((return-type :initarg :return-type :reader msl-helper-return-type)
   (name :initarg :name :reader msl-helper-name)
   (parameters :initarg :parameters :reader msl-helper-parameters)
   (statements :initarg :statements :reader msl-helper-statements)
   (result :initarg :result :reader msl-helper-result)
   (origin :initarg :origin :reader msl-helper-origin)))

(defclass msl-entry-point ()
  ((stage :initarg :stage :reader msl-entry-point-stage)
   (return-type :initarg :return-type :reader msl-entry-point-return-type)
   (name :initarg :name :reader msl-entry-point-name)
   (parameters :initarg :parameters :reader msl-entry-point-parameters)
   (statements :initarg :statements :reader msl-entry-point-statements)))

(defclass msl-document ()
  ((target :initarg :target :reader msl-document-target)
   (specification :initarg :specification :reader msl-document-specification)
   (declarations :initarg :declarations :reader msl-document-declarations)
   (entry-point :initarg :entry-point :reader msl-document-entry-point)
   (source :initarg :source :accessor msl-document-source)
   (expression-occurrences
    :initarg :expression-occurrences
    :reader msl-document-expression-occurrences)
   (occurrence-expression
    :initarg :occurrence-expression
    :reader msl-document-occurrence-expression)))

(defclass msl-lowering-context ()
  ((target :initarg :target :reader msl-context-target)
   (specification :initarg :specification :reader msl-context-specification)
   (references
    :initform (make-hash-table :test #'eq)
    :accessor msl-context-references)
   (expression-occurrences
    :initform (make-hash-table :test #'eq)
    :reader msl-context-expression-occurrences)
   (occurrence-expression
    :initform (make-hash-table :test #'eq)
    :reader msl-context-occurrence-expression)
   (function-call-results
    :initform (make-hash-table :test #'eq)
    :accessor msl-context-function-call-results)
   (pending-statements
    :initform nil :accessor msl-context-pending-statements)
   (fold-counter :initform 0 :accessor msl-context-fold-counter)
   (atomic-targets
    :initarg :atomic-targets
    :initform nil
    :reader msl-context-atomic-targets
    :documentation
    "Buffers and workgroup arrays some atomic touches: atomic_uint in MSL,
so every access to them is atomic.")
   (local-names
    :initform (make-hash-table :test #'equal)
    :accessor msl-context-local-names)
   (helper-names
    :initform (make-hash-table :test #'eq)
    :reader msl-context-helper-names)
   (temporary-counter :initform 0 :accessor msl-context-temporary-counter)))

(defun register-msl-helper-names (context target specification)
  "Assign each SHADER-HELPER-FUNCTION in SPECIFICATION a unique MSL name."
  (let ((used (make-hash-table :test #'equal))
        (names (msl-context-helper-names context)))
    (setf (gethash (msl-entry-point-name-for target specification) used) t)
    (dolist (helper (shader:shader-specification-helper-functions specification))
      (let* ((base (msl-identifier (shader:shader-object-name helper)))
             (name (if (not (gethash base used))
                       base
                       (loop for ordinal from 2
                             for candidate = (format nil "~A_~D" base ordinal)
                             unless (gethash candidate used)
                               return candidate))))
        (setf (gethash name used) t
              (gethash helper names) name)))))

(defun msl-helper-name-for (context helper)
  (or (gethash helper (msl-context-helper-names context))
      (msl-identifier (shader:shader-object-name helper))))

(defun drain-msl-pending-statements (context)
  (prog1 (msl-context-pending-statements context)
    (setf (msl-context-pending-statements context) nil)))

(defparameter *msl-reserved-words*
  '("auto" "bool" "break" "case" "char" "class" "const" "constant"
    "continue" "default" "delete" "device" "do" "double" "else" "enum"
    "explicit" "extern" "false" "float" "for" "fragment" "goto" "half"
    "if" "inline" "int" "kernel" "long" "metal" "namespace" "new"
    "operator" "private" "protected" "public" "ray_data" "register"
    "return" "sampler" "short" "signed" "sizeof" "static" "struct"
    "switch" "template" "texture" "this" "thread" "threadgroup" "true"
    "typedef" "typename" "uint" "union" "unsigned" "using" "vertex"
    "void" "volatile" "while")
  "Words a shader name may spell but MSL (C++14) cannot declare.")

(defun msl-identifier (name)
  (let* ((text (string-downcase (string name)))
         (identifier
           (with-output-to-string (stream)
             (loop for character across text
                   for firstp = t then nil
                   for emitted = (if (or (alphanumericp character)
                                         (char= character #\_))
                                     character
                                     #\_)
                   do (when (and firstp (digit-char-p emitted))
                        (write-char #\_ stream))
                      (write-char emitted stream)))))
    (if (member identifier *msl-reserved-words* :test #'string=)
        (concatenate 'string identifier "_")
        identifier)))

(defun msl-type-name (type &optional source-form)
  (when (shader:shader-struct-type-p (shader:find-shader-type type source-form))
    (return-from msl-type-name
      (msl-structure-name-for
       (shader:shader-type-name (shader:find-shader-type type)))))
  (when (shader:shader-storage-texture-type-p
         (shader:find-shader-type type source-form))
    (return-from msl-type-name
      (msl-storage-texture-type-name (shader:find-shader-type type))))
  (case (shader:shader-type-name (shader:find-shader-type type source-form))
    (:bool "bool")
    (:float "float")
    (:uint "uint")
    (:uint64 "ulong")
    (:vec2 "float2")
    (:vec3 "float3")
    (:vec4 "float4")
    (:uvec2 "uint2")
    (:uvec3 "uint3")
    (:uvec4 "uint4")
    (:int "int")
    (:ivec2 "int2")
    (:ivec3 "int3")
    (:ivec4 "int4")
    (:bvec2 "bool2")
    (:bvec3 "bool3")
    (:bvec4 "bool4")
    (:mat2 "float2x2")
    (:mat3 "float3x3")
    (:mat4 "float4x4")
    (:texture-2d "texture2d<float>")
    (:depth-texture-2d "depth2d<float>")
    (:uint-texture-2d "texture2d<uint>")
    (:texture-2d-array "texture2d_array<float>")
    (:depth-texture-2d-array "depth2d_array<float>")
    (:texture-cube "texturecube<float>")
    (:texture-3d "texture3d<float>")
    (:sampler "sampler")
    (otherwise
     (error 'shader:shader-language-error
            :form source-form :reason :unsupported-msl-type
            :details (shader:shader-type-name type)))))

(defun msl-structure-name-for (name &optional suffix)
  (let ((capitalize-next-p t))
    (with-output-to-string (stream)
      (loop for character across (string-downcase (string name))
            if (alphanumericp character)
              do (write-char (if capitalize-next-p
                                 (char-upcase character)
                                 character)
                             stream)
                 (setf capitalize-next-p nil)
            else
              do (setf capitalize-next-p t))
      (when suffix
        (write-string suffix stream)))))

(defun msl-float-literal (value)
  (let* ((raw (string-downcase
               (write-to-string (coerce value 'single-float))))
         (normalized
           (map 'string
                (lambda (character)
                  (if (find character "sfdl" :test #'char=)
                      #\e
                      character))
                raw)))
    (format nil "~A~Af"
            normalized
            (if (or (find #\. normalized) (find #\e normalized)) "" ".0"))))

(defun write-msl-semantic-comments
    (origin stream indentation &key sampled-p unannotated-p)
  (dolist (sentence
           (shader:shader-semantic-sentences
            origin :sampled-p sampled-p :unannotated-p unannotated-p))
    (format stream "~A// ~A~%" indentation sentence)))

(defun note-msl-occurrence (context expression text)
  (let ((occurrence
          (make-instance 'msl-source-occurrence
                         :expression expression :text text)))
    (push occurrence
          (gethash expression (msl-context-expression-occurrences context)))
    (setf (gethash occurrence (msl-context-occurrence-expression context))
          expression)
    occurrence))

(defun msl-occurrence-text (occurrence)
  (msl-source-occurrence-text occurrence))

(defgeneric lower-msl-expression (context expression)
  (:documentation
   "Render one shader EXPRESSION and retain a source occurrence for it."))

(defun msl-scalar-literal (type value)
  "VALUE as an MSL literal of scalar TYPE."
  (ecase (shader:shader-type-scalar-kind (shader:find-shader-type type))
    (:float (msl-float-literal value))
    (:uint (format nil "~Du" value))
    (:int (cond ((= value (- (expt 2 31))) "(-2147483647 - 1)")
                ((minusp value) (format nil "(~D)" value))
                (t (format nil "~D" value))))
    (:bool (if value "true" "false"))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-literal))
  (note-msl-occurrence
   context expression
   (msl-scalar-literal (shader:shader-expression-type expression)
                       (shader:shader-literal-value expression))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-reference))
  (let* ((target (shader:shader-reference-target expression))
         (text (gethash target (msl-context-references context))))
    (cond (text
           (note-msl-occurrence context expression text))
          ((typep target 'shader:shader-function-parameter-binding)
           (let ((argument
                   (lower-msl-expression
                    context (shader:shader-binding-expression target))))
             (note-msl-occurrence
              context expression (msl-occurrence-text argument))))
          (t
           (error 'shader:shader-language-error
                  :form (shader:shader-expression-source-form expression)
                  :reason :unsupported-msl-reference
                  :details (shader:shader-object-name target))))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-payload-element))
  (let ((index
          (lower-msl-expression
           context (shader:shader-payload-element-index expression))))
    (note-msl-occurrence
     context expression
     (format nil "payload.~A[~A]"
             (msl-identifier
              (shader:shader-object-name
               (shader:shader-payload-element-field expression)))
             (msl-occurrence-text index)))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-buffer-element))
  (let ((index
          (lower-msl-expression
           context (shader:shader-buffer-element-index expression)))
        (buffer (shader:shader-buffer-element-buffer expression)))
    (note-msl-occurrence
     context expression
     (msl-atomic-load-text
      context buffer
      (format nil "~A[~A]"
              (msl-identifier (shader:shader-object-name buffer))
              (msl-occurrence-text index))))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-call))
  (shader:lower-shader-call (shader:shader-call-operator expression)
                         context expression))

(defmethod lower-msl-expression
    ((context msl-lowering-context)
     (expression shader:shader-struct-construction))
  ;; Aggregate initialization, in field order.  #V16OXI
  (note-msl-occurrence
   context expression
   (format nil "~A{~{~A~^, ~}}"
           (msl-type-name (shader:shader-expression-type expression))
           (mapcar (lambda (value)
                     (msl-occurrence-text (lower-msl-expression context value)))
                   (shader:shader-struct-construction-values expression)))))

(defmethod lower-msl-expression
    ((context msl-lowering-context)
     (expression shader:shader-struct-field-read))
  (note-msl-occurrence
   context expression
   (format nil "~A.~A"
           (msl-occurrence-text
            (lower-msl-expression
             context (shader:shader-struct-field-read-operand expression)))
           (msl-identifier
            (shader:shader-object-name
             (shader:shader-struct-field-read-field expression))))))

(defun msl-struct-structures (specification)
  "Declarations of the structures SPECIFICATION uses, contained ones
first.  Metal's device layout of a host-shareable structure is the
language's (see SHADER:DEFINE-SHADER-STRUCT)."
  (mapcar (lambda (struct)
            (make-instance
             'msl-structure-declaration
             :name (msl-type-name struct)
             :fields
             (mapcar (lambda (field)
                       (make-instance
                        'msl-field
                        :type (msl-type-name (shader:shader-struct-field-type
                                              field))
                        :name (msl-identifier (shader:shader-object-name field))
                        :attribute nil :origin nil))
                     (shader:shader-struct-type-fields struct))))
          (shader:shader-specification-struct-types specification)))

(defun check-msl-structure-names (declarations)
  "A structure the author defined must not share a generated one's name."
  (let ((seen nil))
    (dolist (declaration declarations declarations)
      (when (typep declaration 'msl-structure-declaration)
        (when (member (msl-structure-name declaration) seen :test #'string=)
          (error 'shader:shader-language-error
                 :reason :msl-structure-name-collision
                 :details (msl-structure-name declaration)))
        (push (msl-structure-name declaration) seen)))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-function-call))
  (let ((helper (shader:shader-function-call-helper expression)))
    (when helper
      (let* ((arguments
               (mapcar (lambda (argument)
                         (msl-occurrence-text
                          (lower-msl-expression context argument)))
                       (shader:shader-function-call-arguments expression)))
             (text (format nil "~A(~{~A~^, ~})"
                           (msl-helper-name-for context helper)
                           arguments)))
        (return-from lower-msl-expression
          (note-msl-occurrence context expression text)))))
  (multiple-value-bind (cached-result cached-p)
      (gethash expression (msl-context-function-call-results context))
    (if cached-p
        (note-msl-occurrence context expression cached-result)
        (let ((outer-statements (drain-msl-pending-statements context))
              (local-statements nil)
              (saved-references nil))
          (unwind-protect
               (progn
                 (dolist (binding (shader:shader-function-call-bindings expression))
                   (unless (or (and (typep binding
                                           'shader:shader-function-parameter-binding)
                                    (not (shader:shader-parameter-binding-needs-local-p
                                          binding expression
                                          (msl-context-references context))))
                               (nth-value 1
                                 (gethash binding
                                          (msl-context-references context))))
                     (multiple-value-bind (old-reference old-reference-p)
                         (gethash binding (msl-context-references context))
                       (push (list binding old-reference old-reference-p)
                             saved-references))
                     (let* ((binding-expression
                              (shader:shader-binding-expression binding))
                            (name
                              (msl-identifier (shader:shader-object-name binding)))
                            (value
                              (lower-msl-expression context binding-expression)))
                       (setf local-statements
                             (nconc local-statements
                                    (drain-msl-pending-statements context))
                             (gethash binding (msl-context-references context)) name)
                       (setf local-statements
                             (nconc
                              local-statements
                              (list
                               (make-instance
                                'msl-variable-statement
                                :type (msl-type-name
                                       (shader:shader-expression-type
                                        binding-expression))
                                :name name :value value :origin binding)))))))
                 (let* ((result
                          (lower-msl-expression
                           context (shader:shader-function-call-result expression)))
                        (result-text (msl-occurrence-text result)))
                   (setf local-statements
                         (nconc local-statements
                                (drain-msl-pending-statements context))
                         (msl-context-pending-statements context)
                         (nconc outer-statements local-statements)
                         (gethash expression
                                  (msl-context-function-call-results context))
                         result-text)
                   (note-msl-occurrence context expression result-text)))
            (dolist (saved saved-references)
              (destructuring-bind (binding old-reference old-reference-p) saved
                (if old-reference-p
                    (setf (gethash binding (msl-context-references context))
                          old-reference)
                    (remhash binding (msl-context-references context))))))))))

(defun lower-msl-conditional-arm (context expression)
  "Lower an arm without publishing its local values to sibling scopes."
  (let ((references (msl-context-references context))
        (calls (msl-context-function-call-results context)))
    (unwind-protect
         (progn
           (setf (slot-value context 'references)
                 (alexandria:copy-hash-table references)
                 (slot-value context 'function-call-results)
                 (alexandria:copy-hash-table calls))
           (let ((value (lower-msl-expression context expression)))
             (values value (drain-msl-pending-statements context))))
      (setf (slot-value context 'references) references
            (slot-value context 'function-call-results) calls))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-conditional))
  (let* ((condition
           (lower-msl-expression
            context (lang:arithmetic-conditional-condition expression)))
         (outer (drain-msl-pending-statements context)))
    (multiple-value-bind (consequent consequent-bindings)
        (lower-msl-conditional-arm
         context (lang:arithmetic-conditional-consequent expression))
      (multiple-value-bind (alternative alternative-bindings)
          (lower-msl-conditional-arm
           context (lang:arithmetic-conditional-alternative expression))
        (if (or consequent-bindings alternative-bindings)
            (let ((name (msl-local-name
                         context (format nil "conditional_value_~D"
                                         (incf (msl-context-temporary-counter context))))))
              (setf (msl-context-pending-statements context)
                    (nconc outer
                           (list (make-instance
                                  'msl-conditional-value-statement
                                  :type (msl-type-name (shader:shader-expression-type expression))
                                  :name name :condition condition
                                  :consequent-bindings consequent-bindings
                                  :consequent consequent
                                  :alternative-bindings alternative-bindings
                                  :alternative alternative))))
              (note-msl-occurrence context expression name))
            (progn
              (setf (msl-context-pending-statements context) outer)
              (note-msl-occurrence
               context expression
               (format nil "(~A ? ~A : ~A)"
                       (msl-occurrence-text condition)
                       (msl-occurrence-text consequent)
                       (msl-occurrence-text alternative)))))))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-counted-fold))
  (let* ((ordinal (incf (msl-context-fold-counter context)))
         (state-name (format nil "fold_state_~D" ordinal))
         (index-name (format nil "fold_index_~D" ordinal))
         (count
           (lower-msl-expression
            context (lang:arithmetic-counted-fold-count expression)))
         (initial
           (lower-msl-expression
            context (lang:arithmetic-counted-fold-initial expression)))
         (outer-results (msl-context-function-call-results context))
         (index-binding
           (lang:arithmetic-counted-fold-index-binding expression))
         (state-binding
           (lang:arithmetic-counted-fold-state-binding expression)))
    ;; Only COUNT and INITIAL dominate uses after the loop. Calls first
    ;; evaluated in its body must not export references to body-local names.
    (setf (slot-value context 'function-call-results)
          (alexandria:copy-hash-table outer-results))
    (multiple-value-bind (old-index old-index-p)
        (gethash index-binding (msl-context-references context))
      (multiple-value-bind (old-state old-state-p)
          (gethash state-binding (msl-context-references context))
        (setf (gethash index-binding (msl-context-references context))
              index-name
              (gethash state-binding (msl-context-references context))
              state-name)
        (let* ((preheader-statements
                 (drain-msl-pending-statements context))
               (until-expression
                 (lang:arithmetic-counted-fold-until expression))
               (until
                 (and until-expression
                      (lower-msl-expression context until-expression)))
               (until-statements
                 (and until (drain-msl-pending-statements context)))
               (local-statements nil))
          (dolist (binding
                   (lang:arithmetic-counted-fold-bindings expression))
            (let* ((binding-expression
                     (shader:shader-binding-expression binding))
                   (name (msl-identifier (shader:shader-object-name binding)))
                   (value (lower-msl-expression context binding-expression)))
              (setf local-statements
                    (nconc local-statements
                           (drain-msl-pending-statements context)))
              (setf (gethash binding (msl-context-references context)) name)
              (setf local-statements
                    (nconc
                     local-statements
                     (list
                      (make-instance
                       'msl-variable-statement
                       :type (msl-type-name
                              (shader:shader-expression-type binding-expression))
                       :name name :value value :origin binding))))))
          (let ((update
                  (lower-msl-expression
                   context (lang:arithmetic-counted-fold-update expression))))
            (setf local-statements
                  (nconc local-statements
                         (drain-msl-pending-statements context)))
            (setf (msl-context-pending-statements context)
                  (nconc preheader-statements
                         (list
                          (make-instance
                           'msl-counted-fold-statement
                           :type (msl-type-name
                                  (shader:shader-expression-type expression))
                           :state-name state-name :initial initial
                           :index-name index-name
                           :index-type
                           (msl-type-name
                            (shader:shader-expression-type
                             (lang:arithmetic-counted-fold-count expression)))
                           :count count
                           :bindings local-statements
                           :update update
                           :until-bindings until-statements
                           :until until
                           :origin expression))))
            (dolist (binding
                     (lang:arithmetic-counted-fold-bindings expression))
              (remhash binding (msl-context-references context)))
            (if old-index-p
                (setf (gethash index-binding
                               (msl-context-references context))
                      old-index)
                (remhash index-binding (msl-context-references context)))
            (if old-state-p
                (setf (gethash state-binding
                               (msl-context-references context))
                      old-state)
                (remhash state-binding (msl-context-references context)))))))
    (setf (slot-value context 'function-call-results) outer-results)
    (note-msl-occurrence context expression state-name)))

(defgeneric lower-msl-shader-map-application
    (definition context application)
  (:documentation "Render one semantic shader-map application for MSL."))

(defmethod lower-msl-shader-map-application
    (definition (context msl-lowering-context)
     (application shader:shader-map-application))
  (declare (ignore context))
  (error 'shader:shader-language-error
         :form (shader:shader-expression-source-form application)
         :reason :unsupported-msl-shader-map
         :details (class-name (class-of definition))))

(defmethod lower-msl-shader-map-application
    ((definition shader:shader-projective-map-definition)
     (context msl-lowering-context)
     (application shader:shader-map-application))
  (declare (ignore definition))
  (let* ((point
           (msl-occurrence-text
            (lower-msl-expression
             context (shader:shader-map-application-point application))))
           (rows
             (mapcar (lambda (row)
                       (msl-occurrence-text
                        (lower-msl-expression context row)))
                     (shader:shader-map-application-rows application)))
           (homogeneous (format nil "float4(~A, 1.0f)" point))
           (clip-components
             (mapcar (lambda (row)
                       (format nil "dot(~A, ~A)" row homogeneous))
                     rows)))
    (note-msl-occurrence
     context application
     (format nil "float4(~{~A~^, ~})" clip-components))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-map-projection))
  (let* ((application (shader:shader-map-projection-application expression))
         (definition (shader:shader-map-application-definition application))
         (point
           (msl-occurrence-text
            (lower-msl-expression
             context (shader:shader-map-application-point application))))
         (rows
           (mapcar (lambda (row)
                     (msl-occurrence-text
                      (lower-msl-expression context row)))
                   (shader:shader-map-application-rows application)))
         (homogeneous (format nil "float4(~A, 1.0f)" point))
         (clip-components
           (mapcar (lambda (row)
                     (format nil "dot(~A, ~A)" row homogeneous))
                   rows))
           (normalized
             (format nil "(float3(~{~A~^, ~}) / ~A)"
                     (subseq clip-components 0 3)
                     (fourth clip-components)))
           (scale
             (format nil "float3(~{~A~^, ~})"
                     (mapcar #'msl-float-literal
                             (shader:shader-projective-map-coordinate-scale
                              definition))))
           (offset
             (format nil "float3(~{~A~^, ~})"
                     (mapcar #'msl-float-literal
                             (shader:shader-projective-map-coordinate-offset
                              definition)))))
    (note-msl-occurrence
     context expression
     (format nil "((~A * ~A) + ~A)" normalized scale offset))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-map-application))
  (lower-msl-shader-map-application
   (shader:shader-map-application-definition expression) context expression))

(defun lower-msl-quantity-boundary (context expression operand)
  (let ((lowered (lower-msl-expression context operand)))
    (note-msl-occurrence context expression (msl-occurrence-text lowered))))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-interpretation))
  (lower-msl-quantity-boundary
   context expression (shader:shader-interpretation-operand expression)))

(defmethod lower-msl-expression
    ((context msl-lowering-context)
     (expression shader:shader-quantity-construction))
  (lower-msl-quantity-boundary
   context expression (shader:shader-quantity-construction-operand expression)))

(defmethod lower-msl-expression
    ((context msl-lowering-context)
     (expression shader:shader-quantity-assumption))
  (lower-msl-quantity-boundary
   context expression (shader:shader-quantity-assumption-operand expression)))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-representation))
  (lower-msl-quantity-boundary
   context expression (shader:shader-representation-operand expression)))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-unit-conversion))
  (let* ((operand
           (lower-msl-expression
            context (shader:shader-unit-conversion-operand expression)))
         (factor (shader:shader-unit-conversion-factor expression))
         (text
           (if (= factor 1)
               (msl-occurrence-text operand)
               (format nil "(~A * ~A)"
                       (msl-occurrence-text operand)
                       (msl-float-literal factor)))))
    (note-msl-occurrence context expression text)))

(defmethod lower-msl-expression
    ((context msl-lowering-context) (expression shader:shader-expression))
  (declare (ignore context))
  (error 'shader:shader-language-error
         :form (shader:shader-expression-source-form expression)
         :reason :unsupported-msl-expression
         :details (class-name (class-of expression))))

(defun lower-msl-operands (context expression)
  (mapcar (lambda (operand)
            (lower-msl-expression context operand))
          (shader:shader-call-operands expression)))

(defun lower-msl-infix-call (context expression operator)
  (let ((operands (mapcar #'msl-occurrence-text
                          (lower-msl-operands context expression))))
    (note-msl-occurrence
     context expression
     (cond
       ((and (string= operator "-") (= (length operands) 1))
        (format nil "(-~A)" (first operands)))
       ((= (length operands) 1)
        (format nil "(~A)" (first operands)))
       (t
        (reduce (lambda (left right)
                  (format nil "(~A ~A ~A)" left operator right))
                (rest operands) :initial-value (first operands)))))))

(defun lower-msl-function-call (context expression name)
  (let ((operands (mapcar #'msl-occurrence-text
                          (lower-msl-operands context expression))))
    (note-msl-occurrence
     context expression (format nil "~A(~{~A~^, ~})" name operands))))

(defun lower-msl-chained-function-call (context expression name)
  (let ((operands (mapcar #'msl-occurrence-text
                          (lower-msl-operands context expression))))
    (note-msl-occurrence
     context expression
     (reduce (lambda (left right)
               (format nil "~A(~A, ~A)" name left right))
             (rest operands) :initial-value (first operands)))))

(defmethod shader:lower-shader-call
    (operator (context msl-lowering-context) expression)
  (error 'shader:shader-language-error
         :form (shader:shader-expression-source-form expression)
         :reason :unsupported-msl-operator :details operator))

(defmacro define-msl-infix-operator (operator text)
  `(defmethod shader:lower-shader-call
       ((operator (eql ',operator))
        (context msl-lowering-context)
        (expression shader:shader-call))
     (declare (ignore operator))
     (lower-msl-infix-call context expression ,text)))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:ldb))
     (context msl-lowering-context)
     (expression shader:shader-bit-field-call))
  "Lower LDB to a logical shift and mask in the operand's own width."
  (declare (ignore operator))
  (let* ((operands (shader:shader-call-operands expression))
         (value (msl-occurrence-text
                 (lower-msl-expression context (first operands))))
         (size (shader:shader-bit-field-size expression))
         (position (shader:shader-bit-field-position expression))
         (width (shader:shader-type-bit-width
                 (shader:shader-expression-type expression)))
         (suffix (if (= width 64) "ul" "u"))
         (shift (cond (position (format nil "~D~A" position suffix))
                      ((= width 64)
                       (format nil "ulong(~A)"
                               (msl-occurrence-text
                                (lower-msl-expression
                                 context (second operands)))))
                      (t (msl-occurrence-text
                          (lower-msl-expression
                           context (second operands)))))))
    (note-msl-occurrence
     context expression
     (cond ((and position (zerop position) (= size width))
            (format nil "(~A)" value))
           ((and position (= (+ size position) width))
            (format nil "(~A >> ~A)" value shift))
           (t
            (format nil "((~A >> ~A) & 0x~X~A)"
                    value shift (1- (ash 1 size)) suffix))))))

(define-msl-infix-operator + "+")
(define-msl-infix-operator - "-")
(define-msl-infix-operator * "*")
(define-msl-infix-operator / "/")
(define-msl-infix-operator rem "%")
(define-msl-infix-operator < "<")
(define-msl-infix-operator <= "<=")
(define-msl-infix-operator > ">")
(define-msl-infix-operator >= ">=")
(define-msl-infix-operator = "==")
(define-msl-infix-operator /= "!=")
;; Metal's logical operators also work componentwise on boolean vectors.
(define-msl-infix-operator and "&&")
(define-msl-infix-operator or "||")
(define-msl-infix-operator logand "&")
(define-msl-infix-operator logior "|")
(define-msl-infix-operator logxor "^")

(defmethod shader:lower-shader-call
    ((operator (eql 'mod))
     (context msl-lowering-context)
     (expression shader:shader-call))
  "Unsigned MOD is %; signed MOD is floored, its sign following the divisor."
  (declare (ignore operator))
  (if (eq :int (shader:shader-type-scalar-kind
                (shader:shader-expression-type expression)))
      (destructuring-bind (left right)
          (mapcar #'msl-occurrence-text (lower-msl-operands context expression))
        (let* ((type (msl-type-name (shader:shader-expression-type expression)))
               (divisor (msl-temporary-name context "mod_divisor"))
               (remainder (msl-temporary-name context "mod_remainder"))
               (zero (format nil "~A(0)" type)))
          ;; Adding the divisor unconditionally can overflow. Select the
          ;; correction first, then add; both operands are evaluated once.
          (push-msl-pending
           context
           (msl-line expression "~A ~A = ~A;" type divisor right)
           (msl-line expression "~A ~A = (~A % ~A);"
                     type remainder left divisor))
          (note-msl-occurrence
           context expression
           (format nil "(~A + select(~A, ~A, ((~A != ~A) & ((~A < ~A) != (~A < ~A)))))"
                   remainder zero divisor remainder zero
                   remainder zero divisor zero))))
      (lower-msl-infix-call context expression "%")))

(defun lower-msl-prefix-call (context expression operator)
  (note-msl-occurrence
   context expression
   (format nil "(~A~A)" operator
           (msl-occurrence-text
            (lower-msl-expression
             context (first (shader:shader-call-operands expression)))))))

(defmethod shader:lower-shader-call
    ((operator (eql 'not))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (lower-msl-prefix-call context expression "!"))

(defmethod shader:lower-shader-call
    ((operator (eql 'lognot))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (lower-msl-prefix-call context expression "~"))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:select))
     (context msl-lowering-context)
     (expression shader:shader-call))
  "Metal's select(a, b, c) is c ? b : a, the reverse of the source order."
  (declare (ignore operator))
  (destructuring-bind (condition consequent alternative)
      (mapcar #'msl-occurrence-text (lower-msl-operands context expression))
    (note-msl-occurrence
     context expression
     (format nil "select(~A, ~A, ~A)" alternative consequent condition))))

(defun lower-msl-shift (context expression operator count)
  (note-msl-occurrence
   context expression
   (format nil "(~A ~A ~A)"
           (msl-occurrence-text
            (lower-msl-expression
             context (first (shader:shader-call-operands expression))))
           operator count)))

(defmethod shader:lower-shader-call
    ((operator (eql 'ash))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (let ((count (first (shader:shader-call-parameters expression))))
    (if (zerop count)
        (lower-msl-infix-call context expression "")
        (lower-msl-shift context expression (if (plusp count) "<<" ">>")
                         (format nil "~Du" (abs count))))))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:shift-left))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (lower-msl-infix-call context expression "<<"))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:shift-right))
     (context msl-lowering-context)
     (expression shader:shader-call))
  ;; Metal shifts signed values arithmetically and unsigned ones logically.
  (declare (ignore operator))
  (lower-msl-infix-call context expression ">>"))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:count-leading-zeros))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (lower-msl-function-call context expression "clz"))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:bit-cast))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (note-msl-occurrence
   context expression
   (format nil "as_type<~A>(~A)"
           (msl-type-name (shader:shader-expression-type expression))
           (msl-occurrence-text
            (lower-msl-expression
             context (first (shader:shader-call-operands expression)))))))

(defmacro define-msl-function-operator (operator name)
  `(defmethod shader:lower-shader-call
       ((operator (eql ',operator))
        (context msl-lowering-context)
        (expression shader:shader-call))
     (declare (ignore operator))
     (lower-msl-function-call context expression ,name)))

(define-msl-function-operator shader:dot "dot")
(define-msl-function-operator shader:mix "mix")
(define-msl-function-operator abs "abs")
(define-msl-function-operator shader:any "any")
(define-msl-function-operator shader:all "all")
(define-msl-function-operator sqrt "sqrt")
(define-msl-function-operator shader:derivative-x "dfdx")
(define-msl-function-operator shader:derivative-y "dfdy")
(define-msl-function-operator expt "pow")
(define-msl-function-operator shader:clamp "clamp")
(define-msl-function-operator shader:smoothstep "smoothstep")
(define-msl-function-operator shader:step "step")
(define-msl-function-operator shader:normalize "normalize")
(define-msl-function-operator floor "floor")
(define-msl-function-operator shader:fract "fract")
(define-msl-function-operator sin "sin")
(define-msl-function-operator cos "cos")
(define-msl-function-operator exp "exp")
(define-msl-function-operator log "log")

(defmacro define-msl-chained-function-operator (operator name)
  `(defmethod shader:lower-shader-call
       ((operator (eql ',operator))
        (context msl-lowering-context)
        (expression shader:shader-call))
     (declare (ignore operator))
     (lower-msl-chained-function-call context expression ,name)))

(define-msl-chained-function-operator min "min")
(define-msl-chained-function-operator max "max")

(defmethod shader:lower-shader-call
    ((operator (eql 'signum))
     (context msl-lowering-context)
     (expression shader:shader-call))
  "Metal's sign is float-only; a signed SIGNUM subtracts two comparisons."
  (declare (ignore operator))
  (let ((type (shader:shader-expression-type expression)))
    (if (eq :int (shader:shader-type-scalar-kind type))
        (let ((operand (msl-occurrence-text
                        (first (lower-msl-operands context expression))))
              (name (msl-type-name type)))
          (note-msl-occurrence
           context expression
           (format nil "(~A(~A > 0) - ~A(~A < 0))"
                   name operand name operand)))
        (lower-msl-function-call context expression "sign"))))

(defun lower-msl-vector-constructor (context expression)
  (let ((operands (mapcar #'msl-occurrence-text
                          (lower-msl-operands context expression))))
    (note-msl-occurrence
     context expression
     (format nil "~A(~{~A~^, ~})"
             (msl-type-name (shader:shader-expression-type expression)
                            (shader:shader-expression-source-form expression))
             operands))))

(defmacro define-msl-vector-constructor (operator)
  `(defmethod shader:lower-shader-call
       ((operator (eql ',operator))
        (context msl-lowering-context)
        (expression shader:shader-call))
     (declare (ignore operator))
     (lower-msl-vector-constructor context expression)))

(define-msl-vector-constructor shader:vec2)
(define-msl-vector-constructor shader:vec3)
(define-msl-vector-constructor shader:vec4)
(define-msl-vector-constructor shader:uvec2)
(define-msl-vector-constructor shader:uvec3)
(define-msl-vector-constructor shader:uvec4)
(define-msl-vector-constructor shader:ivec2)
(define-msl-vector-constructor shader:ivec3)
(define-msl-vector-constructor shader:ivec4)
(define-msl-vector-constructor shader:bvec2)
(define-msl-vector-constructor shader:bvec3)
(define-msl-vector-constructor shader:bvec4)

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:int))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (lower-msl-function-call context expression "int"))

;;; Matrices are Metal's own: column-major, built from columns, with *
;;; meaning the linear-algebra product either way round.  #QEHEEE
(define-msl-vector-constructor shader:mat2)
(define-msl-vector-constructor shader:mat3)
(define-msl-vector-constructor shader:mat4)
(define-msl-function-operator shader:transpose "transpose")

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:column))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (note-msl-occurrence
   context expression
   (format nil "~A[~D]"
           (msl-occurrence-text
            (lower-msl-expression
             context (first (shader:shader-call-operands expression))))
           (first (shader:shader-call-parameters expression)))))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:uint))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (lower-msl-function-call context expression "uint"))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:uint64))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (lower-msl-function-call context expression "ulong"))

(defmethod shader:lower-shader-call
    ((operator (eql 'float))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (lower-msl-function-call context expression "float"))

(defmethod shader:lower-shader-call
    ((operator (eql 'shader:swizzle))
     (context msl-lowering-context)
     (expression shader:shader-call))
  (declare (ignore operator))
  (let* ((operand
           (lower-msl-expression
            context (first (shader:shader-call-operands expression))))
         (components
           (string-downcase
            (string (first (shader:shader-call-parameters expression))))))
    (note-msl-occurrence
     context expression
     (format nil "~A.~A" (msl-occurrence-text operand) components))))

(defun msl-interface-attribute (stage declaration)
  (let ((direction (shader:shader-interface-direction declaration))
        (location (shader:shader-interface-location declaration))
        (built-in (shader:shader-interface-built-in declaration))
        (interpolation (shader:shader-interface-interpolation declaration))
        (source-form (shader:shader-object-source-form declaration)))
    (cond
      ((and (eq direction :output) (eq built-in :position))
       (if (shader:shader-interface-invariant-p declaration)
           "[[position, invariant]]"
           "[[position]]"))
      ((msl-stage-built-in-attribute stage direction built-in))
      ((and (eq stage :vertex) (eq direction :input)
            (eq built-in :vertex-index))
       "[[vertex_id]]")
      ((and (eq stage :vertex) (eq direction :input)
            (eq built-in :instance-index))
       "[[instance_id]]")
      ((and (member stage '(:task :mesh :compute)) (eq direction :input))
       (case built-in
         (:local-invocation-index "[[thread_index_in_threadgroup]]")
         (:local-invocation-id "[[thread_position_in_threadgroup]]")
         (:global-invocation-id "[[thread_position_in_grid]]")
         (:workgroup-id "[[threadgroup_position_in_grid]]")
         (:num-workgroups "[[threadgroups_per_grid]]")
         (:workgroup-size "[[threads_per_threadgroup]]")
         (otherwise
          (error 'shader:shader-language-error
                 :form source-form :reason :unsupported-msl-built-in
                 :details (list direction built-in)))))
      (built-in
       (error 'shader:shader-language-error
              :form source-form :reason :unsupported-msl-built-in
              :details (list direction built-in)))
      ((and (eq stage :vertex) (eq direction :input))
       (format nil "[[attribute(~D)]]" location))
      ((and (eq stage :fragment) (eq direction :output))
       (format nil "[[color(~D)]]" location))
      (t
       (format nil "[[user(locn~D)~@[, ~A~]]]"
               location
               (case interpolation
                 (:flat "flat")
                 (otherwise nil)))))))

(defun msl-interface-structure (name suffix stage declarations)
  (make-instance
   'msl-structure-declaration
   :name (msl-structure-name-for name suffix)
   :fields
   (mapcar
    (lambda (declaration)
      (make-instance
       'msl-field
       :type (msl-type-name (shader:shader-declaration-type declaration)
                            (shader:shader-object-source-form declaration))
       :name (msl-identifier (shader:shader-object-name declaration))
       :attribute (msl-interface-attribute stage declaration)
       :origin declaration))
    declarations)))

(defun msl-built-in-input-parameter (stage declaration)
  (make-instance
   'msl-parameter
   :type (msl-type-name (shader:shader-declaration-type declaration)
                        (shader:shader-object-source-form declaration))
   :name (msl-identifier (shader:shader-object-name declaration))
   :attribute (msl-interface-attribute stage declaration)
   :origin declaration))

(defun msl-uniform-structure (resource)
  (make-instance
   'msl-structure-declaration
   :name (msl-structure-name-for (shader:shader-object-name resource))
   :fields
   (mapcar
    (lambda (member)
      (make-instance
       'msl-field
       :type (msl-type-name (shader:shader-declaration-type member)
                            (shader:shader-object-source-form member))
       :name (msl-identifier (shader:shader-object-name member))
       :attribute nil :origin member))
    (shader:shader-uniform-block-members resource))))

(defun msl-task-payload-structure (payload)
  (make-instance
   'msl-structure-declaration
   :name (msl-structure-name-for (shader:shader-object-name payload))
   :fields
   (mapcar
    (lambda (field)
      (make-instance
       'msl-field
       :type (msl-type-name (shader:shader-declaration-type field)
                            (shader:shader-object-source-form field))
       :name (msl-identifier (shader:shader-object-name field))
       :attribute nil :origin field
       :array-length (shader:shader-task-payload-field-element-count field)))
    (shader:shader-task-payload-fields payload))))

(defun msl-resource-parameter (resource &optional atomic-targets)
  (unless (zerop (shader:shader-resource-descriptor-set resource))
    (error 'shader:shader-language-error
           :form (shader:shader-object-source-form resource)
           :reason :unsupported-msl-descriptor-set
           :details (shader:shader-resource-descriptor-set resource)))
  (let* ((name (msl-identifier (shader:shader-object-name resource)))
         (binding (shader:shader-resource-binding resource))
         (type (shader:shader-declaration-type resource))
         (kind (shader:shader-type-opaque-kind type)))
    (case kind
      (:uniform-block
       (make-instance
        'msl-parameter
        :type (format nil "constant ~A&"
                      (msl-structure-name-for
                       (shader:shader-object-name resource)))
        :name name :attribute (format nil "[[buffer(~D)]]" binding)
        :origin resource))
      (:storage-buffer
       (make-instance
        'msl-parameter
        :type (format nil "~:[const ~;~]device ~A*"
                      (shader:shader-storage-buffer-writable-p resource)
                      (if (member resource atomic-targets)
                          "atomic_uint"
                          (msl-type-name
                           (shader:shader-storage-buffer-element-type resource)
                           (shader:shader-object-source-form resource))))
        :name name :attribute (format nil "[[buffer(~D)]]" binding)
        :origin resource))
      (:texture
       (make-instance
        'msl-parameter
        :type (msl-type-name type (shader:shader-object-source-form resource))
        :name name :attribute (format nil "[[texture(~D)]]" binding)
        :origin resource))
      ;; Storage textures follow the sampled textures' sixteen indices.
      (:storage-texture
       (make-instance
        'msl-parameter
        :type (msl-type-name type (shader:shader-object-source-form resource))
        :name name
        :attribute (format nil "[[texture(~D)]]"
                           (+ binding *storage-texture-index-offset*))
        :origin resource))
      (:sampler
       (make-instance
        'msl-parameter
        :type "sampler" :name name
        :attribute (format nil "[[sampler(~D)]]" binding)
        :origin resource))
      (otherwise
       (error 'shader:shader-language-error
              :form (shader:shader-object-source-form resource)
              :reason :unsupported-msl-resource :details kind)))))

(defun register-msl-declaration-references
    (context specification input-parameter-name)
  (dolist (input (shader:shader-specification-inputs specification))
    (setf (gethash input (msl-context-references context))
          (if (shader:shader-interface-built-in input)
              (msl-identifier (shader:shader-object-name input))
              (format nil "~A.~A" input-parameter-name
                      (msl-identifier (shader:shader-object-name input))))))
  (dolist (array (shader:shader-specification-shared-arrays specification))
    (setf (gethash array (msl-context-references context))
          (msl-identifier (shader:shader-object-name array))))
  (dolist (resource (shader:shader-specification-resources specification))
    (let ((resource-name (msl-identifier (shader:shader-object-name resource))))
      (setf (gethash resource (msl-context-references context)) resource-name)
      (when (typep resource 'shader:shader-uniform-block)
        (dolist (member (shader:shader-uniform-block-members resource))
          (setf (gethash member (msl-context-references context))
                (format nil "~A.~A" resource-name
                        (msl-identifier (shader:shader-object-name member))))))))
  (let ((payload (shader:shader-specification-task-payload specification)))
    (when payload
      (dolist (field (shader:shader-task-payload-fields payload))
        (unless (shader:shader-task-payload-field-element-count field)
          (setf (gethash field (msl-context-references context))
                (format nil "payload.~A"
                        (msl-identifier (shader:shader-object-name field))))))))
  context)

(defgeneric write-msl-declaration (declaration stream))

(defmethod write-msl-declaration
    ((declaration msl-structure-declaration) stream)
  (format stream "struct ~A {~%" (msl-structure-name declaration))
  (dolist (field (msl-structure-fields declaration))
    (when (msl-field-origin field)
      (write-msl-semantic-comments
       (msl-field-origin field) stream "  " :unannotated-p t))
    (format stream "  ~A ~A~A~@[ ~A~];~%"
            (msl-field-type field)
            (msl-field-name field)
            (if (msl-field-array-length field)
                (format nil "[~D]" (msl-field-array-length field))
                "")
            (msl-field-attribute field)))
  (format stream "};~%"))

(defgeneric write-msl-statement (statement stream))

(defvar *msl-statement-indentation* 1)

(defun write-msl-indent (stream &optional (extra 0))
  (loop repeat (+ *msl-statement-indentation* extra)
        do (write-string "  " stream)))

(defun msl-position-adjusted-text (declaration value)
  (if (eq :position (shader:shader-interface-built-in declaration))
      ;; The shared camera graph intentionally retains Vulkan's
      ;; framebuffer-oriented clip Y. Metal owns the target conversion.
      (format nil "float4((~A).x, -(~A).y, (~A).z, (~A).w)"
              value value value value)
      value))

(defun msl-control-condition-text (condition)
  (if (and (plusp (length condition))
           (char= #\( (char condition 0))
           (char= #\) (char condition (1- (length condition)))))
      condition
      (format nil "(~A)" condition)))

(defmethod write-msl-statement ((statement msl-variable-statement) stream)
  (write-msl-indent stream)
  (write-msl-semantic-comments
   (msl-variable-statement-origin statement) stream ""
   :unannotated-p t)
  (write-msl-indent stream)
  (format stream "~A ~A = ~A;~%"
          (msl-variable-statement-type statement)
          (msl-variable-statement-name statement)
          (msl-occurrence-text (msl-variable-statement-value statement))))

(defmethod write-msl-statement ((statement msl-output-statement) stream)
  (let* ((origin (msl-output-statement-origin statement))
         (output (shader:shader-assignment-output origin))
         (value (msl-occurrence-text
                 (msl-output-statement-value statement)))
         (text (msl-position-adjusted-text output value)))
    (write-msl-indent stream)
    (format stream "result.~A = ~A;~%"
            (msl-output-statement-field statement) text)))

(defmethod write-msl-statement ((statement msl-if-statement) stream)
  (write-msl-indent stream)
  (format stream "if ~A {~%"
          (msl-control-condition-text
           (msl-occurrence-text (msl-if-statement-condition statement))))
  (let ((*msl-statement-indentation* (1+ *msl-statement-indentation*)))
    (dolist (child (msl-if-statement-statements statement))
      (write-msl-statement child stream)))
  (if (msl-if-statement-else-statements statement)
      (progn
        (write-msl-indent stream)
        (format stream "} else {~%")
        (let ((*msl-statement-indentation* (1+ *msl-statement-indentation*)))
          (dolist (child (msl-if-statement-else-statements statement))
            (write-msl-statement child stream)))
        (write-msl-indent stream)
        (format stream "}~%"))
      (progn
        (write-msl-indent stream)
        (format stream "}~%"))))

(defmethod write-msl-statement ((statement msl-while-statement) stream)
  (write-msl-indent stream)
  (let ((pending (msl-while-statement-condition-pending statement))
        (infinite (msl-while-statement-infinite-p statement))
        (cond-text (and (msl-while-statement-condition statement)
                        (msl-control-condition-text
                         (msl-occurrence-text
                          (msl-while-statement-condition statement))))))
    (cond
      ((or infinite pending)
       (format stream "while (true) {~%")
       (let ((*msl-statement-indentation* (1+ *msl-statement-indentation*)))
         (dolist (child pending)
           (write-msl-statement child stream))
         (unless infinite
           (write-msl-indent stream)
           (format stream "if (!~A) { break; }~%" cond-text))
         (dolist (child (msl-while-statement-statements statement))
           (write-msl-statement child stream))))
      (t
       (format stream "while ~A {~%" cond-text)
       (let ((*msl-statement-indentation* (1+ *msl-statement-indentation*)))
         (dolist (child (msl-while-statement-statements statement))
           (write-msl-statement child stream))))))
  (write-msl-indent stream)
  (format stream "}~%"))

(defmethod write-msl-statement ((statement msl-conditional-value-statement) stream)
  (write-msl-indent stream)
  (format stream "~A ~A;~%" (msl-conditional-value-type statement)
          (msl-conditional-value-name statement))
  (write-msl-indent stream)
  (format stream "if ~A {~%"
          (msl-control-condition-text
           (msl-occurrence-text (msl-conditional-value-condition statement))))
  (flet ((arm (bindings value)
           (let ((*msl-statement-indentation* (1+ *msl-statement-indentation*)))
             (dolist (child bindings) (write-msl-statement child stream))
             (write-msl-indent stream)
             (format stream "~A = ~A;~%" (msl-conditional-value-name statement)
                     (msl-occurrence-text value)))))
    (arm (msl-conditional-value-consequent-bindings statement)
         (msl-conditional-value-consequent statement))
    (write-msl-indent stream)
    (format stream "} else {~%")
    (arm (msl-conditional-value-alternative-bindings statement)
         (msl-conditional-value-alternative statement)))
  (write-msl-indent stream)
  (format stream "}~%"))

(defmethod write-msl-statement
    ((statement msl-mesh-output-counts-statement) stream)
  (write-msl-indent stream)
  (format stream "// publishes ~A vertices and ~A primitives~%"
          (msl-occurrence-text
           (msl-mesh-output-counts-vertex-count statement))
          (msl-occurrence-text
           (msl-mesh-output-counts-primitive-count statement)))
  (write-msl-indent stream)
  (format stream "if (~A == 0u)~%"
          (msl-mesh-output-counts-lane statement))
  (write-msl-indent stream 1)
  (format stream "mesh_out.set_primitive_count(~A);~%"
          (msl-occurrence-text
           (msl-mesh-output-counts-primitive-count statement))))

(defmethod write-msl-statement
    ((statement msl-mesh-vertex-statement) stream)
  (write-msl-indent stream)
  (format stream "mesh_out.set_vertex(~A, ~A{~{~A~^, ~}});~%"
          (msl-occurrence-text (msl-mesh-vertex-index statement))
          (msl-mesh-vertex-type statement)
          (loop for (declaration . occurrence)
                  in (msl-mesh-vertex-values statement)
                collect
                (msl-position-adjusted-text
                 declaration (msl-occurrence-text occurrence)))))

(defmethod write-msl-statement
    ((statement msl-mesh-primitive-statement) stream)
  (let* ((primitive-index
           (msl-occurrence-text (msl-mesh-primitive-index statement)))
         (indices (msl-occurrence-text (msl-mesh-primitive-indices statement)))
         (components
           (ecase (msl-mesh-primitive-topology statement)
             (:points '(nil))
             (:lines '("x" "y"))
             (:triangles '("x" "y" "z"))))
         (width (length components)))
    (loop for component in components
          for offset from 0
          do (write-msl-indent stream)
             (format stream "mesh_out.set_index((~A * ~Du) + ~Du, ~A~A);~%"
                     primitive-index width offset indices
                     (if component (format nil ".~A" component) "")))
    (when (msl-mesh-primitive-type statement)
      (write-msl-indent stream)
      (format stream "mesh_out.set_primitive(~A, ~A{~{~A~^, ~}});~%"
              primitive-index
              (msl-mesh-primitive-type statement)
              (mapcar (lambda (pair)
                        (msl-occurrence-text (cdr pair)))
                      (msl-mesh-primitive-values statement))))))

(defmethod write-msl-statement
    ((statement msl-task-payload-store-statement) stream)
  (write-msl-indent stream)
  (format stream "payload.~A~A = ~A;~%"
          (msl-task-payload-store-field statement)
          (if (msl-task-payload-store-index statement)
              (format nil "[~A]"
                      (msl-occurrence-text
                       (msl-task-payload-store-index statement)))
              "")
          (msl-occurrence-text (msl-task-payload-store-value statement))))

(defmethod write-msl-statement ((statement msl-buffer-store-statement) stream)
  (write-msl-indent stream)
  (if (msl-buffer-store-atomic-p statement)
      (format stream "atomic_store_explicit(&~A[~A], ~A, memory_order_relaxed);~%"
              (msl-buffer-store-buffer statement)
              (msl-occurrence-text (msl-buffer-store-index statement))
              (msl-occurrence-text (msl-buffer-store-value statement)))
      (format stream "~A[~A] = ~A;~%"
              (msl-buffer-store-buffer statement)
              (msl-occurrence-text (msl-buffer-store-index statement))
              (msl-occurrence-text (msl-buffer-store-value statement)))))

(defmethod write-msl-statement
    ((statement msl-emit-mesh-workgroups-statement) stream)
  (write-msl-indent stream)
  (format stream "if (~A == 0u)~%"
          (msl-emit-mesh-workgroups-lane statement))
  (write-msl-indent stream 1)
  (format stream "mesh_grid.set_threadgroups_per_grid(~A);~%"
          (msl-occurrence-text
           (msl-emit-mesh-workgroups-counts statement))))

(defmethod write-msl-statement
    ((statement msl-counted-fold-statement) stream)
  (write-msl-indent stream)
  (format stream "~A ~A = ~A;~%"
          (msl-counted-fold-statement-type statement)
          (msl-counted-fold-statement-state-name statement)
          (msl-occurrence-text
           (msl-counted-fold-statement-initial statement)))
  (let* ((index-type (msl-counted-fold-statement-index-type statement))
         (unsigned-p (string= index-type "uint")))
    (write-msl-indent stream)
    (format stream "for (~A ~A = ~A; ~A < ~A; ~A += ~A) {~%"
            index-type
            (msl-counted-fold-statement-index-name statement)
            (if unsigned-p "0u" "0.0f")
            (msl-counted-fold-statement-index-name statement)
            (msl-occurrence-text (msl-counted-fold-statement-count statement))
            (msl-counted-fold-statement-index-name statement)
            (if unsigned-p "1u" "1.0f")))
  (let ((until (msl-counted-fold-statement-until statement)))
    (when until
      (let ((*msl-statement-indentation* (1+ *msl-statement-indentation*)))
        (dolist (binding (msl-counted-fold-statement-until-bindings statement))
          (write-msl-statement binding stream)))
      (write-msl-indent stream 1)
      (format stream "if ~A break;~%"
              (msl-control-condition-text (msl-occurrence-text until)))))
  (let ((*msl-statement-indentation* (1+ *msl-statement-indentation*)))
    (dolist (binding (msl-counted-fold-statement-bindings statement))
      (write-msl-statement binding stream)))
  (write-msl-indent stream 1)
  (format stream "~A = ~A;~%"
          (msl-counted-fold-statement-state-name statement)
          (msl-occurrence-text
           (msl-counted-fold-statement-update statement)))
  (write-msl-indent stream)
  (format stream "}~%"))

(defun msl-stage-qualifier (stage)
  (ecase stage
    (:vertex "vertex")
    (:fragment "fragment")
    (:compute "kernel")
    (:task "[[object]]")
    (:mesh "[[mesh]]")))

(defun write-msl-entry-point (entry-point stream)
  (format stream "~A ~A ~A("
          (msl-stage-qualifier (msl-entry-point-stage entry-point))
          (msl-entry-point-return-type entry-point)
          (msl-entry-point-name entry-point))
  (loop for parameter in (msl-entry-point-parameters entry-point)
        for firstp = t then nil
        do (unless firstp
             (format stream ",~%"))
           (when (msl-parameter-origin parameter)
             (write-msl-semantic-comments
              (msl-parameter-origin parameter) stream "    "
              :sampled-p t))
           (unless firstp
             (write-string "    " stream))
           (format stream "~A ~A~@[ ~A~]"
                   (msl-parameter-type parameter)
                   (msl-parameter-name parameter)
                   (msl-parameter-attribute parameter)))
  (let ((void-p (string= "void" (msl-entry-point-return-type entry-point))))
    (format stream ") {~%")
    (unless void-p
      (format stream "  ~A result = {};~%"
              (msl-entry-point-return-type entry-point)))
    (let ((*msl-statement-indentation* 1))
      (dolist (statement (msl-entry-point-statements entry-point))
        (write-msl-statement statement stream)))
    (unless void-p
      (format stream "  return result;~%"))
    (format stream "}~%")))

(defmethod write-msl-declaration
    ((declaration msl-helper-function-declaration) stream)
  (format stream "static ~A ~A(~{~A~^, ~}) {~%"
          (msl-helper-return-type declaration)
          (msl-helper-name declaration)
          (mapcar (lambda (parameter)
                    (format nil "~A ~A"
                            (msl-parameter-type parameter)
                            (msl-parameter-name parameter)))
                  (msl-helper-parameters declaration)))
  (let ((*msl-statement-indentation* 1))
    (dolist (statement (msl-helper-statements declaration))
      (write-msl-statement statement stream)))
  (format stream "  return ~A;~%}~%"
          (msl-occurrence-text (msl-helper-result declaration))))

(defun render-msl-document (document)
  (with-output-to-string (stream)
    (format stream "#include <metal_stdlib>~%~%using namespace metal;~%")
    (when (eq (shader:shader-specification-math-mode
               (msl-document-specification document))
              :precise)
      (format stream "~%#pragma clang fp contract(off)~%"))
    (dolist (declaration (msl-document-declarations document))
      (terpri stream)
      (write-msl-declaration declaration stream))
    (terpri stream)
    (write-msl-entry-point (msl-document-entry-point document) stream)))

(defun msl-local-invocation-index-name (specification)
  (msl-identifier
   (shader:shader-object-name
    (find :local-invocation-index
          (shader:shader-specification-inputs specification)
          :key #'shader:shader-interface-built-in))))

(defgeneric lower-msl-statement (context statement)
  (:documentation "Lower one semantic shader statement to structured MSL."))

(defun lower-msl-expression-with-pending (context expression)
  (let ((value (lower-msl-expression context expression)))
    (values value (drain-msl-pending-statements context))))

(defmethod lower-msl-statement
    ((context msl-lowering-context) (statement shader:shader-output-assignment))
  (multiple-value-bind (value pending)
      (lower-msl-expression-with-pending
       context (shader:shader-assignment-value statement))
    (append
     pending
     (list
      (make-instance
       'msl-output-statement
       :field (msl-identifier
               (shader:shader-object-name
                (shader:shader-assignment-output statement)))
       :value value :origin statement)))))

(defmethod lower-msl-statement
    ((context msl-lowering-context)
     (statement shader:shader-conditional-statement))
  (multiple-value-bind (condition pending)
      (lower-msl-expression-with-pending
       context (shader:shader-conditional-statement-condition statement))
    (let ((outer (msl-context-function-call-results context))
          (then-stmts nil)
          (else-stmts nil))
      (unwind-protect
           (progn
             (setf (slot-value context 'function-call-results)
                   (alexandria:copy-hash-table outer)
                   then-stmts
                   (mapcan (lambda (child) (lower-msl-statement context child))
                           (shader:shader-conditional-statement-statements
                            statement)))
             (when (shader:shader-conditional-statement-else-statements
                    statement)
               (setf (slot-value context 'function-call-results)
                     (alexandria:copy-hash-table outer)
                     else-stmts
                     (mapcan (lambda (child) (lower-msl-statement context child))
                             (shader:shader-conditional-statement-else-statements
                              statement)))))
        (setf (slot-value context 'function-call-results) outer))
      (append
       pending
       (list
        (make-instance
         'msl-if-statement
         :condition condition
         :statements then-stmts
         :else-statements else-stmts
         :origin statement))))))

(defmethod lower-msl-statement
    ((context msl-lowering-context)
     (statement shader:shader-mesh-output-counts))
  (let ((vertex-count
          (lower-msl-expression
           context (shader:shader-mesh-output-vertex-count statement)))
        (primitive-count
          (lower-msl-expression
           context (shader:shader-mesh-output-primitive-count statement))))
    (append
     (drain-msl-pending-statements context)
     (list
      (make-instance
       'msl-mesh-output-counts-statement
       :lane (msl-local-invocation-index-name
              (msl-context-specification context))
       :vertex-count vertex-count :primitive-count primitive-count
       :origin statement)))))

(defun lower-msl-declaration-values (context values)
  (let ((pending nil)
        (lowered nil))
    (dolist (pair values)
      (let ((value (lower-msl-expression context (cdr pair))))
        (setf pending
              (nconc pending (drain-msl-pending-statements context)))
        (push (cons (car pair) value) lowered)))
    (values (nreverse lowered) pending)))

(defmethod lower-msl-statement
    ((context msl-lowering-context) (statement shader:shader-mesh-vertex-store))
  (let ((index
          (lower-msl-expression
           context (shader:shader-mesh-vertex-store-index statement))))
    (let ((pending (drain-msl-pending-statements context)))
      (multiple-value-bind (values value-pending)
          (lower-msl-declaration-values
           context (shader:shader-mesh-vertex-store-values statement))
        (append
         pending value-pending
         (list
          (make-instance
           'msl-mesh-vertex-statement
           :index index
           :vertex-type
           (msl-structure-name-for
            (shader:shader-object-name (msl-context-specification context))
            "Vertex")
           :values values :origin statement)))))))

(defmethod lower-msl-statement
    ((context msl-lowering-context)
     (statement shader:shader-mesh-primitive-store))
  (let ((index
          (lower-msl-expression
           context (shader:shader-mesh-primitive-store-index statement)))
        (indices
          (lower-msl-expression
           context (shader:shader-mesh-primitive-store-indices statement))))
    (let ((pending (drain-msl-pending-statements context)))
      (multiple-value-bind (values value-pending)
          (lower-msl-declaration-values
           context (shader:shader-mesh-primitive-store-values statement))
        (let* ((specification (msl-context-specification context))
               (mesh-output (shader:shader-specification-mesh-output specification)))
          (append
           pending value-pending
           (list
            (make-instance
             'msl-mesh-primitive-statement
             :index index :indices indices
             :topology (shader:shader-mesh-output-topology mesh-output)
             :primitive-type
             (and values
                  (msl-structure-name-for
                   (shader:shader-object-name specification) "Primitive"))
             :values values :origin statement))))))))

(defmethod lower-msl-statement
    ((context msl-lowering-context)
     (statement shader:shader-task-payload-store))
  (let ((index
          (and (shader:shader-task-payload-store-index statement)
               (lower-msl-expression
                context (shader:shader-task-payload-store-index statement))))
        (value
          (lower-msl-expression
           context (shader:shader-task-payload-store-value statement))))
    (append
     (drain-msl-pending-statements context)
     (list
      (make-instance
       'msl-task-payload-store-statement
       :field (msl-identifier
               (shader:shader-object-name
                (shader:shader-task-payload-store-field statement)))
       :index index :value value :origin statement)))))

(defmethod lower-msl-statement
    ((context msl-lowering-context) (statement shader:shader-buffer-store))
  (let* ((index (lower-msl-expression
                 context (shader:shader-buffer-store-index statement)))
         (value (lower-msl-expression
                 context (shader:shader-buffer-store-value statement))))
    (append
     (drain-msl-pending-statements context)
     (list
      (make-instance
       'msl-buffer-store-statement
       :buffer (msl-identifier
                (shader:shader-object-name
                 (shader:shader-buffer-store-buffer statement)))
       :atomic-p (member (shader:shader-buffer-store-buffer statement)
                         (msl-context-atomic-targets context))
       :index index :value value :origin statement)))))

(defmethod lower-msl-statement
    ((context msl-lowering-context)
     (statement shader:shader-emit-mesh-workgroups))
  (multiple-value-bind (workgroups pending)
      (lower-msl-expression-with-pending
       context (shader:shader-emit-mesh-workgroups-counts statement))
    (append
     pending
     (list
      (make-instance
       'msl-emit-mesh-workgroups-statement
       :lane (msl-local-invocation-index-name
              (msl-context-specification context))
       :workgroups workgroups :origin statement)))))

(defun lower-msl-binding-list (context bindings)
  (let ((statements nil))
    (dolist (binding bindings)
      (let* ((expression (shader:shader-binding-expression binding))
             ;; A LET* may rebind a name, which one scope cannot redeclare.
             (name (msl-local-name
                    context
                    (msl-identifier (shader:shader-object-name binding))
                    t))
             (value (lower-msl-expression context expression)))
        (setf statements
              (nconc statements (drain-msl-pending-statements context)))
        (setf (gethash binding (msl-context-references context)) name)
        (setf statements
              (nconc
               statements
               (list
                (make-instance
                 'msl-variable-statement
                 :type (msl-type-name
                        (shader:shader-expression-type expression)
                        (shader:shader-expression-source-form expression))
                 :name name :value value :origin binding))))))
    statements))

(defun lower-msl-bindings (context specification)
  (lower-msl-binding-list context (shader:shader-specification-bindings specification)))

(defun lower-msl-helper-function (context helper)
  "Lower one outlined SHADER-HELPER-FUNCTION in an isolated function scope."
  (let ((saved-references (msl-context-references context))
        (saved-call-results (msl-context-function-call-results context))
        (saved-pending (msl-context-pending-statements context))
        (saved-local-names (msl-context-local-names context))
        (saved-fold-counter (msl-context-fold-counter context))
        (saved-temp-counter (msl-context-temporary-counter context)))
    (unwind-protect
         (progn
           (setf (msl-context-references context) (make-hash-table :test #'eq)
                 (msl-context-function-call-results context) (make-hash-table :test #'eq)
                 (msl-context-pending-statements context) nil
                 (msl-context-local-names context) (make-hash-table :test #'equal)
                 (msl-context-fold-counter context) 0
                 (msl-context-temporary-counter context) 0)
           (let* ((parameters
                    (loop for parameter in (shader:shader-helper-function-parameters helper)
                          for name = (msl-local-name
                                      context
                                      (msl-identifier (shader:shader-object-name parameter))
                                      t)
                          do (setf (gethash parameter (msl-context-references context)) name)
                          collect (make-instance
                                   'msl-parameter
                                   :type (msl-type-name
                                          (shader:shader-declaration-type parameter)
                                          (shader:shader-object-source-form parameter))
                                   :name name :attribute nil :origin parameter)))
                  (binding-statements
                    (lower-msl-binding-list
                     context (shader:shader-helper-function-bindings helper)))
                  (result
                    (lower-msl-expression
                     context (shader:shader-helper-function-result helper)))
                  (result-pending (drain-msl-pending-statements context)))
             (make-instance
              'msl-helper-function-declaration
              :return-type (msl-type-name
                            (shader:shader-helper-function-return-type helper)
                            (shader:shader-object-source-form helper))
              :name (msl-helper-name-for context helper)
              :parameters parameters
              :statements (nconc binding-statements result-pending)
              :result result :origin helper)))
      (setf (msl-context-references context) saved-references
            (msl-context-function-call-results context) saved-call-results
            (msl-context-pending-statements context) saved-pending
            (msl-context-local-names context) saved-local-names
            (msl-context-fold-counter context) saved-fold-counter
            (msl-context-temporary-counter context) saved-temp-counter))))

(defun lower-msl-helper-functions (context specification)
  (mapcar (lambda (helper) (lower-msl-helper-function context helper))
          (shader:shader-specification-helper-functions specification)))

(defun lower-msl-statements (context specification)
  (mapcan (lambda (statement) (lower-msl-statement context statement))
          (shader:shader-specification-statements specification)))

(defun msl-uniform-structures (specification)
  (loop for resource in (shader:shader-specification-resources specification)
        when (typep resource 'shader:shader-uniform-block)
          collect (msl-uniform-structure resource)))

(defun finish-msl-document
    (target specification context declarations entry-point)
  (let ((helpers (lower-msl-helper-functions context specification)))
    (setf declarations
          (append
           (check-msl-structure-names
            (append (msl-struct-structures specification) declarations))
           helpers)))
  (maphash (lambda (expression occurrences)
             (setf (gethash expression
                            (msl-context-expression-occurrences context))
                   (nreverse occurrences)))
           (msl-context-expression-occurrences context))
  (let ((document
          (make-instance
           'msl-document
           :target target :specification specification
           :declarations declarations :entry-point entry-point :source ""
           :expression-occurrences
           (msl-context-expression-occurrences context)
           :occurrence-expression
           (msl-context-occurrence-expression context))))
    (setf (msl-document-source document) (render-msl-document document))
    document))

(defmethod lower-msl-statement
    ((context msl-lowering-context) (statement shader:shader-clip-guard))
  (declare (ignore context statement))
  nil)

(defun msl-clip-distances (structure outputs)
  ;; Keep the original varying available for shading. Read its final
  ;; value after all vertex assignments, including conditional ones.
  (let ((planes (remove-if-not #'shader:shader-interface-clip-min outputs)))
    (when planes
      (let* ((fields (msl-structure-fields structure))
             (name (loop for i from 0
                         for candidate = (format nil "luv_clip_~D" i)
                         unless (find candidate fields :key #'msl-field-name
                                                      :test #'string=)
                           return candidate)))
        ;; Metal puts the attribute before the array bound.
        (nconc fields
               (list (make-instance
                      'msl-field :type "float" :name name :origin nil
                      :attribute (format nil "[[clip_distance]][~D]"
                                         (length planes)))))
        (loop for plane in planes
              for index from 0
              collect (msl-line
                       plane "result.~A[~D] = result.~A - ~A;"
                       name index (msl-identifier (shader:shader-object-name plane))
                       (msl-float-literal
                        (shader:shader-interface-clip-min plane))))))))

(defun lower-traditional-msl-specification
    (target specification context)
  (let* ((stage (shader:shader-specification-stage specification))
         (base-name (shader:shader-object-name specification))
         (ordinary-inputs
           (remove-if #'shader:shader-interface-built-in
                      (shader:shader-specification-inputs specification)))
         (built-in-inputs
           (remove-if-not #'shader:shader-interface-built-in
                          (shader:shader-specification-inputs specification)))
         (input-structure
           (when ordinary-inputs
             (msl-interface-structure base-name "Input" stage ordinary-inputs)))
         (output-structure
           (msl-interface-structure
            base-name "Output" stage
            (shader:shader-specification-outputs specification)))
         (input-parameter-name "stage_in"))
    (unless (member stage '(:vertex :fragment))
      (error 'shader:shader-language-error
             :form (shader:shader-object-source-form specification)
             :reason :unsupported-msl-stage :details stage))
    (register-msl-declaration-references
     context specification input-parameter-name)
    (let ((entry-point
            (make-instance
             'msl-entry-point
             :stage stage :return-type (msl-structure-name output-structure)
             :name (msl-entry-point-name-for target specification)
             :parameters
             (append
              (when input-structure
                (list
                 (make-instance
                  'msl-parameter :type (msl-structure-name input-structure)
                  :name input-parameter-name :attribute "[[stage_in]]")))
              (mapcar (lambda (input)
                        (msl-built-in-input-parameter stage input))
                      built-in-inputs)
              (msl-resource-parameters context specification))
             :statements
             (nconc (lower-msl-bindings context specification)
                    (lower-msl-statements context specification)
                    (msl-clip-distances
                     output-structure
                     (shader:shader-specification-outputs specification))))))
      (finish-msl-document
       target specification context
       (append (remove nil (list input-structure output-structure))
               (msl-uniform-structures specification))
       entry-point))))

(defun msl-workgroup-parameters (stage specification)
  (mapcar (lambda (input) (msl-built-in-input-parameter stage input))
          (shader:shader-specification-inputs specification)))

(defun msl-payload-parameter (stage payload)
  (when payload
    (make-instance
     'msl-parameter
     :type (format nil "object_data ~A~A&"
                   (if (eq stage :mesh) "const " "")
                   (msl-structure-name-for (shader:shader-object-name payload)))
     :name "payload" :attribute "[[payload]]")))

(defun lower-task-msl-specification (target specification context)
  (let* ((payload (shader:shader-specification-task-payload specification))
         (payload-structure (and payload (msl-task-payload-structure payload))))
    (register-msl-declaration-references context specification "stage_in")
    (finish-msl-document
     target specification context
     (append (remove nil (list payload-structure))
             (msl-uniform-structures specification))
     (make-instance
      'msl-entry-point
      :stage :task :return-type "void"
      :name (msl-entry-point-name-for target specification)
      :parameters
      (append
       (remove nil
               (list (msl-payload-parameter :task payload)
                     (make-instance
                      'msl-parameter
                      :type "metal::mesh_grid_properties"
                      :name "mesh_grid" :attribute nil)))
       (msl-workgroup-parameters :task specification)
       (msl-resource-parameters context specification))
      :statements
      (nconc (lower-msl-bindings context specification)
             (lower-msl-statements context specification))))))

(defun lower-compute-msl-specification (target specification context)
  "A kernel: its workgroup built-ins and resources as parameters.  Metal
takes the threadgroup size from the dispatch; the reflection carries it."
  (register-msl-declaration-references context specification "stage_in")
  (finish-msl-document
   target specification context
   (msl-uniform-structures specification)
   (make-instance
    'msl-entry-point
    :stage :compute :return-type "void"
    :name (msl-entry-point-name-for target specification)
    :parameters
    (append (msl-workgroup-parameters :compute specification)
            (msl-resource-parameters context specification))
    :statements
    (nconc (msl-threadgroup-declarations context specification)
           (lower-msl-bindings context specification)
           (lower-msl-statements context specification)))))

(defun msl-mesh-topology-name (topology)
  (ecase topology
    (:points "point")
    (:lines "line")
    (:triangles "triangle")))

(defun lower-mesh-msl-specification (target specification context)
  (let* ((base-name (shader:shader-object-name specification))
         (mesh-output (shader:shader-specification-mesh-output specification))
         (vertex-structure
           (msl-interface-structure
            base-name "Vertex" :mesh
            (shader:shader-mesh-output-vertex-outputs mesh-output)))
         (primitive-outputs
           (shader:shader-mesh-output-primitive-outputs mesh-output))
         (primitive-structure
           (and primitive-outputs
                (msl-interface-structure
                 base-name "Primitive" :mesh primitive-outputs)))
         (payload (shader:shader-specification-task-payload specification))
         (payload-structure (and payload (msl-task-payload-structure payload)))
         (mesh-type
           (format nil "metal::mesh<~A, ~A, ~D, ~D, metal::topology::~A>"
                   (msl-structure-name vertex-structure)
                   (if primitive-structure
                       (msl-structure-name primitive-structure)
                       "void")
                   (shader:shader-mesh-output-max-vertices mesh-output)
                   (shader:shader-mesh-output-max-primitives mesh-output)
                   (msl-mesh-topology-name
                    (shader:shader-mesh-output-topology mesh-output)))))
    (register-msl-declaration-references context specification "stage_in")
    (finish-msl-document
     target specification context
     (append (remove nil
                     (list vertex-structure primitive-structure
                           payload-structure))
             (msl-uniform-structures specification))
     (make-instance
      'msl-entry-point
      :stage :mesh :return-type "void"
      :name (msl-entry-point-name-for target specification)
      :parameters
      (append
       (list (make-instance 'msl-parameter
                            :type mesh-type :name "mesh_out" :attribute nil))
       (remove nil (list (msl-payload-parameter :mesh payload)))
       (msl-workgroup-parameters :mesh specification)
       (msl-resource-parameters context specification))
      :statements
      (nconc (lower-msl-bindings context specification)
             (lower-msl-statements context specification))))))

(defun msl-entry-point-name-for (target specification)
  (or (msl-target-entry-point-name target)
      (msl-identifier (shader:shader-object-name specification))))

(defun check-msl-binding-collisions (specification)
  "Metal shares one buffer index space among uniform blocks and storage
buffers; textures and samplers have their own.  Reject a shared index."
  (let ((collision
          (first (shader:shader-family-binding-collisions specification))))
    (when collision
      (destructuring-bind (first second) collision
        (error 'shader:shader-language-error
               :form (shader:shader-object-source-form second)
               :reason :msl-binding-collision
               :details (list (shader:shader-resource-family second)
                              (shader:shader-resource-binding second)
                              (shader:shader-object-name first)
                              (shader:shader-object-name second)))))))

(defmethod shader:lower-shader-specification
    ((target msl-target) (specification shader:shader-specification))
  "Lower the shared shader graph directly to a structured MSL document."
  (check-msl-binding-collisions specification)
  (let ((context
          (make-instance 'msl-lowering-context
                         :target target :specification specification
                         :atomic-targets
                         (shader:shader-specification-atomic-targets
                          specification))))
    (register-msl-helper-names context target specification)
    (case (shader:shader-specification-stage specification)
      ((:vertex :fragment)
       (lower-traditional-msl-specification target specification context))
      (:task (lower-task-msl-specification target specification context))
      (:mesh (lower-mesh-msl-specification target specification context))
      (:compute
       (lower-compute-msl-specification target specification context))
      (otherwise
       (error 'shader:shader-language-error
              :form (shader:shader-object-source-form specification)
              :reason :unsupported-msl-stage
              :details (shader:shader-specification-stage specification))))))

(defun compile-msl
    (specification &key (target *metal-4-target*) entry-point-name)
  "Lower SPECIFICATION to an MSL document, naming its entry ENTRY-POINT-NAME
when given and after the specification otherwise."
  (shader:lower-shader-specification
   (if entry-point-name
       (make-instance 'msl-target
                      :language-version (msl-target-language-version target)
                      :entry-point-name entry-point-name)
       target)
   specification))

(defun write-msl (document pathname)
  "Write DOCUMENT's deterministic source to PATHNAME and return PATHNAME."
  (check-type document msl-document)
  (with-open-file (stream pathname
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (write-string (msl-document-source document) stream))
  pathname)
