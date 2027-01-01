(in-package #:luft.terrain)

;;; Cells retain only authored placement identity and the optical facts needed
;;; by voxel lighting.  The material classes and their compilation are terrain;
;;; which materials exist is a game's palette (luft/world/palette.lisp).
;;; Terrain appearance is owned by the fixed star shader; there is
;;; deliberately no per-face material vocabulary.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter +material-reliefs+
    '(:none :grass :stone :grain :wood :leaves :planks :snow :gloss :cloth
      :straw :cactus :metal :faceted)
    "The relief fields the star shader knows, in the order of their codes.")
  (defparameter +material-patterns+
    '(:none :bond :grid :shingle :checker :shelf :window :timbered :panel
      :screen :reel :figured :bound :basin :vein :fleck)
    "The laid patterns the star shader knows, in the order of their codes.
From :SHELF on they are face-aware: a side face is laid differently from a
top or bottom one.")
  (defparameter +material-bodies+
    '(:none :barrel :crate :reel :screen :fountain :lava-spring :disco-lamp :disco-ball)
    "The drawn fixture bodies the renderer knows, in the order of their codes."))

(defclass material-kind ()
  ((name :initarg :name :reader material-kind-name)
   (base-tone :initarg :base-tone :reader material-kind-base-tone
              :quantity (:quantity quantities::surface-tone :unit :one :tensor-order 1))
   (top-tone :initarg :top-tone :initform nil :reader material-kind-top-tone
             :quantity (:quantity quantities::surface-tone :unit :one :tensor-order 1))
   (side-tone :initarg :side-tone :initform nil :reader material-kind-side-tone
              :quantity (:quantity quantities::surface-tone :unit :one :tensor-order 1))
   (bottom-tone :initarg :bottom-tone :initform nil
                :quantity (:quantity quantities::surface-tone :unit :one :tensor-order 1)
                :reader material-kind-bottom-tone)
   (light-opacity :initarg :light-opacity :initform 15
                  :quantity (:quantity luft::block-propagation-level :unit :one)
                  :reader material-kind-light-opacity)
   (light-emission :initarg :light-emission :initform '(0 0 0)
                   :quantity (:quantity luft::block-propagation-level :unit :one :tensor-order 1)
                   :reader material-kind-light-emission)
   (surface-emission :initarg :surface-emission :initform 0.0
                     :quantity (:quantity quantities::surface-emission :unit :one)
                     :reader material-kind-surface-emission)
   (coverage :initarg :coverage :initform 1.0
             :quantity (:quantity quantities::surface-coverage :unit :one)
             :reader material-kind-coverage
             :documentation
             "How much of what lies behind the surface it hides, 0..1.
A third optical fact beside light opacity and emission.  Below one the kind
is translucent: its cells are meshed apart from the opaque world, drawn
blended after it, and cast no sun shadow (#LNRIRA).")
   (attachment-form :initarg :attachment-form :initform nil
                    :type (member nil :torch :lantern)
                    :reader material-kind-attachment-form
                    :documentation
                    "NIL for a cube.  Otherwise the drawn body an attachment
made of this kind takes; a streamed world realizes a cell of such a kind as
an attachment on the face of a solid neighbour rather than a cube.")
   (relief :initarg :relief :initform :none :type #.`(member ,@+material-reliefs+)
           :reader material-kind-relief
           :documentation "The world-space height field the surface is cut from.")
   (relief-strength :initarg :relief-strength :initform 0.5
                    :quantity (:quantity quantities::surface-relief :unit :one)
                    :reader material-kind-relief-strength)
   (roughness :initarg :roughness :initform 0.85
              :quantity (:quantity quantities::surface-roughness :unit :one)
              :reader material-kind-roughness)
   (edge-wear :initarg :edge-wear :initform 0.5
              :quantity (:quantity quantities::surface-wear :unit :one)
              :reader material-kind-edge-wear
              :documentation "How much convex edges lighten and hollows darken.")
   (pattern :initarg :pattern :initform nil :reader material-kind-pattern
            :documentation
            "NIL, or a laid pattern (SHAPE &key COURSES ASPECT MORTAR-WIDTH
MORTAR-TONE VARIANCE ACCENT-TONE): bricks, tiles, or shingles cut into the
surface in world space.  SHAPE is one of +MATERIAL-PATTERNS+ but :NONE.
COURSES rows fill a cell; each element is ASPECT rows long; MORTAR-WIDTH is
the joint's share of a row, MORTAR-TONE its colour, and VARIANCE how far each
element's tone strays.  The kind's tones are the elements' own, not mortar
and all.

The face-aware shapes read the same keys as parts of a block's face:
:SHELF stands books ASPECT to a row's height on COURSES shelves of
MORTAR-TONE boards, bound in hues turned from ACCENT-TONE, over plain boards
on top; :WINDOW glazes COURSES by COURSES panes of ACCENT-TONE behind a
grooved MORTAR-TONE frame, glowing by the kind's surface emission;
:TIMBERED braces ACCENT-TONE infill with MORTAR-TONE posts; :PANEL raises a
field inside a MORTAR-TONE stile-and-rail frame.  Their MORTAR-WIDTH is the
frame's share of a cell.  :SCREEN insets ACCENT-TONE phosphor marks;
:REEL cuts a hub and spokes; :FIGURED weaves an ACCENT-TONE diamond;
:BOUND ties straw with MORTAR-TONE bands; :BASIN sets ACCENT-TONE liquid
inside a MORTAR-TONE rim. These motifs repeat per cell, not per course.
:VEIN and :FLECK put ACCENT-TONE veins and mineral inclusions in the
continuous world volume, rather than a repeating face tile.")
   (body :initarg :body :initform :none :type #.`(member ,@+material-bodies+)
         :reader material-kind-body
         :documentation
         "A drawn fixture which stands in the cell instead of its star surface.
The cell stays solid for walking and light; only its drawing changes.")
   (bevel-tier :initarg :bevel-tier :initform nil :type (member nil 0 1 2 3)
               :reader material-kind-bevel-tier
               :documentation
               "Optional per-material bevel tier 0..3 (#K5MKUT): 0 sharp masonry,
1 crafted stone/wood, 2 organic earth/terrain, 3 faceted foliage/crystal.
NIL uses the uniform global bevel width."))
  ;; Names, relief/pattern/body codes, and attachment forms are categorical.
  (:metaclass quantity-class)
  (:documentation
   "An authored cell substance: its tones, the relief and edge response the
star shader cuts it with (#HYBFRT), and the facts needed by voxel light."))

(defclass material-placement ()
  ((name :initarg :name :reader material-placement-name)
   (kind :initarg :kind :reader material-placement-kind))
  (:documentation
   "A named authored-editing choice referring to one cell material."))

(defun ensure-semantic-instance (current class &rest initargs)
  "Reinitialize CURRENT when it still has CLASS, preserving live identity."
  (if (and current (eq (class-of current) (find-class class)))
      (progn (apply #'reinitialize-instance current initargs) current)
      (apply #'make-instance class initargs)))

(defun material-kind-oriented-tones (kind)
  "Return KIND's top, side, and underside terrain tones."
  (let ((base (material-kind-base-tone kind)))
    (values (or (material-kind-top-tone kind) base)
            (or (material-kind-side-tone kind) base)
            (or (material-kind-bottom-tone kind) base))))

(defun pack-terrain-tone (tone)
  "Pack one scene-linear RGB tone into an inspectable RGB8 descriptor word."
  (destructuring-bind (red green blue) tone
    (flet ((lane (value)
             (round (* 255 (max 0.0 (min 1.0 value))))))
      (logior (dpb (lane red) #.(terrain-descriptor-byte :red) 0)
              (dpb (lane green) #.(terrain-descriptor-byte :green) 0)
              (dpb (lane blue) #.(terrain-descriptor-byte :blue) 0)))))

(defun pack-terrain-surface (kind)
  "Pack KIND's relief, its strength, roughness, and edge wear.

Bits 0-3 are the relief code, 4-7 its strength, 8-15 roughness, and 16-23
edge wear; the star shader unpacks the same layout."
  (flet ((unit (value bits)
           (round (* (1- (ash 1 bits)) (max 0.0 (min 1.0 value))))))
    (logior (position (material-kind-relief kind) +material-reliefs+)
            (dpb (unit (material-kind-relief-strength kind) 4)
                 #.(terrain-descriptor-byte :strength) 0)
            (dpb (unit (material-kind-roughness kind) 8)
                 #.(terrain-descriptor-byte :roughness) 0)
            (dpb (unit (material-kind-edge-wear kind) 8)
                 #.(terrain-descriptor-byte :wear) 0))))

(defun pack-terrain-pattern (kind)
  "Pack KIND's laid pattern into a word, and return its mortar tone word and
its accent word too.

Bits 0-3 are the pattern code, 4-7 the rows per cell, 8-11 the element length
in half rows, 12-19 the mortar width, and 20-27 the variance.  The accent
word is the accent tone's RGB8 in bits 0-23 and, in bits 24-31, the kind's
surface emission over 4, which face-aware shapes glow by."
  (if (null (material-kind-pattern kind))
      ;; Unpatterned luminous surfaces still emit their own albedo.
      (values 0 0 (ash (round (* 255 (min 1.0 (/ (material-kind-surface-emission kind) 4)))) 24))
      (destructuring-bind (shape &key (courses 4) (aspect 2) (mortar-width 0.12)
                                   (mortar-tone '(0.4 0.4 0.4)) (variance 0.15)
                                   (accent-tone '(0.0 0.0 0.0)))
          (material-kind-pattern kind)
        (flet ((field (value limit) (max 1 (min limit (round value))))
               (unit (value) (round (* 255 (max 0.0 (min 1.0 value))))))
          (values (logior (or (position shape +material-patterns+ :start 1)
                              (error "~S is not a laid pattern." shape))
                          (dpb (field courses 15) #.(terrain-descriptor-byte :courses) 0)
                          (dpb (field (* 2 aspect) 15) #.(terrain-descriptor-byte :aspect) 0)
                          (dpb (unit mortar-width) #.(terrain-descriptor-byte :mortar-width) 0)
                          (dpb (unit variance) #.(terrain-descriptor-byte :variance) 0))
                  (pack-terrain-tone mortar-tone)
                  (logior (pack-terrain-tone accent-tone)
                          (dpb (unit (/ (material-kind-surface-emission kind) 4))
                               #.(terrain-descriptor-byte :emission) 0)))))))

(defun compile-terrain-material-descriptors (placement-vocabulary)
  "Compile AIR plus the scene's u8 placements to two descriptor rows each:
top, side, and bottom RGB8 tones and the packed surface
(PACK-TERRAIN-SURFACE), then the packed pattern, its mortar tone, and its
accent (PACK-TERRAIN-PATTERN)."
  (let* ((placements
           (domains:identity-vocabulary-members placement-vocabulary))
         (words
           (make-array (* 8 (1+ (length placements)))
                       :element-type '(unsigned-byte 32)
                       :initial-element 0)))
    (loop for placement across placements
          for code from 1
          for kind = (material-placement-kind placement)
          do (multiple-value-bind (top side bottom)
                 (material-kind-oriented-tones kind)
               (let ((row (* code 8)))
                 (setf (aref words row) (pack-terrain-tone top)
                       (aref words (+ row 1)) (pack-terrain-tone side)
                       (aref words (+ row 2)) (pack-terrain-tone bottom)
                       (aref words (+ row 3)) (pack-terrain-surface kind))
                 (multiple-value-bind (pattern mortar accent)
                     (pack-terrain-pattern kind)
                   (setf (aref words (+ row 4)) pattern
                         (aref words (+ row 5)) mortar
                         (aref words (+ row 6)) accent
                         (aref words (+ row 7)) (pack-terrain-transmission kind))))))
    words))

(defun material-kind-translucent-p (kind)
  "Whether KIND shows what lies behind it (#LNRIRA)."
  (< (material-kind-coverage kind) 1.0))

(defun pack-terrain-transmission (kind)
  "KIND's transmission, one minus its coverage, as the unorm8 low byte of
the eighth descriptor word, plus its optional 3-bit bevel tier (1+tier) in bits 8..10."
  (logior
   (dpb (round (* 255 (- 1.0 (max 0.0 (min 1.0 (material-kind-coverage kind))))))
        #.(terrain-descriptor-byte :transmission) 0)
   (let ((tier (material-kind-bevel-tier kind)))
     (if tier
         (dpb (1+ tier) #.(terrain-descriptor-byte :bevel-tier) 0)
         0))))

(defun terrain-descriptor-translucent-codes (descriptors)
  "A bit vector by material code of the codes DESCRIPTORS draws translucent,
or NIL when it draws none."
  (let* ((count (floor (length descriptors) 8))
         (codes (make-array count :element-type 'bit :initial-element 0)))
    (dotimes (code count)
      (unless (zerop (ldb #.(terrain-descriptor-byte :transmission)
                          (aref descriptors (+ (* 8 code) 7))))
        (setf (aref codes code) 1)))
    (and (find 1 codes) codes)))

(defun material-translucency-table (placement-vocabulary)
  "A vector by placement offset of whether each placement is translucent, or
NIL when none is."
  (let* ((placements
           (domains:identity-vocabulary-members placement-vocabulary))
         (table (map 'simple-vector
                     (lambda (placement)
                       (material-kind-translucent-p
                        (material-placement-kind placement)))
                     placements)))
    (and (find t table) table)))

(defun material-chunk-translucent-cells (table material-chunk)
  "The (CELL) of every translucent cell in MATERIAL-CHUNK."
  (let ((cells nil))
    (when (and table material-chunk)
      (etypecase material-chunk
        (chunk-materials
         (let ((key (chunk-materials-key material-chunk))
               (limit (length table)))
           (map-chunk-material-runs
            (lambda (col z0 z1 offset)
              (when (and (< offset limit) (aref table offset))
                (loop for z from z0 below z1 do
                  (push (list (material-column-site key col z)) cells))))
            material-chunk)))
        (hash-table
         (maphash (lambda (cell offset)
                    (when (and (< offset (length table)) (aref table offset))
                      (push (list cell) cells)))
                  material-chunk))))
    cells))

;;; Compact immutable Z-run-length-encoded per-chunk material storage.
;;;
;;; Columns are indexed by COL = LX + 64 * LY, which matches ascending
;;; canonical site order (Z in bits 4..11, LX in bits 12..17, LY in bits
;;; 18..23).  Within each column, solid runs are non-overlapping, sorted by
;;; ascending Z0, and maximally coalesced.

(defconstant +material-chunk-column-count+
  (* luft:+chunk-size+ luft:+chunk-size+))
(defconstant +material-air-sentinel+ #xffff)

(declaim (inline pack-material-run material-run-z0 material-run-z1
                 material-run-offset material-column-index
                 material-column-site))

(defun pack-material-run (z0 z1 offset)
  (declare (type (unsigned-byte 8) z0 z1)
           (type (unsigned-byte 16) offset)
           (optimize (speed 3) (safety 1)))
  (the (unsigned-byte 32)
       (logior z0 (ash z1 8) (ash offset 16))))

(defun material-run-z0 (run)
  (declare (type (unsigned-byte 32) run) (optimize (speed 3) (safety 1)))
  (logand run #xff))

(defun material-run-z1 (run)
  (declare (type (unsigned-byte 32) run) (optimize (speed 3) (safety 1)))
  (logand (ash run -8) #xff))

(defun material-run-offset (run)
  (declare (type (unsigned-byte 32) run) (optimize (speed 3) (safety 1)))
  (ash run -16))

(defun material-column-index (lx ly)
  (declare (type (integer 0 63) lx ly) (optimize (speed 3) (safety 1)))
  (logior lx (ash ly 6)))

(defun material-column-site (key col z)
  (declare (type luft:chunk-key key)
           (type (integer 0 4095) col)
           (type (integer 0 254) z)
           (optimize (speed 3) (safety 1)))
  (logior luft:+cell-extent+
          (ash z luft:+z-shift+)
          (ash col luft:+x-local-shift+)
          (ash key luft:+chunk-morton-shift+)))

(defstruct (chunk-materials
             (:constructor %make-chunk-materials (key cell-count column-starts runs))
             (:copier nil))
  "Immutable Z-RLE material offsets for one 64x64x255 chunk."
  (key 0 :type luft:chunk-key :read-only t)
  (cell-count 0 :type fixnum :read-only t)
  (column-starts #.(make-array 4097 :element-type '(unsigned-byte 32) :initial-element 0)
                 :type (simple-array (unsigned-byte 32) (4097))
                 :read-only t)
  (runs #.(make-array 0 :element-type '(unsigned-byte 32))
        :type (simple-array (unsigned-byte 32) (*))
        :read-only t))

(defmethod print-object ((chunk chunk-materials) stream)
  (print-unreadable-object (chunk stream :type t)
    (format stream "chunk ~D (~D ~D) ~D cells ~D runs"
            (chunk-materials-key chunk)
            (luft:chunk-key-x (chunk-materials-key chunk))
            (luft:chunk-key-y (chunk-materials-key chunk))
            (chunk-materials-cell-count chunk)
            (length (chunk-materials-runs chunk)))))

(defun make-empty-chunk-materials (key)
  "An immutable empty CHUNK-MATERIALS for KEY."
  (%make-chunk-materials
   key 0
   (make-array (1+ +material-chunk-column-count+)
               :element-type '(unsigned-byte 32) :initial-element 0)
   (make-array 0 :element-type '(unsigned-byte 32))))

(defun chunk-materials-byte-size (chunk)
  "Byte payload of CHUNK's column index and packed run arrays."
  (+ (* 4 (length (chunk-materials-column-starts chunk)))
     (* 4 (length (chunk-materials-runs chunk)))))

(defun copy-chunk-materials (chunk)
  "A fresh CHUNK-MATERIALS with identical content and distinct EQ identity."
  (let* ((old-starts (chunk-materials-column-starts chunk))
         (old-runs (chunk-materials-runs chunk))
         (starts (make-array (length old-starts) :element-type '(unsigned-byte 32)))
         (runs (make-array (length old-runs) :element-type '(unsigned-byte 32))))
    (replace starts old-starts)
    (replace runs old-runs)
    (%make-chunk-materials (chunk-materials-key chunk)
                           (chunk-materials-cell-count chunk)
                           starts runs)))

(declaim (inline chunk-materials-at-local))
(defun chunk-materials-at-local (chunk lx ly z)
  "Look up local coordinates (LX, LY, Z) inside CHUNK."
  (declare (type chunk-materials chunk)
           (type (integer 0 63) lx ly)
           (type fixnum z)
           (optimize (speed 3) (safety 1)))
  (let* ((col (material-column-index lx ly))
         (starts (chunk-materials-column-starts chunk))
         (runs (chunk-materials-runs chunk))
         (start (aref starts col))
         (end (aref starts (1+ col))))
    (declare (type (unsigned-byte 32) start end))
    (loop for i of-type (unsigned-byte 32) from start below end
          for run of-type (unsigned-byte 32) = (aref runs i)
          for z0 of-type fixnum = (material-run-z0 run)
          for z1 of-type fixnum = (material-run-z1 run)
          do (cond ((< z z0) (return (values nil nil)))
                   ((< z z1) (return (values (material-run-offset run) t))))
          finally (return (values nil nil)))))

(defun chunk-materials-at (chunk cell)
  "Look up canonical site CELL in CHUNK."
  (declare (type chunk-materials chunk)
           (type luft:site cell)
           (optimize (speed 3) (safety 1)))
  (if (= (luft:site-chunk-key cell) (chunk-materials-key chunk))
      (chunk-materials-at-local
       chunk
       (ldb (byte luft:+chunk-bits+ luft:+x-local-shift+) cell)
       (ldb (byte luft:+chunk-bits+ luft:+y-local-shift+) cell)
       (ldb (byte luft:+vertical-coordinate-bits+ luft:+z-shift+) cell))
      (values nil nil)))

(defun map-chunk-material-runs (function chunk)
  "Call FUNCTION with (COL Z0 Z1 OFFSET) for each solid run in ascending site order."
  (declare (type function function)
           (type chunk-materials chunk)
           (optimize (speed 3) (safety 1)))
  (let ((starts (chunk-materials-column-starts chunk))
        (runs (chunk-materials-runs chunk)))
    (dotimes (col +material-chunk-column-count+)
      (let ((start (aref starts col))
            (end (aref starts (1+ col))))
        (declare (type (unsigned-byte 32) start end))
        (loop for i of-type (unsigned-byte 32) from start below end
              for run of-type (unsigned-byte 32) = (aref runs i)
              do (funcall function col
                          (material-run-z0 run)
                          (material-run-z1 run)
                          (material-run-offset run))))))
  nil)

(defun map-chunk-materials (function chunk)
  "Call FUNCTION with (CELL OFFSET) for every solid cell in ascending site order."
  (declare (type function function)
           (type chunk-materials chunk)
           (optimize (speed 3) (safety 1)))
  (let ((key (chunk-materials-key chunk)))
    (map-chunk-material-runs
     (lambda (col z0 z1 offset)
       (declare (type (integer 0 4095) col)
                (type (unsigned-byte 8) z0 z1)
                (type (unsigned-byte 16) offset))
       (loop for z fixnum from z0 below z1 do
         (funcall function (material-column-site key col z) offset)))
     chunk)))

(defun chunk-materials= (left right)
  "Whether LEFT and RIGHT store identical material cells."
  (and (= (chunk-materials-key left) (chunk-materials-key right))
       (= (chunk-materials-cell-count left) (chunk-materials-cell-count right))
       (= (length (chunk-materials-runs left)) (length (chunk-materials-runs right)))
       (equalp (chunk-materials-column-starts left)
               (chunk-materials-column-starts right))
       (equalp (chunk-materials-runs left)
               (chunk-materials-runs right))))

(defun chunk-materials-with-cell (chunk cell offset)
  "Return a new CHUNK-MATERIALS with CELL set to OFFSET, or removed for NIL."
  (declare (type chunk-materials chunk)
           (type luft:site cell)
           (optimize (speed 3) (safety 1)))
  (when offset
    (check-type offset (integer 0 #xfffe)))
  (let* ((col (ldb (byte (* 2 luft:+chunk-bits+) luft:+x-local-shift+) cell))
         (z (ldb (byte luft:+vertical-coordinate-bits+ luft:+z-shift+) cell))
         (old-starts (chunk-materials-column-starts chunk))
         (old-runs (chunk-materials-runs chunk))
         (start (aref old-starts col))
         (end (aref old-starts (1+ col)))
         (col-runs (make-array (+ 2 (- end start)) :element-type '(unsigned-byte 32)))
         (out-count 0)
         (old-present-p nil)
         (inserted-p nil))
    (declare (type (integer 0 4095) col)
             (type (integer 0 254) z)
             (type (unsigned-byte 32) start end)
             (type fixnum out-count))
    (flet ((emit (z0 z1 mat)
             (declare (type fixnum z0 z1 mat))
             (when (< z0 z1)
               (if (and (plusp out-count)
                        (= z0 (material-run-z1 (aref col-runs (1- out-count))))
                        (= mat (material-run-offset (aref col-runs (1- out-count)))))
                   (setf (aref col-runs (1- out-count))
                         (pack-material-run
                          (material-run-z0 (aref col-runs (1- out-count)))
                          z1 mat))
                   (progn
                     (setf (aref col-runs out-count) (pack-material-run z0 z1 mat))
                     (incf out-count))))))
      (loop for i of-type (unsigned-byte 32) from start below end
            for run of-type (unsigned-byte 32) = (aref old-runs i)
            for z0 of-type fixnum = (material-run-z0 run)
            for z1 of-type fixnum = (material-run-z1 run)
            for mat of-type fixnum = (material-run-offset run)
            do (cond
                 ((<= z1 z)
                  (emit z0 z1 mat))
                 ((<= z0 z)
                  (setf old-present-p t
                        inserted-p t)
                  (emit z0 z mat)
                  (when offset (emit z (1+ z) offset))
                  (emit (1+ z) z1 mat))
                 (t
                  (unless inserted-p
                    (setf inserted-p t)
                    (when offset (emit z (1+ z) offset)))
                  (emit z0 z1 mat))))
      (unless inserted-p
        (when offset (emit z (1+ z) offset))))
    (let* ((old-col-count (- end start))
           (delta (- out-count old-col-count))
           (new-total (+ (length old-runs) delta))
           (new-starts (make-array (1+ +material-chunk-column-count+)
                                   :element-type '(unsigned-byte 32)))
           (new-runs (make-array new-total :element-type '(unsigned-byte 32)))
           (new-cell-count (+ (chunk-materials-cell-count chunk)
                              (if offset 1 0)
                              (if old-present-p -1 0))))
      (declare (type fixnum old-col-count delta new-total new-cell-count))
      (replace new-starts old-starts :end1 (1+ col) :end2 (1+ col))
      (loop for c fixnum from (1+ col) to +material-chunk-column-count+ do
        (setf (aref new-starts c) (the (unsigned-byte 32) (+ (aref old-starts c) delta))))
      (replace new-runs old-runs :end1 start :end2 start)
      (replace new-runs col-runs :start1 start :end1 (+ start out-count) :end2 out-count)
      (replace new-runs old-runs :start1 (+ start out-count) :start2 end)
      (%make-chunk-materials (chunk-materials-key chunk) new-cell-count new-starts new-runs))))

(defun chunk-materials-from-grid (key grid &optional (max-z (1- luft:+top-z+)))
  "Compress flat 64x64x256 u16 GRID (indexed Z + 256*COL) into CHUNK-MATERIALS."
  (declare (type luft:chunk-key key)
           (type (simple-array (unsigned-byte 16) (*)) grid)
           (type fixnum max-z)
           (optimize (speed 3) (safety 1)))
  (let ((starts (make-array (1+ +material-chunk-column-count+)
                            :element-type '(unsigned-byte 32)
                            :initial-element 0))
        (runs (make-array 4096 :element-type '(unsigned-byte 32)
                               :adjustable t :fill-pointer 0))
        (cell-count 0)
        (z-limit (min luft:+top-z+ (1+ max-z))))
    (declare (type fixnum cell-count z-limit))
    (dotimes (col +material-chunk-column-count+)
      (setf (aref starts col) (fill-pointer runs))
      (when (plusp z-limit)
        (let ((base (ash col 8))
              (z 0))
          (declare (type fixnum base z))
          (loop while (< z z-limit)
                for mat of-type (unsigned-byte 16) = (aref grid (+ base z))
                do (if (= mat +material-air-sentinel+)
                       (incf z)
                       (let ((z0 z))
                         (incf z)
                         (loop while (and (< z z-limit)
                                          (= (aref grid (+ base z)) mat))
                               do (incf z))
                         (incf cell-count (- z z0))
                         (vector-push-extend (pack-material-run z0 z mat) runs)))))))
    (setf (aref starts +material-chunk-column-count+) (fill-pointer runs))
    (let ((packed (make-array (fill-pointer runs) :element-type '(unsigned-byte 32))))
      (replace packed runs)
      (%make-chunk-materials key cell-count starts packed))))

(defun chunk-materials-from-table (key table)
  "Convert a per-chunk CELL->OFFSET hash table into compact CHUNK-MATERIALS."
  (if (zerop (hash-table-count table))
      (make-empty-chunk-materials key)
      (let ((columns (make-array +material-chunk-column-count+ :initial-element nil)))
        (maphash (lambda (cell offset)
                   (check-type offset (integer 0 #xfffe))
                   (let ((col (ldb (byte (* 2 luft:+chunk-bits+) luft:+x-local-shift+) cell))
                         (z (ldb (byte luft:+vertical-coordinate-bits+ luft:+z-shift+) cell)))
                     (push (cons z offset) (aref columns col))))
                 table)
        (let ((starts (make-array (1+ +material-chunk-column-count+)
                                  :element-type '(unsigned-byte 32)
                                  :initial-element 0))
              (runs (make-array 256 :element-type '(unsigned-byte 32)
                                    :adjustable t :fill-pointer 0))
              (cell-count 0))
          (dotimes (col +material-chunk-column-count+)
            (setf (aref starts col) (fill-pointer runs))
            (let ((entries (aref columns col)))
              (when entries
                (setf entries (sort entries #'< :key #'car))
                (let* ((first (pop entries))
                       (run-z0 (car first))
                       (run-z1 (1+ run-z0))
                       (run-mat (cdr first)))
                  (incf cell-count)
                  (dolist (entry entries)
                    (incf cell-count)
                    (let ((z (car entry)) (mat (cdr entry)))
                      (if (and (= z run-z1) (= mat run-mat))
                          (incf run-z1)
                          (progn
                            (vector-push-extend (pack-material-run run-z0 run-z1 run-mat) runs)
                            (setf run-z0 z run-z1 (1+ z) run-mat mat)))))
                  (vector-push-extend (pack-material-run run-z0 run-z1 run-mat) runs)))))
          (setf (aref starts +material-chunk-column-count+) (fill-pointer runs))
          (let ((packed (make-array (fill-pointer runs) :element-type '(unsigned-byte 32))))
            (replace packed runs)
            (%make-chunk-materials key cell-count starts packed))))))

;;; Polymorphic chunk accessors supporting compact CHUNK-MATERIALS and
;;; legacy hash-table chunks used in isolated test fixtures.

(defun material-chunk-at (chunk cell)
  (etypecase chunk
    (chunk-materials (chunk-materials-at chunk cell))
    (hash-table (gethash cell chunk))))

(defun material-chunk-count (chunk)
  (etypecase chunk
    (chunk-materials (chunk-materials-cell-count chunk))
    (hash-table (hash-table-count chunk))))

(defun map-material-chunk (function chunk)
  (etypecase chunk
    (chunk-materials (map-chunk-materials function chunk))
    (hash-table (maphash function chunk))))

(defun copy-material-chunk (chunk)
  (etypecase chunk
    (chunk-materials (copy-chunk-materials chunk))
    (hash-table (alexandria:copy-hash-table chunk))))

(defun material-chunk= (left right)
  (cond ((and (typep left 'chunk-materials) (typep right 'chunk-materials))
         (chunk-materials= left right))
        ((= (material-chunk-count left) (material-chunk-count right))
         (let ((equal-p t))
           (map-material-chunk
            (lambda (cell offset)
              (unless (eql offset (material-chunk-at right cell))
                (setf equal-p nil)))
            left)
           equal-p))
        (t nil)))

;;; Published material fields share immutable per-chunk CHUNK-MATERIALS.
;;; An edit copies only the changed chunk and the small chunk index.
(defstruct (material-store (:constructor make-material-store ()))
  (chunks (make-hash-table :test #'eql) :type hash-table :read-only t))

(defun material-cell-at (field cell)
  "Return the placement offset and presence of CELL in FIELD."
  (etypecase field
    (chunk-materials (chunk-materials-at field cell))
    (hash-table (gethash cell field))
    (function (funcall field cell))
    (material-store
     (let ((chunk (gethash (luft:site-chunk-key cell)
                           (material-store-chunks field))))
       (if chunk (material-chunk-at chunk cell) (values nil nil))))))

(defun map-material-cells (function field)
  (etypecase field
    (chunk-materials (map-chunk-materials function field))
    (hash-table (maphash function field))
    (material-store
     (maphash (lambda (key chunk)
                (declare (ignore key))
                (map-material-chunk function chunk))
              (material-store-chunks field)))))

(defun material-store-from-table (table)
  (let ((store (make-material-store))
        (grouped (make-hash-table :test #'eql)))
    (maphash
     (lambda (cell offset)
       (let* ((key (luft:site-chunk-key cell))
              (chunk (or (gethash key grouped)
                         (setf (gethash key grouped)
                               (make-hash-table :test #'eql)))))
         (setf (gethash cell chunk) offset)))
     table)
    (maphash (lambda (key chunk)
               (setf (gethash key (material-store-chunks store))
                     (chunk-materials-from-table key chunk)))
             grouped)
    store))

(defun material-store-with-cell (store cell offset)
  "A new field with CELL changed; NIL removes it. Offset zero is occupied."
  (let* ((copy (make-material-store))
         (key (luft:site-chunk-key cell))
         (old (gethash key (material-store-chunks store)))
         (base (etypecase old
                 (null (make-empty-chunk-materials key))
                 (chunk-materials old)
                 (hash-table (chunk-materials-from-table key old))))
         (chunk (chunk-materials-with-cell base cell offset)))
    (maphash (lambda (chunk-key value)
               (setf (gethash chunk-key (material-store-chunks copy)) value))
             (material-store-chunks store))
    (setf (gethash key (material-store-chunks copy)) chunk)
    copy))

(defun material-cell-reader (field)
  "A read-only lookup that retains this exact material snapshot."
  (declare (optimize (speed 3) (safety 1)))
  (etypecase field
    (function field)
    (chunk-materials (lambda (cell) (chunk-materials-at field cell)))
    (hash-table (lambda (cell) (gethash cell field)))
    (material-store
     (let ((chunks (material-store-chunks field)))
       (lambda (cell)
         (let ((chunk (gethash (luft:site-chunk-key cell) chunks)))
           (if chunk (material-chunk-at chunk cell) (values nil nil))))))))

(defun terrain-descriptor-bevel-tiers (descriptors)
  "A 256-entry u8 table mapping material offset (0..254) to bevel tier 0..3,
or NIL when no material in DESCRIPTORS declares a bevel tier."
  (let* ((count (floor (length descriptors) 8))
         (any-p nil)
         (table (make-array 256 :element-type '(unsigned-byte 8) :initial-element 1)))
    (loop for code from 1 below (min count 256)
          for raw = (ldb #.(terrain-descriptor-byte :bevel-tier)
                         (aref descriptors (+ (* 8 code) 7)))
          when (plusp raw)
            do (setf any-p t
                     (aref table (1- code)) (min 3 (1- raw))))
    (and any-p table)))

(defun compile-surface-mesh-corner-bevels (mesh material-cells descriptors)
  "Pack each active star's 7 lattice-corner bevel tiers (#K5MKUT :stock rule).

Each lattice corner takes the minimum tier among all solid authored cells
touching it, so adjacent stars and chunk seams always agree bit-for-bit.
Returns NIL when DESCRIPTORS declare no per-material bevel tiers."
  (declare (optimize (speed 3) (safety 1)))
  (let ((tiers (terrain-descriptor-bevel-tiers descriptors)))
    (unless tiers
      (return-from compile-surface-mesh-corner-bevels nil))
    (let* ((domain (luft:surface-mesh-domain mesh))
           (x-limit (luft:world-domain-x-limit domain))
           (y-limit (luft:world-domain-y-limit domain))
           (sites (luft:surface-mesh-star-site-words mesh))
           (site-count (ash (length sites) -2))
           (words (make-array site-count :element-type '(unsigned-byte 16)
                                         :initial-element #x4000))
           (store-chunks (and (typep material-cells 'material-store)
                              (material-store-chunks material-cells)))
           (cached-key -1)
           (cached-chunk nil))
      (declare (type (simple-array (unsigned-byte 8) (256)) tiers)
               (type (simple-array (unsigned-byte 32) (*)) sites)
               (type (simple-array (unsigned-byte 16) (*)) words)
               (type fixnum x-limit y-limit site-count cached-key))
      (when (zerop site-count)
        (return-from compile-surface-mesh-corner-bevels words))
      (let ((xmin (aref sites 0)) (ymin (aref sites 1)) (zmin (aref sites 2))
            (xmax (aref sites 0)) (ymax (aref sites 1)) (zmax (aref sites 2)))
        (declare (type fixnum xmin ymin zmin xmax ymax zmax))
        (loop for off fixnum from 4 below (length sites) by 4 do
          (let ((x (aref sites off))
                (y (aref sites (+ off 1)))
                (z (aref sites (+ off 2))))
            (declare (type fixnum x y z))
            (when (< x xmin) (setf xmin x))
            (when (< y ymin) (setf ymin y))
            (when (< z zmin) (setf zmin z))
            (when (> x xmax) (setf xmax x))
            (when (> y ymax) (setf ymax y))
            (when (> z zmax) (setf zmax z))))
        (let* ((width (+ 2 (- xmax xmin)))
               (height (+ 2 (- ymax ymin)))
               (depth (+ 2 (- zmax zmin)))
               (volume (* width height depth))
               (dense (when (<= volume 1048576)
                        (make-array volume :element-type '(unsigned-byte 8)
                                           :initial-element 255)))
               (table (unless dense (make-hash-table :test #'eql))))
          (declare (type fixnum width height depth volume)
                   (type (or null (simple-array (unsigned-byte 8) (*))) dense))
          (flet ((cell-tier (cx cy cz)
                   (declare (type fixnum cx cy cz))
                   (when (and (< -1 cx x-limit) (< -1 cy y-limit)
                              (< -1 cz luft:+top-z+))
                     (multiple-value-bind (offset present-p)
                         (if store-chunks
                             (let ((key (luft:chunk-key-at cx cy)))
                               (unless (= key cached-key)
                                 (setf cached-key key
                                       cached-chunk (gethash key store-chunks)))
                               (cond
                                 ((typep cached-chunk 'chunk-materials)
                                  (chunk-materials-at-local
                                   cached-chunk (logand cx 63) (logand cy 63) cz))
                                 (cached-chunk
                                  (gethash (luft:make-site domain cx cy cz
                                                           luft:+cell-extent+ 1)
                                           cached-chunk))
                                 (t (values nil nil))))
                             (material-cell-at
                              material-cells
                              (luft:make-site domain cx cy cz luft:+cell-extent+ 1)))
                       (when (and present-p offset)
                         (aref tiers (the (unsigned-byte 8) offset)))))))
            (flet ((corner-tier (lx ly lz)
                     (declare (type fixnum lx ly lz))
                     (let* ((idx (if dense
                                     (+ (- lz zmin)
                                        (* depth (+ (- ly ymin)
                                                    (* height (- lx xmin)))))
                                     (logior lz (ash ly 9) (ash lx 27))))
                            (cached (if dense (aref dense idx) (gethash idx table 255))))
                       (declare (type fixnum idx) (type (unsigned-byte 8) cached))
                       (if (< cached 255)
                           cached
                           (let ((best 4))
                             (declare (type fixnum best))
                             (dotimes (sample 8)
                               (let ((tier (cell-tier
                                            (- lx (if (logbitp 0 sample) 0 1))
                                            (- ly (if (logbitp 1 sample) 0 1))
                                            (- lz (if (logbitp 2 sample) 0 1)))))
                                 (when (and tier (< (the fixnum tier) best))
                                   (setf best tier)
                                   (when (zerop best) (return)))))
                             (let ((result (if (= best 4) 1 best)))
                               (if dense (setf (aref dense idx) result)
                                   (setf (gethash idx table) result))
                               result))))))
              (loop for site-index fixnum below site-count
                    for off fixnum from 0 by 4
                    for x fixnum = (aref sites off)
                    for y fixnum = (aref sites (+ off 1))
                    for z fixnum = (aref sites (+ off 2))
                    do (let ((packed #x4000))
                         (declare (type (unsigned-byte 16) packed))
                         (dotimes (point 7)
                           (let ((tier (corner-tier (+ x (ldb (byte 1 0) point))
                                                    (+ y (ldb (byte 1 1) point))
                                                    (+ z (ldb (byte 1 2) point)))))
                             (setf packed (logior packed (ash tier (* 2 point))))))
                         (setf (aref words site-index) packed)))))))
      words)))

(defun compile-surface-mesh-appearance (mesh material-cells descriptors)
  "Compile one eight-u8 material record per active star in MESH.

Code zero is authored air; occupied samples carry one plus their stable scene
vocabulary offset.  The active (X Y Z STAR) words are only read and therefore
remain byte-identical under repainting."
  (declare (optimize (speed 3) (safety 1)))
  (let* ((domain (luft:surface-mesh-domain mesh))
         (sites (luft:surface-mesh-star-site-words mesh))
         (codes (make-array (* 2 (length sites))
                            :element-type '(unsigned-byte 8)
                            :initial-element 0))
         (store-chunks (and (typep material-cells 'material-store)
                            (material-store-chunks material-cells)))
         (cached-key -1)
         (cached-chunk nil))
    (declare (type (simple-array (unsigned-byte 32) (*)) sites)
             (type (simple-array (unsigned-byte 8) (*)) codes)
             (type fixnum cached-key))
    (loop for site-offset fixnum from 0 below (length sites) by 4
          for appearance-offset fixnum from 0 by 8
          for x fixnum = (aref sites site-offset)
          for y fixnum = (aref sites (+ site-offset 1))
          for z fixnum = (aref sites (+ site-offset 2))
          for star fixnum = (aref sites (+ site-offset 3))
          do (dotimes (sample 8)
               (when (logbitp sample star)
                 (let ((cell-x (- x (if (logbitp 0 sample) 0 1)))
                       (cell-y (- y (if (logbitp 1 sample) 0 1)))
                       (cell-z (- z (if (logbitp 2 sample) 0 1))))
                   (declare (type fixnum cell-x cell-y cell-z))
                   (multiple-value-bind (offset present-p)
                       (if store-chunks
                           (let ((key (luft:chunk-key-at cell-x cell-y)))
                             (unless (= key cached-key)
                               (setf cached-key key
                                     cached-chunk (gethash key store-chunks)))
                             (cond
                               ((typep cached-chunk 'chunk-materials)
                                (chunk-materials-at-local
                                 cached-chunk
                                 (logand cell-x 63) (logand cell-y 63) cell-z))
                               (cached-chunk
                                (gethash (luft:make-site domain cell-x cell-y cell-z
                                                         luft:+cell-extent+ 1)
                                         cached-chunk))
                               (t (values nil nil))))
                           (material-cell-at
                            material-cells
                            (luft:make-site domain cell-x cell-y cell-z
                                            luft:+cell-extent+ 1)))
                     (unless present-p
                       (error "Occupied star sample ~D at (~D ~D ~D) has no material."
                              sample x y z))
                     (unless (typep offset '(integer 0 254))
                       (error "Material offset ~S does not fit the u8 terrain palette."
                              offset))
                     (setf (aref codes (+ appearance-offset sample))
                           (1+ offset)))))))
    (setf (luft:surface-mesh-appearance-codes mesh) codes
          (luft:surface-mesh-appearance-descriptor-words mesh) descriptors
          (luft::surface-mesh-corner-bevel-words mesh)
          (compile-surface-mesh-corner-bevels mesh material-cells descriptors))
    mesh))

(defun compile-material-light-opacity-table (placement-vocabulary)
  "Compile authored placement optics to one entered-cell u8 loss lane."
  (let* ((placements
           (domains:identity-vocabulary-members placement-vocabulary))
         (opacities
           (make-array (length placements) :element-type '(unsigned-byte 8))))
    (loop for placement across placements
          for index from 0
          for opacity = (material-kind-light-opacity
                         (material-placement-kind placement))
          do (unless (typep opacity '(integer 0 15))
               (error "Material ~S has invalid voxel-light opacity ~S."
                      (material-placement-name placement) opacity))
             (setf (aref opacities index) opacity))
    opacities))

(defun material-kind-packed-light-emission (kind)
  (destructuring-bind (red green blue) (material-kind-light-emission kind)
    (luft:pack-voxel-light red green blue)))

(defun compile-material-light-sources (material-cells placement-vocabulary)
  "Return packed RGB4 sources for every emissive authored cell."
  (let ((placements
          (domains:identity-vocabulary-members placement-vocabulary))
        (sources nil))
    (map-material-cells
     (lambda (cell placement-offset)
       (let* ((placement (aref placements placement-offset))
              (emission
                (material-kind-packed-light-emission
                 (material-placement-kind placement))))
         (unless (zerop emission)
           (push (luft:make-voxel-light-source cell emission) sources))))
     material-cells)
    sources))
