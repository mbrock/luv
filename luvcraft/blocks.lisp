;;; The semantic block vocabulary and its procedural texture atlas.
;;;
;;; Blocks and faces are ordinary CLOS objects so the interesting semantic
;;; choices stay inspectable and redefinable at the REPL.  The material
;;; palette here is what the player places, what the mesher shades, and what
;;; the shader lab browses; the atlas is generated arithmetic, not an asset.

(in-package #:luvcraft)

(defclass block-kind ()
  ((name :initarg :name :reader block-kind-name)
   (face-tiles :initarg :face-tiles :reader block-kind-face-tiles)
   (categories :initarg :categories :initform nil
               :reader block-kind-categories)
   (display-color :initarg :display-color :initform '(0.5 0.5 0.5)
                  :reader block-kind-display-color)
   (placeable-p :initarg :placeable-p :initform t
                :reader block-kind-placeable-p)
   ;; Light behavior is distinct from collision: opacity is how much a cell
   ;; costs propagating light, emission seeds the propagated blocklight
   ;; field, and surface emission is the material's own visible radiance.
   ;; One glowing crystal may configure both emissions, but they are
   ;; different facts.
   (light-opacity :initarg :light-opacity :initform 15
                  :type (integer 0 15)
                  :quantity (:quantity :block-light-attenuation-step
                             :unit :one)
                  :reader block-kind-light-opacity)
   (light-emission :initarg :light-emission :initform 0
                   :type (integer 0 15)
                   :quantity (:quantity :block-light-emission-step
                              :unit :one)
                   :reader block-kind-light-emission)
   (surface-emission :initarg :surface-emission :initform 0.0
                     :type real
                     :quantity (:quantity :material-emission :unit :one)
                     :reader block-kind-surface-emission))
  (:metaclass luv.arithmetic.records:quantity-class))

(defmethod shared-initialize :after
    ((block block-kind) slot-names &key)
  (declare (ignore slot-names))
  ;; A class prototype -- which CLIM's presentation dispatch asks for, and
  ;; which a class redefinition updates through here -- has no slots at all
  ;; and is not a block kind anyone defined; leave it alone.
  (unless (slot-boundp block 'name)
    (return-from shared-initialize))
  (unless (keywordp (block-kind-name block))
    (error "A block kind name must be a keyword, not ~S."
           (block-kind-name block)))
  (let ((tiles (block-kind-face-tiles block)))
    (unless (and (listp tiles) (evenp (length tiles)))
      (error "Block kind ~S has invalid face tiles ~S."
             (block-kind-name block) tiles))
    (loop for (face tile) on tiles by #'cddr
          unless (and (keywordp face) (keywordp tile))
            do (error "Block kind ~S has non-keyword face tile ~S => ~S."
                      (block-kind-name block) face tile)))
  (unless (every #'keywordp (block-kind-categories block))
    (error "Block kind ~S has invalid categories ~S."
           (block-kind-name block) (block-kind-categories block)))
  (unless (and (= 3 (length (block-kind-display-color block)))
               (every (lambda (component)
                        (and (realp component) (<= 0 component 1)))
                      (block-kind-display-color block)))
    (error "Block kind ~S has invalid display color ~S."
           (block-kind-name block) (block-kind-display-color block))))

(defgeneric block-solid-p (block))
(defgeneric block-face-tile (block face))

(defgeneric block-light-opacity (block)
  (:documentation "How strongly BLOCK attenuates propagated light, 0..15."))
(defgeneric block-light-emission (block)
  (:documentation "The blocklight level BLOCK seeds into its own cell, 0..15."))
(defgeneric block-surface-emission (block)
  (:documentation "BLOCK's own linear material radiance, independent of
propagated light."))

(defmethod block-solid-p ((block null)) nil)
(defmethod block-solid-p ((block block-kind)) t)

(defmethod block-light-opacity ((block null)) 0)
(defmethod block-light-emission ((block null)) 0)
(defmethod block-surface-emission ((block null)) 0.0)

(defmethod block-light-opacity ((block block-kind))
  (block-kind-light-opacity block))
(defmethod block-light-emission ((block block-kind))
  (block-kind-light-emission block))
(defmethod block-surface-emission ((block block-kind))
  (block-kind-surface-emission block))

(defclass block-face ()
  ((name :initarg :name :reader block-face-name)
   (neighbor :initarg :neighbor :reader block-face-neighbor)
   (corners :initarg :corners :reader block-face-corners)))

(defun make-block-face (name neighbor corners)
  (make-instance 'block-face :name name :neighbor neighbor
                              :corners corners))

(defun block-face-local-uv (face corner)
  "Project CORNER onto FACE's plane as tile-local UV coordinates.

The rule is read from the face's own outward normal rather than its name:
horizontal faces map world X,Z straight across the tile, and lateral faces
keep the world-horizontal axis as U while flipping world Y into V so tiles
hang upright."
  (let ((normal (block-face-neighbor face)))
    (cond ((not (zerop (voxel-direction-dy normal)))
           (values (first corner) (third corner)))
          ((not (zerop (voxel-direction-dz normal)))
           (values (first corner) (- 1 (second corner))))
          (t (values (third corner) (- 1 (second corner)))))))

(defparameter *block-faces*
  (list
   (make-block-face :left +voxel-negative-x+
                    '((0 0 0) (0 0 1) (0 1 1) (0 1 0)))
   (make-block-face :right +voxel-positive-x+
                    '((1 0 1) (1 0 0) (1 1 0) (1 1 1)))
   (make-block-face :bottom +voxel-negative-y+
                    '((0 0 1) (0 0 0) (1 0 0) (1 0 1)))
   (make-block-face :top +voxel-positive-y+
                    '((0 1 0) (0 1 1) (1 1 1) (1 1 0)))
   (make-block-face :back +voxel-negative-z+
                    '((1 0 0) (0 0 0) (0 1 0) (1 1 0)))
   (make-block-face :front +voxel-positive-z+
                    '((0 0 1) (1 0 1) (1 1 1) (0 1 1)))))

(defmethod block-face-tile ((block block-kind) (face block-face))
  (let ((tiles (block-kind-face-tiles block)))
    (or (getf tiles (block-face-name face))
        (and (member (block-face-name face) '(:left :right :back :front))
             (getf tiles :side))
        (getf tiles :all)
        (error "No texture tile for ~S face ~S."
               (block-kind-name block) (block-face-name face)))))

(defvar *block-kinds* nil)

(defclass tape-block-kind (block-kind) ()
  (:metaclass luv.arithmetic.records:quantity-class)
  (:documentation
   "The film reel a player loads with a YouTube code; see luvcraft/tape.lisp.

A class of its own rather than a name test, so activating one is a method
on the kind and no other block's activation has to know about tapes."))

(defclass film-block-kind (block-kind) ()
  (:metaclass luv.arithmetic.records:quantity-class)
  (:documentation
   "The one static film material.  A film's video, title, and media are a
FILM entity over it, so the material vocabulary closes (#KSWJZG)."))

(defclass spring-block-kind (block-kind) ()
  (:metaclass luv.arithmetic.records:quantity-class)
  (:documentation
   "A block that throws things: a fountain of water, a well of lava.  What
it throws is decided by its name in luvcraft/balls.lisp; the class is what
lets placing and removing one be a method rather than a name test."))

(defun ensure-block-kind
    (current name &key face-tiles categories
                       (display-color '(0.5 0.5 0.5)) (placeable-p t)
                       (light-opacity 15) (light-emission 0)
                       (surface-emission 0.0) (class 'block-kind))
  "Define NAME while preserving CURRENT's identity across live redefinition.

CLASS is the block kind class to make; a CURRENT of another class is
replaced rather than reinitialized, since its methods would be the wrong
ones."
  (let ((initargs
          (list :name name :face-tiles face-tiles :categories categories
                :display-color display-color :placeable-p placeable-p
                :light-opacity light-opacity :light-emission light-emission
                :surface-emission surface-emission)))
    (if (and (typep current 'block-kind)
             (eq (class-name (class-of current)) class)
             (eq name (block-kind-name current)))
        (apply #'reinitialize-instance current initargs)
        (apply #'make-instance class initargs))))

(defmacro define-block-kinds (&body definitions)
  "Define the complete ordered block vocabulary.

Each definition is (VARIABLE NAME &rest BLOCK-KIND-INITARGS), optionally
followed by a variable documentation string.  Re-evaluation updates existing
objects in place, so resident worlds and live inventories observe the new
definition."
  (let ((variables (mapcar #'first definitions)))
    `(progn
       ,@(loop for (variable name . options) in definitions
               for documentation = (and (stringp (first options))
                                        (pop options))
               collect
               `(progn
                  (defvar ,variable nil ,@(when documentation
                                             (list documentation)))
                  (setf ,variable
                        (ensure-block-kind ,variable ,name ,@options))))
       (setf *block-kinds* (list ,@variables)))))

(define-block-kinds
  (*grass-block* :grass
   :face-tiles '(:top :grass-top :side :grass-side :bottom :dirt)
   :categories '(:natural) :display-color '(0.28 0.66 0.25))
  (*dirt-block* :dirt
   :face-tiles '(:all :dirt)
   :categories '(:natural) :display-color '(0.48 0.31 0.18))
  (*stone-block* :stone
   :face-tiles '(:all :stone)
   :categories '(:building :masonry) :display-color '(0.49 0.52 0.54))
  (*wood-block* :wood
   :face-tiles '(:top :wood-end :bottom :wood-end :side :wood-side)
   :categories '(:building :woodwork) :display-color '(0.57 0.36 0.17))
  (*leaf-block* :leaves
   :face-tiles '(:all :leaves)
   :categories '(:natural) :display-color '(0.19 0.50 0.22))
  (*sand-block* :sand
   :face-tiles '(:all :sand)
   :categories '(:natural) :display-color '(0.78 0.68 0.37))
  (*snow-block* :snow
   :face-tiles '(:top :snow :side :snow :bottom :dirt)
   :categories '(:natural) :display-color '(0.86 0.91 0.94))
  (*crystal-block* :crystal
   :face-tiles '(:all :crystal)
   :categories '(:luminous) :display-color '(0.18 0.86 0.88)
   :light-emission 12 :surface-emission 1.2)
  (*terminal-block* :terminal
   "The graphite display-block material used by world-native terminals."
   :face-tiles '(:all :terminal)
   :categories '(:building :luminous) :display-color '(0.13 0.31 0.34)
   :surface-emission 0.16)
  (*legacy-urbit-block* :urbit
   "Inert legacy material retained so existing worlds round-trip after the
Urbit application was retired.  It is absent from the building palette."
   :face-tiles '(:all :terminal)
   :categories '(:building :luminous) :display-color '(0.07 0.07 0.09)
   :placeable-p nil :surface-emission 0.22)
  (*gravel-block* :gravel
   :face-tiles '(:all :gravel)
   :categories '(:natural) :display-color '(0.46 0.44 0.40))
  (*clay-block* :clay
   :face-tiles '(:all :clay)
   :categories '(:natural) :display-color '(0.63 0.68 0.70))
  (*mud-block* :mud
   :face-tiles '(:all :mud)
   :categories '(:natural) :display-color '(0.31 0.20 0.12))
  (*moss-block* :moss
   :face-tiles '(:all :moss)
   :categories '(:natural) :display-color '(0.29 0.45 0.16))
  (*cactus-block* :cactus
   :face-tiles '(:top :cactus-end :bottom :cactus-end :side :cactus-side)
   :categories '(:natural) :display-color '(0.20 0.49 0.24))
  (*cobblestone-block* :cobblestone
   :face-tiles '(:all :cobblestone)
   :categories '(:building :masonry) :display-color '(0.42 0.43 0.41))
  (*stone-bricks-block* :stone-bricks
   :face-tiles '(:all :stone-bricks)
   :categories '(:building :masonry) :display-color '(0.53 0.54 0.51))
  (*bricks-block* :bricks
   :face-tiles '(:all :bricks)
   :categories '(:building :masonry) :display-color '(0.63 0.28 0.19))
  (*planks-block* :planks
   :face-tiles '(:all :planks)
   :categories '(:building :woodwork) :display-color '(0.66 0.45 0.23))
  (*sandstone-block* :sandstone
   :face-tiles '(:all :sandstone)
   :categories '(:building :masonry) :display-color '(0.79 0.68 0.43))
  (*slate-block* :slate
   :face-tiles '(:all :slate)
   :categories '(:building :masonry :roofing) :display-color '(0.25 0.29 0.32))
  (*tape-block* :tape
   "A blank film reel.  Focus it and it asks for a YouTube code; when the
download lands it has become a film, which is a block that can be picked up
and carried.  See luvcraft/tape.lisp."
   :class 'tape-block-kind
   :face-tiles '(:front :tape-flange :back :tape-flange
                 :top :reel-rim :bottom :reel-rim
                 :left :reel-rim :right :reel-rim)
   :categories '(:building) :display-color '(0.36 0.34 0.32))
  (*orb-mote-block* :orb-mote
   "The bright grain a progress orb is made of; never placed, only emitted."
   :face-tiles '(:all :crystal)
   :categories '(:luminous) :display-color '(0.9 0.95 1.0)
   :placeable-p nil :light-emission 0 :surface-emission 5.0)
  (*fountain-block* :fountain
   "A stone basin that throws water into the air, drop by drop; see
luvcraft/balls.lisp for what the drops do."
   :class 'spring-block-kind
   :face-tiles '(:top :water :side :cobblestone :bottom :cobblestone)
   :categories '(:building) :display-color '(0.35 0.55 0.75))
  (*lava-spring-block* :lava-spring
   "A slate well of lava that spits glowing gobbets which cool where they
land; see luvcraft/balls.lisp."
   :class 'spring-block-kind
   :face-tiles '(:top :lava :side :slate :bottom :slate)
   :categories '(:building :luminous) :display-color '(0.95 0.45 0.10)
   :light-emission 11 :surface-emission 0.0)
  (*flowers-block* :flowers
   "Meadow grass in bloom: a grass block whose top carries small bright
flowers.  The birthday meadow freckles its lawns with these."
   :face-tiles '(:top :flowers-top :side :grass-side :bottom :dirt)
   :categories '(:natural) :display-color '(0.44 0.62 0.31))
  ;; Wool: one soft, saturated block per colour, for building things that
  ;; are red because a four-year-old wanted them red.
  (*red-wool-block* :red-wool
   :face-tiles '(:all :wool-red)
   :categories '(:colors :building)
   :display-color '(0.69 0.18 0.15))
  (*orange-wool-block* :orange-wool
   :face-tiles '(:all :wool-orange)
   :categories '(:colors :building)
   :display-color '(0.93 0.49 0.12))
  (*yellow-wool-block* :yellow-wool
   :face-tiles '(:all :wool-yellow)
   :categories '(:colors :building)
   :display-color '(0.96 0.80 0.20))
  (*lime-wool-block* :lime-wool
   :face-tiles '(:all :wool-lime)
   :categories '(:colors :building)
   :display-color '(0.46 0.74 0.16))
  (*light-blue-wool-block* :light-blue-wool
   :face-tiles '(:all :wool-light-blue)
   :categories '(:colors :building)
   :display-color '(0.27 0.67 0.87))
  (*blue-wool-block* :blue-wool
   :face-tiles '(:all :wool-blue)
   :categories '(:colors :building)
   :display-color '(0.21 0.27 0.67))
  (*purple-wool-block* :purple-wool
   :face-tiles '(:all :wool-purple)
   :categories '(:colors :building)
   :display-color '(0.50 0.21 0.70))
  (*pink-wool-block* :pink-wool
   :face-tiles '(:all :wool-pink)
   :categories '(:colors :building)
   :display-color '(0.93 0.57 0.70))
  (*white-wool-block* :white-wool
   :face-tiles '(:all :wool-white)
   :categories '(:colors :building)
   :display-color '(0.91 0.92 0.91))
  (*black-wool-block* :black-wool
   :face-tiles '(:all :wool-black)
   :categories '(:colors :building)
   :display-color '(0.12 0.12 0.14))
  ;; Architecture: dressed stone, timber, roofs, and the things a room is
  ;; furnished with.  Every one is still a whole cube; what makes a cornice
  ;; or a floor is which face of which material meets which.  The painters
  ;; live in luvcraft/architecture.lisp.
  (*polished-stone-block* :polished-stone
   :face-tiles '(:all :polished-stone)
   :categories '(:building :masonry) :display-color '(0.60 0.62 0.63))
  (*chiseled-stone-block* :chiseled-stone
   :face-tiles '(:all :chiseled-stone)
   :categories '(:building :masonry :decor) :display-color '(0.56 0.57 0.55))
  (*marble-block* :marble
   :face-tiles '(:all :marble)
   :categories '(:building :masonry) :display-color '(0.90 0.89 0.86))
  (*marble-tiles-block* :marble-tiles
   :face-tiles '(:all :marble-tiles)
   :categories '(:building :masonry) :display-color '(0.82 0.81 0.79))
  (*granite-block* :granite
   :face-tiles '(:all :granite)
   :categories '(:building :masonry) :display-color '(0.64 0.47 0.42))
  (*basalt-block* :basalt
   :face-tiles '(:top :basalt-top :bottom :basalt-top :side :basalt-side)
   :categories '(:building :masonry) :display-color '(0.22 0.22 0.24))
  (*limestone-block* :limestone
   :face-tiles '(:all :limestone)
   :categories '(:building :masonry) :display-color '(0.85 0.80 0.67))
  (*mossy-stone-bricks-block* :mossy-stone-bricks
   :face-tiles '(:all :mossy-stone-bricks)
   :categories '(:building :masonry) :display-color '(0.45 0.52 0.40))
  (*cracked-stone-bricks-block* :cracked-stone-bricks
   :face-tiles '(:all :cracked-stone-bricks)
   :categories '(:building :masonry) :display-color '(0.50 0.51 0.48))
  (*terracotta-block* :terracotta
   :face-tiles '(:all :terracotta)
   :categories '(:building :masonry) :display-color '(0.69 0.40 0.27))
  (*plaster-block* :plaster
   :face-tiles '(:all :plaster)
   :categories '(:building :masonry) :display-color '(0.90 0.87 0.80))
  (*concrete-block* :concrete
   :face-tiles '(:all :concrete)
   :categories '(:building :masonry) :display-color '(0.58 0.58 0.56))
  (*checker-floor-block* :checker-floor
   :face-tiles '(:all :checker-floor)
   :categories '(:building :decor) :display-color '(0.50 0.50 0.50))
  (*mosaic-block* :mosaic
   :face-tiles '(:all :mosaic)
   :categories '(:building :decor) :display-color '(0.55 0.52 0.62))
  (*blue-tiles-block* :blue-tiles
   :face-tiles '(:all :blue-tiles)
   :categories '(:building :decor) :display-color '(0.62 0.70 0.86))
  (*obsidian-block* :obsidian
   :face-tiles '(:all :obsidian)
   :categories '(:building :masonry) :display-color '(0.10 0.07 0.14))
  (*roof-tiles-block* :roof-tiles
   :face-tiles '(:all :roof-tiles)
   :categories '(:building :roofing) :display-color '(0.66 0.27 0.18))
  (*slate-shingles-block* :slate-shingles
   :face-tiles '(:all :slate-shingles)
   :categories '(:building :roofing) :display-color '(0.24 0.28 0.33))
  (*thatch-block* :thatch
   :face-tiles '(:all :thatch)
   :categories '(:building :roofing) :display-color '(0.76 0.63 0.33))
  (*dark-planks-block* :dark-planks
   :face-tiles '(:all :dark-planks)
   :categories '(:building :woodwork) :display-color '(0.33 0.21 0.12))
  (*birch-planks-block* :birch-planks
   :face-tiles '(:all :birch-planks)
   :categories '(:building :woodwork) :display-color '(0.84 0.75 0.55))
  (*parquet-block* :parquet
   :face-tiles '(:all :parquet)
   :categories '(:building :woodwork :decor) :display-color '(0.62 0.42 0.22))
  (*timber-block* :timber
   "A square-hewn beam: the grain runs along it, and its ends show the
heart of the tree inside a chamfered edge."
   :face-tiles '(:top :timber-end :bottom :timber-end :side :timber-side)
   :categories '(:building :woodwork) :display-color '(0.48 0.32 0.18))
  (*wainscot-block* :wainscot
   :face-tiles '(:all :wainscot)
   :categories '(:building :woodwork :decor) :display-color '(0.50 0.31 0.17))
  (*half-timber-block* :half-timber
   :face-tiles '(:all :half-timber)
   :categories '(:building :woodwork) :display-color '(0.76 0.70 0.60))
  (*bookshelf-block* :bookshelf
   :face-tiles '(:top :planks :bottom :planks :side :bookshelf)
   :categories '(:woodwork :decor) :display-color '(0.52 0.33 0.20))
  (*crate-block* :crate
   :face-tiles '(:all :crate)
   :categories '(:woodwork :decor) :display-color '(0.70 0.53 0.31))
  (*barrel-block* :barrel
   :face-tiles '(:top :barrel-top :bottom :barrel-top :side :barrel-side)
   :categories '(:woodwork :decor) :display-color '(0.50 0.33 0.18))
  (*hay-bale-block* :hay-bale
   :face-tiles '(:top :hay-top :bottom :hay-top :side :hay-side)
   :categories '(:natural :decor) :display-color '(0.82 0.70 0.30))
  (*copper-block* :copper
   :face-tiles '(:all :copper)
   :categories '(:building :decor) :display-color '(0.78 0.47 0.28))
  (*verdigris-block* :verdigris
   :face-tiles '(:all :verdigris)
   :categories '(:building :decor) :display-color '(0.33 0.62 0.53))
  (*gold-block* :gold
   :face-tiles '(:all :gold)
   :categories '(:decor) :display-color '(0.93 0.74 0.27))
  (*iron-plate-block* :iron-plate
   :face-tiles '(:all :iron-plate)
   :categories '(:building :decor) :display-color '(0.47 0.49 0.52))
  (*tapestry-block* :tapestry
   :face-tiles '(:all :tapestry)
   :categories '(:decor :colors) :display-color '(0.58 0.14 0.13))
  (*lantern-block* :lantern
   "Warm glass in a black iron cage: the lamp to hang in a doorway."
   :face-tiles '(:all :lantern)
   :categories '(:decor :luminous) :display-color '(0.98 0.72 0.34)
   :light-emission 14 :surface-emission 1.1)
  (*lit-window-block* :lit-window
   "A mullioned window with the lamps lit behind it.  It is an opaque block
that glows rather than glass to see through; the world has no transparent
cells."
   :face-tiles '(:all :lit-window)
   :categories '(:building :decor :luminous) :display-color '(0.92 0.76 0.42)
   :light-emission 9 :surface-emission 0.55)
  ;; Appended rather than beside the tape, so earlier offsets stay put and
  ;; Luvcraft on Luft's palette, whose stand-in reel was last, is unchanged.
  (*film-block* :film
   "A loaded film reel.  Every film is this one material; which video it
holds is the FILM entity standing on it (#R7MAN5).  See luvcraft/tape.lisp."
   :class 'film-block-kind
   :face-tiles '(:front :film-flange :back :film-flange
                 :top :reel-rim :bottom :reel-rim
                 :left :reel-rim :right :reel-rim)
   :categories '(:building) :display-color '(0.62 0.55 0.42)
   :placeable-p nil)
  (*snow-fountain-block* :snow-fountain
   "A frosted basin that tosses flurries of snow into the air."
   :class 'spring-block-kind
   :face-tiles '(:top :snow :side :snow :bottom :slate)
   :categories '(:building :decor) :display-color '(0.76 0.91 1.0))
  (*disco-lamp-block* :disco-lamp
   "A black stage light with a travelling rainbow of LEDs."
   :face-tiles '(:all :mosaic)
   :categories '(:decor :luminous :colors) :display-color '(1.0 0.12 0.55)
   :light-emission 15 :surface-emission 1.2)
  (*disco-ball-block* :disco-ball
   "A spinning globe of tiny silver mirrors with a hanging stem."
   :face-tiles '(:all :crystal)
   :categories '(:decor :luminous) :display-color '(0.55 0.86 1.0)
   :light-emission 13 :surface-emission 0.8))

(eval-when (:load-toplevel :execute)
  ;; ENSURE-BLOCK-KIND preserves identities across live redefinition, so
  ;; deleting a source definition alone would leave an old image offering
  ;; the retired material.  Agents no longer inhabit this vocabulary.
  (setf *block-kinds*
        (delete :gnome *block-kinds* :key #'block-kind-name :test #'eq)))

(defun placeable-block-kinds ()
  "Return the numbered material palette used by luvcraft and its tools."
  (remove-if-not #'block-kind-placeable-p *block-kinds*))

(defun block-kind-named (name &optional (error-p t))
  "Return the shared block kind whose durable semantic name is NAME.

When ERROR-P is true, signal an error rather than returning NIL for an
unknown name.  Save files and other external descriptions refer to block
kinds through this vocabulary instead of printing CLOS object identities."
  (or (find name *block-kinds* :key #'block-kind-name :test #'eq)
      (when error-p
        (error "No block kind is named ~S." name))))

(defgeneric block-kind-entity-required-p (kind)
  (:documentation
   "Whether a block of material KIND is whole only with an entity over it.
A bare film material names no video, so it is never a block by itself.")
  (:method (kind)
    (declare (ignore kind))
    nil))

(defmethod block-kind-entity-required-p ((kind film-block-kind)) t)

;;; A block identity is a material and an optional entity (#FBU3TF).  An
;;; entity answers the material protocol for the material it stands on, so
;;; an inventory, a mesher, or a particle system can hold either.

(macrolet ((forward (&rest readers)
             `(progn
                ,@(loop for reader in readers
                        collect `(defmethod ,reader ((entity block-entity))
                                   (,reader (block-entity-material entity)))))))
  (forward block-kind-name block-kind-face-tiles block-kind-categories
           block-kind-display-color block-kind-placeable-p
           block-kind-light-opacity block-kind-light-emission
           block-kind-surface-emission
           block-solid-p block-light-opacity block-light-emission
           block-surface-emission))

(defmethod block-face-tile ((entity block-entity) face)
  (block-face-tile (block-entity-material entity) face))

(deftype block-identity ()
  "Air, a static material, or an entity over one."
  '(or null block-kind block-entity))

;;; The material vocabulary is closed: *BLOCK-KINDS* is every material in the
;;; image, so it can be enumerated and shipped as a table of names.  Offset
;;; zero is air.  A peer or a save resolves such a table into a remap
;;; (RESOLVE-MATERIAL-VOCABULARY in persistence.lisp, #FTDOCV).

(defun material-vocabulary-table ()
  "Return the running material vocabulary as a fresh vector of names.
Element zero is :AIR; element N is the name of the material at offset N."
  (coerce (cons :air (mapcar #'block-kind-name *block-kinds*)) 'simple-vector))

(defun material-offset (material)
  "Return MATERIAL's offset in the running vocabulary; air is zero."
  (if (null material)
      0
      (let ((position (position material *block-kinds* :test #'eq)))
        (unless position
          (error "~S is not a material of this image's vocabulary." material))
        (1+ position))))

(defun material-at-offset (offset)
  "Return the material at OFFSET in the running vocabulary, NIL for air."
  (check-type offset (integer 0))
  (if (zerop offset)
      nil
      (or (nth (1- offset) *block-kinds*)
          (error "Offset ~D is outside the material vocabulary of ~D."
                 offset (1+ (length *block-kinds*))))))

(defun block-identity-offset (identity)
  "Return IDENTITY's material offset and its entity, or NIL for none.
The pair is the name of a block that fits on the wire."
  (values (material-offset (block-identity-material identity))
          (block-identity-entity identity)))

(defconstant +block-atlas-tile-size+ 16)

;;; Painted tiles fill a prefix of a renderer-owned atlas.  Capacity is a live
;;; policy rather than mesh meaning: REFRESH-BLOCK-ATLAS replaces textures when
;;; this changes, while vertices retain their mapping-scoped tile offsets.
(defparameter *block-atlas-tile-capacity* 128
  "How many tiles wide a newly materialized block atlas texture is.")

(defparameter *block-atlas-tile-domain*
  (domains:make-keyword-vocabulary-domain
   '(:grass-top :grass-side :dirt :stone :wood-side :wood-end :leaves
     :sand :snow :crystal :terminal :gravel :clay :mud :moss
     :cactus-side :cactus-end :cobblestone :stone-bricks :bricks :planks
     :sandstone :slate :turtle-carapace :turtle-skin :turtle-plastron
     :player-skin :player-sleeve :phone-body :phone-screen
     :tape-flange :reel-rim :film-flange :ball :water :lava
     :flowers-top
     :wool-red :wool-orange :wool-yellow :wool-lime :wool-light-blue
     :wool-blue :wool-purple :wool-pink :wool-white :wool-black
     :polished-stone :chiseled-stone :marble :marble-tiles :granite
     :basalt-top :basalt-side :limestone :mossy-stone-bricks
     :cracked-stone-bricks :terracotta :plaster :concrete :checker-floor
     :mosaic :blue-tiles :obsidian :roof-tiles :slate-shingles :thatch
     :dark-planks :birch-planks :parquet :timber-side :timber-end :wainscot
     :half-timber :bookshelf :crate :barrel-side :barrel-top :hay-top
     :hay-side :copper :verdigris :gold :iron-plate :tapestry :lantern
     :lit-window))
  "The replaceable interpretation of atlas tile identities as dense offsets.

Re-evaluating this definition constructs a new domain.  Existing offsets stay
closed by the old domain; atlas refresh and later publication explicitly adopt
the new one instead of pretending a vocabulary is materialized only once.")

(defun block-atlas-tile-count (&optional (domain *block-atlas-tile-domain*))
  (domains:domain-cardinality domain))

(defun block-atlas-tile-offset
    (tile &optional (domain *block-atlas-tile-domain*))
  "Return TILE's dense offset under the explicitly supplied atlas DOMAIN."
  (domains:keyword-vocabulary-offset domain tile))

(defun block-atlas-tile-at-offset
    (offset &optional (domain *block-atlas-tile-domain*))
  "Return the semantic tile identity at OFFSET under atlas DOMAIN."
  (domains:keyword-vocabulary-keyword domain offset))
(defconstant +block-atlas-texture-format+ :rgba8-unorm-srgb)
(defconstant +block-normal-atlas-texture-format+ :rgba8-unorm)

(defgeneric paint-block-atlas-relief (tile x y)
  (:documentation
   "Return the 0..255 surface height of atlas tile TILE at tile-local X,Y.

Like the colour, each named tile is one EQL method, so a live image can
re-sculpt a single material's micro-surface and rebuild both atlases without
touching the rest of the palette.

See #CHUKWD for why relief and normals are generated beside colour rather
than arriving as authored assets."))

(defun block-atlas-byte (value)
  (max 0 (min 255 (round value))))

(defun pack-block-atlas-rgba (red green blue)
  (logior (block-atlas-byte red)
          (ash (block-atlas-byte green) 8)
          (ash (block-atlas-byte blue) 16)
          #xff000000))

(defun block-atlas-variation (x y tile)
  "Fine colour grain modulated by TILE's shared procedural relief."
  (+ (- (mod (+ (* x 17) (* y 31)
                   (* (block-atlas-tile-offset tile) 43) (* x y 7))
                25)
           12)
     (round (- (paint-block-atlas-relief tile x y) 128) 12)))

(defun shaded-block-atlas-pixel (red green blue &optional (variation 0))
  (pack-block-atlas-rgba (+ red variation)
                         (+ green variation)
                         (+ blue variation)))

(defun block-atlas-brick-mortar-p (x y brick-width course-height)
  "Whether X,Y lies in staggered mortar for a regular masonry bond."
  (let* ((course (floor y course-height))
         (offset (if (oddp course) (floor brick-width 2) 0)))
    (or (zerop (mod y course-height))
        (zerop (mod (+ x offset) brick-width)))))

(defun block-atlas-plate-distance (x y width height &key (stagger-p t))
  "Return 0..1 distance from X,Y to the centre of its WIDTH by HEIGHT plate.

The same bond BLOCK-ATLAS-BRICK-MORTAR-P reads as a mask, read as a shape
instead: zero in the middle of a panel and one along its boundary, so a
plated surface can be both coloured and domed from one expression."
  (let* ((course (floor y height))
         (offset (if (and stagger-p (oddp course)) (floor width 2) 0))
         (u (mod (+ x offset) width))
         (v (mod y height))
         (half-u (/ (1- width) 2.0))
         (half-v (/ (1- height) 2.0)))
    (max (/ (abs (- u half-u)) half-u)
         (/ (abs (- v half-v)) half-v))))

(defgeneric paint-block-atlas-tile (tile x y)
  (:documentation
   "Return the packed RGBA pixel of atlas tile TILE at tile-local X,Y.

Each named tile is one EQL method, so a live image can repaint a single
material and rebuild the atlas without touching the rest of the palette."))

(defmethod paint-block-atlas-tile (tile x y)
  (declare (ignore x y))
  (error "Unknown block atlas tile ~S." tile))

(defmethod paint-block-atlas-tile ((tile (eql :grass-top)) x y)
  "Grass top."
  (shaded-block-atlas-pixel 97 142 71 (block-atlas-variation x y tile)))

(defmethod paint-block-atlas-tile ((tile (eql :grass-side)) x y)
  "Grass side: a green fringe over dirt."
  (let ((variation (block-atlas-variation x y tile)))
    (if (< y 4)
        (shaded-block-atlas-pixel 91 133 63 variation)
        (shaded-block-atlas-pixel 116 82 54 (round variation 2)))))

(defmethod paint-block-atlas-tile ((tile (eql :dirt)) x y)
  "Dirt."
  (shaded-block-atlas-pixel 118 84 56 (block-atlas-variation x y tile)))

(defmethod paint-block-atlas-tile ((tile (eql :stone)) x y)
  "Stone, with sparse bright flecks."
  (shaded-block-atlas-pixel
   116 121 125
   (+ (round (block-atlas-variation x y tile) 2)
      (if (zerop (mod (+ (* x 3) (* y 5)) 19)) 20 0))))

(defmethod paint-block-atlas-tile ((tile (eql :wood-side)) x y)
  "Wood bark, with vertical grain stripes."
  (shaded-block-atlas-pixel
   108 76 46
   (+ (round (block-atlas-variation x y tile) 3)
      (if (zerop (mod x 5)) 18 0))))

(defmethod paint-block-atlas-tile ((tile (eql :wood-end)) x y)
  "Wood end grain: concentric rings around the tile centre."
  (let* ((dx (- x 7.5))
         (dy (- y 7.5))
         (ring (mod (floor (+ (* dx dx) (* dy dy))) 18)))
    (shaded-block-atlas-pixel 124 92 56 (- ring 9))))

(defmethod paint-block-atlas-tile ((tile (eql :leaves)) x y)
  "Leaves: a strong checker so the canopy reads as foliage."
  (shaded-block-atlas-pixel
   57 112 59
   (+ (block-atlas-variation x y tile) (if (evenp (+ x y)) 8 -8))))

(defmethod paint-block-atlas-tile ((tile (eql :sand)) x y)
  "Sand, with sparse darker grains."
  (shaded-block-atlas-pixel
   172 157 122
   (+ (round (block-atlas-variation x y tile) 2)
      (if (zerop (mod (+ x (* y 3)) 13)) 13 0))))

(defmethod paint-block-atlas-tile ((tile (eql :snow)) x y)
  "Snow, with sparse glints."
  (shaded-block-atlas-pixel
   219 231 236
   (+ (round (block-atlas-variation x y tile) 3)
      (if (zerop (mod (+ (* x 5) (* y 7)) 23)) 14 0))))

(defmethod paint-block-atlas-tile ((tile (eql :crystal)) x y)
  "Blue crystal, with bright diagonal facets."
  (let* ((diagonal (abs (- x y)))
         (facet (if (or (<= diagonal 1)
                        (<= (abs (- (+ x y) 15)) 1))
                    42
                    0))
         (edge (if (or (zerop x) (zerop y)
                       (= x (1- +block-atlas-tile-size+))
                       (= y (1- +block-atlas-tile-size+)))
                   28
                   0))
         (variation (block-atlas-variation x y tile)))
    (pack-block-atlas-rgba
     (+ 72 (round variation 3) edge)
     (+ 176 (round variation 2) facet edge)
     (+ 235 variation facet edge))))

(defmethod paint-block-atlas-tile ((tile (eql :terminal)) x y)
  "Terminal graphite: a quiet face with a raised per-block bezel."
  (let* ((outer-edge
           (if (or (zerop x) (zerop y)
                   (= x (1- +block-atlas-tile-size+))
                   (= y (1- +block-atlas-tile-size+)))
               18
               0))
         (inner-edge
           (if (or (= x 1) (= y 1)
                   (= x (- +block-atlas-tile-size+ 2))
                   (= y (- +block-atlas-tile-size+ 2)))
               6
               0))
         (variation (round (block-atlas-variation x y tile) 5))
         (bezel (+ outer-edge inner-edge)))
    (pack-block-atlas-rgba
     (+ 18 variation bezel)
     (+ 25 variation bezel)
     (+ 36 variation bezel))))

(defmethod paint-block-atlas-tile ((tile (eql :gravel)) x y)
  "Gravel: mixed cool and warm stones."
  (let* ((grain (block-atlas-lattice-hash x y 111))
         (variation (+ (round (block-atlas-variation x y tile) 2)
                       (- (mod grain 43) 21))))
    (shaded-block-atlas-pixel 111 107 99 variation)))

(defmethod paint-block-atlas-tile ((tile (eql :clay)) x y)
  "Clay: cool compact earth with faint horizontal bands."
  (shaded-block-atlas-pixel
   146 158 163
   (+ (round (block-atlas-variation x y tile) 4)
      (case (mod y 6) (0 -7) (1 -3) (t 2)))))

(defmethod paint-block-atlas-tile ((tile (eql :mud)) x y)
  "Mud: dark wet clods with occasional glossy pockets."
  (let ((pocket (if (> (block-atlas-lattice-hash x y 132) 232) 20 0)))
    (shaded-block-atlas-pixel
     78 51 31 (+ pocket (round (block-atlas-variation x y tile) 2)))))

(defmethod paint-block-atlas-tile ((tile (eql :moss)) x y)
  "Moss: dense green cushions mottled across the face."
  (let ((clump (- (block-atlas-clump x y 141 4) 128)))
    (pack-block-atlas-rgba
     (+ 67 (round clump 8))
     (+ 115 (round clump 4))
     (+ 35 (round clump 10)))))

(defmethod paint-block-atlas-tile ((tile (eql :cactus-side)) x y)
  "Cactus side: vertical ribs dotted with pale spines."
  (let* ((rib (case (mod x 5) (0 -18) (1 8) (2 18) (3 8) (t -10)))
         (spine (if (zerop (mod (+ (* x 3) (* y 5)) 17)) 34 0)))
    (pack-block-atlas-rgba (+ 42 rib spine)
                           (+ 125 rib spine)
                           (+ 55 (round rib 2) spine))))

(defmethod paint-block-atlas-tile ((tile (eql :cactus-end)) x y)
  "Cactus top: a radial cut surface around a dark green rind."
  (let* ((dx (- x 7.5))
         (dy (- y 7.5))
         (radius (sqrt (+ (* dx dx) (* dy dy))))
         (rind (if (> radius 5.5) -35 0))
         (ring (round (* 7 (sin (* radius 2.3))))))
    (pack-block-atlas-rgba (+ 83 rind ring)
                           (+ 151 rind ring)
                           (+ 68 rind (round ring 2)))))

(defmethod paint-block-atlas-tile ((tile (eql :cobblestone)) x y)
  "Cobblestone: irregular grey stones divided by dark joints."
  (let* ((joint (or (zerop (mod (+ x (* 2 y)) 7))
                    (zerop (mod (+ (* 3 x) y) 13))))
         (variation (round (block-atlas-variation x y tile) 2)))
    (if joint
        (shaded-block-atlas-pixel 64 66 64 variation)
        (shaded-block-atlas-pixel 123 126 120 variation))))

(defmethod paint-block-atlas-tile ((tile (eql :stone-bricks)) x y)
  "Stone bricks in a pale staggered bond."
  (if (block-atlas-brick-mortar-p x y 8 5)
      (shaded-block-atlas-pixel 77 79 76)
      (shaded-block-atlas-pixel
       139 142 135 (round (block-atlas-variation x y tile) 3))))

(defmethod paint-block-atlas-tile ((tile (eql :bricks)) x y)
  "Fired red bricks with warm variation and deep mortar."
  (if (block-atlas-brick-mortar-p x y 8 5)
      (shaded-block-atlas-pixel 83 69 61)
      (shaded-block-atlas-pixel
       166 72 49 (round (block-atlas-variation x y tile) 2))))

(defmethod paint-block-atlas-tile ((tile (eql :planks)) x y)
  "Sawn planks with horizontal seams and wandering grain."
  (let ((seam (zerop (mod y 5)))
        (grain (round (* 9 (sin (/ (+ (* x 2) y) 2.4))))))
    (if seam
        (shaded-block-atlas-pixel 91 58 28)
        (shaded-block-atlas-pixel 170 116 58 grain))))

(defmethod paint-block-atlas-tile ((tile (eql :sandstone)) x y)
  "Cut sandstone with broad sediment bands."
  (let ((band (case (mod y 7) (0 -18) (1 -8) (5 7) (t 0))))
    (shaded-block-atlas-pixel
     205 178 111 (+ band (round (block-atlas-variation x y tile) 4)))))

(defmethod paint-block-atlas-tile ((tile (eql :slate)) x y)
  "Slate: dark blue-grey layers with fine pale cleavage lines."
  (let ((seam (or (zerop (mod y 5))
                  (and (zerop (mod y 3)) (> (mod (+ x y) 7) 4)))))
    (if seam
        (shaded-block-atlas-pixel 91 103 111)
        (shaded-block-atlas-pixel
         58 69 77 (round (block-atlas-variation x y tile) 4)))))

;;; Not every atlas tile is a material the player places.  The last three
;;; belong to the animals which walk over the terrain rather than to the
;;; terrain itself: a critter model is built from small textured boxes drawn by
;;; the ordinary block surface pipeline, so its hide is painted by exactly the
;;; same per-tile arithmetic as stone or moss.  See CRITTERS.LISP.

(defconstant +turtle-carapace-tile+ :turtle-carapace)
(defconstant +turtle-skin-tile+ :turtle-skin)
(defconstant +turtle-plastron-tile+ :turtle-plastron)

;;; A critter tile is stretched across a box face a fraction of a cell wide
;;; rather than tiled over a whole block, so its pattern is deliberately
;;; several times finer than a terrain material's: roughly three scutes across
;;; a shell rather than two plates across a wall.

(defconstant +turtle-scute-width+ 5)
(defconstant +turtle-scute-height+ 4)

(defmethod paint-block-atlas-tile ((tile (eql :turtle-carapace)) x y)
  "Turtle carapace: small staggered scutes with dark keratin joints."
  (let ((distance (block-atlas-plate-distance
                   x y +turtle-scute-width+ +turtle-scute-height+))
        (variation (round (block-atlas-variation x y tile) 3)))
    (if (block-atlas-brick-mortar-p
         x y +turtle-scute-width+ +turtle-scute-height+)
        (shaded-block-atlas-pixel 56 70 40 variation)
        (shaded-block-atlas-pixel
         84 108 50 (+ variation (round (* 22 (- 0.75 distance))))))))

(defmethod paint-block-atlas-tile ((tile (eql :turtle-skin)) x y)
  "Turtle skin: dark olive hide pebbled with paler flecks."
  (let ((pebble (- (block-atlas-clump x y 241 3) 128))
        (fleck (if (> (block-atlas-lattice-hash x y 242) 232) 34 0)))
    (pack-block-atlas-rgba (+ 98 (round pebble 5) fleck)
                           (+ 116 (round pebble 4) fleck)
                           (+ 56 (round pebble 7) (round fleck 2)))))

(defun turtle-plastron-seam-p (x y)
  "Whether X,Y lies in the straight seam between two belly plates."
  (or (zerop (mod x 6)) (zerop (mod y 5))))

(defmethod paint-block-atlas-tile ((tile (eql :turtle-plastron)) x y)
  "Turtle plastron: pale horn plates in a straight, unstaggered bond."
  (let ((variation (round (block-atlas-variation x y tile) 4)))
    (if (turtle-plastron-seam-p x y)
        (shaded-block-atlas-pixel 148 130 88 variation)
        (shaded-block-atlas-pixel 202 188 132 variation))))

;;; Colour is only half of what a material looks like.  The other half is its
;;; micro-surface: whether it is granular, grooved, tufted, or faceted.  The
;;; normal atlas carries that as a height field and the unit normal derived
;;; from it, painted by the same per-tile arithmetic that paints the colour.
;;; The block shader reads that normal directly to perturb its shading normal.

(defun block-atlas-lattice-hash (x y salt)
  "A small deterministic hash of one integer lattice site into 0..255."
  (let ((value (+ (* x 374761393) (* y 668265263) (* salt 2654435761))))
    (setf value (logand (logxor value (ash value -13)) #xffffffff))
    (setf value (logand (* value 1274126177) #xffffffff))
    (ldb (byte 8 13) value)))

(defun block-atlas-clump (x y salt period)
  "Smooth 0..255 clumping at PERIOD, so a material can read as tufted."
  (let* ((cx (floor x period))
         (cy (floor y period))
         (fx (/ (mod x period) (float period)))
         (fy (/ (mod y period) (float period)))
         (sx (* fx fx (- 3.0 (* 2.0 fx))))
         (sy (* fy fy (- 3.0 (* 2.0 fy))))
         (a (block-atlas-lattice-hash cx cy salt))
         (b (block-atlas-lattice-hash (1+ cx) cy salt))
         (c (block-atlas-lattice-hash cx (1+ cy) salt))
         (d (block-atlas-lattice-hash (1+ cx) (1+ cy) salt)))
    (round (+ (* (+ a (* (- b a) sx)) (- 1.0 sy))
              (* (+ c (* (- d c) sx)) sy)))))

(defmethod paint-block-atlas-relief (tile x y)
  "A plausible default: fine grain, so a new material is never dead flat."
  (+ 128
     (- (ash (block-atlas-lattice-hash
              x y (+ 91 (block-atlas-tile-offset tile)))
             -2)
        32)))

(defmethod paint-block-atlas-relief ((tile (eql :grass-top)) x y)
  "Grass top: blades clumped into tufts."
  (block-atlas-byte
   (+ (* 0.62 (block-atlas-clump x y 3 4))
      (* 0.38 (block-atlas-lattice-hash x y 11)))))

(defmethod paint-block-atlas-relief ((tile (eql :grass-side)) x y)
  "Grass side: a ragged fringe over dirt clods."
  (if (< y 5)
      (block-atlas-byte
       (+ 60 (* 0.75 (block-atlas-lattice-hash x y 12))
          (* 40 (- 4 y))))
      (block-atlas-byte (* 0.85 (block-atlas-clump x y 13 5)))))

(defmethod paint-block-atlas-relief ((tile (eql :dirt)) x y)
  "Dirt: rounded clods with grit between them."
  (block-atlas-byte
   (+ (* 0.70 (block-atlas-clump x y 21 5))
      (* 0.30 (block-atlas-lattice-hash x y 22)))))

(defmethod paint-block-atlas-relief ((tile (eql :stone)) x y)
  "Stone: granular, cut by a couple of shallow cracks."
  (let ((crack (if (or (zerop (mod (+ (* x 3) y) 11))
                       (zerop (mod (+ x (* y 5)) 13)))
                   -70
                   0)))
    (block-atlas-byte
     (+ 150 crack
        (* 0.45 (- (block-atlas-lattice-hash x y 31) 128))
        (* 0.40 (- (block-atlas-clump x y 32 4) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :wood-side)) x y)
  "Wood bark: deep vertical grooves with grain between them."
  (let ((groove (case (mod x 5) (0 -80) (1 -30) (4 -25) (t 20))))
    (block-atlas-byte
     (+ 150 groove (* 0.30 (- (block-atlas-lattice-hash x y 41) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :wood-end)) x y)
  "Wood end grain: raised concentric rings."
  (let* ((dx (- x 7.5))
         (dy (- y 7.5))
         (ring (mod (floor (+ (* dx dx) (* dy dy))) 18)))
    (block-atlas-byte
     (+ 128 (* 7 (- ring 9))
        (* 0.20 (- (block-atlas-lattice-hash x y 51) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :leaves)) x y)
  "Leaves: overlapping lobes with gaps between them."
  (block-atlas-byte
   (+ (* 0.80 (block-atlas-clump x y 61 4))
      (* 0.35 (block-atlas-lattice-hash x y 62))
      (if (evenp (+ x y)) 18 -18))))

(defmethod paint-block-atlas-relief ((tile (eql :sand)) x y)
  "Sand: fine wind ripples over a soft dune."
  (block-atlas-byte
   (+ 128
      (* 26 (sin (/ (+ x (* 0.6 y)) 1.7)))
      (* 0.45 (- (block-atlas-clump x y 71 6) 128))
      (* 0.18 (- (block-atlas-lattice-hash x y 72) 128)))))

(defmethod paint-block-atlas-relief ((tile (eql :snow)) x y)
  "Snow: soft drifts with the odd crystal glint standing proud."
  (block-atlas-byte
   (+ (* 0.80 (block-atlas-clump x y 81 6))
      (* 0.20 (block-atlas-lattice-hash x y 82))
      (if (zerop (mod (+ (* x 5) (* y 7)) 23)) 60 0))))

(defmethod paint-block-atlas-relief ((tile (eql :crystal)) x y)
  "Crystal: sharp faceted planes meeting along the tile diagonals."
  (let ((diagonal (abs (- x y)))
        (anti (abs (- (+ x y) 15))))
    (block-atlas-byte
     (+ 110 (* 9 (- 8 (min diagonal 8))) (* 6 (- 8 (min anti 8)))))))

(defmethod paint-block-atlas-relief ((tile (eql :terminal)) x y)
  "Terminal graphite: flat glass inside a raised per-block bezel."
  (let ((edge (min x y (- +block-atlas-tile-size+ 1 x)
                   (- +block-atlas-tile-size+ 1 y))))
    (block-atlas-byte
     (+ 96 (* 55 (max 0 (- 2 edge)))
        (* 0.10 (- (block-atlas-lattice-hash x y 101) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :gravel)) x y)
  "Gravel: sharply varying grains at nearly every texel."
  (block-atlas-byte
   (+ 112 (* 0.70 (- (block-atlas-lattice-hash x y 111) 96)))))

(defmethod paint-block-atlas-relief ((tile (eql :clay)) x y)
  "Clay: compressed layers with very little loose grain."
  (block-atlas-byte
   (+ 132 (case (mod y 6) (0 -24) (1 -9) (t 4))
      (* 0.08 (- (block-atlas-lattice-hash x y 121) 128)))))

(defmethod paint-block-atlas-relief ((tile (eql :mud)) x y)
  "Mud: rounded wet clods interrupted by sunken pockets."
  (let ((pocket (if (> (block-atlas-lattice-hash x y 132) 232) -70 0)))
    (block-atlas-byte
     (+ 132 pocket (* 0.42 (- (block-atlas-clump x y 131 5) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :moss)) x y)
  "Moss: soft overlapping cushions."
  (block-atlas-byte
   (+ 112 (* 0.62 (block-atlas-clump x y 141 4))
      (* 0.14 (- (block-atlas-lattice-hash x y 142) 128)))))

(defmethod paint-block-atlas-relief ((tile (eql :cactus-side)) x y)
  "Cactus side: strong vertical ribs with standing spines."
  (block-atlas-byte
   (+ 118 (case (mod x 5) (0 -55) (1 5) (2 48) (3 5) (t -28))
      (if (zerop (mod (+ (* x 3) (* y 5)) 17)) 70 0))))

(defmethod paint-block-atlas-relief ((tile (eql :cactus-end)) x y)
  "Cactus top: gently domed flesh inside a lower rind."
  (let* ((dx (- x 7.5))
         (dy (- y 7.5))
         (radius (sqrt (+ (* dx dx) (* dy dy)))))
    (block-atlas-byte (+ 178 (- (* radius 8))
                         (if (> radius 5.5) -35 0)))))

(defmethod paint-block-atlas-relief ((tile (eql :cobblestone)) x y)
  "Cobblestone: proud stones separated by recessed irregular joints."
  (if (or (zerop (mod (+ x (* 2 y)) 7))
          (zerop (mod (+ (* 3 x) y) 13)))
      48
      (block-atlas-byte
       (+ 158 (* 0.28 (- (block-atlas-clump x y 171 4) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :stone-bricks)) x y)
  "Stone bricks: shallow-cut mortar around worn faces."
  (if (block-atlas-brick-mortar-p x y 8 5)
      54
      (block-atlas-byte
       (+ 157 (* 0.16 (- (block-atlas-lattice-hash x y 181) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :bricks)) x y)
  "Fired bricks: deeper joints and rougher faces than stone masonry."
  (if (block-atlas-brick-mortar-p x y 8 5)
      42
      (block-atlas-byte
       (+ 164 (* 0.26 (- (block-atlas-lattice-hash x y 191) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :planks)) x y)
  "Planks: recessed seams over gently ridged grain."
  (if (zerop (mod y 5))
      45
      (block-atlas-byte
       (+ 145 (* 18 (sin (/ (+ (* x 2) y) 2.4)))))))

(defmethod paint-block-atlas-relief ((tile (eql :sandstone)) x y)
  "Sandstone: broad sediment layers with granular faces."
  (block-atlas-byte
   (+ 136 (case (mod y 7) (0 -42) (1 -18) (5 14) (t 0))
      (* 0.14 (- (block-atlas-lattice-hash x y 211) 128)))))

(defmethod paint-block-atlas-relief ((tile (eql :slate)) x y)
  "Slate: thin raised sheets divided by sharp cleavage."
  (if (or (zerop (mod y 5))
          (and (zerop (mod y 3)) (> (mod (+ x y) 7) 4)))
      68
      (block-atlas-byte
       (+ 151 (* 0.12 (- (block-atlas-lattice-hash x y 221) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :turtle-carapace)) x y)
  "Turtle carapace: each scute domes up out of the joint around it."
  (let ((distance (block-atlas-plate-distance
                   x y +turtle-scute-width+ +turtle-scute-height+)))
    (block-atlas-byte
     (+ (if (block-atlas-brick-mortar-p
             x y +turtle-scute-width+ +turtle-scute-height+)
            58
            (+ 158 (* 52 (- 0.75 distance))))
        (* 0.10 (- (block-atlas-lattice-hash x y 231) 128))))))

(defmethod paint-block-atlas-relief ((tile (eql :turtle-skin)) x y)
  "Turtle skin: small tight pebbles all over the hide."
  (block-atlas-byte
   (+ 118 (* 0.34 (- (block-atlas-clump x y 241 3) 128))
      (* 0.22 (- (block-atlas-lattice-hash x y 243) 128)))))

(defmethod paint-block-atlas-relief ((tile (eql :turtle-plastron)) x y)
  "Turtle plastron: flat belly plates with narrow sunken seams."
  (block-atlas-byte
   (+ (if (turtle-plastron-seam-p x y) 72 150)
      (* 0.09 (- (block-atlas-lattice-hash x y 251) 128)))))

;;; The player's own body and what it holds are drawn the same way as the
;;; animals -- textured boxes on the block surface pipeline -- and paint their
;;; hide, sleeve, and gadgets from the same atlas.  See BODY.LISP.

(defconstant +player-skin-tile+ :player-skin)
(defconstant +player-sleeve-tile+ :player-sleeve)
(defconstant +phone-body-tile+ :phone-body)
(defconstant +phone-screen-tile+ :phone-screen)

(defmethod paint-block-atlas-tile ((tile (eql :player-skin)) x y)
  "Player skin: warm hide with the faintest knuckle mottling."
  (let ((pebble (- (block-atlas-clump x y 261 4) 128)))
    (pack-block-atlas-rgba (+ 214 (round pebble 9))
                           (+ 166 (round pebble 8))
                           (+ 132 (round pebble 8)))))

(defmethod paint-block-atlas-tile ((tile (eql :player-sleeve)) x y)
  "Player sleeve: a knitted teal cuff, ribbed along the arm."
  (let ((rib (if (evenp (floor x 2)) 6 -6))
        (variation (round (block-atlas-variation x y tile) 4)))
    (shaded-block-atlas-pixel 44 112 118 (+ rib variation))))

(defmethod paint-block-atlas-tile ((tile (eql :phone-body)) x y)
  "Phone body: matte dark metal, one even tone with no visible grain."
  (declare (ignore x y))
  (pack-block-atlas-rgba 34 35 39))

(defun phone-screen-icon-p (x y)
  "Whether X,Y lies on one of the app icons in the phone screen's grid.

The tile is stretched over the whole screen, so its sixteen rows are the
screen's height: a status bar along the top row, three rows of four icons,
and a dock row at the bottom."
  (and (>= y 3) (< y 13)
       (let ((column (mod x 4)) (row (mod (- y 3) 3)))
         (and (>= column 1) (< column 3) (< row 2)))))

(defmethod paint-block-atlas-tile ((tile (eql :phone-screen)) x y)
  "Phone screen: a lit wallpaper gradient with a grid of little app icons."
  (cond ((= y 0)
         (shaded-block-atlas-pixel 236 236 240))
        ((= y 15)
         (shaded-block-atlas-pixel 60 66 92))
        ((phone-screen-icon-p x y)
         (let ((hue (block-atlas-lattice-hash (floor x 4) (floor y 3) 291)))
           (pack-block-atlas-rgba (+ 120 (mod hue 120))
                                  (+ 110 (mod (* 3 hue) 130))
                                  (+ 150 (mod (* 7 hue) 100)))))
        (t
         (pack-block-atlas-rgba (+ 30 (* 2 y))
                                (+ 70 (* 4 y))
                                (+ 150 (* 5 y))))))

(defmethod paint-block-atlas-relief ((tile (eql :player-skin)) x y)
  "Player skin: soft, barely textured."
  (block-atlas-byte
   (+ 128 (* 0.10 (- (block-atlas-clump x y 261 4) 128)))))

(defmethod paint-block-atlas-relief ((tile (eql :player-sleeve)) x y)
  "Player sleeve: knitted ribs along the arm."
  (block-atlas-byte (if (evenp (floor x 2)) 150 106)))

(defmethod paint-block-atlas-relief ((tile (eql :phone-body)) x y)
  "Phone body: bead-blasted flat, the least relief a tile is allowed."
  (+ 128 (mod (block-atlas-lattice-hash x y 283) 2)))

(defmethod paint-block-atlas-relief ((tile (eql :phone-screen)) x y)
  "Phone screen: glass, flat but for the faintest bow across the pane."
  (+ 126 (floor (+ x y) 8)))

;;; ---------------------------------------------------------------------
;;; The tape: a film reel, drawn flange-on and rim-on.

(defun reel-radius (x y)
  "Distance of texel X,Y from the tile's centre, in texels."
  (let ((dx (- x 7.5)) (dy (- y 7.5)))
    (sqrt (+ (* dx dx) (* dy dy)))))

(defun reel-spoke-p (x y)
  "Whether X,Y lies on one of the three flange spokes laid over the film."
  (let* ((dx (- x 7.5)) (dy (- y 7.5))
         (angle (atan dy dx)))
    (loop for spoke in '(1.5708 3.6652 -0.5236)
          for difference = (abs (- (mod (+ (- angle spoke) pi) (* 2 pi)) pi))
          thereis (< (* difference (sqrt (+ (* dx dx) (* dy dy)))) 0.9))))

(defun paint-reel-flange (x y label-p)
  "A reel flange: dark corners, a bright rim, wound film showing between
three spokes, a hub with a spindle.  LABEL-P paints a paper label on the
film."
  (let ((r (reel-radius x y))
        (grain (block-atlas-variation x y :tape-flange)))
    (cond ((> r 7.6)
           ;; The canister the reel sits in.
           (shaded-block-atlas-pixel 44 42 40 (round grain 4)))
          ((> r 6.6)
           (shaded-block-atlas-pixel 168 166 158 (round grain 3)))
          ((> r 2.4)
           (cond ((reel-spoke-p x y)
                  (shaded-block-atlas-pixel 128 126 120 (round grain 3)))
                 ((and label-p (< (abs (- y 7.5)) 1.6) (> x 8))
                  (shaded-block-atlas-pixel 226 214 178 (round grain 6)))
                 (t
                  ;; Wound film: dark sepia, faint concentric rings.
                  (shaded-block-atlas-pixel 62 44 32
                                            (+ (round grain 4)
                                               (if (evenp (round r)) 6 -6))))))
          ((> r 1.1)
           (shaded-block-atlas-pixel 150 148 140 (round grain 4)))
          (t
           (shaded-block-atlas-pixel 30 30 30 0)))))

(defmethod paint-block-atlas-tile ((tile (eql :tape-flange)) x y)
  "Tape flange: an empty reel, film wound dark behind its windows."
  (paint-reel-flange x y nil))

(defmethod paint-block-atlas-tile ((tile (eql :reel-rim)) x y)
  "Reel rim: two bright flanges with the wound film's edge between them."
  (let ((grain (block-atlas-variation x y :reel-rim)))
    (cond ((or (< y 2) (> y 13))
           (shaded-block-atlas-pixel 168 166 158 (round grain 3)))
          ((or (= y 2) (= y 13))
           (shaded-block-atlas-pixel 96 94 90 (round grain 4)))
          (t
           ;; The film's edge, striated along the winding.
           (shaded-block-atlas-pixel 58 42 30
                                     (+ (round grain 4)
                                        (if (evenp x) 5 -5)))))))

(defmethod paint-block-atlas-tile ((tile (eql :film-flange)) x y)
  "Film flange: a loaded reel with a paper label across the film."
  (paint-reel-flange x y t))

(defmethod paint-block-atlas-relief ((tile (eql :tape-flange)) x y)
  "Tape flange: the rim and hub stand proud, the windows sink."
  (let ((r (reel-radius x y)))
    (cond ((> r 7.6) 96)
          ((> r 6.6) 176)
          ((reel-spoke-p x y) 160)
          ;; The film's winding, a faint spiral of ridges.
          ((> r 2.4) (+ 100 (if (evenp (+ x y)) 6 0)))
          ((> r 1.1) 168)
          (t 60))))

(defmethod paint-block-atlas-relief ((tile (eql :reel-rim)) x y)
  "Reel rim: flanges proud, the film between them lower and ribbed."
  (cond ((or (< y 2) (> y 13)) 176)
        ((or (= y 2) (= y 13)) 130)
        (t (if (evenp x) 110 104))))

(defmethod paint-block-atlas-relief ((tile (eql :film-flange)) x y)
  (paint-block-atlas-relief :tape-flange x y))

;;; The birthday meadow's blooming grass.  One tile: the grass top scattered
;;; with small four-petal flowers.  Each bloom belongs to one 4x4 texel cell,
;;; so blooms never collide and the tiling stays unobtrusive.

(defun flowers-top-bloom (x y)
  "Return the bloom part covering texel X,Y, or NIL for plain grass.

Each 4x4 cell may host one five-texel flower: four petals around a warm
centre, jittered inside its cell and coloured per cell."
  (let* ((cell-x (floor x 4))
         (cell-y (floor y 4))
         (gate (block-atlas-lattice-hash cell-x cell-y 311)))
    (when (> gate 112)
      (let* ((jitter (block-atlas-lattice-hash cell-x cell-y 313))
             (bloom-x (+ (* cell-x 4) 1 (mod jitter 2)))
             (bloom-y (+ (* cell-y 4) 1 (mod (ash jitter -2) 2)))
             (distance (+ (abs (- x bloom-x)) (abs (- y bloom-y)))))
        (cond ((zerop distance) :center)
              ((= distance 1)
               (case (mod (block-atlas-lattice-hash cell-x cell-y 317) 4)
                 (0 :pink) (1 :white) (2 :violet) (t :blue))))))))

(defmethod paint-block-atlas-tile ((tile (eql :flowers-top)) x y)
  "Blooming grass top: little bright flowers over the meadow green."
  (case (flowers-top-bloom x y)
    (:center (pack-block-atlas-rgba 246 208 96))
    (:pink (pack-block-atlas-rgba 236 132 178))
    (:white (pack-block-atlas-rgba 240 242 234))
    (:violet (pack-block-atlas-rgba 172 132 226))
    (:blue (pack-block-atlas-rgba 120 158 236))
    (t (shaded-block-atlas-pixel 97 142 71 (block-atlas-variation x y tile)))))

(defmethod paint-block-atlas-relief ((tile (eql :flowers-top)) x y)
  "Blooming grass top: the grass top's tufts, each flower standing proud."
  (block-atlas-byte
   (+ (* 0.55 (block-atlas-clump x y 3 4))
      (* 0.33 (block-atlas-lattice-hash x y 11))
      (if (flowers-top-bloom x y) 40 0))))

;;; Wool is one knit texture in ten colours.  The colour list is the data;
;;; each tile is still its own EQL method, like every other material.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *wool-colours*
    '((:wool-red 176 46 38)
      (:wool-orange 236 124 30)
      (:wool-yellow 246 204 52)
      (:wool-lime 118 188 40)
      (:wool-light-blue 70 172 222)
      (:wool-blue 54 70 170)
      (:wool-purple 128 54 178)
      (:wool-pink 238 146 178)
      (:wool-white 232 234 232)
      (:wool-black 30 30 36))
    "Each wool tile and its base sRGB colour, 0..255."))

(defun paint-wool-pixel (tile red green blue x y)
  "Knit wool: rows of small V stitches with a soft fibre grain."
  (let* ((stitch (if (= (mod (+ x (if (oddp (floor y 2)) 2 0)) 4) 0) -16 0))
         (row (if (zerop (mod y 2)) 4 -4))
         (fibre (round (- (block-atlas-lattice-hash x y
                                                    (block-atlas-tile-offset
                                                     tile))
                          128)
                       24)))
    (shaded-block-atlas-pixel red green blue (+ stitch row fibre))))

(defun wool-relief (x y)
  "Wool: puffy rows of stitches between shallow furrows."
  (block-atlas-byte
   (+ 150
      (if (= (mod (+ x (if (oddp (floor y 2)) 2 0)) 4) 0) -40 0)
      (if (zerop (mod y 2)) 12 -12)
      (* 0.12 (- (block-atlas-lattice-hash x y 207) 128)))))

(macrolet ((define-wool-tiles ()
             `(progn
                ,@(loop for (tile red green blue) in *wool-colours*
                        collect
                        `(defmethod paint-block-atlas-tile
                             ((tile (eql ,tile)) x y)
                           (paint-wool-pixel tile ,red ,green ,blue x y))
                        collect
                        `(defmethod paint-block-atlas-relief
                             ((tile (eql ,tile)) x y)
                           (wool-relief x y))))))
  (define-wool-tiles))

(defun make-block-texture-atlas ()
  "Return the little world's horizontal RGBA8 atlas as packed pixel words.

RGB is the material's procedural colour and A is opaque coverage.  The
array spans the full tile capacity; tiles past the painted count stay
zero, waiting for a material to claim them."
  (let* ((domain *block-atlas-tile-domain*)
         (*block-atlas-tile-domain* domain)
         (count (block-atlas-tile-count domain))
         (width (* +block-atlas-tile-size+ *block-atlas-tile-capacity*))
         (pixels (make-array (list +block-atlas-tile-size+ width)
                             :element-type '(unsigned-byte 32))))
    (assert (<= count *block-atlas-tile-capacity*))
    (dotimes (y +block-atlas-tile-size+)
      (dotimes (offset count)
        (let ((tile (block-atlas-tile-at-offset offset domain)))
          (dotimes (x +block-atlas-tile-size+)
            (setf (aref pixels y (+ x (* offset +block-atlas-tile-size+)))
                  (paint-block-atlas-tile tile x y))))))
    pixels))

(defun block-atlas-relief-at (tile x y)
  "Read TILE's relief with coordinates clamped to its own boundary."
  (paint-block-atlas-relief
   tile
   (max 0 (min (1- +block-atlas-tile-size+) x))
   (max 0 (min (1- +block-atlas-tile-size+) y))))

(defun pack-block-atlas-normal (x y z height)
  "Pack a signed tangent-space normal and its source HEIGHT into RGBA8."
  ;; PACK-BLOCK-ATLAS-RGBA supplies opaque alpha; replace it with the
  ;; inspectable height after reusing its channel encoding.
  (logior (logand (pack-block-atlas-rgba (* (+ x 1.0) 127.5)
                                         (* (+ y 1.0) 127.5)
                                         (* (+ z 1.0) 127.5))
                  #x00ffffff)
          (ash (block-atlas-byte height) 24)))

(defun paint-block-atlas-normal (tile x y)
  "Return TILE's packed tangent-space normal at X,Y.

The normal is the central difference of the exact procedural relief painted
beside the colour.  Boundary reads clamp to the tile, so neither the generated
map nor later texture filtering can borrow a neighbouring material's shape."
  (let* ((height (block-atlas-relief-at tile x y))
         (dx (* 1.15
                (/ (- (block-atlas-relief-at tile (1- x) y)
                      (block-atlas-relief-at tile (1+ x) y))
                   255.0)))
         (dy (* 1.15
                (/ (- (block-atlas-relief-at tile x (1- y))
                      (block-atlas-relief-at tile x (1+ y)))
                   255.0)))
         (length (sqrt (+ (* dx dx) (* dy dy) 1.0))))
    (pack-block-atlas-normal (/ dx length) (/ dy length) (/ length) height)))

(defun make-block-normal-atlas ()
  "Return the relief-correlated tangent-space normal atlas as packed RGBA8.

RGB is a linear encoded unit normal and A is the procedural height from which
it was derived.  This is a derived materialization, not an authored asset."
  (let* ((domain *block-atlas-tile-domain*)
         (*block-atlas-tile-domain* domain)
         (count (block-atlas-tile-count domain))
         (width (* +block-atlas-tile-size+ *block-atlas-tile-capacity*))
         (pixels (make-array (list +block-atlas-tile-size+ width)
                             :element-type '(unsigned-byte 32))))
    (assert (<= count *block-atlas-tile-capacity*))
    (dotimes (y +block-atlas-tile-size+)
      (dotimes (offset count)
        (let ((tile (block-atlas-tile-at-offset offset domain)))
          (dotimes (x +block-atlas-tile-size+)
            (setf (aref pixels y (+ x (* offset +block-atlas-tile-size+)))
                  (paint-block-atlas-normal tile x y))))))
    pixels))
