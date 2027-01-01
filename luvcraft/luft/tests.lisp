;;;; Luvcraft on Luft against Luvcraft itself: the same seed, read through
;;;; Luvcraft's own streaming load path, must raise the same cells in Luft.

(defpackage #:luvcraft.luft.tests
  (:use #:cl)
  (:import-from #:parachute #:define-test #:true #:false #:is)
  (:local-nicknames (#:game #:luvcraft.luft)
                    (#:terrain #:luft.terrain)))

(in-package #:luvcraft.luft.tests)

(define-test palette-reload-preserves-open-world-materials
  (let* ((original (game::make-luvcraft-palette))
         (refreshed (game::make-luvcraft-palette original))
         (block (luvcraft:block-kind-named :yellow-wool))
         (before (game:block-placement block original))
         (after (game:block-placement block refreshed)))
    (is eq before after)
    (true (luv.domains:identity-vocabulary-offset (game:luvcraft-palette-vocabulary original) after nil))))

(define-test distinctive-materials-reach-the-renderer-descriptors
  (let* ((palette game:*luvcraft-palette*)
         (vocabulary (game:luvcraft-palette-vocabulary palette))
         (words (terrain:compile-terrain-material-descriptors vocabulary)))
    ;; These are the wire codes consumed by the fixed star shader, not just
    ;; palette annotations.  All fit the existing two descriptor rows.
    (loop for (name relief pattern) in
            '((:hay-bale 10 12) (:thatch 10 0) (:cactus 11 0)
              (:iron-plate 12 8) (:terminal 8 0) (:urbit 8 0)
              (:tape 12 0) (:film 12 0) (:tapestry 9 11)
              (:fountain 8 0) (:lava-spring 8 0) (:marble 8 14) (:granite 2 15))
          for placement = (find name (luv.domains:identity-vocabulary-members vocabulary)
                                :key #'terrain:material-placement-name)
          for row = (* 8 (1+ (luv.domains:identity-vocabulary-offset
                             vocabulary placement)))
          do (is = relief (ldb (byte 4 0) (aref words (+ row 3))))
             (is = pattern (ldb (byte 4 0) (aref words (+ row 4)))))))

(define-test object-materials-use-fixture-bodies
  (let ((placements (luv.domains:identity-vocabulary-members
                     (game:luvcraft-palette-vocabulary game:*luvcraft-palette*))))
    (loop for (name body) in
            '((:barrel :barrel) (:crate :crate)
              (:tape :reel) (:film :reel)
              (:terminal :screen) (:urbit :screen)
              (:fountain :fountain) (:lava-spring :lava-spring)
              (:iron-plate :none) (:blue-wool :none))
          for placement = (find name placements :key #'terrain:material-placement-name)
          do (is eq body (terrain:material-kind-body
                          (terrain:material-placement-kind placement))))))

(defun luvcraft-oracle-world (little height edits chunk-keys)
  "A Luvcraft world over LITTLE whose CHUNK-KEYS were loaded as Luvcraft streams them."
  (let ((world (luvcraft::make-block-world :chunk-height height :source little)))
    (loop for (block x y z) in edits
          do (luvcraft::record-block-edit
              (luvcraft:little-world-source-edits little) block x y z))
    (dolist (key chunk-keys world)
      (let* ((request (luvcraft::make-block-chunk-load-request little world key 1 0))
             (payload (luv.production:perform-production-request request)))
        (destructuring-bind (x y z) key
          (luvcraft::install-world-chunk-storage
           world x y z (luvcraft::block-chunk-load-payload-content payload)))))))

(defun compare-luft-chunk (seed relief height luft-key edits
                           &key (class 'luvcraft:little-world-source))
  "Count cells of Luft chunk LUFT-KEY that differ from Luvcraft's world."
  (let* ((offset 1024)
         (keys (let ((x0 (floor (- (luft:chunk-origin-x luft-key) offset) 16))
                     (z0 (floor (- (luft:chunk-origin-y luft-key) offset) 16)))
                 (loop for i below 4
                       nconc (loop for j below 4
                                   collect (list (+ x0 i) 0 (+ z0 j))))))
         (world (luvcraft-oracle-world
                 (make-instance class :seed seed :relief relief)
                 height edits keys))
         (little (luvcraft:block-world-source world))
         (source (game::little-world-luft-source little height :offset offset))
         (chunk (terrain:materialize-world-source-chunk
                 source luft-key 1
                 :edits (terrain:capture-world-source-chunk-edits source luft-key)))
         (materials (terrain::resident-cell-chunk-material-cells chunk))
         (fibers (terrain::resident-cell-chunk-fibers chunk))
         (vocabulary (terrain:world-source-material-vocabulary source))
         (domain (terrain:world-source-domain source))
         (differences 0) (solid 0))
    (dolist (key keys)
      (destructuring-bind (cx cy cz) key
        (declare (ignore cy))
        (dotimes (lx 16)
          (dotimes (lz 16)
            (dotimes (y height)
              (let* ((x (+ (* cx 16) lx)) (z (+ (* cz 16) lz))
                     (block (luvcraft::world-block-at world x y z))
                     (site (luft:make-site domain (+ x offset) (+ z offset) y
                                           luft:+cell-extent+ 1))
                     (offset-code (terrain:material-chunk-at materials site))
                     (placement
                       (and offset-code
                            (luv.domains:identity-vocabulary-member
                             vocabulary offset-code))))
                (when block (incf solid))
                (unless (and (eq placement (game:block-placement block))
                             (= (if block 1 0)
                                (luft:fibers-cell-bit
                                 fibers (+ x offset) (+ z offset) y)))
                  (incf differences))))))))
    (values differences solid (terrain:material-chunk-count materials))))

(define-test alpine-chunks-match-luvcraft-cell-for-cell
  ;; Two Luft chunks: one at Luvcraft's origin, one in rough ground.
  (dolist (origin '((1024 1024) (1216 896)))
    (multiple-value-bind (differences solid count)
        (compare-luft-chunk 5 :alpine 64
                            (luft:chunk-key-at (first origin) (second origin))
                            nil)
      (is = 0 differences)
      ;; The comparison saw real ground, and Luft holds nothing else.
      (true (< 20000 solid))
      (is = solid count))))

(define-test meadow-edits-replay-like-a-luvcraft-save
  ;; A short meadow world, as the oldest saves are, with negative coordinates,
  ;; a placed block, a carved one, and a placed block above the ground.
  (let ((edits (list (list luvcraft::*planks-block* -20 6 -30)
                     (list nil -21 3 -30)
                     (list luvcraft::*crystal-block* -22 12 -31))))
    (multiple-value-bind (differences solid count)
        (compare-luft-chunk 121 :meadow 16 (luft:chunk-key-at 960 960) edits)
      (is = 0 differences)
      (true (< 10000 solid))
      (is = solid count))))

(define-test the-palette-keeps-luvcraft-faces-and-light
  (flet ((kind (name)
           (luft.terrain:material-placement-kind
            (game:block-placement (luvcraft:block-kind-named name)))))
    (destructuring-bind (red green blue) (terrain::material-kind-top-tone (kind :grass))
      (true (> green red)) (true (> green blue)))
    ;; A grass block's bottom is dirt, redder than its top.
    (true (> (first (terrain::material-kind-bottom-tone (kind :grass)))
             (second (terrain::material-kind-bottom-tone (kind :grass)))))
    (true (plusp (reduce #'max (terrain::material-kind-light-emission (kind :crystal)))))
    (is equal '(0 0 0) (terrain::material-kind-light-emission (kind :stone)))))

(define-test old-buildings-keep-their-pigments-and-scalar-lights
  (dolist (block luvcraft::*block-kinds*)
    (let* ((kind (terrain:material-placement-kind (game:block-placement block)))
           (level (luvcraft::block-kind-light-emission block)))
      ;; Hue belongs to the old shader's warm response, not to the emitter's
      ;; display colour. Cyan crystal must illuminate white wool warmly.
      (is equal (case (luvcraft:block-kind-name block)
                  (:disco-lamp '(15 5 12))
                  (:disco-ball '(6 11 13))
                  (otherwise (make-list 3 :initial-element level)))
          (terrain::material-kind-light-emission kind))))
  (dolist (name '(:polished-stone :white-wool :black-wool :wood))
    (let ((block (luvcraft:block-kind-named name)))
      (is equalp (game::atlas-face-tone block :side) (game::block-face-tone block :side))))
  (let* ((block luvcraft::*bricks-block*)
         (kind (terrain:material-placement-kind (game:block-placement block)))
         (pattern (terrain:material-kind-pattern kind)))
    ;; Mortar used to be brighter than the brick, reversing the old painting.
    (loop for actual in (getf (rest pattern) :mortar-tone)
          for byte in '(83 69 61)
          do (true (< (abs (- actual (game::srgb-byte-to-linear byte))) 0.001)))
    (is = 3 (getf (rest pattern) :courses)))
  (let ((crystal (terrain:material-placement-kind (game:block-placement luvcraft::*crystal-block*))))
    (is eq :faceted (terrain::material-kind-relief crystal))
    (is = 13 (ldb (byte 4 0) (terrain:pack-terrain-surface crystal)))
    (true (plusp (ldb (byte 8 24) (nth-value 2 (terrain:pack-terrain-pattern crystal)))))))

(define-test the-spawn-stands-on-luvcraft-ground
  (let ((source (game:make-luvcraft-world-source :seed 5 :relief :alpine)))
    (multiple-value-bind (x y z) (terrain:world-source-spawn source)
      (let* ((key (luft:chunk-key-at x y))
             (fibers (terrain::resident-cell-chunk-fibers
                      (terrain:materialize-world-source-chunk source key 1))))
        (is = 1 (luft:fibers-cell-bit fibers x y (1- z)))
        (is = 0 (luft:fibers-cell-bit fibers x y z))
        (is = 0 (luft:fibers-cell-bit fibers x y (1+ z)))))))

(define-test lanterns-stand-on-and-hang-from-their-neighbours
  ;; Above a meadow: a plank with a lantern on it and one hanging beneath,
  ;; and a lantern with nothing above or below, which stays a cube.
  (let* ((lantern luvcraft::*lantern-block*)
         (world (luvcraft:make-empty-little-block-world
                 :seed 121 :relief :meadow :chunk-height 16))
         (little (luvcraft:block-world-source world)))
    (loop for (block x y z) in (list (list luvcraft::*planks-block* -20 13 -30)
                                     (list lantern -20 14 -30)
                                     (list lantern -20 12 -30)
                                     (list lantern -24 14 -30))
          do (luvcraft::record-block-edit
              (luvcraft:little-world-source-edits little) block x y z))
    (let* ((source (game::little-world-luft-source little 16))
           (key (luft:chunk-key-at 1004 994))
           (chunk (terrain:materialize-world-source-chunk
                   source key 1
                   :edits (terrain:capture-world-source-chunk-edits source key)))
           (domain (terrain:world-source-domain source))
           (materials (terrain::resident-cell-chunk-material-cells chunk))
           (attachments (terrain:resident-cell-chunk-attachments chunk)))
      (flet ((cell (x y z) (luft:make-site domain (+ 1024 x) (+ 1024 z) y
                                           luft:+cell-extent+ 1)))
        (is = 2 (length attachments))
        (dolist (attachment attachments)
          (true (eq :lantern (terrain:material-kind-attachment-form
                              (terrain:surface-attachment-material attachment))))
          (is = (cell -20 13 -30) (terrain::surface-attachment-support-cell attachment))
          (true (null (terrain:material-chunk-at
                       materials
                       (terrain:surface-attachment-clearance-cell attachment)))))
        (true (terrain:material-chunk-at materials (cell -20 13 -30)))
        (true (terrain:material-chunk-at materials (cell -24 14 -30)))))))

(defun write-save (world pathname &key resume)
  (luvcraft::write-luvcraft-save-description
   (luvcraft:make-luvcraft-save-description world) pathname)
  (when resume
    (let ((description (with-open-file (stream pathname) (read stream))))
      (setf (getf (rest description) :resume) resume)
      (luvcraft::write-luvcraft-save-description description pathname)))
  pathname)

(defparameter *format-1-save-with-films*
  "(:luvcraft-world :format-version 1
 :world (:block-world
         :space (:chunk-shape (16 32 16) :cell-extent (1.0 1.0 1.0))
         :source (:little-world :source-version 1 :seed 41 :relief :meadow
                  :edits ((:at (1 9 2)
                           :value (:film :video-id \"fmt1-reel-a\" :title \"Reel A\"
                                   :uploader \"luv\" :duration 61
                                   :upload-date \"20261104\"
                                   :pathname \"/tmp/fmt1-reel-a.mp4\"))
                          (:at (3 9 2) :value (:film :video-id \"fmt1-reel-a\"))
                          (:at (5 9 2)
                           :value (:film :video-id \"fmt1-reel-b\" :title \"Reel B\"))
                          (:at (6 9 2) :value (:block :name :bricks))
                          (:at (7 9 2) :value (:block :name :gnome))
                          (:at (8 9 2) :value (:block :name :retired-moonstone))
                          (:at (9 9 2) :value (:air)))))
 :resume (:player-position (1.5d0 10d0 2.5d0) :look (:yaw 0d0 :pitch 0d0)
          :selected-block (:film :video-id \"fmt1-reel-b\")
          :carried ((:film :video-id \"fmt1-reel-b\"))))"
  "A format-1 save as Luvcraft wrote it, films and all, frozen as text.")

(defun forget-test-films ()
  (dolist (id '("fmt1-reel-a" "fmt1-reel-b"))
    (remhash id luvcraft:*films*)))

(defun save-edit-entries (world)
  (luvcraft::block-edit-overlay-entries
   (luvcraft:little-world-source-edits (luvcraft:block-world-source world))))

(define-test a-format-1-save-with-films-loads-intact-and-heals-to-format-2
  (forget-test-films)
  (uiop:with-temporary-file (:pathname pathname :type "sexp")
    (with-open-file (stream pathname :direction :output :if-exists :supersede)
      (write-string *format-1-save-with-films* stream))
    (multiple-value-bind (world resume) (luvcraft:read-luvcraft-save pathname)
      (let* ((entries (save-edit-entries world))
             (a (gethash '(1 9 2) entries))
             (b (gethash '(5 9 2) entries))
             (missing (gethash '(8 9 2) entries)))
        ;; Films are entities over the one film material, and the same
        ;; video placed twice is one entity.
        (true (typep a 'luvcraft:film))
        (is eq a (gethash '(3 9 2) entries))
        (is equal "Reel A" (luvcraft:film-title a))
        (is = 61 (luvcraft:film-duration a))
        (is equal #p"/tmp/fmt1-reel-a.mp4" (luvcraft:film-pathname a))
        (is equal "Reel B" (luvcraft:film-title b))
        (is eq luvcraft:*film-block* (luvcraft:block-identity-material a))
        (multiple-value-bind (offset entity) (luvcraft:block-identity-offset a)
          (is eq luvcraft:*film-block* (luvcraft:material-at-offset offset))
          (is eq a entity))
        ;; The vocabulary closes: every edit's material is in *BLOCK-KINDS*.
        (true (loop for identity being the hash-values of entries
                    for material = (luvcraft:block-identity-material identity)
                    always (or (null material)
                               (member material luvcraft::*block-kinds*))))
        ;; A retired name is its alias, and an unknown one a placeholder.
        (is eq luvcraft::*bricks-block* (gethash '(6 9 2) entries))
        (multiple-value-bind (block present-p) (gethash '(7 9 2) entries)
          (true present-p) (is eq nil block))
        (is eq :retired-moonstone (luvcraft::missing-material-name missing))
        (is eq luvcraft::*stone-block* (luvcraft:block-identity-material missing))
        ;; Dense storage holds the material; the film is found by its site.
        (luvcraft:center-little-world-residency
         (luvcraft:block-world-source world) world 0 0 :radius 0)
        (is eq luvcraft:*film-block* (luvcraft:world-block-at world 1 9 2))
        (is eq a (luvcraft:world-block-identity-at world 1 9 2))
        (true (notany (lambda (member) (typep member 'luvcraft:block-entity))
                      (luvcraft.world:block-vocabulary-members
                       (luvcraft.world:block-world-vocabulary world))))
        ;; The journal keeps the film itself, Luft paints its material, and
        ;; the save is format 2.
        (let ((source (game:luvcraft-world-luft-source world)))
          (is eq a (gethash (game:luvcraft-cell-site source 1 9 2)
                            (terrain:world-source-edits source)))
          (let ((site (game:luvcraft-cell-site source 1 9 2)))
            (is eq (game:block-placement luvcraft:*film-block*)
                (cdr (assoc site (terrain:capture-world-source-chunk-edits
                                  source (luft:site-chunk-key site))))))
          (let ((healed (game:luvcraft-save-description source world :resume resume)))
            (luvcraft::write-luvcraft-save-description healed pathname)
            (destructuring-bind (&key format-version vocabulary entities edits
                                   journal players &allow-other-keys)
                (rest healed)
              (is = 2 format-version)
              (is equalp (luvcraft:material-vocabulary-table)
                  (subseq vocabulary 0 (1- (length vocabulary))))
              (is eq :retired-moonstone (aref vocabulary (1- (length vocabulary))))
              (is = 2 (length entities))
              (is = 7 (length (getf edits :materials)))
              (is = 0 (getf edits :watermark))
              (is eq nil journal)
              (is eq nil players))
            ;; Read back with no films in the image: everything comes from
            ;; the file, and writing again is the same save.
            (forget-test-films)
            (multiple-value-bind (again again-resume) (luvcraft:read-luvcraft-save pathname)
              (let* ((entries (save-edit-entries again))
                     (a (gethash '(1 9 2) entries)))
                (is equal "Reel A" (luvcraft:film-title a))
                (is equal "luv" (luvcraft:film-uploader a))
                (is equal "20261104" (luvcraft:film-upload-date a))
                (is eq a (gethash '(3 9 2) entries))
                (is equal "Reel B" (luvcraft:film-title (gethash '(5 9 2) entries)))
                (is eq :retired-moonstone
                    (luvcraft::missing-material-name (gethash '(8 9 2) entries)))
                (is equal resume again-resume)
                (is equalp healed
                    (game:luvcraft-save-description
                     (game:luvcraft-world-luft-source again) again
                     :resume again-resume))))))))))

(define-test a-saved-vocabulary-is-a-remap-not-an-ordering
  ;; Reordered, aliased, and unknown rows each resolve on their own.
  (let ((remap (luvcraft:resolve-material-vocabulary
                #(:air :stone :gnome :not-a-material :bricks))))
    (is eq nil (aref remap 0))
    (is eq luvcraft::*stone-block* (aref remap 1))
    (is eq nil (aref remap 2))
    (is eq :not-a-material (luvcraft::missing-material-name (aref remap 3)))
    (is eq luvcraft::*bricks-block* (aref remap 4)))
  (multiple-value-bind (world)
      (luvcraft:restore-luvcraft-save-description
       '(:luvcraft-world :format-version 2
         :recipe (:block-world
                  :space (:chunk-shape (16 32 16) :cell-extent (1.0 1.0 1.0))
                  :source (:little-world :source-version 1 :seed 3 :relief :meadow))
         :vocabulary #(:air :bricks :film :stone)
         :entities ((:film :video-id "remap-reel"))
         :edits (:watermark 0 :sites #(0 9 0 1 9 0 2 9 0)
                 :materials #(3 1 2) :entities #(nil nil 0))
         :journal () :players () :resume nil))
    (let ((entries (save-edit-entries world)))
      (is eq luvcraft::*stone-block* (gethash '(0 9 0) entries))
      (is eq luvcraft::*bricks-block* (gethash '(1 9 0) entries))
      (is equal "remap-reel" (luvcraft:film-video-id (gethash '(2 9 0) entries)))))
  ;; A film material without its entity, or an entity on another material,
  ;; names no block and is refused.
  (dolist (columns '((:materials #(2) :entities #(nil))
                     (:materials #(1) :entities #(0))))
    (true (handler-case
              (progn
                (luvcraft:restore-luvcraft-save-description
                 `(:luvcraft-world :format-version 2
                   :recipe (:block-world
                            :space (:chunk-shape (16 32 16) :cell-extent (1.0 1.0 1.0))
                            :source (:little-world :source-version 1 :seed 3))
                   :vocabulary #(:air :bricks :film)
                   :entities ((:film :video-id "remap-reel"))
                   :edits (:watermark 0 :sites #(0 9 0) ,@columns)
                   :journal () :players () :resume nil))
                nil)
            (luvcraft::invalid-luvcraft-save () t)))))

(define-test a-relative-save-pathname-lands-where-it-names
  (let* ((directory (uiop:ensure-directory-pathname
                     (uiop:merge-pathnames*
                      (format nil "luvcraft-relative-save-~36R" (random (expt 36 8)
                                                                        (make-random-state t)))
                      (uiop:temporary-directory))))
         (*default-pathname-defaults* directory))
    (unwind-protect
         (progn
           (luvcraft::write-luvcraft-save-description '(:save) #p"nested/world.sexp")
           (true (probe-file (merge-pathnames "nested/world.sexp" directory)))
           (true (not (probe-file (merge-pathnames "nested/nested/world.sexp"
                                                     directory)))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(define-test luft-edits-save-back-into-a-luvcraft-save
  (uiop:with-temporary-file (:pathname pathname :type "sexp")
    (let ((world (luvcraft:make-empty-little-block-world :seed 7 :relief :meadow)))
      ;; A film keeps its own reel; a block outside the Luft domain is kept.
      (luvcraft::record-block-edit
       (luvcraft:little-world-source-edits (luvcraft:block-world-source world))
       luvcraft::*crystal-block* 2 9 2)
      (luvcraft::record-block-edit
       (luvcraft:little-world-source-edits (luvcraft:block-world-source world))
       luvcraft::*stone-block* 5000 3 0)
      (write-save world pathname
                  :resume (list :player-position '(1.5d0 7d0 2.5d0)
                                :look '(:yaw 0.25d0 :pitch -0.1d0)
                                :selected-block '(:block :name :grass)
                                :carried '((:block :name :planks)))))
    (multiple-value-bind (source dropped world resume)
        (game:luvcraft-save-world-source pathname)
      (is = 1 dropped)
      (multiple-value-bind (position yaw pitch flying-p)
          (game:luvcraft-resume-luft-pose source resume)
        (is equal '(1025.5d0 1026.5d0 7d0) position)
        (true (< (abs (- yaw (- (/ pi 2) 0.25))) 1e-5))
        (true (< (abs (+ pitch 0.1)) 1e-5))
        ;; A save from before flight was recorded stands on its ground.
        (is eq nil flying-p))
      ;; Two edits in Luft: carve the crystal, build bricks above the lawn.
      (terrain:record-world-events
       (terrain:world-source-journal source)
       (list (list (game:luvcraft-cell-site source 2 9 2) :unrecorded nil)
             (list (game:luvcraft-cell-site source -3 8 4) :unrecorded
                   luvcraft::*bricks-block*)))
      (luvcraft::write-luvcraft-save-description
       (game:luvcraft-save-description
        source world :resume resume
        :position '(1030.5 1020.5 9.0) :yaw 1.0 :pitch 0.2 :flying-p t
        :selected (game:block-placement luvcraft::*bricks-block*))
       pathname)
      ;; A player saved in the air resumes flying instead of falling.
      (multiple-value-bind (world resume) (luvcraft:read-luvcraft-save pathname)
        (declare (ignore world))
        (true (nth-value 3 (game:luvcraft-resume-luft-pose source resume)))))
    ;; Luvcraft itself reads the result: the same meadow, both edits, the
    ;; out-of-domain block, and the player where Luft left them.
    (multiple-value-bind (world resume) (luvcraft:read-luvcraft-save pathname)
      (let* ((little (luvcraft:block-world-source world))
             (entries (luvcraft::block-edit-overlay-entries
                       (luvcraft:little-world-source-edits little))))
        (true (typep little 'luvcraft:little-world-source))
        (is = 7 (luvcraft:little-world-source-seed little))
        (is = 3 (hash-table-count entries))
        (multiple-value-bind (block present-p) (gethash '(2 9 2) entries)
          (true present-p) (is eq nil block))
        (is eq luvcraft::*bricks-block* (gethash '(-3 8 4) entries))
        (is eq luvcraft::*stone-block* (gethash '(5000 3 0) entries)))
      (is equalp '(6.5d0 9d0 -3.5d0) (getf resume :player-position))
      (true (< (abs (- (getf (getf resume :look) :yaw) (- (/ pi 2) 1))) 1e-5))
      (is equal '(:block :name :bricks) (getf resume :selected-block))
      (is equal '((:block :name :planks)) (getf resume :carried)))))

(defun little-world-generation-fingerprint (seed relief cx cz)
  "FNV-1a of Z/Y/X-ordered block names, each terminated by a zero byte.
Unlike SXHASH this freezes a portable, independently captured baseline."
  (let* ((world (luvcraft-oracle-world
                 (make-instance 'luvcraft:little-world-source :seed seed :relief relief)
                 64 nil (list (list cx 0 cz))))
         (hash 2166136261))
    (dotimes (z 16)
      (dotimes (y 64)
        (dotimes (x 16)
          (let* ((block (luvcraft:world-block-at world (+ (* cx 16) x) y (+ (* cz 16) z)))
                 (name (symbol-name (if block (luvcraft:block-kind-name block) :air))))
            (loop for character across name do
              (setf hash (logand #xffffffff
                                (* 16777619 (logxor hash (char-code character)))))))
          (setf hash (logand #xffffffff (* 16777619 (logxor hash 0)))))))
    hash))

(define-test the-hollow-walk-does-not-change-existing-generation
  ;; Captured before adding the opt-in authoring constructor, at 294b723.
  (loop for (seed relief cx cz expected) in
          '((7 :alpine -2 3 474099773) (7 :alpine 0 4 2885716455)
            (121 :alpine -1 -1 812114554) (121 :meadow 0 0 1437255226))
        do (is = expected (little-world-generation-fingerprint seed relief cx cz)))
  (is = 1 luvcraft:+luvcraft-save-format-version+)
  (is = 1 luvcraft::+little-world-source-version+)
  (is eq :meadow
      (luvcraft:little-world-source-relief
       (luvcraft:restore-world-source-save-description
        :little-world '(:source-version 1 :seed 121 :edits ())))))

(define-test hollow-walk-is-a-bounded-deterministic-edit-composition
  (multiple-value-bind (world camera player review) (luvcraft:make-first-journey-world)
    (let* ((little (luvcraft:block-world-source world))
           (overlay (luvcraft:little-world-source-edits little))
           (entries (luvcraft::block-edit-overlay-entries overlay))
           (description (luvcraft:make-luvcraft-save-description
                         world :camera camera :player player
                         :selected-block luvcraft::*stone-block*)))
      (is eq 'luvcraft:little-world-source (type-of little))
      (is = 7 (luvcraft:little-world-source-seed little))
      (is eq :alpine (luvcraft:little-world-source-relief little))
      (true (< 1000 (hash-table-count entries) 10000))
      (true (loop for (x y z) being the hash-keys of entries
                  always (and (<= -60 x 50) (<= 1 y 26) (<= 7 z 113))))
      (multiple-value-bind (again camera2 player2 review2) (luvcraft:make-first-journey-world)
        (is equal review review2)
        (is equalp description
            (luvcraft:make-luvcraft-save-description
             again :camera camera2 :player player2 :selected-block luvcraft::*stone-block*)))
      ;; Named places have real bodies, not just entries in a waypoint list.
      (dolist (xz '((-55 35) (-53 44) (-48 47) (-42 32) (-48 30) (-57 40) (-43 39)))
        (is eq luvcraft::*wood-block* (luvcraft:world-block-at world (first xz) 17 (second xz))))
      (is eq luvcraft::*stone-block* (luvcraft:world-block-at world -23 12 72))
      (true (loop for y from 8 below 64 never (luvcraft:world-block-at world -23 y 57)))
      (is eq luvcraft::*slate-block* (luvcraft:world-block-at world -23 12 60))
      (is eq luvcraft::*crystal-block* (luvcraft:world-block-at world -27 9 71))
      (true (luvcraft:world-block-at world 29 19 108))
      (dolist (point (getf review :foot-cells))
        (destructuring-bind (x y z) point
          (true (luvcraft:world-block-at world x (1- y) z))
          (true (loop for h from y below (+ y 4)
                      never (luvcraft:world-block-at world x h z)))))
      ;; Round trip without the constructor. Restoring has no resident chunks.
      (multiple-value-bind (restored resume) (luvcraft:restore-luvcraft-save-description description)
        (is equalp '(-47.5d0 12d0 8.5d0) (getf resume :player-position))
        (is = 0 (length (luvcraft.world:resident-world-chunks restored)))
        (is equal (luvcraft::world-save-description world) (luvcraft::world-save-description restored))
        (let ((source (luvcraft:block-world-source restored)))
          (luvcraft:center-little-world-residency source restored -2 4 :radius 0)
          (is eq luvcraft::*crystal-block* (luvcraft:world-block-at restored -27 9 71))
          (luvcraft:edit-block-at nil restored -27 9 71)
          (luvcraft:edit-block-at luvcraft::*bricks-block* restored -25 8 75)
          (luvcraft:center-little-world-residency source restored 20 20 :radius 0)
          (is = 1 (length (luvcraft.world:resident-world-chunks restored)))
          (luvcraft:center-little-world-residency source restored -2 4 :radius 0)
          (is = 1 (length (luvcraft.world:resident-world-chunks restored)))
          (is eq nil (luvcraft:world-block-at restored -27 9 71))
          (is eq luvcraft::*bricks-block* (luvcraft:world-block-at restored -25 8 75))
          (multiple-value-bind (block present-p)
              (luvcraft.world:block-edit-at (luvcraft:little-world-source-edits source) -27 9 71)
            (true present-p)
            (is eq nil block))))
      ;; Independent old streaming requests and Luft materialization agree,
      ;; including cross-boundary trees, solid foundations and carved air.
      (let ((edits (loop for (x y z) being the hash-keys of entries using (hash-value block)
                         collect (list block x y z))))
        (dolist (x '(960 1024))
          (dolist (y '(1024 1088))
            (is = 0 (compare-luft-chunk 7 :alpine 64 (luft:chunk-key-at x y) edits))))))))

(define-test a-world-tag-names-the-recipe-and-the-palette
  (flet ((tag (&rest initargs)
           (terrain:world-source-tag (apply #'game:make-luvcraft-world-source initargs))))
    (is string= (tag :seed 121) (tag :seed 121))
    (dolist (other (list (tag :seed 122) (tag :seed 121 :relief :meadow)
                         (tag :seed 121 :height 32) (tag :seed 121 :offset 1040)))
      (false (string= (tag :seed 121) other))))
  ;; Edits travel as events, not in the tag.
  (let ((source (game:make-luvcraft-world-source :seed 121)))
    (terrain:record-world-events
     (terrain:world-source-journal source)
     (list (list (game:luvcraft-cell-site source 0 40 0) :unrecorded
                 (game:block-placement luvcraft::*stone-block*))))
    (is string= (terrain:world-source-tag (game:make-luvcraft-world-source :seed 121))
        (terrain:world-source-tag source))))

(define-test seed-121-source-and-chunk-hashes
  ;; Original Linux chunk hash, with the source tag updated for the disco fixtures. A change here
  ;; means the generator, palette, or hash changed: bump
  ;; +LUVCRAFT-GENERATOR-VERSION+ for a generator change and recapture, or,
  ;; on another platform, trace the disagreement (#RELI34).
  (let ((source (game:make-luvcraft-world-source :seed 121 :relief :alpine)))
    (is string= "7d99c7f8436b70db2e0301c54efc393a" (terrain:world-source-tag source))
    (is string= "531b4d83896da5b7c81603911042e182"
        (terrain:world-source-chunk-hash source (luft:chunk-key-at 1024 1024)))))

(define-test a-chunk-hash-is-its-content-not-its-history
  (let* ((source (game:make-luvcraft-world-source :seed 121 :relief :meadow :height 32))
         (domain (terrain:world-source-domain source))
         (key (luft:chunk-key-at 1024 1024))
         (scene (game:make-luvcraft-streaming-scene source)))
    (multiple-value-bind (baseline resident) (terrain:world-source-chunk-hash source key)
      (setf (gethash key (terrain:streaming-scene-store scene)) resident)
      (terrain:rebuild-authored-world-resident-values scene (list key))
      (is string= baseline (terrain:streaming-scene-chunk-hash scene key))
      (labels ((top (x y)
                 (loop for z from 31 downto 0
                       when (= 1 (luft:fiber-store-cell-bit (terrain:scene-solid scene) x y z))
                         return z))
               (edit (x y z placement)
                 (is eq :edited
                     (nth-value 1 (terrain:edit-world-cell
                                   scene (luft:make-site domain x y z luft:+cell-extent+ 1)
                                   placement)))))
        ;; A removal, a stone in the air, and a lantern, which becomes an
        ;; attachment appended to the live chunk's list.
        (edit 1030 1030 (top 1030 1030) nil)
        (edit 1040 1030 (+ 3 (top 1040 1030)) (game:block-placement luvcraft::*stone-block*))
        (edit 1050 1030 (1+ (top 1050 1030)) (game:block-placement luvcraft::*lantern-block*)))
      (let ((live (terrain:streaming-scene-chunk-hash scene key)))
        (false (string= baseline live))
        ;; A peer raising the chunk from the recipe and the edits agrees.
        (is string= live (terrain:world-source-chunk-hash source key))
        ;; So does one whose material table filled in another order.
        (let* ((resident (gethash key (terrain:streaming-scene-store scene)))
               (materials (terrain:resident-cell-chunk-material-cells resident))
               (cells nil)
               (reversed (make-hash-table :test #'eql)))
          (is = 1 (length (terrain:resident-cell-chunk-attachments resident)))
          (terrain:map-material-chunk
           (lambda (cell offset) (push (cons cell offset) cells))
           materials)
          (dolist (entry (sort cells #'> :key #'car))
            (setf (gethash (car entry) reversed) (cdr entry)))
          (is string= live
              (terrain:resident-cell-chunk-hash
               (terrain:%make-resident-cell-chunk
                key 99 (terrain:resident-cell-chunk-fibers resident) reversed
                (reverse (terrain:resident-cell-chunk-attachments resident))))))))))

(define-test a-lantern-and-its-support-can-be-mined
  ;; Picking aims at the lantern itself, and every edit around it re-realizes
  ;; its column as a peer raising the chunk from the journal would.
  (let* ((source (game:make-luvcraft-world-source :seed 121 :relief :meadow :height 32))
         (domain (terrain:world-source-domain source))
         (key (luft:chunk-key-at 1024 1024))
         (scene (game:make-luvcraft-streaming-scene source))
         (lantern (game:block-placement luvcraft::*lantern-block*))
         (stone (game:block-placement luvcraft::*stone-block*)))
    (setf (gethash key (terrain:streaming-scene-store scene))
          (nth-value 1 (terrain:world-source-chunk-hash source key)))
    (terrain:rebuild-authored-world-resident-values scene (list key))
    (let ((z (loop for z from 31 downto 0
                   when (= 1 (luft:fiber-store-cell-bit (terrain:scene-solid scene) 1050 1030 z))
                     return z)))
      (flet ((edit (dz placement)
               (is eq :edited
                   (nth-value 1 (terrain:edit-world-cell
                                 scene (luft:make-site domain 1050 1030 (+ z dz)
                                                       luft:+cell-extent+ 1)
                                 placement)))
               (is string= (terrain:world-source-chunk-hash source key)
                   (terrain:streaming-scene-chunk-hash scene key)))
             (lantern-solid-p ()
               (= 1 (luft:fiber-store-cell-bit (terrain:scene-solid scene) 1050 1030 (1+ z)))))
        (edit 1 lantern)
        (is = (1+ z) (nth-value 3 (terrain:raycast-face
                                   scene (luv.arithmetic.lisp.vec3:make-vec3 1050.5 1030.5 (+ z 5.5))
                                   (luv.arithmetic.lisp.vec3:make-vec3 0 0 -1) :fixtures t)))
        (edit 2 stone)                  ; a ceiling above the standing lantern
        (edit 0 nil)                    ; its support mined: it hangs
        (false (lantern-solid-p))
        (edit 2 nil)                    ; its ceiling mined too: a cube
        (true (lantern-solid-p))
        (edit 0 stone)                  ; it stands again
        (false (lantern-solid-p))
        (edit 1 nil)
        (is = 0 (length (terrain:scene-attachments scene)))))))

(define-test biomes-relief-generates-diverse-biomes-and-distant-columns
  (let* ((source (game:make-luvcraft-world-source :seed 121 :relief :biomes :height 128))
         (little (luvcraft.luft::luvcraft-little-world-source source))
         (seen (make-hash-table :test #'eq)))
    (loop for z from -1200 to 1200 by 96 do
      (loop for x from -1200 to 1200 by 96
            do (setf (gethash (luvcraft::little-world-biome-at little x z) seen) t)))
    (true (>= (hash-table-count seen) 6))
    (true (gethash :meadow seen))
    (true (gethash :desert seen))
    (true (gethash :mesa seen))
    (true (gethash :alpine seen))
    ;; Analytical surface grid fills heights and non-zero material codes.
    (let* ((count 32)
           (grid-len (* (+ count 2) (+ count 2)))
           (heights (make-array grid-len :element-type '(signed-byte 32) :initial-element -1))
           (tops (make-array grid-len :element-type '(unsigned-byte 8) :initial-element 0))
           (sides (make-array grid-len :element-type '(unsigned-byte 8) :initial-element 0)))
      (terrain:sample-world-source-surface-grid source 1024 1024 4 count heights tops sides)
      (true (every (lambda (h) (>= h 2)) heights))
      (true (plusp (aref tops (+ 34 1))))
      (true (plusp (aref sides (+ 34 1)))))))

(define-test rebasing-meadow-save-to-biomes-preserves-homeland-and-round-trips
  (uiop:with-temporary-file (:pathname source-path :suffix ".sexp")
    (uiop:with-temporary-file (:pathname rebased-path :suffix ".sexp")
      (let* ((world (luvcraft:make-empty-little-block-world
                     :seed 121 :relief :meadow :chunk-height 16))
             (little (luvcraft:block-world-source world))
             (h0 (luvcraft::little-world-surface-height little 10 20 16)))
        (luvcraft::record-block-edit (luvcraft:little-world-source-edits little)
                                     luvcraft::*stone-block* 10 (1+ h0) 20)
        (luvcraft::record-block-edit (luvcraft:little-world-source-edits little)
                                     luvcraft::*terracotta-block* 10 (+ h0 15) 20)
        (luvcraft::write-luvcraft-save-description
         (luvcraft::make-luvcraft-format-2-save-description world)
         source-path)
        (multiple-value-bind (dest homeland verified)
            (luvcraft::rebase-luvcraft-save-to-biomes source-path rebased-path
                                                      :chunk-height 128)
          (is equal dest rebased-path)
          (is = 2 verified)
          (true (plusp (length (getf homeland :boxes)))))
        ;; Round-trip reload restores :BIOMES, height 128, homeland, and edits.
        (multiple-value-bind (reloaded dropped)
            (game:luvcraft-save-world-source rebased-path)
          (is = 0 dropped)
          (is eq :biomes (game:luvcraft-world-source-relief reloaded))
          (is = 128 (game:luvcraft-world-source-height reloaded))
          (let ((new-little (luvcraft.luft::luvcraft-little-world-source reloaded)))
            (is = h0 (luvcraft::little-world-surface-height new-little 10 20 128))
            ;; Distant landmark projection lifts the authored tower column above ground.
            (let* ((count 32)
                   (grid-len (* (+ count 2) (+ count 2)))
                   (heights (make-array grid-len :element-type '(signed-byte 32) :initial-element -1))
                   (tops (make-array grid-len :element-type '(unsigned-byte 8) :initial-element 0))
                   (sides (make-array grid-len :element-type '(unsigned-byte 8) :initial-element 0)))
              (terrain:sample-world-source-surface-grid reloaded 1024 1024 2 count heights tops sides)
              (let ((col (1+ (floor 10 2)))
                    (row (1+ (floor 20 2))))
                (is = (+ h0 15) (aref heights (+ (* row 34) col)))))))))))
