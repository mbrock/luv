(in-package #:luft.render)

;;; Saving the large world: TODO #DLH49J's first, smallest form.
;;;
;;; The authored world is a pure function of its seed, so a save is only what
;;; a player changed: the sparse edits, where they stand, whether they fly,
;;; where they look, and the time of day.  Chunks, meshes, and light are
;;; derived again on load.  The file is one readable s-expression, written
;;; whole to a temporary file and renamed over the old one, like Luvcraft's
;;; checkpoints, so a crash leaves the previous save intact.

(defparameter *luft-autosave-seconds* 30.0
  "How often a playing viewer writes its world when something changed.")

(defun default-luft-world-pathname ()
  "The ordinary persistent LUFT world, beside Luvcraft's under XDG data."
  (merge-pathnames
   #P"luft/worlds/default.sexp"
   (let ((data-home (or (uiop:getenv "XDG_DATA_HOME")
                        #+win32 (uiop:getenv "LOCALAPPDATA"))))
     (if (and data-home (plusp (length data-home)))
         (uiop:ensure-directory-pathname (pathname data-home))
         (merge-pathnames #P".local/share/" (user-homedir-pathname))))))

(defstruct (viewer-world-save (:constructor make-viewer-world-save (pathname)))
  "Where a viewer's world is kept, and what was last written there."
  pathname
  (written nil)
  (next-time 0.0d0))

(defvar *viewer-world-saves* (make-hash-table :test #'eq :weakness :key)
  "Each persistent viewer's save record.")

(defun persistent-world-source (scene)
  "SCENE's Luft world source, the only kind a Luft save describes."
  (and (typep scene 'streaming-scene)
       (typep (streaming-scene-source scene) 'authored-world-source)
       (streaming-scene-source scene)))

(defun placement-named (name)
  (find name (domains:identity-vocabulary-members
              (make-scene-material-vocabulary))
        :key #'material-placement-name))

(defgeneric viewer-world-description (viewer)
  (:documentation
   "Return VIEWER's world as a save description, or NIL when it has none.
A game hosted in a viewer answers with its own save format.")
  (:method ((viewer game-host)) nil)
  (:method ((viewer viewer)) (luft-world-description viewer)))

(defgeneric write-viewer-world-description (viewer description pathname)
  (:documentation "Replace PATHNAME with VIEWER's save DESCRIPTION.")
  (:method ((viewer viewer) description pathname)
    (write-luft-world-description description pathname)))

(defun luft-world-description (viewer)
  "Return VIEWER's world as a save description, or NIL without one."
  (let ((source (persistent-world-source (viewer-source viewer))))
    (when source
      (let* ((domain (world-source-domain source))
             (player (viewer-player viewer))
             (camera (viewer-camera viewer))
             (edits nil))
        (maphash (lambda (cell placement)
                   (push (list (luft:site-x cell) (luft:site-y cell)
                               (luft:site-z cell)
                               (and placement (material-placement-name placement)))
                         edits))
                 (world-source-edits source))
        (append
         (list :luft-world 1
               :seed (authored-world-source-seed source)
               :x-bits (luft:world-domain-x-bits domain)
               :y-bits (luft:world-domain-y-bits domain)
               :edits (sort edits #'< :key (lambda (edit)
                                            (+ (* 1000000 (first edit))
                                               (* 1000 (second edit))
                                               (third edit))))
               :yaw (camera-yaw camera)
               :pitch (camera-pitch camera)
               :sky-hour *sky-hour*)
         (when player
           (let ((position (body-position (character-body player))))
             (list :player (list (vec3-x position) (vec3-y position)
                                 (vec3-z position))
                   :flying-p (character-flying-p player)))))))))

(defun write-luft-world-description (description pathname)
  "Replace PATHNAME with DESCRIPTION, never leaving a partial file."
  ;; Absolute first: RENAME-FILE merges a relative target against the
  ;; temporary's own directory.
  (setf pathname (merge-pathnames pathname))
  (ensure-directories-exist pathname)
  (let ((temporary (make-pathname :type "tmp" :defaults pathname)))
    (with-open-file (stream temporary :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (let ((*print-pretty* t) (*print-right-margin* 100))
          (write description :stream stream)
          (terpri stream))))
    (rename-file temporary pathname))
  pathname)

(defun read-luft-world-description (pathname)
  "Return the save description at PATHNAME, or NIL when there is none."
  (when (probe-file pathname)
    (handler-case
        (with-open-file (stream pathname)
          (with-standard-io-syntax
            (let ((*read-eval* nil))
              (let ((description (read stream nil nil)))
                (and (listp description)
                     (eql 1 (getf description :luft-world))
                     description)))))
      (error (condition)
        (warn "Ignoring unreadable LUFT world ~A: ~A" pathname condition)
        nil))))

(defun load-luft-world-description (scene pathname)
  "Import PATHNAME's edits into SCENE's source journal; return its description.

Runs before any chunk is materialized, so every chunk is built with the
edits already in place.  A save from another seed or world size is left
alone rather than applied to the wrong landscape."
  (let ((source (persistent-world-source scene))
        (description (and pathname (read-luft-world-description pathname))))
    (when (and source description)
      (let ((domain (world-source-domain source)))
        (if (and (eql (getf description :seed) (authored-world-source-seed source))
                 (eql (getf description :x-bits) (luft:world-domain-x-bits domain))
                 (eql (getf description :y-bits) (luft:world-domain-y-bits domain)))
            (let ((changes nil))
              (dolist (edit (getf description :edits))
                (destructuring-bind (x y z name) edit
                  (let ((placement (and name (placement-named name))))
                    (when (or (null name) placement)
                      (push (list (luft:make-site domain x y z
                                                  luft:+cell-extent+ 1)
                                  :unrecorded placement)
                            changes)))))
              ;; A format-1 save keeps only the edit set, so it imports as
              ;; one transaction that claims no earlier values (#OVEP9A).
              (when changes
                (record-world-events (world-source-journal source)
                                     (nreverse changes)
                                     :actor :import :cause (list :save pathname)))
              (when (realp (getf description :sky-hour))
                (setf *sky-hour* (getf description :sky-hour)))
              description)
            (progn
              (warn "LUFT world ~A belongs to another seed or size; not loading it."
                    pathname)
              nil))))))

(defun void-recovery-position (scene body x y)
  "Return a nearby clear surface in published collision terrain, or the world spawn."
  (let ((solid (scene-solid scene))
        (center-x (floor x))
        (center-y (floor y)))
    (dotimes (radius 9)
      (loop for dx from (- radius) to radius do
        (loop for dy from (- radius) to radius
              for cell-x = (+ center-x dx)
              for cell-y = (+ center-y dy)
              when (and (= radius (max (abs dx) (abs dy)))
                        (scene-collision-resident-p scene cell-x cell-y))
                do (let ((top (luft:fiber-store-highest-cell-below
                               solid cell-x cell-y luft:+top-z+)))
                     (when (and top (body-standable-cell-p body scene cell-x cell-y (1+ top)))
                       (return-from void-recovery-position
                         (values (+ cell-x 0.5) (+ cell-y 0.5) (1+ top)))))))))
  (multiple-value-bind (sx sy sz) (world-source-spawn (streaming-scene-source scene))
    (values (+ sx 0.5) (+ sy 0.5) sz)))

(defun restore-luft-world-player (viewer description)
  "Restore the player and camera, bringing escaped poses back inside."
  (let ((player (viewer-player viewer))
        (camera (viewer-camera viewer))
        (saved (getf description :player)))
    (when (and player saved (= 3 (length saved)) (every #'realp saved))
      (let* ((body (character-body player))
             (source (viewer-source viewer))
             (domain (and (typep source 'scene) (scene-domain source)))
             (x (coerce (first saved) 'single-float))
             (y (coerce (second saved) 'single-float))
             (z (coerce (third saved) 'single-float))
             (flying-p (getf description :flying-p)))
        (when domain
          ;; Keep the clipped coordinate from rounding through the wall.
          (let ((radius (coerce (body-radius body) 'double-float))
                (x-limit (luft:world-domain-x-limit domain))
                (y-limit (luft:world-domain-y-limit domain)))
            (setf x (max radius (min x (- x-limit radius)))
                  y (max radius (min y (- y-limit radius))))))
        (when (and (minusp z) (typep source 'streaming-scene)
                   (streaming-scene-source source))
          (multiple-value-setq (x y z) (void-recovery-position source body x y))
          (setf flying-p nil))
        (dolist (position (list (body-position body) (body-previous-position body)))
          (setf (vec3-x position) x (vec3-y position) y (vec3-z position) z))
        (setf (vec3-x (body-velocity body)) 0.0
              (vec3-y (body-velocity body)) 0.0
              (vec3-z (body-velocity body)) 0.0)
        (set-character-flying player flying-p)))
    (when (realp (getf description :yaw))
      (setf (camera-yaw camera) (coerce (getf description :yaw) 'single-float)))
    (when (realp (getf description :pitch))
      (setf (camera-pitch camera) (coerce (getf description :pitch) 'single-float))))
  viewer)

(defun note-viewer-world-pathname (viewer pathname)
  "Make VIEWER save its world to PATHNAME as it plays and when it stops."
  (if pathname
      (setf (gethash viewer *viewer-world-saves*)
            (make-viewer-world-save pathname))
      (remhash viewer *viewer-world-saves*))
  viewer)

(defun save-viewer-world (viewer &key force-p)
  "Write VIEWER's world if it changed since the last write; return its path."
  (let ((save (gethash viewer *viewer-world-saves*)))
    (when save
      (let ((description (viewer-world-description viewer)))
        (when (and description
                   (or force-p
                       (not (equalp description (viewer-world-save-written save)))))
          (write-viewer-world-description viewer description
                                          (viewer-world-save-pathname save))
          (setf (viewer-world-save-written save) description)
          (viewer-world-save-pathname save))))))

(defun autosave-viewer-world (viewer)
  "Every *LUFT-AUTOSAVE-SECONDS*, write VIEWER's world if it changed."
  (let ((save (gethash viewer *viewer-world-saves*))
        (now (/ (get-internal-real-time)
                (float internal-time-units-per-second 1d0))))
    (when (and save (>= now (viewer-world-save-next-time save)))
      (setf (viewer-world-save-next-time save) (+ now *luft-autosave-seconds*))
      (handler-case (save-viewer-world viewer)
        (error (condition)
          (warn "Could not save the LUFT world: ~A" condition))))))
