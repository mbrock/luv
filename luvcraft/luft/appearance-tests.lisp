(in-package #:luvcraft.luft.game.tests)

(define-test avatar-palette-has-stable-defaults-and-canonical-wire-names
  (is equal "violet" (first (host::default-appearance "ada")))
  (is equal "ocean" (first (host::default-appearance "bea")))
  (loop for (name coat ink) in host::*avatar-appearances*
        do (true (host::valid-appearance-p name))
           ;; The vertex shader uses zero red to leave companions undyed.
           (true (plusp (first coat)))
           (true (every #'< coat ink)))
  (dolist (bad '(nil :rust "" "RUST" "rust " "unknown"))
    (is eq nil (host::valid-appearance-p bad))))

(define-test changing-color-redresses-a-stationary-avatar-and-invalidates-its-nameplate
  (with-host (world session network)
    (multiple-value-bind (guest-world bea guest) (join-resident session network "bea" "Bea")
      (let* ((remote (host:find-world-player world "bea"))
             (viewer (make-instance 'host:luvcraft-viewer :world world
                                    :local-player (host:find-world-player world "ada")
                                    :source (host:world-scene world)))
             (avatar (make-instance 'host::remote-avatar :session viewer :x 0 :y 0 :z 0
                                                         :position (v:make-vec3 0 0 0)))
             (shown (host:make-pose-snapshot :position (vector 1040d0 1040d0 20d0)
                                             :velocity (vector 0d0 0d0 0d0))))
        (is equal (host::player-appearance bea) (host::player-appearance remote))
        (setf (host::track-shown (host::player-track remote)) shown)
        (host::pose-remote-avatar world avatar remote shown 1)
        (let ((old-key (host::nameplate-key (host::nameplate-placements viewer)))
              (old-coat (host::avatar-coat avatar))
              (rose (assoc "rose" host::*avatar-appearances* :test #'equal)))
          (host::set-presence-field guest-world :appearance "rose")
          (true (pump (list session guest)
                      :until (lambda () (equal rose (host::player-appearance remote)))))
          ;; PUMP also advances the track. Draw the identical pose again.
          (setf (host::track-shown (host::player-track remote)) shown)
          (host::pose-remote-avatar world avatar remote shown 1)
          (is equal (second rose) (host::avatar-coat avatar))
          (true (not (equal old-coat (host::avatar-coat avatar))))
          (let ((plates (host::nameplate-placements viewer)))
            (is equal (third rose) (sixth (first plates)))
            (true (not (equal old-key (host::nameplate-key plates)))))))
      (host:close-world-session guest))))
