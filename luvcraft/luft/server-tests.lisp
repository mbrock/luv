;;;; A dedicated host saves only guests, even with a guest still online.
(in-package #:luvcraft.luft.game.tests)

(define-test a-dedicated-server-reopens-without-adopting-its-first-guest
  (uiop:with-temporary-file (:pathname pathname :type "sexp")
    (delete-file pathname)
    (let ((network (luvcraft.wire.net:make-loopback-network))
          (guest nil) (site nil))
      (unwind-protect
           (host::run-server
            :pathname pathname :name "host" :loopback network :radius 0
            :relief :meadow :seed 291 :autosave 1/100
            :stop-p
            (lambda (session)
              (cond (guest
                     ;; An autosave while still running, not the exit save.
                     (let ((journal (nth-value 3 (luvcraft:read-luvcraft-save pathname))))
                       (is equal '("bea") (mapcar (lambda (r) (getf r :id)) (getf journal :players))))
                     t)
                    (t
                     (is equal nil (host:world-players (host:session-world session)))
                     (multiple-value-bind (world player joined) (join-resident session network "bea" "Bea")
                       (setf guest joined site (air-cell world 1030 1030)
                             (luvcraft:player-creative-p player) t)
                       (is eq :requested (nth-value 1 (host:player-edit-world-cell
                                                      world player site luvcraft::*stone-block*)))
                       (true (pump (list guest session) :until (applied-p guest (host:session-world session))))
                       (is equal (list player) (host:world-players world)))
                     nil))))
        (when guest (host:close-world-session guest)))
      (host::run-server
       :pathname pathname :name "host" :loopback network :radius 0 :seed 7
       :stop-p
       (lambda (session)
         (is equal nil (host:world-players (host:session-world session)))
         (multiple-value-bind (world player joined) (join-resident session network "bea" "Bea")
           (unwind-protect
                (progn
                  (true (luvcraft:player-creative-p player))
                  (is = 1 (host:session-applied joined))
                  (is eq (game:block-placement luvcraft::*stone-block*)
                      (terrain:scene-material-placement-at (host:world-scene world) site)))
             (host:close-world-session joined)))
         t)))))
