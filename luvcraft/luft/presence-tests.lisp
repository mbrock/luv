(in-package #:luvcraft.luft.game.tests)

(define-test a-running-world-can-open-and-close-without-replacing-its-player
  (let* ((world (session-test-world))
         (ada (host:find-world-player world "ada"))
         (character (host:player-character ada))
         (viewer (make-instance 'host:luvcraft-viewer :world world :local-player ada
                                                      :player character :source (host:world-scene world)))
         (site (air-cell world 1031 1032)))
    (is eq :edited (nth-value 1 (host:player-edit-world-cell world ada site luvcraft::*stone-block*)))
    (let ((session (host::open-to-friends viewer :port 0)))
      (unwind-protect
           (progn
             (is eq session (host:world-session world))
             (is eq viewer (host::session-viewer session))
             (is = 1 (host::session-broadcast-mark session))
             (fail (host::open-to-friends viewer :port 0))
             (host::set-presence-field world :plan (cons (host::site-wire site) "grass")))
        (host:close-world-session session)))
    (is eq nil (host:world-session world))
    (is eq nil (host::player-presence ada))
    (is eq character (host:player-character ada))
    (is eq (game:block-placement luvcraft::*stone-block*)
        (terrain:scene-material-placement-at (host:world-scene world) site))))

(define-test a-new-guest-does-not-spawn-inside-the-host
  (with-host (world session network)
    (multiple-value-bind (x y z) (terrain:world-source-spawn (host:world-source world))
      (let ((body (terrain:character-body (host:player-character (host:world-owner world)))))
        (setf (terrain:body-position body) (v:make-vec3 (+ x 0.5) (+ y 0.5) z))
        (multiple-value-bind (replica player guest pose) (join-resident session network "bea" "Bea")
          (declare (ignore replica player))
          (unwind-protect
               (let ((p (luvcraft.wire:pose-position pose)))
                 (true (<= 2.25 (+ (expt (- (aref p 0) x 0.5) 2) (expt (- (aref p 1) y 0.5) 2)) 16)))
            (host:close-world-session guest)))))))

(define-test marks-follow-their-owner-across-late-joins-without-editing-terrain
  (with-host (world session network)
    (let ((waypoint (cons (luvcraft.wire:make-site 1031 1034 10) "Māja"))
          (plan (cons (luvcraft.wire:make-site 1033 1047 12) "stone")))
      (host::set-presence-field world :waypoint waypoint)
      (multiple-value-bind (first-world bea first) (join-resident session network "bea" "Bea")
        (declare (ignore bea))
        (unwind-protect
             (flet ((mark (world id field)
                      (let ((player (host:find-world-player world id)))
                        (and player (getf (host::player-presence player) field)))))
               (host::set-presence-field first-world :plan plan)
               (true (pump (list session first)
                           :until (lambda () (and (equalp plan (mark world "bea" :plan))
                                                  (equalp waypoint (mark first-world "ada" :waypoint))))))
               (multiple-value-bind (late-world cao late) (join-resident session network "cao" "Cao")
                 (declare (ignore cao))
                 (unwind-protect
                      (let ((sessions (list session first late)))
                        (true (pump sessions :until (lambda () (equalp plan (mark late-world "bea" :plan)))))
                        (is equalp waypoint (mark late-world "ada" :waypoint))
                        ;; Even a message claiming Ada's identity only changes Bea's marks.
                        (luvcraft.wire.net:send-message
                         (host:session-endpoint first) (luvcraft.wire:make-presence-message :player "ada")
                         (host::session-peer first))
                        (true (pump sessions :until (lambda () (null (mark late-world "bea" :plan)))))
                        (is equalp waypoint (mark late-world "ada" :waypoint))
                        (host::set-presence-field world :waypoint nil)
                        (true (pump sessions :until (lambda () (null (mark late-world "ada" :waypoint)))))
                        (is = 0 (host::session-journal-head session)))
                   (host:close-world-session late))))
          (host:close-world-session first))))))
