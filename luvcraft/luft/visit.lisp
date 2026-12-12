;;;; Visit a friend on foot, even beyond the local streaming window.
(in-package #:luvcraft.luft.game)

(defun visitable-players (world)
  "Players whose avatars are here now, not saved players or dropped links."
  (let ((session (world-session world)) (now (wall-seconds)))
    (when (and session (eq :open (session-state session)))
      (loop for friend in (session-remote-players session)
            for track = (player-track friend)
            when (and (track-shown track) (track-present-p track now)
                      (not (and (typep session 'host-session)
                                (assoc friend (session-away session)))))
              collect friend))))

(defun visit-landing (world body target &optional avoid-body)
  "Find a supported, clear column near TARGET's feet. Probe just its chunk,
including edits, without changing residency or mistaking unloaded cells for air."
  (let* ((scene (world-scene world)) (domain (terrain:scene-domain scene))
         (source (world-source world))
         (x (floor (svref target 0))) (y (floor (svref target 1)))
         (z (round (svref target 2))) (height (ceiling (terrain:body-height body))))
    ;; At a cell center the walking body's whole footprint fits one column.
    (when (and (<= (terrain:body-radius body) 0.5)
               (< -1 x (luft:world-domain-x-limit domain))
               (< -1 y (luft:world-domain-y-limit domain)) (<= 0 z (1- luft:+top-z+)))
      (let* ((key (luft:chunk-key-at x y))
             (chunk (terrain:materialize-world-source-chunk
                     source key 1 :edits (terrain:capture-world-source-chunk-edits source key)))
             (fibers (terrain:resident-cell-chunk-fibers chunk))
             (best nil) (distance nil))
        (loop for i from (max (- x 4) (luft:chunk-origin-x key))
                below (min (+ x 5) (+ (luft:chunk-origin-x key) luft:+chunk-size+)
                           (luft:world-domain-x-limit domain)) do
          (loop for j from (max (- y 4) (luft:chunk-origin-y key))
                  below (min (+ y 5) (+ (luft:chunk-origin-y key) luft:+chunk-size+)
                             (luft:world-domain-y-limit domain))
                for horizontal = (+ (expt (- (+ i 0.5) (svref target 0)) 2)
                                    (expt (- (+ j 0.5) (svref target 1)) 2))
                when (<= 2.25 horizontal 16) do
            (loop for k from (max 1 (- z 4)) to (min (+ z 4) (- luft:+top-z+ height))
                  ;; Leave enough room to see the whole avatar on arrival.
                  for score = (+ (expt (- (sqrt horizontal) 3.5) 2) (expt (- k z) 2))
                  when (and (or (null best) (< score distance))
                            (plusp (luft:fibers-cell-bit fibers i j (1- k)))
                            (loop for h from k below (+ k height)
                                  for cell = (luft:make-site domain i j h luft:+cell-extent+ 1)
                                  always (and (zerop (luft:fibers-cell-bit fibers i j h))
                                              (not (and avoid-body (terrain:body-overlaps-cell-p avoid-body cell)))
                                              (not (remote-player-occupies-cell-p (world-session world) cell)))))
                    do (setf best (list (+ i 0.5) (+ j 0.5) (float k)) distance score))))
        best))))

(defun free-spawn-landing (world spawn)
  "When a friend is still at spawn, don't start inside their head."
  (let* ((session (world-session world))
         (local (player-character (session-local-player session)))
         (body (and local (terrain:character-body local)))
         (cell (luft:make-site (terrain:scene-domain (world-scene world))
                               (floor (svref spawn 0)) (floor (svref spawn 1)) (floor (svref spawn 2))
                               luft:+cell-extent+ 1)))
    (when (or (and body (terrain:body-overlaps-cell-p body cell))
              (remote-player-occupies-cell-p session cell))
      (visit-landing world (make-instance 'terrain:physical-body) spawn body))))

(defun landing-yaw (landing target)
  (atan (- (svref target 1) (second landing)) (- (svref target 0) (first landing))))

(defun visit-player (viewer friend)
  "Recheck the choice when the prompt closes, then move only the visitor."
  (let* ((world (viewer-world viewer)) (player (render:viewer-player viewer)))
    (unless (member friend (visitable-players world)) (error "That friend isn't here."))
    (when (or (null player) (render:viewer-modal-focus viewer))
      (error "Return to your own view before visiting."))
    (let* ((target (pose-snapshot-position (track-shown (player-track friend))))
           (landing (visit-landing world (terrain:character-body player) target)))
      (unless landing (error "No safe landing near ~A." (player-name friend)))
      (render::restore-luft-world-player
       viewer (list :player landing :pitch -0.15 :yaw (landing-yaw landing target)))
      (render::place-viewer-at-player-eyes viewer)
      (when (render:viewer-renderer viewer)
        (setf (render:renderer-history-valid-p (render:viewer-renderer viewer)) nil))
      ;; Otherwise the frame loop retargets after the outstanding cohort.
      ;; Physics waits for collision under the new feet in either case.
      (when (and (render::viewer-production-system viewer)
                 (not (terrain:streaming-scene-replacement (world-scene world))))
        (render::retarget-viewer-streaming viewer))
      landing)))

(clim:define-command (com-visit :command-table luvcraft-world :name "Visit Friend") ()
  (let ((viewer (render:viewer-command-viewer)))
    (call-companion-ui
     viewer
     (lambda ()
       (let ((choices (loop for player in (visitable-players (viewer-world viewer))
                            collect (cons (format nil "~A (~A)" (player-name player) (player-id player))
                                          player))))
         (unless choices (error "No friends are here to visit."))
         (labels ((matches (text)
                    (loop for (label) in choices when (search text label :test #'char-equal)
                          collect label))
                  (choose (text)
                    (let* ((labels (matches text))
                           (label (or (find text labels :test #'equal)
                                      (and (null (rest labels)) (first labels)))))
                      (unless label (error "Choose one friend from the list."))
                      (visit-player viewer (cdr (assoc label choices :test #'equal))))))
           (luv.workbench:open-workbench-prompt
            (luv.workbench:application-workbench viewer) :label "Visit a friend" :action "Visit"
            :swatches (loop for (label . player) in choices
                            collect (cons label (apply #'clim:make-rgb-color (second (player-appearance player)))))
            :completer #'matches
            :function (lambda (text) (call-companion-ui viewer (lambda () (choose text)))))))))))
