;;;; A persistent Luvcraft host without a viewer or a local body.
(in-package #:luvcraft.luft.game)

(defun server-world (pathname seed relief)
  "Open PATHNAME, using SEED and RELIEF only if there is no save yet."
  (multiple-value-bind (blocks resume inhabitants journal)
      (if (probe-file pathname)
          (luvcraft:read-luvcraft-save pathname)
          (luvcraft:make-empty-little-block-world :seed seed :relief relief
                                                 :chunk-height luvcraft::*little-world-height*))
    (let* ((source (game:luvcraft-world-luft-source blocks :journal journal))
           ;; Nobody adopts the first record. An old single-player save
           ;; belongs to the local identity, not the first guest to arrive.
           (records (or (getf journal :players)
                        (when resume
                          (list (list* :id (default-player-identity) :name (default-player-name)
                                       (resume-player-record resume)))))))
      (make-luvcraft-world :block-world blocks :inhabitants inhabitants :player-records records
                           :scene (game:make-luvcraft-streaming-scene source)))))

(defun server-residency (world radius)
  "Return a frame chore keeping collision around spawn and each guest,
without scheduling meshes or retaining chunks the guests have left."
  (let* ((scene (world-scene world))
         (source (world-source world))
         (store (terrain:streaming-scene-store scene))
         (spawn (first (soak-chunk-keys world 0)))
         (previous nil))
    (lambda ()
      (let ((foci (cons spawn (terrain:streaming-scene-interest-keys scene))))
        (unless (equal foci previous)
          (let ((keys (remove-duplicates
                       (loop for focus in foci
                             append (terrain::streaming-domain-keys-near scene focus radius)))))
            (loop for key being the hash-keys of store
                  unless (member key keys) do (remhash key store))
            (dolist (key keys)
              (unless (gethash key store)
                (setf (gethash key store)
                      (terrain:materialize-world-source-chunk
                       source key 1 :edits (terrain:capture-world-source-chunk-edits source key)))))
            (terrain:rebuild-authored-world-resident-values scene keys)
            (setf previous foci)))))))

(defun run-server (&key (pathname (make-pathname :name "server"
                                                :defaults (luvcraft::default-luvcraft-world-pathname)))
                     (port wire:+default-port+) (name "Luvcraft") (seed 1) (relief :alpine)
                     (radius 1) (autosave 60) loopback (stop-p (constantly nil)))
  "Serve PATHNAME until STOP-P returns true for the session.
Checkpoint every AUTOSAVE seconds and on exit."
  (check-type port (integer 0 65535))
  (check-type autosave (real (0)))
  (check-type radius (integer 0 *))
  (let* ((world (server-world pathname seed relief))
         (reside (server-residency world radius))
         ;; The endpoint needs a name, not a participant. Empty ids cannot
         ;; join. With no character and no table entry this sends no pose,
         ;; appears in no welcome or save and occupies no player's place.
         (host (make-luvcraft-player :id "" :name name))
         (step 1/60))
    (funcall reside)
    (let ((session (host-luvcraft-world world host :port port :announce name :loopback loopback))
          (due (+ (wall-seconds) autosave)))
      (flet ((checkpoint ()
               (save-luvcraft-world world nil pathname)
               (session-log session "Saved ~A at sequence ~D." pathname (session-journal-head session))
               (setf due (+ (wall-seconds) autosave))))
        (unwind-protect
             (progn
               (unless (probe-file pathname) (checkpoint))
               (session-log session "Serving ~A on port ~A at sequence ~D."
                            pathname (or (net:endpoint-port (session-endpoint session)) :loopback)
                            (session-journal-head session))
               (call-paced step (lambda ()
                                  (advance-luvcraft-world world step)
                                  (funcall reside)
                                  (when (>= (wall-seconds) due) (checkpoint))
                                  (funcall stop-p session)))
               (checkpoint))
          (shutdown-luvcraft-world world))))))

(defun server-main (arguments)
  (let ((options nil) (stop nil))
    (loop while arguments
          for option = (pop arguments)
          do (flet ((value () (or (pop arguments) (error "~A needs a value." option))))
               (cond ((string= option "--world") (setf (getf options :pathname) (pathname (value))))
                     ((string= option "--port") (setf (getf options :port) (parse-integer (value))))
                     ((string= option "--name") (setf (getf options :name) (value)))
                     ((string= option "--seed") (setf (getf options :seed) (parse-integer (value))))
                     ((string= option "--relief")
                      (setf (getf options :relief)
                            (or (find (value) '(:alpine :meadow) :test #'string-equal)
                                (error "Expected alpine or meadow."))))
                     ((string= option "--radius") (setf (getf options :radius) (parse-integer (value))))
                     ((string= option "--autosave")
                      (setf (getf options :autosave) (parse-integer (value))))
                     (t (error "Unknown option ~A." option)))))
    ;; Signal handlers only request shutdown. Finish the current tick and
    ;; perform all I/O on the simulation thread, outside the interrupt.
    #+unix
    (flet ((stop-server (&rest ignored) (declare (ignore ignored)) (setf stop t)))
      (sb-sys:enable-interrupt sb-unix:sigterm #'stop-server)
      (sb-sys:enable-interrupt sb-unix:sigint #'stop-server))
    (apply #'run-server :stop-p (lambda (session) (declare (ignore session)) stop) options)))
