;;;; Only a palette name travels with a player. The coat and its brighter
;;;; nameplate ink are linear RGB, shared by every view.
(in-package #:luvcraft.luft.game)

(defparameter *avatar-appearances*
  '(("rust"   (0.53 0.09 0.03) (1.8 0.65 0.35))
    ("ocean"  (0.03 0.20 0.72) (0.45 1.05 1.9))
    ("fern"   (0.07 0.40 0.09) (0.65 1.7 0.60))
    ("violet" (0.35 0.07 0.66) (1.3 0.72 1.9))
    ("honey"  (0.85 0.43 0.03) (1.9 1.40 0.38))
    ("teal"   (0.02 0.43 0.37) (0.4 1.65 1.45))
    ("rose"   (0.68 0.04 0.19) (1.9 0.55 0.90))))

(defun valid-appearance-p (string)
  (not (null (assoc string *avatar-appearances* :test #'equal))))

(defun default-appearance (id)
  ;; Not SXHASH: even independently built clients must agree.
  (let ((hash 0))
    (loop for c across id do (setf hash (ldb (byte 32 0) (+ (* 31 hash) (char-code c)))))
    (nth (mod hash (length *avatar-appearances*)) *avatar-appearances*)))

(defun player-appearance (player)
  (or (assoc (getf (player-presence player) :appearance) *avatar-appearances* :test #'equal)
      (default-appearance (player-id player))))

(clim:define-command (com-avatar-color :command-table luvcraft-world :name "Avatar Color") ()
  (let* ((viewer (render:viewer-command-viewer))
         (workbench (luv.workbench:application-workbench viewer))
         (world (viewer-world viewer))
         (player (viewer-local-player viewer)))
    (flet ((choose (text)
             (let ((color (string-downcase (string-trim '(#\Space #\Tab) text))))
               (unless (valid-appearance-p color)
                 (error "Choose one of: ~{~A~^, ~}." (mapcar #'first *avatar-appearances*)))
               (set-presence-field world :appearance color)
               (luv.workbench:show-workbench-message workbench (format nil "Coat and nameplate: ~A" color))))
           (complete (text)
             (loop with prefix = (string-downcase text)
                   for (name) in *avatar-appearances*
                   when (uiop:string-prefix-p prefix name) collect name)))
      (if (world-session world)
          (luv.workbench:open-workbench-prompt
           workbench :label (format nil "Avatar color · wearing ~A" (first (player-appearance player)))
           :action "Wear" :swatches (loop for (name rgb) in *avatar-appearances*
                                          collect (cons name (apply #'clim:make-rgb-color rgb)))
           :completer #'complete
           :function (lambda (text) (call-companion-ui viewer (lambda () (choose text)))))
          (luv.workbench:show-workbench-message workbench "Join a multiplayer session to choose an avatar color.")))))
