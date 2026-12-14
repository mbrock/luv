(in-package #:openai)

;; Carry the helper into saved Lisp images as well as checkout builds.
(defparameter *chatgpt-helper*
  #.(uiop:read-file-string (asdf:system-relative-pathname :openai "openai/chatgpt.py")))

(defvar *account-lock* (sb-thread:make-mutex :name "OpenAI account"))
(defvar *account* '(:unknown))
(defvar *account-process* nil)

(defun run-account-helper (action)
  (let ((process (uiop:launch-program
                  (list "python3" "-I" "-c" *chatgpt-helper* (string-downcase action))
                  :output :stream :error-output nil)))
    (when (eq action :login)
      (sb-thread:with-mutex (*account-lock*)
        (if (eq (first *account*) :login)
            (setf *account-process* process)
            (uiop:terminate-process process))))
    (unwind-protect
         (let ((line (read-line (uiop:process-info-output process) nil)))
           (when line (cl-json:decode-json-from-string line)))
      (uiop:close-streams process)
      (uiop:wait-process process))))

(defun change-account (action)
  "Start one browser operation off the canvas. Only publish display data."
  (sb-thread:with-mutex (*account-lock*)
    (let ((state (first *account*)))
      (cond
        ((and (eq state :login) (eq action :cancel))
         (setf *account* '(:cancelling))
         (when *account-process* (uiop:terminate-process *account-process*)))
        ((member state '(:login :logout :status :cancelling)) nil)
        ((eq action :api-key) (setf *account* (list :api-key)))
        ((member action '(:status :login :logout))
         (setf *account* (list action))
         (sb-thread:make-thread
          (lambda ()
            (let ((result (ignore-errors (run-account-helper action))))
              (sb-thread:with-mutex (*account-lock*)
                (setf *account-process* nil
                      *account*
                      (cond ((eq (first *account*) :cancelling) '(:unknown))
                            ((equal "connected" (cdr (assoc :status result)))
                             (list :connected (cdr (assoc :email result))))
                            (t (list :disconnected
                                     (or (cdr (assoc :error result))
                                         (unless result "Cannot start ChatGPT. Check Python and PyJWT.")))))))))
          :name "ChatGPT account")))))
  nil)

(defun account-state ()
  "A snapshot for display. The first read starts a local status check."
  (when (eq (first *account*) :unknown) (change-account :status))
  *account*)
