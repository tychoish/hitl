;;; hitl-plan-collect-test.el --- Collecting plan tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise plans whose first step collects the rest of their work.

;;; Code:

(require 'ert)
(require 'hitl-plan)
(require 'hitl-plan-collect)

(defvar hitl-plan-collect-test--done nil)

(defun hitl-plan-collect-test--scan (&rest _)
  "Return two things to tidy."
  '(a b))

(defmacro hitl-plan-collect-test--with-env (&rest body)
  "Run BODY with an isolated plan store and a `collect-test' domain."
  (declare (indent 0))
  `(let* ((hitl-plan-directory (make-temp-file "hitl-plan-collect-" t))
          (hitl-plan--store (make-hash-table :test #'equal))
          (hitl-plan--op-registry (make-hash-table :test #'equal))
          (hitl-plan--domain-registry (make-hash-table :test #'eq))
          (hitl-plan-collect--allowed (make-hash-table :test #'eq))
          (hitl-plan-collect--callbacks (make-hash-table :test #'eq))
          (hitl-plan-save-buffers nil)
          (hitl-plan-after-apply-functions nil)
          (hitl-plan-collect-test--done nil))
     (unwind-protect
         (progn
           (hitl-plan-register-domain 'collect-test :resolve-target #'identity
             :format-target #'hitl-plan-collect-format-target)
           (hitl-plan-register-op 'collect-test 'tidy
             :apply (lambda () (push hitl-plan-current-target hitl-plan-collect-test--done)))
           ,@body)
       (delete-directory hitl-plan-directory t))))

(defun hitl-plan-collect-test--settle (plan)
  "Let timers run until PLAN's first step leaves `waiting', for up to two seconds."
  (let ((deadline (+ (float-time) 2)))
    (while (and (eq 'waiting (hitl-plan-step-status (car (hitl-plan-steps plan))))
                (< (float-time) deadline))
      (sit-for 0.02))))

(defun hitl-plan-collect-test--run (collector &rest keys)
  "Create a plan collecting with COLLECTOR, start it and let the timer fire.
KEYS are passed to `hitl-plan-create-collecting'."
  (let ((plan (apply #'hitl-plan-create-collecting
                     :domain 'collect-test :collector collector :op 'tidy
                     :label "scan" keys)))
    (hitl-plan-collect-start plan)
    (should (eq 'waiting (hitl-plan-step-status (car (hitl-plan-steps plan)))))
    (hitl-plan-collect-test--settle plan)
    plan))

(ert-deftest hitl-plan-collect-appends-steps-and-stops-for-review ()
  (hitl-plan-collect-test--with-env
    (hitl-plan-register-collect 'collect-test :collectors '(hitl-plan-collect-test--scan))
    (let ((plan (hitl-plan-collect-test--run 'hitl-plan-collect-test--scan)))
      (should (equal '(done pending pending)
                     (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))))
      (should (eq 'paused (hitl-plan-status plan)))
      (should-not hitl-plan-collect-test--done)
      (hitl-plan-execute plan)
      (should (equal '(b a) hitl-plan-collect-test--done))
      (should (eq 'complete (hitl-plan-status plan))))))

(ert-deftest hitl-plan-collect-plist-response-sets-description-metadata-and-steps ()
  (hitl-plan-collect-test--with-env
    (let (seen)
      (hitl-plan-register-collect 'collect-test
        :collectors '(hitl-plan-collect-test--rich)
        :collected (lambda (plan response) (setq seen (list (hitl-plan-id plan) response))))
      (defun hitl-plan-collect-test--rich ()
        (list :targets '(a) :steps (list (list :op 'tidy :target 'extra))
              :description "found" :metadata '(:tree "t")))
      (let ((plan (hitl-plan-collect-test--run 'hitl-plan-collect-test--rich)))
        (should (equal "found" (hitl-plan-description plan)))
        (should (equal "t" (plist-get (hitl-plan-metadata plan) :tree)))
        (should (equal '(extra a)
                       (seq-map #'hitl-plan-step-target (cdr (hitl-plan-steps plan)))))
        (should (equal (hitl-plan-id plan) (car seen)))))))

(ert-deftest hitl-plan-collect-nothing-completes-the-plan ()
  (hitl-plan-collect-test--with-env
    (hitl-plan-register-collect 'collect-test :collectors '(ignore))
    (let ((plan (hitl-plan-collect-test--run 'ignore)))
      (should (eq 'complete (hitl-plan-status plan))))))

(ert-deftest hitl-plan-collect-error-fails-the-step ()
  (hitl-plan-collect-test--with-env
    (defun hitl-plan-collect-test--boom () (error "no network"))
    (hitl-plan-register-collect 'collect-test :collectors '(hitl-plan-collect-test--boom))
    (let* ((plan (hitl-plan-collect-test--run 'hitl-plan-collect-test--boom))
           (step (car (hitl-plan-steps plan))))
      (should (eq 'failed (hitl-plan-step-status step)))
      (should (string-match-p "no network" (hitl-plan-step-message step))))))

(ert-deftest hitl-plan-collect-refuses-unregistered-collector ()
  (hitl-plan-collect-test--with-env
    (hitl-plan-register-collect 'collect-test :collectors '(hitl-plan-collect-test--scan))
    (let ((plan (hitl-plan-create-collecting
                 :domain 'collect-test :collector 'delete-file :args '("/tmp/x") :op 'tidy)))
      (hitl-plan-execute plan nil 1)
      (should (eq 'failed (hitl-plan-step-status (car (hitl-plan-steps plan))))))))

(ert-deftest hitl-plan-collect-uses-the-given-runner ()
  (hitl-plan-collect-test--with-env
    (hitl-plan-register-collect 'collect-test :collectors '(hitl-plan-collect-test--scan))
    (let* (calls
           (plan (hitl-plan-create-collecting
                  :domain 'collect-test :collector 'hitl-plan-collect-test--scan
                  :feature 'feat :args '(1) :op 'tidy)))
      (hitl-plan-collect-start
       plan (lambda (fn args feature on-done _on-error)
              (push (list fn args feature) calls)
              (funcall on-done '(z))))
      (should (equal '((hitl-plan-collect-test--scan (1) feat)) calls))
      (hitl-plan-collect-test--settle plan)
      (should (equal '(done pending)
                     (seq-map #'hitl-plan-step-status (hitl-plan-steps plan)))))))

(ert-deftest hitl-plan-collect-regenerate-collects-again ()
  (hitl-plan-collect-test--with-env
    (hitl-plan-register-collect 'collect-test :collectors '(hitl-plan-collect-test--scan))
    (let ((plan (hitl-plan-collect-test--run 'hitl-plan-collect-test--scan)))
      (should (= 3 (length (hitl-plan-steps plan))))
      (hitl-plan-regenerate plan)
      (should (equal '(pending) (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))))
      (should (equal "scan" (cdr (hitl-plan-collect-format-target
                                  (hitl-plan-step-target (car (hitl-plan-steps plan))))))))))

(provide 'hitl-plan-collect-test)
;;; hitl-plan-collect-test.el ends here
