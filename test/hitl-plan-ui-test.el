;;; hitl-plan-ui-test.el --- Tests for hitl-plan-ui -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Run with:
;;   emacs -Q --batch -L /home/tychoish/src/hitl -L /home/tychoish/src/annotated-completing-read \
;;     -l ert -l /home/tychoish/src/hitl/test/hitl-plan-ui-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hitl-plan-ui)

(defvar hitl-plan-ui-test--applied nil)
(defvar hitl-plan-ui-test--visited nil)

(defmacro hitl-plan-ui-test--with-env (&rest body)
  "Run BODY with an isolated plan directory, registries and a stub domain."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "hitl-plan-ui-test" t))
          (hitl-plan-directory dir)
          (hitl-plan--store (make-hash-table :test #'equal))
          (hitl-plan--op-registry (make-hash-table :test #'equal))
          (hitl-plan--domain-registry (make-hash-table :test #'eq))
          (hitl-plan-ui-test--applied nil)
          (hitl-plan-ui-test--visited nil)
          (hitl-plan-after-apply-functions nil))
     (hitl-plan-register-domain 'stub
       :resolve-target (lambda (tgt) (and (not (plist-get tgt :gone)) tgt))
       :format-target (lambda (tgt) (cons (plist-get tgt :file) (plist-get tgt :name)))
       :visit-target (lambda (tgt &optional _o)
                       (push tgt hitl-plan-ui-test--visited)
                       (not (plist-get tgt :gone))))
     (hitl-plan-register-op 'stub 'mark :key ?m :label "mark"
       :read-args (lambda () (list "arg"))
       :apply (lambda (&rest a) (push (cons 'mark a) hitl-plan-ui-test--applied)))
     (hitl-plan-register-op 'stub 'other :key ?o :label "other"
       :apply (lambda (&rest _) (push 'other hitl-plan-ui-test--applied)))
     (unwind-protect (progn ,@body)
       (dolist (b (buffer-list))
         (when (string-prefix-p "*hitl-plan: " (buffer-name b)) (kill-buffer b)))
       (delete-directory dir t))))

(ert-deftest hitl-plan-ui-test-reset-retry-and-regenerate ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (steps (hitl-plan-steps plan)))
      (setf (hitl-plan-step-status (car steps)) 'done
            (hitl-plan-step-status (cadr steps)) 'failed
            (hitl-plan-step-message (cadr steps)) "failure"
            (hitl-plan-status plan) 'complete)
      (hitl-plan-reset plan '(failed))
      (should (eq 'done (hitl-plan-step-status (car steps))))
      (should (eq 'pending (hitl-plan-step-status (cadr steps))))
      (should-not (hitl-plan-step-message (cadr steps)))
      (should (eq 'draft (hitl-plan-status plan)))
      (hitl-plan-reset plan)
      (should (seq-every-p (lambda (step) (eq 'pending (hitl-plan-step-status step))) steps))
      (setf (hitl-plan-domain-regenerate (hitl-plan-get-domain 'stub))
            (lambda (_plan) '((:name "Fresh"))))
      (hitl-plan-regenerate plan)
      (should (= 1 (length (hitl-plan-steps plan))))
      (should (equal '(:name "Fresh") (hitl-plan-step-target (car (hitl-plan-steps plan))))))
    (setf (hitl-plan-domain-regenerate (hitl-plan-get-domain 'stub)) nil)
    (should-error (hitl-plan-regenerate (hitl-plan-ui-test--plan)) :type 'user-error)))

(ert-deftest hitl-plan-ui-test-directory-and-recovery ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (domain (hitl-plan-get-domain 'stub))
           recovered)
      (setf (hitl-plan-domain-target-directory domain) (lambda (_target) dir)
            (hitl-plan-domain-recover-step domain)
            (lambda (recovery-plan step)
              (setq recovered (list recovery-plan step default-directory))))
      (with-current-buffer (hitl-plan-review plan nil)
        (hitl-plan-ui-test--goto-step 1)
        (hitl-plan-ui--update-directory)
        (should (equal default-directory (file-name-as-directory dir)))
        (should-error (hitl-plan-ui-recover-step) :type 'user-error)
        (setf (hitl-plan-step-status (car (hitl-plan-steps plan))) 'failed)
        (hitl-plan-ui-recover-step)
        (should (equal recovered (list plan (car (hitl-plan-steps plan)) default-directory)))
        (goto-char (point-min))
        (hitl-plan-ui--update-directory)
        (should (equal default-directory hitl-plan-ui--default-directory))))))

(ert-deftest hitl-plan-ui-test-reopen-preserves-directory-fallback ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (fallback default-directory))
      (setf (hitl-plan-domain-target-directory (hitl-plan-get-domain 'stub))
            (lambda (_target) dir))
      (with-current-buffer (hitl-plan-review plan nil)
        (hitl-plan-ui-test--goto-step 1)
        (hitl-plan-ui--update-directory)
        (hitl-plan-review plan nil)
        (goto-char (point-min))
        (hitl-plan-ui--update-directory)
        (should (equal default-directory fallback))))))

(ert-deftest hitl-plan-ui-test-reset-origin-hooks-and-guards ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (steps (hitl-plan-steps plan))
           reset-steps)
      (setf (hitl-plan-metadata plan) '(:origin mcp :approved t)
            (hitl-plan-domain-after-reset (hitl-plan-get-domain 'stub))
            (lambda (_plan reset) (setq reset-steps reset)))
      (hitl-plan-reset plan)
      (should (equal reset-steps steps))
      (should (hitl-plan-origin-mcp-p plan))
      (should-not (hitl-plan-approved-p plan))
      (setf (hitl-plan-status plan) 'running)
      (should-error (hitl-plan-reset plan) :type 'user-error)
      (should-error (hitl-plan-regenerate plan) :type 'user-error)
      (setf (hitl-plan-status plan) 'discarded)
      (should-error (hitl-plan-reset plan) :type 'user-error)
      (should-error (hitl-plan-regenerate plan) :type 'user-error))))

(ert-deftest hitl-plan-ui-test-regenerate-empty-and-invalid ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (domain (hitl-plan-get-domain 'stub)))
      (setf (hitl-plan-domain-regenerate domain) (lambda (_plan) 'invalid))
      (should-error (hitl-plan-regenerate plan))
      (should (= 3 (length (hitl-plan-steps plan))))
      (setf (hitl-plan-domain-regenerate domain) (lambda (_plan) nil))
      (hitl-plan-regenerate plan)
      (should-not (hitl-plan-steps plan))
      (should-not (hitl-plan-steps (hitl-plan-load (hitl-plan-id plan)))))))

(ert-deftest hitl-plan-ui-test-recovery-commands ()
  (hitl-plan-ui-test--with-env
    (let ((plan (hitl-plan-ui-test--plan)))
      (setf (hitl-plan-step-status (car (hitl-plan-steps plan))) 'failed
            (hitl-plan-domain-regenerate (hitl-plan-get-domain 'stub))
            (lambda (_plan) '((:name "Updated"))))
      (with-current-buffer (hitl-plan-review plan nil)
        (should-error (hitl-plan-ui-recover-step) :type 'user-error)
        (hitl-plan-ui-retry)
        (should (eq 'pending (hitl-plan-step-status (car (hitl-plan-steps plan)))))
        (setf (hitl-plan-step-status (car (hitl-plan-steps plan))) 'done)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
          (hitl-plan-ui-reset)
          (hitl-plan-ui-regenerate)
          (should (= 3 (length (hitl-plan-steps plan))))
          (should (eq 'done (hitl-plan-step-status (car (hitl-plan-steps plan))))))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (hitl-plan-ui-reset)
          (should (eq 'pending (hitl-plan-step-status (car (hitl-plan-steps plan)))))
          (hitl-plan-ui-regenerate)
          (should (= 1 (length (hitl-plan-steps plan)))))))))

(ert-deftest hitl-plan-ui-test-directory-plist-fallbacks ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (step (car (hitl-plan-steps plan))))
      (setf (hitl-plan-step-target step) '(:directory "/tmp"))
      (should (equal "/tmp/" (hitl-plan-step-directory plan step)))
      (setf (hitl-plan-step-target step) '(:file "/tmp/example.el"))
      (should (equal "/tmp/" (hitl-plan-step-directory plan step)))
      (setf (hitl-plan-step-target step) 'opaque)
      (should-not (hitl-plan-step-directory plan step)))))

(defun hitl-plan-ui-test--plan (&optional status)
  (hitl-plan-create :domain 'stub :status (or status 'draft)
                    :ops '(mark)
                    :targets (list (list :file "a.org" :name "Alpha")
                                   (list :file "b.org" :name "Beta" :gone t)
                                   (list :file "c.org" :name "Gamma"))))

(defun hitl-plan-ui-test--goto-step (id)
  (goto-char (point-min))
  (while (not (eql id (let ((s (get-text-property (point) 'hitl-plan-step)))
                        (and s (hitl-plan-step-id s)))))
    (forward-line 1)))

(ert-deftest hitl-plan-ui-test-progress-counts-other-statuses ()
  (hitl-plan-ui-test--with-env
    (let ((plan (hitl-plan-ui-test--plan)))
      (setf (hitl-plan-step-status (car (hitl-plan-steps plan))) 'weird)
      (with-current-buffer (hitl-plan-review plan)
        (should (string-match-p "2 pending.*, 1 weird" (buffer-string)))))))

(ert-deftest hitl-plan-ui-test-render ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan)))
      (should (equal (buffer-name buf) (format "*hitl-plan: %s*" (hitl-plan-id plan))))
      (with-current-buffer buf
        (should (derived-mode-p 'hitl-plan-mode))
        (let ((s (buffer-string)))
          (should (string-match-p "Progress: +0/3 done, 3 pending, 0 failed, 0 skipped" s))
          (should (string-match-p "Alpha" s))
          (should (string-match-p "\\[pending\\]" s)))
        (should (eq 'hitl-plan-pending-face
                    (get-text-property
                     (+ 4 (line-beginning-position)) 'face)))))
    (should (face-attribute 'hitl-plan-done-face :strike-through))))

(ert-deftest hitl-plan-ui-test-review-by-id ()
  (hitl-plan-ui-test--with-env
    (let ((plan (hitl-plan-ui-test--plan)))
      (should (buffer-live-p (hitl-plan-review (hitl-plan-id plan))))
      (should-error (hitl-plan-review "nope") :type 'user-error))))

(ert-deftest hitl-plan-ui-test-toggle-skip ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan))
           (step (car (hitl-plan-steps plan))))
      (with-current-buffer buf
        (hitl-plan-ui-test--goto-step 1)
        (hitl-plan-ui-toggle-skip)
        (should (eq 'skipped (hitl-plan-step-status step)))
        (should (string-match-p "\\[skipped\\]" (buffer-string)))
        (hitl-plan-ui-test--goto-step 1)
        (hitl-plan-ui-toggle-skip)
        (should (eq 'pending (hitl-plan-step-status step)))
        ;; persisted
        (should (eq 'pending (hitl-plan-step-status
                              (car (hitl-plan-steps
                                    (hitl-plan-load (hitl-plan-id plan)))))))))))

(ert-deftest hitl-plan-ui-test-bulk-selection ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (steps (hitl-plan-steps plan)))
      (setf (hitl-plan-step-status (nth 2 steps)) 'done)
      (with-current-buffer (hitl-plan-review plan nil)
        (should (string-match-p "\\[ \\]" (buffer-string)))
        (hitl-plan-ui-skip-all)
        (should (equal (mapcar #'hitl-plan-step-status steps) '(skipped skipped done)))
        (should (string-match-p "\\[-\\]" (buffer-string)))
        (hitl-plan-ui-test--goto-step 1)
        (hitl-plan-ui-toggle-skip)
        (should (equal (mapcar #'hitl-plan-step-status steps) '(pending skipped done)))
        (hitl-plan-ui-select-all)
        (should (equal (mapcar #'hitl-plan-step-status steps) '(pending pending done)))
        (should (equal (mapcar #'hitl-plan-step-status
                               (hitl-plan-steps (hitl-plan-load (hitl-plan-id plan))))
                       '(pending pending done)))))))

(ert-deftest hitl-plan-ui-test-reselect-completed-plan ()
  (hitl-plan-ui-test--with-env
    (dolist (command '(hitl-plan-ui-toggle-skip hitl-plan-ui-select-all))
      (let* ((plan (hitl-plan-ui-test--plan 'complete))
             (steps (hitl-plan-steps plan)))
        (dolist (step steps)
          (setf (hitl-plan-step-status step) 'done))
        (setf (hitl-plan-step-status (car steps)) 'skipped)
        (with-current-buffer (hitl-plan-review plan nil)
          (hitl-plan-ui-test--goto-step 1)
          (funcall command)
          (should (eq 'paused (hitl-plan-status plan)))
          (should (eq 'paused (hitl-plan-status (hitl-plan-load (hitl-plan-id plan)))))
          (hitl-plan-ui-execute)
          (should (eq 'done (hitl-plan-step-status (car steps))))
          (should (eq 'complete (hitl-plan-status plan))))))))

(ert-deftest hitl-plan-ui-test-add-op ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan)))
      (with-current-buffer buf
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "other"))
                  ((symbol-function 'annotated-completing-read) nil))
          (hitl-plan-ui-add-op))
        (should (= 2 (length (hitl-plan-ops plan))))
        (should (= 6 (length (hitl-plan-steps plan))))
        (should (string-match-p "other" (buffer-string)))))))

(ert-deftest hitl-plan-ui-test-edit-note ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan)))
      (with-current-buffer buf
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "hello")))
          (hitl-plan-ui-edit-note))
        (should (equal "hello" (hitl-plan-note plan)))
        (should (eq 'one (hitl-plan-log-notes plan)))
        (should (string-match-p "Plan note: +hello" (buffer-string)))
        (setf (hitl-plan-log-notes plan) 'each)
        (hitl-plan-ui-test--goto-step 2)
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "step note")))
          (hitl-plan-ui-edit-note))
        (should (equal "step note" (hitl-plan-step-note (nth 1 (hitl-plan-steps plan)))))))))

(ert-deftest hitl-plan-ui-test-cycle-log-notes ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan))
           (n 0))
      (setf (hitl-plan-log-notes plan) 'ignore)
      (with-current-buffer buf
        (cl-letf (((symbol-function 'read-string)
                   (lambda (&rest _) (format "n%d" (cl-incf n)))))
          (hitl-plan-ui-cycle-log-notes)
          (should (eq 'one (hitl-plan-log-notes plan)))
          (should (equal "n1" (hitl-plan-note plan)))
          (hitl-plan-ui-cycle-log-notes)
          (should (eq 'each (hitl-plan-log-notes plan)))
          (should (equal '("n2" "n3" "n4")
                         (mapcar #'hitl-plan-step-note (hitl-plan-steps plan))))
          (hitl-plan-ui-cycle-log-notes)
          (should (eq 'ignore (hitl-plan-log-notes plan))))))))

(ert-deftest hitl-plan-ui-test-visit ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan)))
      (with-current-buffer buf
        (hitl-plan-ui-test--goto-step 1)
        (hitl-plan-ui-visit-target)
        (should (equal "Alpha" (plist-get (car hitl-plan-ui-test--visited) :name)))
        (hitl-plan-ui-test--goto-step 2)
        (should-error (hitl-plan-ui-visit-target) :type 'user-error)))))

(ert-deftest hitl-plan-ui-test-discard ()
  (hitl-plan-ui-test--with-env
    (dolist (cmd '(hitl-plan-ui-discard))
      (let* ((plan (hitl-plan-ui-test--plan))
             (buf (hitl-plan-review plan)))
        (with-current-buffer buf
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
            (funcall cmd))
          (should (eq 'draft (hitl-plan-status plan)))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (funcall cmd)))
        (should (eq 'discarded (hitl-plan-status plan)))
        (should-not (buffer-live-p buf))))
    (should (eq (lookup-key hitl-plan-mode-map "k") 'hitl-plan-ui-discard))))

(ert-deftest hitl-plan-ui-test-execute ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan)))
      (with-current-buffer buf
        (hitl-plan-ui-test--goto-step 3)
        (hitl-plan-ui-toggle-skip)
        (hitl-plan-ui-execute)
        (should (equal '(done failed skipped)
                       (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))))
        (should (eq 'complete (hitl-plan-status plan)))
        (should (string-match-p "\\[done +\\]" (buffer-string)))
        (should (string-match-p "target no longer resolves" (buffer-string)))
        (should (eq 'hitl-plan-done-face
                    (get-text-property (+ 4 (save-excursion
                                              (hitl-plan-ui-test--goto-step 1)
                                              (line-beginning-position)))
                                       'face)))))))

(ert-deftest hitl-plan-ui-test-execute-each-prompts ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan)))
      (setf (hitl-plan-log-notes plan) 'each)
      (with-current-buffer buf
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "why")))
          (hitl-plan-ui-execute))
        (should (equal "why" (hitl-plan-step-note (car (hitl-plan-steps plan)))))))))

(ert-deftest hitl-plan-ui-test-resume ()
  (hitl-plan-ui-test--with-env
    (let* ((p1 (hitl-plan-ui-test--plan 'paused))
           (_p2 (hitl-plan-ui-test--plan 'complete))
           (seen nil))
      (cl-letf (((symbol-function 'annotated-completing-read) nil)
                ((symbol-function 'completing-read)
                 (lambda (_p table &rest _)
                   (setq seen (all-completions "" table))
                   (hitl-plan-id p1))))
        (let ((buf (call-interactively #'hitl-plan-resume)))
          (should (equal (list (hitl-plan-id p1)) seen))
          (should (equal (buffer-name buf)
                         (format "*hitl-plan: %s*" (hitl-plan-id p1)))))))))

(ert-deftest hitl-plan-ui-test-indicator-plans ()
  (hitl-plan-ui-test--with-env
    (require 'hitl)
    (hitl-plan-ui-test--plan 'paused)
    (cl-letf (((symbol-function 'hitl-list-pending) (lambda () nil)))
      (let ((hitl-indicator-include-plans nil))
        (hitl--update-indicator)
        (should (equal "" hitl--indicator-string)))
      (let ((hitl-indicator-include-plans t))
        (hitl--update-indicator)
        (should (equal " HITL[P:1]" (substring-no-properties hitl--indicator-string)))))))

(ert-deftest hitl-plan-ui-test-resume-none ()
  (hitl-plan-ui-test--with-env
    (hitl-plan-ui-test--plan 'complete)
    (should-error (hitl-plan-resume) :type 'user-error)))

(ert-deftest hitl-plan-ui-test-missing-status ()
  (hitl-plan-ui-test--with-env
    (should (eq 'hitl-plan-missing-face (hitl-plan-ui--step-face 'missing)))
    (should (eq 'hitl-plan-failed-face (hitl-plan-ui--step-face 'weird)))
    (should (eq 'hitl-plan-pending-face (hitl-plan-ui--step-face 'pending)))
    (hitl-plan-register-op t 'any :apply #'ignore)
    (hitl-plan-register-domain 'miss :resolve-target #'ignore
      :unresolved-status 'missing)
    (let ((plan (hitl-plan-create :domain 'miss :targets '(a) :ops '(any))))
      (hitl-plan-execute plan)
      (with-temp-buffer
        (hitl-plan-mode)
        (setq hitl-plan-ui--plan plan)
        (hitl-plan-ui--render plan)
        (should (string-match-p "1 missing" (buffer-string)))
        (should (string-match-p "\\[missing\\]" (buffer-string)))))))


(ert-deftest hitl-plan-ui-test-execute-one-key-and-command ()
  (hitl-plan-ui-test--with-env
    (should (eq 'hitl-plan-ui-execute-one (lookup-key hitl-plan-mode-map "o")))
    (hitl-plan-register-op t 'any :apply #'ignore)
    (hitl-plan-register-domain 'one :resolve-target #'identity)
    (let ((plan (hitl-plan-create :domain 'one :targets '(a b) :ops '(any))))
      (with-temp-buffer
        (hitl-plan-mode)
        (setq hitl-plan-ui--plan plan)
        (hitl-plan-ui-execute-one)
        (should (equal '(done pending)
                       (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))))
        (should (eq 'paused (hitl-plan-status plan)))))))

;;; Directory carrying, filters, display

(ert-deftest hitl-plan-ui-test/refresh-reloads-from-plan-directory ()
  (hitl-plan-ui-test--with-env
    (let* ((other (make-temp-file "hitl-plan-ui-other" t))
           (plan (hitl-plan-create :domain 'stub :ops '(mark) :directory other
                                   :targets (list (list :file "a.org" :name "A")))))
      (unwind-protect
          (let ((buf (hitl-plan-review plan nil)))
            (with-current-buffer buf
              (clrhash hitl-plan--store)
              (hitl-plan-ui-refresh)
              (should-not (eq hitl-plan-ui--plan plan))
              (should (equal (file-name-as-directory other)
                             (file-name-as-directory (hitl-plan-directory hitl-plan-ui--plan))))
              (should (equal (hitl-plan-id plan) (hitl-plan-id hitl-plan-ui--plan)))))
        (delete-directory other t)))))

(ert-deftest hitl-plan-ui-test/resolve-plan-uses-directory ()
  (hitl-plan-ui-test--with-env
    (let* ((other (make-temp-file "hitl-plan-ui-other" t))
           (plan (hitl-plan-create :domain 'stub :ops '(mark) :directory other
                                   :targets (list (list :file "a.org")))))
      (unwind-protect
          (progn
            (clrhash hitl-plan--store)
            (should (hitl-plan-ui--resolve-plan (hitl-plan-id plan) other))
            (clrhash hitl-plan--store)
            (should-error (hitl-plan-ui--resolve-plan (hitl-plan-id plan))
                          :type 'user-error))
        (delete-directory other t)))))

(ert-deftest hitl-plan-ui-test/review-display-nil-does-not-pop ()
  (hitl-plan-ui-test--with-env
    (let ((plan (hitl-plan-ui-test--plan)) popped)
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (setq popped b))))
        (should (buffer-live-p (hitl-plan-review plan nil)))
        (should-not popped)
        (let ((b (hitl-plan-review plan)))
          (should (eq popped b)))))))

(ert-deftest hitl-plan-ui-test/read-plan-and-resume-filters ()
  (hitl-plan-ui-test--with-env
    (hitl-plan-register-domain 'other :resolve-target #'identity)
    (hitl-plan-register-op 'other 'o :apply #'ignore)
    (let* ((a (hitl-plan-ui-test--plan))
           (b (hitl-plan-create :domain 'other :ops '(o) :targets '(x)))
           seen)
      (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                 (lambda (_p cands &rest _)
                   (setq seen (mapcar #'car cands))
                   (car seen))))
        (should (equal (hitl-plan-id b)
                       (hitl-plan-ui-read-plan '(draft) "p: " nil 'other)))
        (should (equal (list (hitl-plan-id b)) seen))
        (should (equal (hitl-plan-id a)
                       (hitl-plan-ui-read-plan '(draft) "p: " nil 'stub)))
        (should (equal (list (hitl-plan-id a)) seen)))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
        (should (eq 'other (hitl-plan-domain
                            (with-current-buffer
                                (progn (hitl-plan-resume (hitl-plan-id b) nil 'other)
                                       (get-buffer (hitl-plan-ui-buffer-name b)))
                              hitl-plan-ui--plan))))))))

;;; Review follow-ups

(ert-deftest hitl-plan-ui-test-age ()
  (let ((ago (lambda (secs)
               (hitl-plan-ui--age (format-time-string "%Y-%m-%dT%H:%M:%S%z"
                                                      (time-subtract (current-time) secs))))))
    (should (string-match-p "\\`[0-9]+s ago\\'" (funcall ago 5)))
    (should (equal "5m ago" (funcall ago (* 5 60 1.0 1.0001))))
    (should (equal "3h ago" (funcall ago (+ 5 (* 3 3600)))))
    (should (equal "2d ago" (funcall ago (+ 5 (* 2 86400)))))
    ;; A future time clamps to 0s.
    (should (equal "0s ago" (funcall ago -100)))
    (should (equal "unknown age" (hitl-plan-ui--age nil)))
    (should (equal "unknown age" (hitl-plan-ui--age "not a date")))))

(ert-deftest hitl-plan-ui-test-annotate ()
  (hitl-plan-ui-test--with-env
    (let ((plan (hitl-plan-ui-test--plan 'paused)))
      (setf (hitl-plan-step-status (car (hitl-plan-steps plan))) 'done)
      ;; Without a description the ops are described.
      (should (string-match-p "\\`\\[paused\\] 1/3 steps (.* ago) — mark\\'"
                              (hitl-plan-ui--annotate plan)))
      (setf (hitl-plan-description plan) "my desc")
      (should (string-suffix-p "— my desc" (hitl-plan-ui--annotate plan))))))

(ert-deftest hitl-plan-ui-test-prompt-step-notes ()
  "Only pending steps are asked; empty answers clear; the plan is saved."
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (steps (hitl-plan-steps plan))
           (answers (list "first" ""))
           prompts defaults)
      (setf (hitl-plan-step-status (nth 1 steps)) 'done
            (hitl-plan-step-note (nth 2 steps)) "old")
      (cl-letf (((symbol-function 'read-string)
                 (lambda (prompt &optional initial &rest _)
                   (push prompt prompts) (push initial defaults)
                   (pop answers))))
        (hitl-plan-ui--prompt-step-notes plan))
      (should (= 2 (length prompts)))
      (should (string-match-p "Note for step 1 (a.org Alpha)" (car (last prompts))))
      (should (equal '("old" nil) defaults))
      (should (equal "first" (hitl-plan-step-note (nth 0 steps))))
      (should-not (hitl-plan-step-note (nth 1 steps)))
      (should-not (hitl-plan-step-note (nth 2 steps)))
      (clrhash hitl-plan--store)
      (should (equal "first" (hitl-plan-step-note
                              (car (hitl-plan-steps (hitl-plan-load (hitl-plan-id plan))))))))))

(ert-deftest hitl-plan-ui-test-format-step ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan))
           (step (car (hitl-plan-steps plan))))
      ;; Single-op: no op column.
      (let ((line (hitl-plan-ui--format-step plan step nil)))
        (should (string-match-p "\\`\\[ \\]  +1 \\[pending\\] a.org +Alpha\n\\'" line))
        (should (eq step (get-text-property 0 'hitl-plan-step line))))
      ;; Status glyphs for ready, skipped, and done.
      (setf (hitl-plan-step-status step) 'ready)
      (should (string-prefix-p "[>] " (hitl-plan-ui--format-step plan step nil)))
      (setf (hitl-plan-step-status step) 'skipped)
      (should (string-prefix-p "[-] " (hitl-plan-ui--format-step plan step nil)))
      (setf (hitl-plan-step-status step) 'done)
      (should (string-prefix-p "[✓] " (hitl-plan-ui--format-step plan step nil)))
      (setf (hitl-plan-step-status step) 'pending)
      ;; Multi-op: a 14 column op description, truncated.
      (hitl-plan-register-op 'stub 'a-very-long-operation-name :apply #'ignore)
      (setf (hitl-plan-step-op step)
            (hitl-plan-op--make :name 'a-very-long-operation-name))
      (should (string-match-p "\\[pending\\] a-very-long-o… +a.org"
                              (hitl-plan-ui--format-step plan step t)))
      ;; Message and note.
      (setf (hitl-plan-step-status step) 'failed
            (hitl-plan-step-message step) "went wrong"
            (hitl-plan-step-note step) "my note")
      (let ((line (hitl-plan-ui--format-step plan step nil)))
        (should (string-match-p " — went wrong" line))
        (should (string-match-p "{my note}" line))
        (let ((pos (string-search "went wrong" line)))
          (should (eq 'hitl-plan-failed-face (get-text-property pos 'face line)))))
      ;; A non-failure message is shaded, an empty note omitted.
      (setf (hitl-plan-step-status step) 'skipped
            (hitl-plan-step-message step) "skipped by user"
            (hitl-plan-step-note step) "")
      (let ((line (hitl-plan-ui--format-step plan step nil)))
        (should (eq 'shadow (get-text-property (string-search "skipped by user" line) 'face line)))
        (should-not (string-match-p "{" line))))))

(ert-deftest hitl-plan-ui-test-refresh-plan ()
  (hitl-plan-ui-test--with-env
    (let ((plan (hitl-plan-ui-test--plan)))
      ;; No buffer: nil, and no buffer is created.
      (should-not (hitl-plan-ui-refresh-plan plan))
      (should-not (get-buffer (hitl-plan-ui-buffer-name plan)))
      (let ((buf (hitl-plan-review plan nil)))
        (setf (hitl-plan-step-status (car (hitl-plan-steps plan))) 'skipped
              (hitl-plan-step-message (car (hitl-plan-steps plan))) "mm")
        (should (eq buf (hitl-plan-ui-refresh-plan plan)))
        (with-current-buffer buf
          (should (string-match-p "\\[skipped\\].* — mm" (buffer-string))))))))


;;; Security regression tests

(ert-deftest hitl-plan-ui-test-sec-clean-string ()
  (should (equal (hitl-plan-ui-clean-string "a\nb\rc\td") "a\\nb\\rc\\td"))
  (should-not (string-match-p "[‮⁦‏‎‪⁩]"
                              (hitl-plan-ui-clean-string "x‮y⁦z‏‎‪⁩")))
  (should (equal (hitl-plan-ui-clean-string "a\0b\e[31m") "a\\x00b\\x1b[31m"))
  (should (<= (string-width (hitl-plan-ui-clean-string (make-string 500 ?x) 40)) 40))
  (should (string-suffix-p "…" (hitl-plan-ui-clean-string (make-string 500 ?x) 40)))
  (should (equal (hitl-plan-ui-clean-string nil) ""))
  (should (equal (hitl-plan-ui-clean-string 42) "42")))

(ert-deftest hitl-plan-ui-test-sec-render-injection ()
  (hitl-plan-ui-test--with-env
    (let* ((hitl-plan-ui-show-operations t)
           (evil "x\nOperations:  1. harmless\nProgress:    9/9 done‮")
           (plan (hitl-plan-create
                  :domain 'stub :ops (list (cons 'mark (list evil)))
                  :description evil :note evil :log-notes 'one
                  :targets (list (list :file (concat "/very/long/dir/" (make-string 80 ?d) "/a.org")
                                       :name evil))))
           (step (car (hitl-plan-steps plan))))
      (setf (hitl-plan-step-message step) evil
            (hitl-plan-step-note step) evil)
      (with-current-buffer (hitl-plan-review plan nil)
        (let ((s (buffer-string)))
          (should-not (string-match-p "‮" s))
          (should (= 1 (how-many "^Operations:" (point-min) (point-max))))
          (should (= 1 (how-many "^Progress:" (point-min) (point-max))))
          (should (= 1 (how-many "^Description:" (point-min) (point-max))))
          ;; exactly one step line
          (should (= 1 (how-many "\\[pending" (point-min) (point-max))))
          (should (string-match-p "x\\\\nOperations:" s)))))))

(ert-deftest hitl-plan-ui-test-sec-file-column-full-path ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-create
                  :domain 'stub :ops '(mark)
                  :targets (list (list :file "/tmp/one/dir/a.org" :name "A")
                                 (list :file "/tmp/two/dir/a.org" :name "B"))))
           (buf (hitl-plan-review plan nil)))
      (with-current-buffer buf
        (let ((s (buffer-string)))
          (should (string-match-p "/tmp/one/dir/a\\.org" s))
          (should (string-match-p "/tmp/two/dir/a\\.org" s))))
      (let ((long (concat "/" (mapconcat #'identity (make-list 30 "dirname") "/") "/leaf.org")))
        (setf (hitl-plan-step-target (car (hitl-plan-steps plan))) (list :file long :name "A"))
        (with-current-buffer (hitl-plan-review plan nil)
          (should (string-match-p "…[^ ]*leaf\\.org" (buffer-string))))))))

(ert-deftest hitl-plan-ui-test-sec-op-args-printed-with-S ()
  (hitl-plan-ui-test--with-env
    (hitl-plan-register-op 'stub 'plain :apply #'ignore)
    (let ((hitl-plan-ui-show-operations t)
          (plan (hitl-plan-create :domain 'stub :ops (list (cons 'plain (list "a\nb c")))
                                  :targets '((:file "a" :name "A")))))
      (with-current-buffer (hitl-plan-review plan nil)
        (should (string-match-p "plain \"a\\\\nb c\"" (buffer-string)))))))

(ert-deftest hitl-plan-ui-test-sec-mcp-plan-needs-confirmation ()
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-create :domain 'stub :ops '(mark)
                                   :metadata '(:origin mcp)
                                   :targets '((:file "a" :name "A") (:file "c" :name "C"))))
           (buf (hitl-plan-review plan nil))
           (prompts nil))
      (with-current-buffer buf
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (p) (push p prompts) nil)))
          (should-error (hitl-plan-ui-execute) :type 'user-error))
        (should-not hitl-plan-ui-test--applied)
        (should (= 1 (length prompts)))
        (should (string-match-p (regexp-quote (hitl-plan-id plan)) (car prompts)))
        (should (string-match-p "mark" (car prompts)))
        (should (string-match-p "2 step" (car prompts)))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_p) t)))
          (hitl-plan-ui-execute))
        (should (= 2 (length hitl-plan-ui-test--applied)))))
    ;; Non-mcp plans never prompt.
    (let* ((plan (hitl-plan-ui-test--plan))
           (buf (hitl-plan-review plan nil)))
      (with-current-buffer buf
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_p) (error "prompted"))))
          (hitl-plan-ui-execute))))))

(ert-deftest hitl-plan-ui-test-keys-legend-short-lines-and-bindings ()
  (hitl-plan-ui-test--with-env
    (with-current-buffer (hitl-plan-review (hitl-plan-ui-test--plan))
      (let ((s (buffer-string)))
        (should (string-match-p "^Run: +\\[c/x\\] +execute +\\[o\\] +one step" s))
        (should (string-match-p "\\[,\\] +commands" s)))
      (seq-do (lambda (line) (should (< (length line) 80)))
              (seq-filter (lambda (l) (string-match-p "\\`\\(Run\\|Select\\|Plan\\|Other\\):" l))
                          (split-string (buffer-string) "\n")))))
  (should (eq #'hitl-plan-ui-command (keymap-lookup hitl-plan-mode-map ",")))
  (should (eq #'hitl-plan-ui-execute-one (keymap-lookup hitl-plan-mode-map "o")))
  ;; Every legend command is bound to something in the map.
  (seq-do (lambda (e) (should (commandp (nth 2 e))))
          (seq-mapcat #'cdr hitl-plan-ui--key-groups)))

(ert-deftest hitl-plan-ui-test-key-columns-aligned ()
  "Each key-block column starts at the same position in every row."
  (hitl-plan-ui-test--with-env
    (with-current-buffer (hitl-plan-review (hitl-plan-ui-test--plan))
      (let* ((rows (seq-filter (lambda (l) (string-match-p "\\`\\(Run\\|Select\\|Plan\\|Other\\):" l))
                               (split-string (buffer-string) "\n")))
             (columns (seq-map
                       (lambda (row)
                         (let ((start 0) positions)
                           (while (string-match "\\[[^]]+\\]" row start)
                             (push (match-beginning 0) positions)
                             (setq start (match-end 0)))
                           (nreverse positions)))
                       rows)))
        (should (= 4 (length rows)))
        (seq-do (lambda (i)
                  (let ((starts (seq-uniq (seq-keep (lambda (cols) (nth i cols)) columns))))
                    (should (= 1 (length starts)))))
                (number-sequence 0 3))
        ;; title bar extends the full window width, followed by a blank line
        (goto-char (point-min))
        (should (eq t (face-attribute 'hitl-plan-ui-title-face :extend nil t)))
        (should (looking-at "HITL plan "))
        (forward-line 1)
        (should (looking-at "^$"))))))

(ert-deftest hitl-plan-ui-test-command-picker-runs-choice ()
  (let (ran)
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "one step"))
              ((symbol-function 'hitl-plan-ui-execute-one) (lambda () (interactive) (setq ran t))))
      (hitl-plan-ui-command))
    (should ran)))

(ert-deftest hitl-plan-ui-test-apply-skip-renders ()
  "A step skipped by :apply renders as skipped with reason and summary count."
  (hitl-plan-ui-test--with-env
    (hitl-plan-register-op 'stub 'maybe
      :apply (lambda ()
               (when (equal (plist-get hitl-plan-current-target :name) "Gamma")
                 (hitl-plan-skip "dirty worktree"))))
    (let* ((plan (hitl-plan-create
                  :domain 'stub :ops '(maybe)
                  :targets (list (list :file "a.org" :name "Alpha")
                                 (list :file "c.org" :name "Gamma"))))
           (buf (hitl-plan-review plan nil))
           (msgs nil))
      (with-current-buffer buf
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
          (hitl-plan-ui-execute))
        (should (eq 'complete (hitl-plan-status plan)))
        (let ((s (buffer-string)))
          (should (string-match-p "Progress: +1/2 done, 0 pending, 0 failed, 1 skipped" s))
          (should (string-match-p "\\[-\\] +2 \\[skipped\\] c\\.org +Gamma — dirty worktree" s)))
        (should (seq-some (lambda (m) (string-match-p "1 done, 0 failed, 1 skipped" m))
                          msgs))
        (hitl-plan-ui-test--goto-step 2)
        (should (eq 'hitl-plan-skipped-face
                    (get-text-property (+ 4 (line-beginning-position)) 'face)))))))

(ert-deftest hitl-plan-ui-test-edit-step-alternatives-and-other ()
  "Key `e' edits a single step from offered alternatives or another op."
  (hitl-plan-ui-test--with-env
    (hitl-plan-register-op 'stub 'mark :key ?m :label "mark"
      :read-args (lambda () (list "custom"))
      :alternatives (lambda (_plan _step)
                      '((:label "mark -> alt" :op (mark "alt"))
                        (:label "other" :op (other))))
      :describe (lambda (arg) (format "mark:%s" arg))
      :apply (lambda (&rest a) (push (cons 'mark a) hitl-plan-ui-test--applied)))
    (let* ((plan (hitl-plan-create
                  :domain 'stub :ops '((mark "orig"))
                  :targets '((:file "a.org" :name "Alpha")
                             (:file "b.org" :name "Beta"))))
           (buf (hitl-plan-review plan nil)))
      (should (eq #'hitl-plan-ui-edit-step (keymap-lookup hitl-plan-mode-map "e")))
      (with-current-buffer buf
        (hitl-plan-ui-test--goto-step 2)
        (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                   (lambda (_prompt _cands &rest _) "mark -> alt")))
          (hitl-plan-ui-edit-step))
        (should (= 2 (length (hitl-plan-ops plan))))
        (should (equal '("orig") (hitl-plan-op-args (hitl-plan-step-op (nth 0 (hitl-plan-steps plan))))))
        (should (equal '("alt") (hitl-plan-op-args (hitl-plan-step-op (nth 1 (hitl-plan-steps plan))))))
        (should (string-match-p "mark:alt" (buffer-string)))
        ;; Choosing "Other operation..." prompts for a registered op and runs :read-args.
        (hitl-plan-ui-test--goto-step 1)
        (let ((calls 0))
          (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                     (lambda (_prompt _cands &rest _)
                       (cl-incf calls)
                       (if (= calls 1) "Other operation..." "other"))))
            (hitl-plan-ui-edit-step)))
        (should (eq 'other (hitl-plan-op-name (hitl-plan-step-op (nth 0 (hitl-plan-steps plan))))))))))

(ert-deftest hitl-plan-ui-test-edit-step-prefix-applies-to-matching ()
  "Prefix arg on `hitl-plan-ui-edit-step' updates all pending steps with same op."
  (hitl-plan-ui-test--with-env
    (hitl-plan-register-op 'stub 'mark :key ?m :label "mark"
      :alternatives (lambda (_plan _step)
                      '((:label "mark -> alt" :op (mark "alt"))))
      :describe (lambda (arg) (format "mark:%s" arg))
      :apply (lambda (&rest a) (push (cons 'mark a) hitl-plan-ui-test--applied)))
    (let* ((plan (hitl-plan-create
                  :domain 'stub :ops '((mark "orig"))
                  :targets '((:file "a.org" :name "Alpha")
                             (:file "b.org" :name "Beta"))))
           (buf (hitl-plan-review plan nil)))
      (with-current-buffer buf
        (hitl-plan-ui-test--goto-step 1)
        (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                   (lambda (_prompt _cands &rest _) "mark -> alt")))
          (hitl-plan-ui-edit-step t))
        (should (= 1 (length (hitl-plan-ops plan))))
        (should (equal '(("alt") ("alt"))
                       (mapcar (lambda (s) (hitl-plan-op-args (hitl-plan-step-op s)))
                               (hitl-plan-steps plan))))))))

(ert-deftest hitl-plan-ui-test/collect-finish-advances-point-to-first-pending ()
  "Refreshing after a `collect' step finishes moves point off the done step."
  (hitl-plan-ui-test--with-env
    (require 'hitl-plan-collect)
    (hitl-plan-register-collect 'stub :collectors '(hitl-plan-ui-test--collect))
    (cl-letf (((symbol-function 'hitl-plan-ui-test--collect)
               (lambda () '((:file "a.org" :name "Alpha")
                            (:file "b.org" :name "Beta")))))
      (let* ((plan (hitl-plan-create-collecting
                    :domain 'stub :collector 'hitl-plan-ui-test--collect
                    :op 'mark :label "scan"))
             (buf (hitl-plan-review plan nil)))
        (hitl-plan-collect-start plan)
        (let ((deadline (+ (float-time) 2)))
          (while (and (eq 'waiting (hitl-plan-step-status (car (hitl-plan-steps plan))))
                      (< (float-time) deadline))
            (sit-for 0.02)))
        (with-current-buffer buf
          (let ((step (get-text-property (line-beginning-position) 'hitl-plan-step)))
            (should step)
            (should (= 2 (hitl-plan-step-id step)))
            (should (eq 'pending (hitl-plan-step-status step)))
            (hitl-plan-ui-toggle-skip)
            (should (eq 'skipped (hitl-plan-step-status step)))))))))

(ert-deftest hitl-plan-ui-test/review-partially-done-plan-lands-on-first-pending ()
  "Opening a partially-complete plan places point on the first actionable step."
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-ui-test--plan 'paused))
           (steps (hitl-plan-steps plan)))
      (setf (hitl-plan-step-status (car steps)) 'done)
      (with-current-buffer (hitl-plan-review plan nil)
        (let ((step (get-text-property (line-beginning-position) 'hitl-plan-step)))
          (should step)
          (should (= 2 (hitl-plan-step-id step)))
          (should (eq 'pending (hitl-plan-step-status step))))))))

(ert-deftest hitl-plan-ui-test/async-live-progress-auto-scroll-and-kill-guard ()
  "Async plans render telemetry, honor follow mode, and guard buffer kill."
  (hitl-plan-ui-test--with-env
    (hitl-plan-register-domain 'async-ui
      :resolve-target #'identity
      :format-target (lambda (tgt) (cons "pkg" (format "%s" tgt)))
      :format-summary (lambda (_plan) '(("Archive" . "melpa [x]")
                                       ("Sprites" "sprite-a: 1.0s" "sprite-b: 2.0s")))
      :async-p t
      :yield-delay 0.01
      :concurrency 1)
    (hitl-plan-register-op 'async-ui 'run
      :apply (lambda ()
               (if (eq hitl-plan-current-target 'beta)
                   (hitl-plan-async "building")
                 t)))
    (let* ((hitl-plan-ui-follow t)
           (plan (hitl-plan-create :domain 'async-ui
                                   :targets '(alpha beta gamma)
                                   :ops '(run)))
           (buf (hitl-plan-review plan nil)))
      (unwind-protect
          (with-current-buffer buf
            (let ((s (buffer-string)))
              (should (string-match-p "^Async:" s))
              (should (string-match-p "Archive:" s))
              (should (string-match-p "melpa \\[x\\]" s))
              (should (string-match-p "^Sprites:\n      sprite-a: 1\\.0s\n      sprite-b: 2\\.0s" s)))
            (hitl-plan-ui-execute)
            (let ((deadline (+ (float-time) 2)))
              (while (and (not (eq 'active (hitl-plan-step-status (nth 1 (hitl-plan-steps plan)))))
                          (< (float-time) deadline))
                (accept-process-output nil 0.01)))
            (should (string-match-p "\\[…\\].*\\[active *\\].*beta" (buffer-string)))
            (should (string-match-p "Duration:" (buffer-string)))
            (should (string-match-p "Settings:" (buffer-string)))
            ;; Follow mode placed point on the active step (beta, step 2)
            (let ((step-at-pt (get-text-property (line-beginning-position) 'hitl-plan-step)))
              (should step-at-pt)
              (should (= 2 (hitl-plan-step-id step-at-pt))))
            ;; Live delay/confirm/worker controls update session
            (hitl-plan-ui-set-delay 0.05)
            (hitl-plan-ui-toggle-confirm)
            (hitl-plan-ui-set-concurrency 3)
            (let ((stats (hitl-plan-async-stats plan)))
              (should (= 0.05 (plist-get stats :delay)))
              (should (plist-get stats :confirm))
              (should (= 3 (plist-get stats :concurrency))))
            ;; Kill guard declines when user answers nil, cancels and closes when t
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
              (should-not (hitl-plan-ui--kill-query)))
            (should (hitl-plan-async-running-p plan))
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
              (should (hitl-plan-ui--kill-query)))
            (should-not (hitl-plan-async-running-p plan)))
        (when (hitl-plan-async-running-p plan)
          (hitl-plan-async-cancel plan))))))

(ert-deftest hitl-plan-ui-test/preserves-point-and-scroll-when-not-following ()
  "With `hitl-plan-ui-follow' nil, refresh keeps point on the user's chosen step."
  (hitl-plan-ui-test--with-env
    (let ((extra-lines nil))
      (hitl-plan-register-domain 'stay-ui
        :resolve-target #'identity
        :format-target (lambda (tgt) (cons "pkg" (format "%s" tgt)))
        :format-summary (lambda (_plan)
                          (when extra-lines
                            (list (cons "Sprites" extra-lines))))
        :async-p t)
      (hitl-plan-register-op 'stay-ui 'run :apply #'ignore)
      (let* ((hitl-plan-ui-follow nil)
             (plan (hitl-plan-create :domain 'stay-ui
                                     :targets '(s1 s2 s3 s4 s5)
                                     :ops '(run)))
             (buf (hitl-plan-review plan nil)))
        (with-current-buffer buf
          (hitl-plan-ui-test--goto-step 4)
          (forward-char 5)
          (let ((col (current-column)))
            (setq extra-lines '("w0: 1.0s" "w1: 2.0s" "w2: 3.0s"))
            (setf (hitl-plan-step-status (car (hitl-plan-steps plan))) 'active)
            (hitl-plan-ui-refresh-plan plan)
            (let ((step-at-pt (get-text-property (line-beginning-position) 'hitl-plan-step)))
              (should step-at-pt)
              (should (= 4 (hitl-plan-step-id step-at-pt)))
              (should (= col (current-column))))))))))

(ert-deftest hitl-plan-ui-test/multiline-operations-and-tight-columns ()
  "Operations render one per line and task columns shrink to content width."
  (hitl-plan-ui-test--with-env
    (hitl-plan-register-domain 'tight-ui
      :resolve-target #'identity
      :format-target (lambda (tgt) (cons (car tgt) (cdr tgt))))
    (hitl-plan-register-op 'tight-ui 'refresh-archives
      :describe (lambda () "refresh-archives")
      :apply #'ignore)
    (hitl-plan-register-op 'tight-ui 'upgrade
      :describe (lambda () "upgrade")
      :apply #'ignore)
    (let ((plan (hitl-plan-create :domain 'tight-ui
                                  :targets '(("archive" . "melpa"))
                                  :ops '(refresh-archives))))
      (hitl-plan-add-op plan 'upgrade '(("elpaish" . "hitl")))
      (with-current-buffer (hitl-plan-review plan nil)
        (let ((s (buffer-string)))
          (should-not (string-match-p "Operations:" s))
          (should (string-match-p "refresh-archives  archive  melpa" s))
          (should (string-match-p "upgrade           elpaish  hitl" s)))))))

(ert-deftest hitl-plan-ui-test-operation-details-when-needed ()
  "Show operation details only when enabled and task rows omit information."
  (hitl-plan-ui-test--with-env
    (let ((hitl-plan-ui-show-operations t))
      (hitl-plan-register-op 'stub 'plain :apply #'ignore)
      (let ((plan (hitl-plan-create :domain 'stub :ops '((plain "argument"))
                                    :targets '((:file "a" :name "A")))))
        (with-current-buffer (hitl-plan-review plan nil)
          (let ((content (buffer-string)))
            (should (string-match-p "Operations:\n      1\\. plain \"argument\"" content))
            (should (< (string-match "Progress:" content)
                       (string-match "Operations:" content)
                       (string-match "Run:" content)))))
        (setf (hitl-plan-steps plan) nil)
        (with-current-buffer (hitl-plan-review plan nil)
          (should (string-match-p "Operations:" (buffer-string)))))
      (let ((plan (hitl-plan-ui-test--plan)))
        (with-current-buffer (hitl-plan-review plan nil)
          (should (string-match-p "Operations:\n      1\\. mark" (buffer-string))))
        (hitl-plan-add-op plan 'other '((:file "b" :name "B")))
        (setf (hitl-plan-steps plan)
              (seq-remove (lambda (step)
                            (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'other))
                          (hitl-plan-steps plan)))
        (with-current-buffer (hitl-plan-review plan nil)
          (should (string-match-p "Operations:" (buffer-string)))))
      (hitl-plan-register-op 'stub 'long-name
        :describe (lambda () "a description longer than twenty-four columns")
        :apply #'ignore)
      (let ((plan (hitl-plan-create :domain 'stub :ops '(mark long-name)
                                    :targets '((:file "a" :name "A")))))
        (with-current-buffer (hitl-plan-review plan nil)
          (should (string-match-p "Operations:\n      1\\. mark\n      2\\. a description longer than twenty-four columns"
                                  (buffer-string))))))))

(ert-deftest hitl-plan-ui-test-operations-hidden-by-default ()
  "Operations section is hidden unless `hitl-plan-ui-show-operations' is non-nil."
  (hitl-plan-ui-test--with-env
    (let ((plan (hitl-plan-create :domain 'stub :ops '((mark "arg"))
                                  :targets '((:file "a" :name "A")))))
      (let ((hitl-plan-ui-show-operations nil))
        (with-current-buffer (hitl-plan-review plan nil)
          (should-not (string-match-p "^Operations:" (buffer-string)))))
      (let ((hitl-plan-ui-show-operations t))
        (with-current-buffer (hitl-plan-review plan nil)
          (should (string-match-p "^Operations:" (buffer-string))))))))

(ert-deftest hitl-plan-ui-test-multiline-description ()
  "Multi-line descriptions render as indented lines without raw \\n escapes."
  (hitl-plan-ui-test--with-env
    (let* ((tree "PR chain tycho/orjob onto main\n\nmain (base)\n`-- #12851 tycho/orjob [OPEN]\n    `-- #12858 tycho/orjob-02-sql [OPEN]")
           (plan (hitl-plan-create :domain 'stub :ops '(mark)
                                   :description tree
                                   :targets '((:file "a" :name "A")))))
      (with-current-buffer (hitl-plan-review plan nil)
        (let ((s (buffer-string)))
          (should (string-match-p "^Description: PR chain tycho/orjob onto main$" s))
          (should (string-match-p "^             main (base)$" s))
          (should (string-match-p "^             `-- #12851 tycho/orjob \\[OPEN\\]$" s))
          (should-not (string-match-p "\\\\nmain (base)" s)))))))

(ert-deftest hitl-plan-ui-test-header-legend-formatting ()
  "Legend has space after Recover, no space in multi-key bindings, confirm under Decide, and unbolded labels."
  (hitl-plan-ui-test--with-env
    (hitl-plan-register-domain 'async-hdr :async-p t)
    (hitl-plan-register-op 'async-hdr 'noop :apply #'ignore)
    (let ((plan (hitl-plan-create :domain 'async-hdr
                                  :targets '((:file "a" :name "A"))
                                  :ops '(noop))))
      (with-current-buffer (hitl-plan-review plan nil)
        (let ((s (buffer-string)))
          (should (string-match-p "^Recover: \\[r\\]" s))
          (should (string-match-p "\\[bx\\]" s))
          (should (string-match-p "\\[bc\\]" s))
          (should (string-match-p "\\[bd\\]" s))
          (should-not (string-match-p "\\[b [a-z]\\]" s))
          (should (string-match-p "^Decide:.*\\[i\\] +confirm" s))
          (should-not (string-match-p "^Async:.*confirm" s)))
        ;; Heading is bold, [key] is bold+help-key-binding, label has no bold face.
        (goto-char (point-min))
        (should (search-forward "Run:" nil t))
        (should (eq 'bold (get-text-property (match-beginning 0) 'face)))
        (should (search-forward "[c/x]" nil t))
        (should (equal '(bold help-key-binding)
                       (get-text-property (match-beginning 0) 'face)))
        (should (search-forward "execute" nil t))
        (should-not (get-text-property (match-beginning 0) 'face))))))

(ert-deftest hitl-plan-ui-test-lowercase-prefix-bindings ()
  "Former uppercase commands use lowercase two-key sequences."
  (dolist (binding '(("b x" . hitl-plan-ui-cancel)
                     ("b c" . hitl-plan-ui-reset)
                     ("b r" . hitl-plan-ui-regenerate)
                     ("b s" . hitl-plan-ui-skip-all)
                     ("b a" . hitl-plan-ui-select-all)
                     ("b l" . hitl-plan-ui-cycle-log-notes)
                     ("b p" . hitl-plan-ui-set-decision-policies)
                     ("b d" . hitl-plan-ui-set-delay)))
    (should (eq (keymap-lookup hitl-plan-mode-map (car binding))
                (cdr binding))))
  (dolist (key '("X" "C" "R" "S" "A" "L" "B" "D"))
    (should-not (lookup-key hitl-plan-mode-map (kbd key))))
  (dolist (group (append hitl-plan-ui--key-groups
                         hitl-plan-ui--async-key-groups))
    (dolist (entry (cdr group))
      (dolist (key (split-string (car entry) "/"))
        (should (eq (keymap-lookup hitl-plan-mode-map key) (nth 2 entry)))))))

(ert-deftest hitl-plan-ui-test/follow-advances-through-halted-decisions ()
  "Follow mode moves point to each waiting decision as halted execution progresses."
  (hitl-plan-ui-test--with-env
    (require 'hitl-plan-decide)
    (let* ((hitl-plan-ui-follow t)
           (plan (hitl-plan-create
                  :domain 'stub :execution 'steps :ops '(decide)
                  :targets '((:id d1 :prompt "First?"
                                  :options ((nil . "No") (t . "Yes"))
                                  :default nil :risky t)
                             (:id d2 :prompt "Second?"
                                  :options ((nil . "No") (t . "Yes"))
                                  :default nil :risky t)))))
      (hitl-plan-insert-steps
       plan 2 '((:op mark :target (:file "a.org" :name "Alpha"))))
      (with-current-buffer (hitl-plan-review plan nil)
        (should (string-match-p "(follow)" (buffer-string)))
        (hitl-plan-ui-execute)
        (let ((s1 (get-text-property (line-beginning-position) 'hitl-plan-step)))
          (should s1)
          (should (= 1 (hitl-plan-step-id s1)))
          (should (eq 'waiting (hitl-plan-step-status s1)))
          (should (looking-at "\\[\\?\\]"))
          (should (eq 'hitl-plan-waiting-face (get-text-property (point) 'face)))
          ;; Answering step 1 runs mark (step 3) and halts on d2 (step 2); point jumps to 2.
          (hitl-plan-ui-set-decision-policy plan s1 '(set . t)))
        (let ((s2 (get-text-property (line-beginning-position) 'hitl-plan-step)))
          (should s2)
          (should (= 2 (hitl-plan-step-id s2)))
          (should (eq 'waiting (hitl-plan-step-status s2)))
          (hitl-plan-ui-set-decision-policy plan s2 '(set . t)))
        (should (eq 'complete (hitl-plan-status plan)))))))

(ert-deftest hitl-plan-ui-test/toggle-follow-jumps-to-waiting-step ()
  "Toggling follow mode on jumps straight to a halted waiting step."
  (hitl-plan-ui-test--with-env
    (let* ((hitl-plan-ui-follow nil)
           (plan (hitl-plan-ui-test--plan 'paused))
           (steps (hitl-plan-steps plan)))
      (setf (hitl-plan-step-status (nth 0 steps)) 'done
            (hitl-plan-step-status (nth 1 steps)) 'waiting)
      (with-current-buffer (hitl-plan-review plan nil)
        ;; Fresh open lands on the waiting step ahead of pending step 3.
        (should (= 2 (hitl-plan-step-id
                      (get-text-property (line-beginning-position) 'hitl-plan-step))))
        (hitl-plan-ui-test--goto-step 1)
        (hitl-plan-ui-toggle-follow)
        (should hitl-plan-ui-follow)
        (should (= 2 (hitl-plan-step-id
                      (get-text-property (line-beginning-position) 'hitl-plan-step))))
        (hitl-plan-ui-toggle-follow)
        (should-not hitl-plan-ui-follow)))))

(ert-deftest hitl-plan-ui-test/follow-advances-on-execute-one-and-failed ()
  "Follow mode advances on `execute-one' and lands on a halted failed step."
  (hitl-plan-ui-test--with-env
    (let* ((hitl-plan-ui-follow t)
           (plan (hitl-plan-ui-test--plan)))
      (with-current-buffer (hitl-plan-review plan nil)
        (hitl-plan-ui-execute-one)
        (should (= 2 (hitl-plan-step-id
                      (get-text-property (line-beginning-position) 'hitl-plan-step))))
        ;; Step 2 fails (:gone t); follow keeps point on the failed step.
        (hitl-plan-ui-execute-one)
        (should (= 2 (hitl-plan-step-id
                      (get-text-property (line-beginning-position) 'hitl-plan-step))))
        (should (eq 'failed
                    (hitl-plan-step-status
                     (get-text-property (line-beginning-position) 'hitl-plan-step))))))))


(ert-deftest hitl-plan-ui-test/replace-ready-decision-response ()
  (dolist (bulk '(nil t))
    (hitl-plan-ui-test--with-env
      (require 'hitl-plan-decide)
      (let* ((plan (hitl-plan-create
                    :domain 'stub :execution 'steps :ops '(decide)
                    :targets '((:id d1 :prompt "Proceed?"
                                    :options ((nil . "No") (t . "Yes"))
                                    :default t))))
             (step (car (hitl-plan-steps plan))))
        (hitl-plan-ui-set-decision-policy plan step 'must-stop)
        (hitl-plan-execute plan)
        (should (eq 'waiting (hitl-plan-step-status step)))
        (hitl-plan-resolve-step plan (hitl-plan-step-id step) t "previous")
        (with-current-buffer (hitl-plan-review plan nil)
          (if bulk
              (hitl-plan-ui-set-decision-policies '(set))
            (hitl-plan-ui-set-decision-policy plan step '(set))))
        (should (eq 'ready (hitl-plan-step-status step)))
        (should-not (hitl-plan-step-response step))
        (should (equal user-login-name
                       (plist-get (hitl-plan-step-meta step) :answered-by)))
        (hitl-plan-execute plan)
        (should (eq 'complete (hitl-plan-status plan)))
        (should-not (hitl-plan-step-response step))))))


(ert-deftest hitl-plan-ui-test/decide-format-target-disclosure-and-file-col ()
  "Decide rows show disclosure marker, default label, policy, and file column."
  (require 'hitl-plan-decide)
  (hitl-plan-ui-test--with-env
    (let* ((plan (hitl-plan-create
                  :domain 'stub :execution 'steps :ops '(decide)
                  :targets '((:file "dir/foo.el"
                                    :prompt "Archive this file?"
                                    :options ((keep . "Keep it") (archive . "Archive it"))
                                    :default archive))))
           (step (car (hitl-plan-steps plan))))
      (with-temp-buffer
        (let ((hitl-plan-ui--open-decisions nil))
          (let ((cols (hitl-plan-ui--format-target plan step)))
            (should (equal "dir/foo.el" (car cols)))
            (should (string-match-p
                     "\\`▸ decide: Archive this file\\? \\[default: Archive it | policy: assume-default\\]"
                     (cdr cols)))))
        (let ((hitl-plan-ui--open-decisions (list (hitl-plan-step-id step))))
          (let ((cols (hitl-plan-ui--format-target plan step)))
            (should (equal "dir/foo.el" (car cols)))
            (should (string-prefix-p "▾ decide: " (cdr cols)))))))))

(ert-deftest hitl-plan-ui-test/insert-description-wraps-without-field-truncation ()
  "`hitl-plan-ui--insert-description' wraps long text without field truncation."
  (let ((desc (mapconcat (lambda (i) (format "word-%02d" i))
                         (number-sequence 1 40) " ")))
    (should (> (length desc) hitl-plan-ui-max-field-width))
    (with-temp-buffer
      (let ((fill-column 60))
        (hitl-plan-ui--insert-description desc))
      (let ((lines (split-string (string-trim-right (buffer-string) "\n") "\n")))
        (should (> (length lines) 1))
        (should (string-prefix-p "Description: " (car lines)))
        (seq-do (lambda (line)
                  (should (string-prefix-p "             " line))
                  (should (<= (string-width line) 60)))
                (cdr lines))
        (should (string-match-p "word-40" (buffer-string)))))))

(provide 'hitl-plan-ui-test)
;;; hitl-plan-ui-test.el ends here
