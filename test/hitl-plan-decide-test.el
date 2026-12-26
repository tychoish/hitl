;;; hitl-plan-decide-test.el --- Decision tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Isolated policy and execution tests.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'hitl-plan)

(defmacro hitl-plan-decide-test--with-plan (&rest body)
  "Run BODY with an isolated, ordered decision plan."
  (declare (indent 0))
  `(let* ((hitl-plan-directory (make-temp-file "hitl-decide-" t))
          (hitl-plan--store (make-hash-table :test #'equal))
          (hitl-plan--domain-registry (copy-hash-table hitl-plan--domain-registry))
          (hitl-plan-save-buffers nil)
          (hitl-plan-step-functions nil)
          (hitl-plan-after-apply-functions nil))
     (require 'hitl-plan-decide)
     (hitl-plan-register-domain 'decision-test :resolve-target #'ignore)
     (unwind-protect
         (let* ((plan (hitl-plan-create
                       :domain 'decision-test :execution 'steps :ops '(decide)
                       :targets (copy-tree '((:id choice :prompt "Choose"
                                      :options ((no . "No") (yes . "Yes"))
                                      :default no)))))
                (step (car (hitl-plan-steps plan))))
           ,@body)
       (delete-directory hitl-plan-directory t))))

(ert-deftest hitl-plan-decide-run-default-and-set ()
  (hitl-plan-decide-test--with-plan
    (hitl-plan-execute plan)
    (should (eq (hitl-plan-step-status step) 'done))
    (should (eq (hitl-plan-step-response step) 'no)))
  (hitl-plan-decide-test--with-plan
    (setf (hitl-plan-step-meta step) '(:policy (set . yes)))
    (hitl-plan-execute plan)
    (should (eq (hitl-plan-step-response step) 'yes))))

(ert-deftest hitl-plan-decide-wait-save-load-answer ()
  (hitl-plan-decide-test--with-plan
    (setf (hitl-plan-step-meta step) '(:policy must-stop))
    (hitl-plan-execute plan)
    (should (eq (hitl-plan-step-status step) 'waiting))
    (should (equal (plist-get (hitl-plan-step-request step) :prompt) "Choose"))
    (setq plan (hitl-plan-load (hitl-plan-id plan))
          step (car (hitl-plan-steps plan)))
    (should (eq (hitl-plan-decide-policy step) 'must-stop))
    (should-error (hitl-plan-resolve-step plan (hitl-plan-step-id step) 'bad)
                  :type 'user-error)
    (hitl-plan-resolve-step plan (hitl-plan-step-id step) 'yes)
    (setq plan (hitl-plan-load (hitl-plan-id plan))
          step (car (hitl-plan-steps plan)))
    (hitl-plan-execute plan)
    (should (eq (hitl-plan-step-status step) 'done))
    (should (eq (hitl-plan-step-response step) 'yes))))

(ert-deftest hitl-plan-decide-invalid-target-at-creation ()
  (hitl-plan-decide-test--with-plan
    (should-error
     (hitl-plan-create :domain 'decision-test :execution 'steps :ops '(decide)
                       :targets '((:prompt "Choose" :options ((yes . "Yes"))
                                           :default no)))
     :type 'user-error)))

(ert-deftest hitl-plan-decide-requires-ordered-plans ()
  (hitl-plan-decide-test--with-plan
    (should-error
     (hitl-plan-create :domain 'decision-test :ops '(decide)
                       :targets (list (hitl-plan-step-target step)))
     :type 'user-error)))

(ert-deftest hitl-plan-decide-cold-registry-and-preset-roundtrip ()
  (hitl-plan-decide-test--with-plan
    (setf (hitl-plan-step-meta step) '(:policy (set . yes)))
    (hitl-plan-save plan)
    (let ((hitl-plan--op-registry (make-hash-table :test #'equal)))
      (setq plan (hitl-plan-load (hitl-plan-id plan)))
      (hitl-plan-execute plan)
      (let ((loaded-step (car (hitl-plan-steps plan))))
        (should (equal (hitl-plan-decide-policy loaded-step) '(set . yes)))
        (should (eq (hitl-plan-step-response loaded-step) 'yes))
        (should (eq (hitl-plan-step-status loaded-step) 'done))))))

(ert-deftest hitl-plan-decide-async-confirm-never-prompts ()
  (hitl-plan-decide-test--with-plan
    (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) 'fake-timer))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (ert-fail "Async executor prompted"))))
      (hitl-plan-execute-async plan :confirm-step t)
      (let ((session (hitl-plan-async-session plan)))
        (hitl-plan--async-tick session)
        (should (eq (hitl-plan-step-status step) 'waiting))
        (should (eq (hitl-plan-status plan) 'paused))))))

(ert-deftest hitl-plan-decide-restricted-risky ()
  (hitl-plan-decide-test--with-plan
    (setf (hitl-plan-step-target step)
          (plist-put (hitl-plan-step-target step) :risky t)
          (hitl-plan-metadata plan) '(:origin mcp))
    (should-error (hitl-plan-decide-check-policy plan step 'assume-default)
                  :type 'user-error)
    (should-error (hitl-plan-decide-check-policy plan step '(set . yes))
                  :type 'user-error)))

(ert-deftest hitl-plan-decide-logs-resolution ()
  (hitl-plan-decide-test--with-plan
    (let* (events
           (logx-event-hook (list (lambda (event) (push event events)))))
      (hitl-plan-execute plan)
      (should (seq-some
               (lambda (event)
                 (and (eq (plist-get event :cat) 'hitl-plan)
                      (string-match-p "no.*assume-default" (plist-get event :msg))))
               events)))))

(ert-deftest hitl-plan-decide-values-are-not-executor-markers ()
  (hitl-plan-decide-test--with-plan
    (let ((value (hitl-plan-async "ordinary choice")))
      (setf (hitl-plan-step-target step)
            (list :prompt "Choose" :options (list (cons value "Choice"))
                  :default value))
      (hitl-plan-execute plan)
      (should (eq (hitl-plan-step-status step) 'done))
      (should (equal (hitl-plan-step-response step) value)))))

(ert-deftest hitl-plan-decide-confirm-survives-async-answer ()
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (setf (hitl-plan-metadata plan) '(:async t))
    (hitl-plan-insert-steps
     plan nil (list (list :op 'decide :target (hitl-plan-step-target step))))
    (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) 'fake-timer)))
      (hitl-plan-execute-async plan :confirm-step t)
      (hitl-plan--async-tick (hitl-plan-async-session plan))
      (with-temp-buffer
        (hitl-plan-mode)
        (setq hitl-plan-ui--plan plan)
        (hitl-plan-ui-set-decision-policy plan step '(set . yes)))
      (let ((session (hitl-plan-async-session plan)))
        (hitl-plan--async-tick session)
        (hitl-plan--async-tick session))
      (should (eq (hitl-plan-step-status (cadr (hitl-plan-steps plan))) 'waiting)))))

(ert-deftest hitl-plan-decide-policies ()
  (require 'hitl-plan-decide)
  (let ((target '(:prompt "Choose" :options ((nil . "No") (yes . "Yes"))
                         :default nil)))
    (should (equal (hitl-plan-decide-resolve target 'assume-default)
                   '(:value nil)))
    (should (equal (hitl-plan-decide-resolve target 'must-stop) '(:stop)))
    (should (equal (hitl-plan-decide-resolve target '(set . yes)) '(:value yes)))
    (should-error (hitl-plan-decide-resolve target '(set . other)) :type 'user-error)
    (should-error (hitl-plan-decide-resolve target 'unknown) :type 'user-error)
    (should-error (hitl-plan-decide-resolve
                   (plist-put (copy-tree target) :default 'other) 'must-stop)
                  :type 'user-error)))

(ert-deftest hitl-plan-decide-ui-fold-and-keys ()
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (with-temp-buffer
      (hitl-plan-mode)
      (setq hitl-plan-ui--plan plan)
      (hitl-plan-ui--render plan)
      (goto-char (point-min))
      (let ((case-fold-search nil)) (search-forward "decide:"))
      (hitl-plan-ui-toggle-decision)
      (should (string-match-p "Choose" (buffer-string)))
      (let* ((suffixes (hitl-plan-ui--decision-suffixes plan step))
             (keys (mapcar #'car suffixes)))
        (should (= (length keys) (length (seq-uniq keys #'equal)))))
      (should (eq (keymap-lookup hitl-plan-mode-map "d") 'hitl-plan-ui-decision))
      (should (eq (keymap-lookup hitl-plan-mode-map "k") 'hitl-plan-ui-discard)))))

(ert-deftest hitl-plan-decide-ui-bulk-policy ()
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (with-temp-buffer
      (hitl-plan-mode)
      (setq hitl-plan-ui--plan plan)
      (dolist (policy '(must-stop (set . yes) assume-default))
        (hitl-plan-ui-set-decision-policies policy)
        (should (equal (hitl-plan-decide-policy step) policy)))
      (should-error (hitl-plan-ui-set-decision-policies '(set . bad))
                    :type 'user-error)
      (should (eq (hitl-plan-decide-policy step) 'assume-default)))))

(ert-deftest hitl-plan-decide-ui-answer-resumes ()
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (setf (hitl-plan-step-meta step) '(:policy must-stop))
    (hitl-plan-execute plan)
    (with-temp-buffer
      (hitl-plan-mode)
      (setq hitl-plan-ui--plan plan)
      (hitl-plan-ui-set-decision-policy plan step '(set . yes))
      (should (eq (hitl-plan-step-status step) 'done))
      (should (eq (hitl-plan-step-response step) 'yes)))))

(ert-deftest hitl-plan-decide-ui-menu-callbacks ()
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (with-temp-buffer
      (hitl-plan-mode)
      (setq hitl-plan-ui--plan plan)
      (let ((suffixes (hitl-plan-ui--decision-suffixes plan step)))
        (dolist (entry '(("a" . (set . no)) ("b" . (set . yes))
                         ("M" . must-stop) ("A" . assume-default)))
          (call-interactively (nth 2 (assoc (car entry) suffixes)))
          (should (equal (hitl-plan-decide-policy step) (cdr entry))))))
    (setf (hitl-plan-step-meta step) '(:policy must-stop))
    (hitl-plan-execute plan)
    (with-temp-buffer
      (hitl-plan-mode)
      (setq hitl-plan-ui--plan plan)
      (hitl-plan-ui--render plan)
      (should (string-search "Choose" (buffer-string))))))

(ert-deftest hitl-plan-decide-ui-bulk-validates-all-and-answers-waits ()
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (hitl-plan-insert-steps
     plan nil '((:op decide :target (:prompt "Different" :options ((other . "Other"))
                                            :default other))))
    (with-temp-buffer
      (hitl-plan-mode)
      (setq hitl-plan-ui--plan plan)
      (should-error (hitl-plan-ui-set-decision-policies '(set . yes))
                    :type 'user-error)
      (should (eq (hitl-plan-decide-policy step) 'assume-default))
      (hitl-plan-ui-set-decision-policies 'must-stop)
      (should (seq-every-p (lambda (item)
                            (eq (hitl-plan-decide-policy item) 'must-stop))
                          (hitl-plan-steps plan)))
      (hitl-plan-execute plan)
      (hitl-plan-ui-set-decision-policies 'assume-default)
      (should (eq (hitl-plan-status plan) 'complete)))))

(ert-deftest hitl-plan-decide-risky-always-blocks ()
  "Risky decisions always pause and reject non-must-stop policies even when unrestricted."
  (hitl-plan-decide-test--with-plan
    (let* ((risky-plan (hitl-plan-create
                        :domain 'decision-test :execution 'steps :ops '(decide)
                        :targets '((:id push :prompt "Push?"
                                        :options ((no . "No") (yes . "Yes"))
                                        :default no :risky t))))
           (risky-step (car (hitl-plan-steps risky-plan)))
           (hitl-plan-agent-may-apply t))
      (should (eq (hitl-plan-decide-policy risky-step) 'must-stop))
      (should-error (hitl-plan-decide-check-policy risky-plan risky-step 'assume-default)
                    :type 'user-error)
      (should-error (hitl-plan-decide-check-policy risky-plan risky-step '(set . yes))
                    :type 'user-error)
      (hitl-plan-execute risky-plan)
      (should (eq (hitl-plan-step-status risky-step) 'waiting))
      (should (eq (hitl-plan-status risky-plan) 'paused))
      (hitl-plan-resolve-step risky-plan (hitl-plan-step-id risky-step) 'yes "alice")
      (let ((s (aref (plist-get (hitl-plan-summary risky-plan) :steps) 0)))
        (should (equal (plist-get s :answered_by) "alice"))
        (should (stringp (plist-get s :answered_at))))
      (hitl-plan-execute risky-plan)
      (should (eq (hitl-plan-step-status risky-step) 'done))
      (should (eq (hitl-plan-step-response risky-step) 'yes)))
    ;; Even a tampered non-MCP risky step with :policy assume-default refuses to run.
    (setf (hitl-plan-step-target step)
          (plist-put (hitl-plan-step-target step) :risky t))
    (hitl-plan-execute plan)
    (should (eq (hitl-plan-step-status step) 'failed))))

(ert-deftest hitl-plan-decide-notify-on-blocked-and-complete ()
  "Notify hook runs when a plan blocks on a gate and when it completes."
  (hitl-plan-decide-test--with-plan
    (let* ((events nil)
           (hitl-plan-notify-functions
            (list (lambda (p state &optional st)
                    (push (list (hitl-plan-id p) state (and st (hitl-plan-step-id st)))
                          events))))
           (risky-plan (hitl-plan-create
                        :domain 'decision-test :execution 'steps :ops '(decide)
                        :targets '((:id push :prompt "Push?"
                                        :options ((no . "No") (yes . "Yes"))
                                        :default no :risky t))))
           (risky-step (car (hitl-plan-steps risky-plan))))
      (hitl-plan-execute risky-plan)
      (should (equal (caar events) (hitl-plan-id risky-plan)))
      (should (eq (cadar events) 'blocked))
      (hitl-plan-resolve-step risky-plan (hitl-plan-step-id risky-step) 'yes "alice")
      (hitl-plan-execute risky-plan)
      (should (eq (cadar events) 'complete)))))

(ert-deftest hitl-plan-decide-answer-step-preserves-risky-policy ()
  "Explicit human answers on pending/ready risky steps keep `must-stop'."
  (hitl-plan-decide-test--with-plan
    (let* ((risky-plan (hitl-plan-create
                        :domain 'decision-test :execution 'steps :ops '(decide)
                        :targets '((:id wt1 :prompt "Delete wt1?"
                                        :options ((nil . "Keep worktree")
                                                  (t . "Delete worktree"))
                                        :default nil :risky t))))
           (risky-step (car (hitl-plan-steps risky-plan))))
      (let ((hitl-plan-restricted t))
        (should-error (hitl-plan-decide-answer-step risky-plan risky-step t)
                      :type 'user-error))
      (should-error (hitl-plan-decide-answer-step risky-plan risky-step 'invalid)
                    :type 'user-error)
      (hitl-plan-decide-answer-step risky-plan risky-step nil "alice")
      (should (eq (hitl-plan-step-status risky-step) 'ready))
      (should (eq (hitl-plan-step-response risky-step) nil))
      (should (eq (hitl-plan-decide-policy risky-step) 'must-stop))
      (should (equal (plist-get (hitl-plan-step-meta risky-step) :answered-by) "alice"))
      (should (stringp (plist-get (hitl-plan-step-meta risky-step) :answered-at)))
      ;; Can change mind while still ready.
      (hitl-plan-decide-answer-step risky-plan risky-step t "bob")
      (should (eq (hitl-plan-step-response risky-step) t))
      (should (equal (plist-get (hitl-plan-step-meta risky-step) :answered-by) "bob"))
      (hitl-plan-execute risky-plan)
      (should (eq (hitl-plan-step-status risky-step) 'done))
      (should (eq (hitl-plan-step-response risky-step) t))
      (should (eq (hitl-plan-status risky-plan) 'complete))
      (should-error (hitl-plan-decide-answer-step risky-plan risky-step nil)
                    :type 'user-error))))

(ert-deftest hitl-plan-decide-ui-bulk-risky-approval ()
  "Bulk policy approves all risky decisions with common options and one confirm."
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (setf (hitl-plan-domain-resolve-target (hitl-plan-get-domain 'decision-test))
          #'identity)
    (let* ((applied nil)
           (_ (hitl-plan-register-op 'decision-test 'delete-wt
                :apply (lambda ()
                         (push (plist-get hitl-plan-current-target :wt) applied))))
           (wt-plan (hitl-plan-create
                     :domain 'decision-test :execution 'steps
                     :ops '(decide)
                     :targets '((:id wt1 :prompt "Delete wt1?"
                                     :options ((nil . "Keep worktree")
                                               (t . "Delete worktree"))
                                     :default nil :risky t)))))
      (hitl-plan-insert-steps
       wt-plan nil
       '((:op delete-wt :target (:wt "wt1"))
         (:op decide :target (:id wt2 :prompt "Delete wt2?"
                                  :options ((nil . "Keep worktree")
                                            (t . "Delete worktree"))
                                  :default nil :risky t))
         (:op delete-wt :target (:wt "wt2"))))
      (with-temp-buffer
        (hitl-plan-mode)
        (setq hitl-plan-ui--plan wt-plan)
        (let ((decide-steps (seq-filter
                             (lambda (s) (eq (hitl-plan-op-name (hitl-plan-step-op s)) 'decide))
                             (hitl-plan-steps wt-plan)))
              (seen-choices nil)
              (prompts nil))
          ;; Interactive reader offers labeled common options.
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (_prompt cands &rest _)
                       (setq seen-choices cands)
                       "set: Delete worktree")))
            (should (equal (hitl-plan-ui--read-decision-policy decide-steps)
                           '(set . t)))
            (should (member "set: Keep worktree" seen-choices))
            (should (member "set: Delete worktree" seen-choices)))
          ;; assume-default is still rejected on risky steps.
          (should-error (hitl-plan-ui-set-decision-policies 'assume-default)
                        :type 'user-error)
          ;; Invalid option fails atomically before prompting.
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (p) (push p prompts) t)))
            (should-error (hitl-plan-ui-set-decision-policies '(set . bad) t)
                          :type 'user-error))
          (should-not prompts)
          ;; Declining confirmation aborts without modifying any step.
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (p) (push p prompts) nil)))
            (should-error (hitl-plan-ui-set-decision-policies '(set . t) t)
                          :type 'user-error))
          (should (= 1 (length prompts)))
          (should (seq-every-p (lambda (s) (eq (hitl-plan-step-status s) 'pending))
                               decide-steps))
          ;; Confirming approves all risky steps while keeping policy must-stop.
          (setq prompts nil)
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (p) (push p prompts) t)))
            (hitl-plan-ui-set-decision-policies '(set . t) t))
          (should (= 1 (length prompts)))
          (should (string-match-p "Delete worktree" (car prompts)))
          (should (string-match-p "2 risky decision" (car prompts)))
          (should (seq-every-p (lambda (s)
                                 (and (eq (hitl-plan-step-status s) 'ready)
                                      (eq (hitl-plan-step-response s) t)
                                      (eq (hitl-plan-decide-policy s) 'must-stop)
                                      (plist-get (hitl-plan-step-meta s) :answered-by)))
                               decide-steps))
          (should-not applied)
          (should (string-match-p "-> Delete worktree (answered by " (buffer-string)))
          ;; Executing runs the whole plan without stopping.
          (hitl-plan-execute wt-plan)
          (should (eq (hitl-plan-status wt-plan) 'complete))
          (should (equal (sort applied #'string<) '("wt1" "wt2"))))))))

(ert-deftest hitl-plan-decide-ui-bulk-risky-resumes-waiting ()
  "Bulk approval resumes once when a risky decision is waiting."
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (let ((risky-plan (hitl-plan-create
                       :domain 'decision-test :execution 'steps :ops '(decide)
                       :targets '((:id d1 :prompt "First?"
                                       :options ((nil . "No") (t . "Yes"))
                                       :default nil :risky t)
                                  (:id d2 :prompt "Second?"
                                       :options ((nil . "No") (t . "Yes"))
                                       :default nil :risky t)))))
      (hitl-plan-execute risky-plan)
      (should (eq (hitl-plan-step-status (nth 0 (hitl-plan-steps risky-plan))) 'waiting))
      (should (eq (hitl-plan-step-status (nth 1 (hitl-plan-steps risky-plan))) 'pending))
      (with-temp-buffer
        (hitl-plan-mode)
        (setq hitl-plan-ui--plan risky-plan)
        (hitl-plan-ui-set-decision-policies '(set . t))
        (should (eq (hitl-plan-status risky-plan) 'complete))
        (should (seq-every-p (lambda (s)
                               (and (eq (hitl-plan-step-status s) 'done)
                                    (eq (hitl-plan-step-response s) t)
                                    (eq (hitl-plan-decide-policy s) 'must-stop)))
                             (hitl-plan-steps risky-plan)))))))

(ert-deftest hitl-plan-decide-ui-review-all-ahead-of-time ()
  "Reviewing decisions ahead of time displays summary, expands details, and saves answers without executing."
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (setf (hitl-plan-domain-resolve-target (hitl-plan-get-domain 'decision-test))
          #'identity)
    (let* ((applied nil)
           (_ (hitl-plan-register-op 'decision-test 'work
                :apply (lambda () (push hitl-plan-current-target applied))))
           (mixed (hitl-plan-create
                   :domain 'decision-test :execution 'steps :ops '(decide)
                   :targets '((:id d1 :prompt "Delete branch?"
                                   :context "Already merged"
                                   :options ((nil . "Keep") (t . "Delete"))
                                   :default nil :risky t)))))
      (hitl-plan-insert-steps
       mixed nil
       '((:op work :target "step-a")
         (:op decide :target (:id d2 :prompt "Notify team?"
                                  :options ((no . "Quiet") (yes . "Notify"))
                                  :default no))
         (:op decide :target (:id d3 :prompt "Tag release?"
                                  :options ((skip . "Skip") (tag . "Tag"))
                                  :default skip))))
      (with-temp-buffer
        (hitl-plan-mode)
        (setq hitl-plan-ui--plan mixed)
        (hitl-plan-ui--render mixed)
        (let ((s (buffer-string)))
          (should (string-match-p "^Decisions: +0/3 decided (3 pending, 1 risky awaiting answer) (TAB fold)$" s))
          (should (string-match-p "\\[RISKY\\]" s)))
        ;; Toggle-all expands all 3 decision steps, then collapses them.
        (hitl-plan-ui-toggle-all-decisions)
        (let ((s (buffer-string)))
          (should (string-match-p "Prompt: +Delete branch\\?" s))
          (should (string-match-p "Context: +Already merged" s))
          (should (string-match-p "- Keep \\[default\\]" s))
          (should (string-match-p "- Quiet \\[default\\]" s))
          (should (string-match-p "- Tag" s)))
        (hitl-plan-ui-toggle-all-decisions)
        (should-not (string-match-p "Prompt: +Delete branch\\?" (buffer-string)))
        ;; Review all 3 ahead of time: answer d1 (Delete), assume default d2, skip d3.
        (let ((answers '("Delete" "Policy: assume default (Quiet)" "Skip (leave unchanged)"))
              (prompts nil)
              (msgs nil))
          (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                     (lambda (prompt _cands &rest _)
                       (push prompt prompts)
                       (pop answers)))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) msgs))))
            (hitl-plan-ui-review-decisions))
          (should (= 3 (length prompts)))
          (should (string-match-p "\\[1/3 RISKY\\] Delete branch\\?" (nth 2 prompts)))
          (should (string-match-p "\\[2/3\\] Notify team\\?" (nth 1 prompts)))
          (should (string-match-p "\\[3/3\\] Tag release\\?" (nth 0 prompts)))
          (should (seq-some (lambda (m)
                              (string-match-p "Reviewed 3 decision(s): 1 answered, 1 policy set, 1 unchanged" m))
                            msgs)))
        ;; Nothing executed yet; d1 is ready with must-stop preserved, d2 pending, d3 pending.
        (should-not applied)
        (let ((d1 (nth 0 (hitl-plan-steps mixed)))
              (d2 (nth 2 (hitl-plan-steps mixed)))
              (d3 (nth 3 (hitl-plan-steps mixed))))
          (should (eq (hitl-plan-step-status d1) 'ready))
          (should (eq (hitl-plan-step-response d1) t))
          (should (eq (hitl-plan-decide-policy d1) 'must-stop))
          (should (plist-get (hitl-plan-step-meta d1) :answered-by))
          (should (eq (hitl-plan-step-status d2) 'pending))
          (should (eq (hitl-plan-decide-policy d2) 'assume-default))
          (should (eq (hitl-plan-step-status d3) 'pending)))
        (let ((s (buffer-string)))
          (should (string-match-p "^Decisions: +1/3 decided (2 pending) (TAB fold)$" s))
          (should (string-match-p "- Delete \\[chosen\\]" s)))
        ;; Executing now runs all steps smoothly without halting.
        (hitl-plan-execute mixed)
        (should (eq (hitl-plan-status mixed) 'complete))
        (should (equal applied '("step-a")))))))

(ert-deftest hitl-plan-decide-ui-review-restricted-and-reset ()
  "Restricted callers cannot review decisions; choosing a policy resets a ready step."
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (with-temp-buffer
      (hitl-plan-mode)
      (setq hitl-plan-ui--plan plan)
      (let ((hitl-plan-restricted t))
        (should-error (hitl-plan-ui-review-decisions) :type 'user-error))
      ;; Pre-answer, then reset back to must-stop policy during review.
      (hitl-plan-decide-answer-step plan step 'yes "alice")
      (should (eq (hitl-plan-step-status step) 'ready))
      (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                 (lambda (&rest _) "Policy: must stop")))
        (hitl-plan-ui-review-decisions))
      (should (eq (hitl-plan-step-status step) 'pending))
      (should-not (hitl-plan-step-response step))
      (should-not (plist-get (hitl-plan-step-meta step) :answered-by))
      (should (eq (hitl-plan-decide-policy step) 'must-stop))
      ;; Waiting decision + assume-default resolves to default without executing.
      (hitl-plan-execute plan)
      (should (eq (hitl-plan-step-status step) 'waiting))
      (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                 (lambda (&rest _) "Policy: assume default (No)")))
        (hitl-plan-ui-review-decisions))
      (should (eq (hitl-plan-step-status step) 'ready))
      (should (eq (hitl-plan-step-response step) 'no)))))

(ert-deftest hitl-plan-decide-ui-review-duplicate-labels-and-quit ()
  "Duplicate option labels are disambiguated and C-g preserves earlier saved answers."
  (require 'hitl-plan-ui)
  (hitl-plan-decide-test--with-plan
    (let* ((dup-plan (hitl-plan-create
                      :domain 'decision-test :execution 'steps :ops '(decide)
                      :targets '((:id d1 :prompt "First"
                                      :options ((a . "Same") (b . "Same"))
                                      :default a)
                                 (:id d2 :prompt "Second"
                                      :options ((no . "No") (yes . "Yes"))
                                      :default no))))
           (d1 (nth 0 (hitl-plan-steps dup-plan)))
           (d2 (nth 1 (hitl-plan-steps dup-plan)))
           (calls 0))
      (with-temp-buffer
        (hitl-plan-mode)
        (setq hitl-plan-ui--plan dup-plan)
        (cl-letf (((symbol-function 'hitl-plan-ui--complete)
                   (lambda (_prompt cands &rest _)
                     (cl-incf calls)
                     (if (= calls 1)
                         (progn
                           (should (assoc "Same (a)" cands))
                           (should (assoc "Same (b)" cands))
                           "Same (b)")
                       (signal 'quit nil)))))
          (condition-case nil
              (hitl-plan-ui-review-decisions)
            (quit nil)))
        (should (eq (hitl-plan-step-status d1) 'ready))
        (should (eq (hitl-plan-step-response d1) 'b))
        (should (eq (hitl-plan-step-status d2) 'pending))))))

(ert-deftest hitl-plan-decide-op-has-schema ()
  "The registered decide op includes a non-empty target schema."
  (require 'hitl-plan-decide)
  (hitl-plan-decide-register)
  (let ((spec (hitl-plan-get-op 'file-target 'decide)))
    (should spec)
    (should (hitl-plan-op-spec-schema spec))))

(provide 'hitl-plan-decide-test)
;;; hitl-plan-decide-test.el ends here
