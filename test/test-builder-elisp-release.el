;;; test-builder-elisp-release.el --- Release adapter tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic integration tests; no real rebuild, upgrade or network calls.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'builder-elisp-release)

(defvar arch-elpa--active-plan)
(defvar arch-elpa-packages-list)
(defvar elpaish-github-repo-slug)

(defmacro builder-release-test--with-run (&rest body)
  "Run BODY with an isolated workflow RUN and release backend mocks."
  (declare (indent 0) (debug t))
  `(let* ((agent-shell-workflow-multi-package--runs
           (make-hash-table :test #'equal))
          (arch-elpa--active-plan nil)
          (arch-elpa-packages-list '(alpha))
          (run (list :id "release" :state 'waiting-ci :repos '("/tmp/alpha/")))
          (prompt nil)
          (tick nil)
          (response nil)
          (upgrade nil)
          (rebuild nil)
          (dispatched nil))
     (setf (map-elt agent-shell-workflow-multi-package--runs "release") run)
     (plist-put run :post-ci
                (lambda (context done)
                  (builder-elisp-release--continue context done 'stable)))
     (cl-letf (((symbol-function 'agent-shell-workflow-multi-package--prompt-user)
                (lambda (&rest args) (setq prompt (plist-get args :callback))))
               ((symbol-function 'arch-elpa-upgrade-packages)
                (lambda (&rest args) (push args upgrade)))
               ((symbol-function 'elpaish-ops-rebuild)
                (lambda (&rest args) (setq rebuild args) '(:status "ok")))
               ((symbol-function 'elpaish-ops-workflow-run)
                (lambda (&rest _args)
                  (setq dispatched t) '(:status "ok" :repo "test/elpaish")))
               ((symbol-function 'run-with-timer)
                (lambda (_delay _interval callback)
                  (setq tick callback) 'fake-timer))
               ((symbol-function 'agent-shell-workflow-multi-package--fetch-runs-async)
                (lambda (_repo callback) (setq response callback))))
       (agent-shell-workflow-multi-package--continue "release")
       (ignore tick response rebuild dispatched)
       ,@body)))

(ert-deftest builder-release-test-local-direct-skip ()
  (dolist (choice '("locally" "directly" "Complete without upgrading"))
    (builder-release-test--with-run
      (funcall prompt choice)
      (should (eq (plist-get run :state) 'completed))
      (if (equal choice "Complete without upgrading")
          (should-not upgrade)
        (should (equal (caar upgrade) 'alpha))
        (should (eq (plist-get (cdar upgrade) :refresh)
                    (equal choice "locally"))))
      (when (equal choice "locally")
        (should (equal rebuild '(:behind-only t :stream stable)))))))

(ert-deftest builder-release-test-remote-and-cancel ()
  (dolist (outcome '(success failure cancel))
    (builder-release-test--with-run
      (funcall prompt "GitHub workflow")
      (should dispatched)
      (should (eq (plist-get run :state) 'waiting-elpaish-ci))
      (funcall tick)
      (when (eq outcome 'cancel)
        (agent-shell-workflow-multi-package-cancel "release")
        (should-not (plist-get run :poll-timer)))
      (funcall response `(((status . "completed")
                           (conclusion . ,(if (eq outcome 'failure)
                                              "failure" "success")))))
      (should (eq (plist-get run :state)
                  (pcase outcome
                    ('success 'completed) ('failure 'blocked) (_ 'cancelled))))
      (if (eq outcome 'success)
          (should (plist-get (cdar upgrade) :refresh))
        (should-not upgrade)))))

(ert-deftest builder-release-test-prompt-errors-and-cancel ()
  (dolist (outcome '(error quit cancel))
    (builder-release-test--with-run
      (cl-letf (((symbol-function 'elpaish-ops-rebuild)
                 (lambda (&rest _args)
                   (if (eq outcome 'quit) (signal 'quit nil) (error "Broken")))))
        (when (eq outcome 'cancel)
          (agent-shell-workflow-multi-package-cancel "release"))
        (funcall prompt "locally")
        (should (eq (plist-get run :state)
                    (if (eq outcome 'error) 'blocked 'cancelled)))
        (should-not upgrade)))))

(ert-deftest builder-release-test-active-plan ()
  (builder-release-test--with-run
    (let ((arch-elpa--active-plan 'existing)
          added)
      (cl-letf (((symbol-function 'hitl-plan-add-op)
                 (lambda (&rest args) (setq added args)))
                ((symbol-function 'hitl-plan-ui-refresh-plan) #'ignore)
                ((symbol-function 'hitl-plan-review) #'ignore))
        (funcall prompt "directly")
        (should (equal added '(existing upgrade ((:pkg alpha :force nil)))))
        (should-not upgrade)
        (should (eq (plist-get run :state) 'completed))))))

(ert-deftest builder-release-test-backend-failures ()
  (dolist (scenario '(missing-rebuild rebuild-error dispatch-error missing-repo
                                     upgrade-error))
    (builder-release-test--with-run
      (cl-letf (((symbol-function 'elpaish-ops-rebuild)
                 (if (eq scenario 'missing-rebuild) nil
                   (lambda (&rest _args) '(:status "error" :errors ("broken")))))
                ((symbol-function 'elpaish-ops-workflow-run)
                 (lambda (&rest _args)
                   (if (eq scenario 'dispatch-error)
                       '(:status "error")
                     '(:status "ok"))))
                ((symbol-function 'arch-elpa-upgrade-packages)
                 (lambda (&rest _args) (error "Upgrade failed"))))
        (let ((elpaish-github-repo-slug nil))
          (funcall prompt
                   (pcase scenario
                     ((or 'missing-rebuild 'rebuild-error) "locally")
                     ('upgrade-error "directly")
                     (_ "GitHub workflow"))))
        (should (eq (plist-get run :state) 'blocked))
        (should (plist-get run :error))
        (should-not (plist-get run :post-ci-active))
        (should-not upgrade)))))

(ert-deftest builder-release-test-fetch-error ()
  (builder-release-test--with-run
    (funcall prompt "GitHub workflow")
    (cl-letf (((symbol-function 'agent-shell-workflow-multi-package--fetch-runs-async)
               (lambda (&rest _args) (error "Fetch failed"))))
      (funcall tick))
    (should (eq (plist-get run :state) 'blocked))
    (should-not (plist-get run :poll-timer))
    (should-not upgrade)))

(ert-deftest builder-release-test-entrypoints ()
  (let (captured)
    (cl-letf (((symbol-function 'agent-shell-workflow-multi-repo-run)
               (lambda (&rest args) (setq captured args) "run-id")))
      (should (equal (agent-shell-workflow-multi-package-run
                      :repos '("/tmp/alpha/") :commit-mode 'serial
                      :elpaish-stream 'stable :poll-interval 4 :max-ci-rounds 2)
                     "run-id"))
      (should (equal (plist-get captured :repos) '("/tmp/alpha/")))
      (should (eq (plist-get captured :commit-mode) 'serial))
      (should (= (plist-get captured :poll-interval) 4))
      (should (= (plist-get captured :max-ci-rounds) 2))
      (should (functionp (plist-get captured :post-ci))))))

(provide 'test-builder-elisp-release)
;;; test-builder-elisp-release.el ends here
