;;; test-builder-elpaish.el --- Tests for builder-elpaish -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; Covers the `elpaish' MCP service hosted by `builder-elpaish'.  Tests that
;; need ELPAish skip when it is not installed.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'builder-elpaish)

(ert-deftest builder-elpaish-test-provider-optional ()
  "The optional provider contributes only an available service."
  (let ((builder-elpaish-service nil))
    (should-not (builder-elpaish-provider)))
  (when builder-elpaish-service
    (let ((mcpkit-registry nil))
      (should (equal (builder-elpaish-provider) '(elpaish)))
      (should (mcpkit-get-service 'elpaish)))))

(declare-function mcpkit-get-service "mcpkit")
(declare-function mcpkit-service-tools "mcpkit")
(declare-function mcpkit-tool-handler "mcpkit")

(defun builder-elpaish-test--call (tool args)
  "Call MCP TOOL on the `elpaish' service with ARGS and return its result."
  (let* ((service (mcpkit-get-service 'elpaish))
         (handler (mcpkit-tool-handler (map-elt (mcpkit-service-tools service) (symbol-name tool))))
         result
         failure
         completed)
    (funcall handler args (lambda (err res)
                            (setq failure err result res completed t)))
    (let ((deadline (+ (float-time) 20)))
      (while (and (not completed) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (unless completed (error "Timed out waiting for %s" tool))
    (when failure (error "%s" failure))
    result))

(ert-deftest builder-elpaish-test-tools-async-metadata ()
  "Blocking ELPAish tools declare :async t."
  (skip-unless builder-elpaish-service)
  (let ((tools (mcpkit-service-tools (mcpkit-get-service 'elpaish))))
    (seq-do (lambda (name)
              (let ((tool (map-elt tools name)))
                (should tool)
                (should (mcpkit-tool-async tool))
                (should-not (mcpkit-tool-blocking tool))))
            '("elpaish_status" "elpaish_rebuild" "elpaish_workflow_dispatch"))))

(ert-deftest builder-elpaish-test-tools-registered ()
  "The elpaish service exposes the ELPAish archive/recipe tools."
  (skip-unless builder-elpaish-service)
  (let ((names (sort (map-keys (mcpkit-service-tools (mcpkit-get-service 'elpaish))) #'string<)))
    (should (equal names '("elpaish_rebuild" "elpaish_recipe" "elpaish_status"
                           "elpaish_workflow_dispatch")))))

(ert-deftest builder-elpaish-test-recipe-and-required-package ()
  "`elpaish_recipe' returns a snippet and rejects a missing package."
  (skip-unless builder-elpaish-service)
  (should (string-match-p "elpaish-register-package"
                          (plist-get (builder-elpaish-test--call 'elpaish_recipe '(:package "demo"))
                                     :snippet)))
  (should-error (builder-elpaish-test--call 'elpaish_recipe nil)))

(ert-deftest builder-elpaish-test-upgrade-redirects-to-arch ()
  "`elpaish_upgrade' redirects via `mcpkit-tool-aliases' to `arch__arch_elp_upgrade'."
  (skip-unless builder-elpaish-service)
  (should (equal (cdr (assoc "elpaish_upgrade" mcpkit-tool-aliases))
                 "arch__arch_elp_upgrade"))
  (let* ((arch-svc (mcpkit-define-service 'arch :description "Mock arch"))
         (svcs (list (cons builder-elpaish-service 'namespace)
                     (cons arch-svc 'namespace))))
    (mcpkit-register-tool 'arch_elp_upgrade arch-svc
      :description "Upgrade"
      (ignore args)
      (list :status "ok"))
    (should (equal (mcpkit-resolve-tool-name "elpaish_upgrade" svcs)
                   "arch__arch_elp_upgrade"))
    (should (equal (mcpkit-resolve-tool-name "elpaish__elpaish_upgrade" svcs)
                   "arch__arch_elp_upgrade"))))

(ert-deftest builder-elpaish-test-missing-elpaish-is-a-clear-error ()
  "Tool handlers explain that ELPAish is missing instead of failing obscurely."
  (cl-letf (((symbol-function 'require)
             (lambda (feature &rest _) (unless (eq feature 'elpaish-ops) feature))))
    (should-error (builder-elpaish--require-ops) :type 'user-error)))

(ert-deftest builder-elpaish-test-status-yields-async ()
  "`elpaish_status' dispatches asynchronously without blocking."
  (skip-unless builder-elpaish-service)
  (let* ((tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'elpaish))
                        "elpaish_status"))
         captured-form
         captured-cb
         result)
    (cl-letf (((symbol-function 'builder-elpaish--require-ops) #'ignore)
              ((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
               (lambda (form cb)
                 (setq captured-form form
                       captured-cb cb)
                 nil)))
      (funcall (mcpkit-tool-handler tool) '(:behind_only t)
               (lambda (err res) (setq result (or err res))))
      (should-not result)
      (should (string-match-p "elpaish-ops-status" (prin1-to-string captured-form)))
      (should (string-match-p ":behind-only t" (prin1-to-string captured-form)))
      (funcall captured-cb '(:total_packages 1 :behind_count 1 :packages []))
      (should (= (plist-get result :behind_count) 1)))))

(ert-deftest builder-elpaish-test-rebuild-accepts-custom-streams ()
  "`elpaish_rebuild' schema allows custom streams such as `eaf' and forwards them asynchronously."
  (skip-unless builder-elpaish-service)
  (let* ((tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'elpaish))
                        "elpaish_rebuild"))
         (schema (mcpkit-tool-input-schema tool))
         (stream-prop (plist-get (plist-get schema :properties) :stream))
         captured-form
         captured-cb
         result)
    (should-not (plist-get stream-prop :enum))
    (cl-letf (((symbol-function 'builder-elpaish--require-ops) #'ignore)
              ((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
               (lambda (form cb)
                 (setq captured-form form
                       captured-cb cb)
                 nil)))
      (funcall (mcpkit-tool-handler tool) '(:stream "eaf")
               (lambda (err res) (setq result (or err res))))
      (should-not result)
      (should (string-match-p "elpaish-ops-rebuild" (prin1-to-string captured-form)))
      (should (string-match-p ":stream 'eaf" (prin1-to-string captured-form)))
      (funcall captured-cb '(:status "ok" :stream "eaf"))
      (should (equal (plist-get result :stream) "eaf")))))

(ert-deftest builder-elpaish-test-workflow-dispatch-async-gh-fallback ()
  "`elpaish_workflow_dispatch' runs gh asynchronously via `make-process' when magit-dash is absent."
  (skip-unless builder-elpaish-service)
  (let ((fake-bin (make-temp-file "builder-elpaish-gh-" t)))
    (unwind-protect
        (let* ((fake-gh (expand-file-name "gh" fake-bin))
               (exec-path (list fake-bin))
               (tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'elpaish))
                              "elpaish_workflow_dispatch"))
               result)
          (with-temp-file fake-gh
            (insert "#!/bin/sh\nsleep 0.05\nexit 0\n"))
          (set-file-modes fake-gh #o755)
          (cl-letf (((symbol-function 'builder-elpaish--require-ops) #'ignore)
                    ((symbol-function 'elpaish-ops--magit-dash-workflow-p) (lambda () nil)))
            (funcall (mcpkit-tool-handler tool)
                     '(:workflow "ci.yml" :repo "owner/repo" :ref "main")
                     (lambda (err res) (setq result (or err res))))
            (should-not result)
            (let ((deadline (+ (float-time) 5)))
              (while (and (not result) (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should (equal (plist-get result :status) "ok"))
            (should (equal (plist-get result :method) "gh-cli"))))
      (ignore-errors (delete-directory fake-bin t)))))

(ert-deftest builder-elpaish-test-workflow-dispatch-missing-gh ()
  "`elpaish_workflow_dispatch' reports an error when neither magit-dash nor gh exists."
  (skip-unless builder-elpaish-service)
  (let ((exec-path nil))
    (cl-letf (((symbol-function 'builder-elpaish--require-ops) #'ignore)
              ((symbol-function 'elpaish-ops--magit-dash-workflow-p) (lambda () nil)))
      (let ((res (builder-elpaish-test--call
                  'elpaish_workflow_dispatch
                  '(:workflow "ci.yml" :repo "owner/repo" :ref "main"))))
        (should (equal (plist-get res :status) "error"))
        (should (string-match-p "Neither magit-dash nor the gh CLI"
                                (plist-get res :error)))))))

(ert-deftest builder-elpaish-test-characterize-batch-envelopes ()
  "Characterize real child PID and :mcp-error envelope handling in elpaish."
  (skip-unless builder-elpaish-service)
  (let (res done-p)
    (builder-elpaish--batch
     '(list (emacs-pid) "ok")
     (lambda (err val) (setq res (cons err val) done-p t)))
    (let ((deadline (+ (float-time) 10)))
      (while (and (not done-p) (< (float-time) deadline))
        (accept-process-output nil 0.02)))
    (should done-p)
    (should-not (car res))
    (should (/= (car (cdr res)) (emacs-pid)))
    (should (equal (cadr (cdr res)) "ok")))
  (let (res done-p)
    (builder-elpaish--batch
     '(condition-case err
          (error "elpaish boom")
        (error (list :mcp-error t :error (error-message-string err))))
     (lambda (err val) (setq res (cons err val) done-p t)))
    (let ((deadline (+ (float-time) 10)))
      (while (and (not done-p) (< (float-time) deadline))
        (accept-process-output nil 0.02)))
    (should done-p)
    (should (equal (car res) "elpaish boom"))
    (should-not (cdr res))))

(provide 'test-builder-elpaish)
;;; test-builder-elpaish.el ends here
