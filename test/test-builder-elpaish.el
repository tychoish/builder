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
         result)
    (funcall handler args (lambda (err res) (if err (error "%s" err) (setq result res))))
    result))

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
  "`elpaish_upgrade' redirects via `mcpkit-tool-aliases' to `arch__arch_elpa_upgrade'."
  (skip-unless builder-elpaish-service)
  (should (equal (cdr (assoc "elpaish_upgrade" mcpkit-tool-aliases))
                 "arch__arch_elpa_upgrade"))
  (let* ((arch-svc (mcpkit-define-service 'arch :description "Mock arch"))
         (svcs (list (cons builder-elpaish-service 'namespace)
                     (cons arch-svc 'namespace))))
    (mcpkit-register-tool 'arch_elpa_upgrade arch-svc
      :description "Upgrade"
      (ignore args)
      (list :status "ok"))
    (should (equal (mcpkit-resolve-tool-name "elpaish_upgrade" svcs)
                   "arch__arch_elpa_upgrade"))
    (should (equal (mcpkit-resolve-tool-name "elpaish__elpaish_upgrade" svcs)
                   "arch__arch_elpa_upgrade"))))

(ert-deftest builder-elpaish-test-missing-elpaish-is-a-clear-error ()
  "Tool handlers explain that ELPAish is missing instead of failing obscurely."
  (cl-letf (((symbol-function 'require)
             (lambda (feature &rest _) (unless (eq feature 'elpaish-ops) feature))))
    (should-error (builder-elpaish--require-ops) :type 'user-error)))

(ert-deftest builder-elpaish-test-rebuild-accepts-custom-streams ()
  "`elpaish_rebuild' schema allows custom streams such as `eaf' and forwards them."
  (skip-unless builder-elpaish-service)
  (let* ((tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'elpaish))
                        "elpaish_rebuild"))
         (schema (mcpkit-tool-input-schema tool))
         (stream-prop (plist-get (plist-get schema :properties) :stream))
         (captured-stream nil))
    (should-not (plist-get stream-prop :enum))
    (cl-letf (((symbol-function 'builder-elpaish--require-ops) #'ignore)
              ((symbol-function 'elpaish-ops-rebuild)
               (lambda (&rest args)
                 (setq captured-stream (plist-get args :stream))
                 (list :status "ok" :stream (symbol-name captured-stream)))))
      (let ((res (builder-elpaish-test--call 'elpaish_rebuild '(:stream "eaf"))))
        (should (eq captured-stream 'eaf))
        (should (equal (plist-get res :stream) "eaf"))))))

(provide 'test-builder-elpaish)
;;; test-builder-elpaish.el ends here
