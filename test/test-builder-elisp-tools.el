;;; test-builder-elisp-tools.el --- Tests for builder's Elisp package tools -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; Covers `builder-elisp-check', `builder-scaffold', `builder-docs', the
;; worktree-aware package name and the MCP tools built on them.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'builder)
(require 'builder-elisp-check)
(require 'builder-scaffold)
(require 'builder-docs)

(defmacro builder-tools-test--with-dir (var &rest body)
  "Run BODY with VAR bound to a fresh temporary directory, deleted afterwards."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "builder-tools-" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defun builder-tools-test--write (file text)
  "Write TEXT to FILE, creating parent directories."
  (make-directory (file-name-directory file) t)
  (with-temp-file file (insert text)))

(defun builder-tools-test--package (root name &optional body)
  "Create package NAME under ROOT with BODY as its code; return the file."
  (let ((file (expand-file-name (concat name ".el") root)))
    (builder-tools-test--write
     file
     (format ";;; %1$s.el --- Demo package -*- lexical-binding: t; -*-\n\n;; Version: 0.1\n\n;;; Code:\n\n%2$s\n(provide '%1$s)\n;;; %1$s.el ends here\n"
             name (or body "(defun demo-fn () \"Return one.\" 1)")))
    file))

(defun builder-tools-test--tools (result tool)
  "Return the findings of TOOL in check RESULT."
  (seq-filter (lambda (f) (equal (plist-get f :tool) tool))
              (append (plist-get result :findings) nil)))

;;;; Package name in worktrees

(ert-deftest builder-test/package-name-plain-directory ()
  "A plain project directory names the package."
  (builder-tools-test--with-dir tmp
    (should (equal (builder-elisp-package--name (expand-file-name "demo" tmp)) "demo"))
    (should (equal (builder-elisp-package--name (expand-file-name "demo.el/" tmp)) "demo"))))

(ert-deftest builder-test/package-name-in-dot-wt-worktree ()
  "A .wt/<topic> worktree is named after its repository."
  (builder-tools-test--with-dir tmp
    (let ((wt (expand-file-name "demo/.wt/topic/" tmp)))
      (builder-tools-test--package wt "demo")
      (should (equal (builder-elisp-package--name wt) "demo"))
      (should (equal (cadr (builder-elisp-package--resolve wt)) "demo"))
      (should (builder-elisp-package-p wt)))))

(ert-deftest builder-test/package-name-worktree-keeps-matching-directory ()
  "A worktree directory that has its own <name>.el keeps that name."
  (builder-tools-test--with-dir tmp
    (let ((wt (expand-file-name "demo/.wt/other/" tmp)))
      (builder-tools-test--package wt "other")
      (should (equal (builder-elisp-package--name wt) "other")))))

;;;; builder-elisp-check

(ert-deftest builder-test/check-clean-package-passes ()
  "A clean package returns ok with no errors and leaves no .elc behind."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo")
    (let* ((builder-elisp-check-use-cache nil)
           (res (builder-elisp-check-package tmp :tools '(parens compile checkdoc))))
      (should (equal (plist-get res :status) "ok"))
      (should (= (plist-get res :errors) 0))
      (should (= (plist-get res :files) 1))
      (should (vectorp (plist-get res :findings)))
      (should-not (file-expand-wildcards (expand-file-name "*.elc" tmp))))))

(ert-deftest builder-test/check-unbalanced-parens-skip-other-checks ()
  "Unbalanced parens are the only finding reported for that file."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo" "(defun demo-fn () (+ 1 2)")
    (let* ((builder-elisp-check-use-cache nil)
           (res (builder-elisp-check-package tmp :tools '(parens compile checkdoc)))
           (findings (append (plist-get res :findings) nil)))
      (should (equal (plist-get res :status) "failed"))
      (should (seq-every-p (lambda (f) (equal (plist-get f :tool) "parens")) findings))
      (should (> (plist-get (car findings) :line) 0)))))

(ert-deftest builder-test/check-reports-compile-warnings-with-lines ()
  "Byte-compile warnings carry file, line and severity."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo" "(defun demo-fn () (demo-undefined-fn))")
    (let* ((builder-elisp-check-use-cache nil)
           (res (builder-elisp-check-package tmp :tools '(compile)))
           (finding (car (builder-tools-test--tools res "compile"))))
      (should finding)
      (should (string-match-p "demo-undefined-fn" (plist-get finding :message)))
      (should (equal (plist-get finding :severity) "warning"))
      (should (> (plist-get finding :line) 0))
      (should (equal (plist-get res :status) "ok")))))

(ert-deftest builder-test/check-cache-reuses-and-invalidates ()
  "Unchanged files are answered from the cache; edits invalidate it."
  (builder-tools-test--with-dir tmp
    (let ((file (builder-tools-test--package tmp "demo"))
          (builder-elisp-check-use-cache t)
          (builder-elisp-check--cache (make-hash-table :test #'equal)))
      (should (= (plist-get (builder-elisp-check-package tmp :tools '(parens checkdoc)) :cached) 0))
      (should (= (plist-get (builder-elisp-check-package tmp :tools '(parens checkdoc)) :cached) 2))
      (with-temp-file file
        (insert ";;; demo.el --- Demo -*- lexical-binding: t; -*-\n(defun demo-fn () (+ 1\n"))
      (let ((res (builder-elisp-check-package tmp :tools '(parens checkdoc))))
        (should (= (plist-get res :cached) 0))
        (should (equal (plist-get res :status) "failed"))))))

(ert-deftest builder-test/check-cache-does-not-alias-results ()
  "Cached findings survive callers that modify the returned vectors."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo" "(defun demo-fn () (demo-undefined-fn))")
    (let ((builder-elisp-check-use-cache t)
          (builder-elisp-check--cache (make-hash-table :test #'equal)))
      (let ((first (builder-elisp-check-package tmp :tools '(compile))))
        (aset (plist-get first :findings) 0 nil))
      (should (builder-tools-test--tools
               (builder-elisp-check-package tmp :tools '(compile)) "compile")))))

(ert-deftest builder-test/check-skips-unavailable-tools ()
  "Tools that cannot run are listed under :skipped, not failed."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo")
    (cl-letf (((symbol-function 'builder-elisp-check--unavailable)
               (lambda (tool) (when (eq tool 'relint) "relint not installed")))
              (builder-elisp-check-use-cache nil))
      (let ((res (builder-elisp-check-package tmp :tools '(parens relint))))
        (should (equal (plist-get res :status) "ok"))
        (should (equal (append (plist-get res :skipped) nil)
                       '("relint: relint not installed")))))))

(ert-deftest builder-test/check-honors-files-and-skips-tests ()
  "Discovery leaves out test files; :files overrides discovery."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo")
    (builder-tools-test--write (expand-file-name "test-demo.el" tmp) "(this is (broken")
    (let ((builder-elisp-check-use-cache nil))
      (should (equal (plist-get (builder-elisp-check-package tmp :tools '(parens)) :status) "ok"))
      (should (equal (plist-get (builder-elisp-check-package
                                 tmp :tools '(parens) :files '("test-demo.el"))
                                :status)
                     "failed")))))

(ert-deftest builder-test/static-findings-shared-by-lint-paths ()
  "`builder-elisp-static-findings' reports long docstring lines per file."
  (builder-tools-test--with-dir tmp
    (let ((file (builder-tools-test--package
                 tmp "demo"
                 (format "(defun demo-fn ()\n  %S\n  1)" (make-string 100 ?x)))))
      (let ((findings (builder-elisp-static-findings tmp (list file))))
        (should (= (length findings) 1))
        (should (equal (plist-get (car findings) :file) file))
        (should (string-match-p "exceeds" (builder-elisp--finding-text (car findings))))))))

(ert-deftest builder-test/static-checks-subsequent-defun-docstring-lines ()
  "`builder-elisp-check-docstrings' checks every docstring line, not just line 1."
  (builder-tools-test--with-dir tmp
    (let ((file (builder-tools-test--package
                 tmp "demo"
                 (format "(defun demo-fn ()\n  \"Short summary.\n%s\"\n  1)"
                         (make-string 85 ?a)))))
      (let ((findings (builder-elisp-check-docstrings file)))
        (should (= (length findings) 1))
        (should (string-match-p "line 2 exceeds 80" (car findings)))))))

(ert-deftest builder-test/static-checks-test-helper-load-path ()
  "`builder-elisp-check-test-files' flags missing load-path before test-helper."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo")
    (builder-tools-test--write (expand-file-name "test/test-helper.el" tmp)
                               "(provide 'test-helper)\n")
    (builder-tools-test--write (expand-file-name "test/test-bad.el" tmp)
                               "(require 'ert)\n(require 'test-helper)\n")
    (builder-tools-test--write
     (expand-file-name "test/test-good.el" tmp)
     "(require 'ert)\n(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))\n(require 'test-helper)\n")
    (let ((findings (builder-elisp-check-test-files tmp)))
      (should (= (length findings) 1))
      (should (string-suffix-p "test-bad.el" (plist-get (car findings) :file)))
      (should (string-match-p "test-helper" (plist-get (car findings) :message))))
    ;; When CI explicitly passes load-paths containing test, no error is emitted.
    (builder-tools-test--write
     (expand-file-name ".github/workflows/ci.yml" tmp)
     "steps:\n  - uses: tychoish/elisp-ci@main\n    with:\n      load-paths: \". test\"\n")
    (should-not (builder-elisp-check-test-files tmp))))

(ert-deftest builder-test/strict-compile-catches-free-vars-as-errors ()
  "Strict compile mode enables `free-vars' and fails on warnings."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package
     tmp "demo"
     "(defun demo-fn () demo-declared-later)\n(defvar demo-declared-later nil)")
    (let* ((builder-elisp-check-use-cache nil)
           (res (builder-elisp-check-package tmp :tools '(compile) :strict t))
           (findings (builder-tools-test--tools res "compile")))
      (should (equal (plist-get res :status) "failed"))
      (should (> (plist-get res :errors) 0))
      (should (seq-some (lambda (f)
                          (and (equal (plist-get f :severity) "error")
                               (string-match-p "demo-declared-later"
                                               (plist-get f :message))))
                        findings)))))

(ert-deftest builder-test/mcp-elisp-validate-combines-preflight-and-tests ()
  "`elisp_validate' runs isolated strict preflight and ERT tests in one call."
  (builder-tools-test--with-dir base
    (let ((tmp (expand-file-name "demo/" base)))
      (builder-tools-test--package tmp "demo" "(defun demo-fn () \"Return one.\" 1)")
      (builder-tools-test--write
       (expand-file-name "test/test-demo.el" tmp)
       "(require 'ert)\n(require 'demo)\n(ert-deftest demo-test/ok () (should (= (demo-fn) 1)))\n")
      (let ((ok-res (builder-mcp-call-tool 'elisp_validate (list :directory tmp))))
        (should (equal (plist-get ok-res :status) "ok"))
        (should (eq (plist-get ok-res :success) t))
        (should (equal (plist-get (plist-get ok-res :tests) :passed) 1)))
      ;; Break free-var order -> elisp_validate fails even though tests pass.
      (builder-tools-test--package
       tmp "demo"
       "(defun demo-fn () \"Return one.\" (if demo-later 2 1))\n(defvar demo-later nil)")
      (let ((bad-res (builder-mcp-call-tool 'elisp_validate (list :directory tmp))))
        (should (equal (plist-get bad-res :status) "failed"))
        (should (eq (plist-get bad-res :success) :json-false))
        (should (> (plist-get (plist-get bad-res :preflight) :errors) 0))))))

;;;; builder-scaffold

(ert-deftest builder-test/scaffold-ci-workflow-toggles-steps ()
  "The workflow includes only the requested steps and dependencies."
  (let ((full (builder-scaffold-ci-workflow :dependencies '(dash "f"))))
    (should (string-match-p "dependencies: \"dash f\"" full))
    (should (string-match-p "/lint@main" full))
    (should (string-match-p "/coverage@main" full))
    (should (string-match-p "codecov-action" full))
    (should (string-match-p "\"29.4\"" full)))
  (let ((bare (builder-scaffold-ci-workflow :with-lint nil :with-coverage nil)))
    (should-not (string-match-p "lint" bare))
    (should-not (string-match-p "coverage" bare))
    (should-not (string-match-p "dependencies" bare)))
  (should-not (string-match-p "codecov-action"
                              (builder-scaffold-ci-workflow :with-codecov nil))))

(ert-deftest builder-test/scaffold-ci-workflow-uses-customization ()
  "Action repository, ref and Emacs versions are customizable."
  (let ((builder-scaffold-ci-action "me/ci")
        (builder-scaffold-ci-action-ref "v1")
        (builder-scaffold-ci-emacs-versions '("31.1")))
    (let ((text (builder-scaffold-ci-workflow)))
      (should (string-match-p "uses: me/ci/lint@v1" text))
      (should (string-match-p "uses: me/ci@v1" text))
      (should (string-match-p "\"31.1\"" text))
      (should-not (string-match-p "29.4" text)))))

(ert-deftest builder-test/scaffold-package-dry-run-writes-nothing ()
  "Dry run reports the files it would create and writes none."
  (builder-tools-test--with-dir tmp
    (let* ((dir (expand-file-name "demo" tmp))
           (res (builder-scaffold-package "demo" :directory dir :dry-run t)))
      (should (eq (plist-get res :dry_run) t))
      (should (= (length (plist-get res :created)) 4))
      (should-not (file-exists-p dir)))))

(ert-deftest builder-test/scaffold-package-writes-and-never-overwrites ()
  "A real run writes the four files; a second run leaves them untouched."
  (builder-tools-test--with-dir tmp
    (let* ((dir (expand-file-name "demo" tmp))
           (builder-scaffold-author "Ada Lovelace")
           (builder-scaffold-email "ada@example.org")
           (builder-scaffold-github-owner "ada")
           (res (builder-scaffold-package "demo" :directory dir :summary "A demo"
                                          :dependencies '(dash))))
      (should (= (length (plist-get res :created)) 4))
      (should (file-exists-p (expand-file-name ".gitignore" dir)))
      (should (file-exists-p (expand-file-name "test/test-demo.el" dir)))
      (let ((main (builder-scaffold--read-file (expand-file-name "demo.el" dir))))
        (should (string-match-p "--- A demo" main))
        (should (string-match-p "Author: Ada Lovelace <ada@example.org>" main))
        (should (string-match-p "URL: https://github.com/ada/demo" main)))
      (should (string-match-p "dependencies: \"dash\""
                              (builder-scaffold--read-file
                               (expand-file-name ".github/workflows/ci.yml" dir))))
      (builder-tools-test--write (expand-file-name "demo.el" dir) "mine")
      (let ((again (builder-scaffold-package "demo" :directory dir)))
        (should (= (length (plist-get again :created)) 0))
        (should (= (length (plist-get again :existing)) 4))
        (should (equal (builder-scaffold--read-file (expand-file-name "demo.el" dir)) "mine"))))))

(ert-deftest builder-test/scaffold-package-the-starter-package-passes-the-check ()
  "The scaffolded package compiles and lints clean."
  (builder-tools-test--with-dir tmp
    (let* ((dir (expand-file-name "demo" tmp))
           (builder-scaffold-author "Ada")
           (builder-scaffold-email "ada@example.org"))
      (builder-scaffold-package "demo" :directory dir)
      (let ((builder-elisp-check-use-cache nil))
        (should (equal (plist-get (builder-elisp-check-package
                                   dir :tools '(parens compile checkdoc))
                                  :status)
                       "ok"))))))

(ert-deftest builder-test/scaffold-ci-infers-dependencies-and-guards-overwrite ()
  "CI setup reads Package-Requires, skips built-ins and respects overwrite."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--write
     (expand-file-name "demo.el" tmp)
     ";;; demo.el --- Demo -*- lexical-binding: t; -*-\n;; Package-Requires: ((emacs \"29.1\") (seq \"2.0\") (dash \"2.19\")\n;;   (f \"0.20\"))\n")
    (let ((dry (builder-scaffold-ci tmp :dry-run t)))
      (should (equal (plist-get dry :status) "dry-run"))
      (should (equal (append (plist-get dry :dependencies) nil) '("dash" "f")))
      (should-not (file-exists-p (plist-get dry :path))))
    (should (equal (plist-get (builder-scaffold-ci tmp) :status) "written"))
    (should (equal (plist-get (builder-scaffold-ci tmp) :status) "exists"))
    (let ((res (builder-scaffold-ci tmp :overwrite t :with-lint nil)))
      (should (equal (plist-get res :status) "written"))
      (should (stringp (plist-get res :existing))))))

;;;; builder-docs

(ert-deftest builder-test/docs-validate-finds-broken-links ()
  "Broken files, anchors, headings and line numbers are reported with lines."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--write (expand-file-name "docs/api.org" tmp)
                               "* Heading\n:PROPERTIES:\n:CUSTOM_ID: known\n:END:\ntext\n")
    (builder-tools-test--write
     (expand-file-name "README.org" tmp)
     (concat "* Intro\n"
             "ok [[file:docs/api.org::#known][known]]\n"
             "bad id [[file:docs/api.org::#missing][x]]\n"
             "bad file [[file:docs/none.org][y]]\n"
             "bad line [[file:docs/api.org::99][z]]\n"
             "bad heading [[file:docs/api.org::*Nope][h]]\n"
             "ok heading [[file:docs/api.org::*Heading]]\n"
             "ok anchor [[#intro]]\n"
             "bad anchor [[#nowhere]]\n"
             "web [[https://example.org][site]]\n"))
    (let* ((res (builder-docs-validate tmp))
           (errors (append (plist-get res :errors) nil)))
      (should (equal (plist-get res :status) "failed"))
      (should (= (plist-get res :count) 5))
      (should (equal (mapcar (lambda (e) (plist-get e :line)) errors) '(3 4 5 6 9)))
      (should (string-match-p "'#missing' not found" (plist-get (nth 0 errors) :message)))
      (should (string-match-p "does not exist" (plist-get (nth 1 errors) :message)))
      (should (string-match-p "out of range" (plist-get (nth 2 errors) :message))))))

(ert-deftest builder-test/docs-validate-clean-directory-is-ok ()
  "Valid links produce an ok result."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--write (expand-file-name "README.org" tmp) "* A\n[[#a]]\n")
    (let ((res (builder-docs-validate tmp)))
      (should (equal (plist-get res :status) "ok"))
      (should (= (plist-get res :count) 0))
      (should (equal (plist-get res :errors) [])))))

(ert-deftest builder-test/docs-generate-api-dry-run-reports-action ()
  "Dry run picks scaffold or regenerate without needing org-docsgen."
  (builder-tools-test--with-dir tmp
    (should (equal (plist-get (builder-docs-generate-api tmp t) :action) "scaffold"))
    (builder-tools-test--write (expand-file-name "docs/api.org" tmp) "")
    (should (equal (plist-get (builder-docs-generate-api tmp t) :action) "regenerate"))))

(ert-deftest builder-test/docs-api-source-lists-package-files ()
  "The scaffolded api.org covers package files and not tests."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo")
    (builder-tools-test--write (expand-file-name "test-demo.el" tmp) "")
    (should (equal (builder-docs--package-files tmp) '("demo.el")))
    (let ((text (builder-docs--api-source "demo" '("demo.el"))))
      (should (string-match-p "#\\+TITLE: demo API Reference" text))
      (should (string-match-p "\"demo.el\"" text))
      (should-not (string-match-p "test-demo" text)))))

;;;; MCP tools

(ert-deftest builder-test/mcp-elisp-preflight-tool ()
  "`elisp_preflight' returns structured findings, honoring cache=false."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package tmp "demo" "(defun demo-fn () (demo-undefined-fn))")
    (let ((res (builder-mcp-call-tool
                'elisp_preflight
                (list :directory tmp :tools ["compile"] :cache :json-false))))
      (should (equal (plist-get res :status) "ok"))
      (should (= (plist-get res :cached) 0))
      (should (= (plist-get res :warnings) 1)))))

(ert-deftest builder-test/mcp-scaffold-tools-default-to-dry-run ()
  "`elisp_package_spinout' and `elisp_ci_setup' write only with dry_run=false."
  (builder-tools-test--with-dir tmp
    (let ((dir (expand-file-name "demo" tmp)))
      (should (eq (plist-get (builder-mcp-call-tool
                              'elisp_package_spinout (list :package "demo" :target_dir dir))
                             :dry_run)
                  t))
      (should-not (file-exists-p dir))
      (builder-mcp-call-tool 'elisp_package_spinout
                             (list :package "demo" :target_dir dir :dry_run :json-false))
      (should (file-exists-p (expand-file-name "demo.el" dir)))
      (should (equal (plist-get (builder-mcp-call-tool 'elisp_ci_setup (list :directory dir))
                                :status)
                     "dry-run"))
      (should (equal (plist-get (builder-mcp-call-tool
                                 'elisp_ci_setup (list :directory dir :dry_run :json-false))
                                :status)
                     "exists"))
      (let ((res (builder-mcp-call-tool
                  'elisp_ci_setup (list :directory dir :overwrite t :with_lint :json-false
                                        :dry_run :json-false))))
        (should (equal (plist-get res :status) "written"))
        (should-not (string-match-p "lint" (plist-get res :workflow)))))))

(ert-deftest builder-test/mcp-doc-tools ()
  "`doc_validate' and `doc_generate_api' (dry run) are wired up."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--write (expand-file-name "README.org" tmp) "[[file:gone.org]]\n")
    (should (= (plist-get (builder-mcp-call-tool 'doc_validate (list :directory tmp)) :count) 1))
    (should (equal (plist-get (builder-mcp-call-tool 'doc_generate_api
                                                     (list :directory tmp :dry_run t))
                              :action)
                   "scaffold"))
    (should-error (builder-mcp-call-tool 'doc_validate nil))))

(ert-deftest builder-test/mcp-package-build-clean-action ()
  "`builder_package_build' with action=clean removes artifacts and rejects bad actions."
  (builder-tools-test--with-dir base
    (let ((tmp (expand-file-name "demo/" base)))
    (builder-tools-test--package tmp "demo")
    (builder-tools-test--write (expand-file-name "build/packages/x.tar" tmp) "x")
    (builder-tools-test--write (expand-file-name "demo.elc" tmp) "x")
    (let ((res (builder-mcp-call-tool 'builder_package_build
                                      (list :directory tmp :action "clean"))))
      (should (equal (plist-get res :status) "ok"))
      (should-not (file-exists-p (expand-file-name "build" tmp)))
      (should-not (file-exists-p (expand-file-name "demo.elc" tmp))))
    (should-error (builder-mcp-call-tool 'builder_package_build
                                         (list :directory tmp :action "nope"))))))

(ert-deftest builder-test/mcp-tests-yield-and-overlap ()
  "Two test requests return before either child finishes."
  (builder-tools-test--with-dir base
    (let* ((root (expand-file-name "demo/" base))
           (tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                          "builder_run_tests"))
           (handler (mcpkit-tool-handler tool))
           first second)
      (builder-tools-test--package root "demo")
      (builder-tools-test--write
       (expand-file-name "test/test-demo.el" root)
       "(require 'ert)\n(ert-deftest demo-test/slow () (sleep-for 0.5) (should t))\n")
      (funcall handler (list :root root) (lambda (err res) (setq first (or err res))))
      (should-not first)
      (funcall handler (list :root root) (lambda (err res) (setq second (or err res))))
      (should-not second)
      (let ((deadline (+ (float-time) 20)))
        (while (and (not (and first second)) (< (float-time) deadline))
          (accept-process-output nil 0.1)))
      (should (equal (plist-get first :status) "ok"))
      (should (equal (plist-get second :status) "ok")))))

(ert-deftest builder-test/mcp-validate-yields-and-reports-preflight-failure ()
  "The validation callback arrives after return and reports lint failures."
  (builder-tools-test--with-dir base
    (let* ((root (expand-file-name "demo/" base))
           (tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                          "elisp_validate"))
           result)
      (builder-tools-test--package root "demo" "(defun demo-broken ( )")
      (funcall (mcpkit-tool-handler tool) (list :directory root :tests :json-false)
               (lambda (err res) (setq result (or err res))))
      (should-not result)
      (let ((deadline (+ (float-time) 20)))
        (while (and (not result) (< (float-time) deadline))
          (accept-process-output nil 0.1)))
      (should (equal (plist-get result :status) "failed"))
      (should (equal (plist-get (plist-get result :preflight) :status) "failed")))))

(ert-deftest builder-test/mcp-preflight-isolated-yields ()
  "Isolated `elisp_preflight' yields and completes asynchronously."
  (builder-tools-test--with-dir base
    (let* ((root (expand-file-name "demo/" base))
           (tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                          "elisp_preflight"))
           result)
      (builder-tools-test--package root "demo")
      (funcall (mcpkit-tool-handler tool)
               (list :directory root :isolated t :tools ["parens"])
               (lambda (err res) (setq result (or err res))))
      (should-not result)
      (let ((deadline (+ (float-time) 20)))
        (while (and (not result) (< (float-time) deadline))
          (accept-process-output nil 0.1)))
      (should (equal (plist-get result :status) "ok")))))

(ert-deftest builder-test/mcp-preflight-defaults-to-async-isolated ()
  "`elisp_preflight' defaults to non-blocking isolated execution."
  (builder-tools-test--with-dir base
    (let* ((root (expand-file-name "demo/" base))
           (tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                          "elisp_preflight"))
           (policy (mcpkit-tool-task-support tool))
           result)
      (should (funcall policy nil))
      (should (funcall policy '(:isolated t)))
      (should-not (funcall policy '(:isolated :json-false)))
      (should-not (funcall policy '(:isolated nil)))
      (builder-tools-test--package root "demo")
      (funcall (mcpkit-tool-handler tool)
               (list :directory root :tools ["parens"])
               (lambda (err res) (setq result (or err res))))
      (should-not result)
      (let ((deadline (+ (float-time) 20)))
        (while (and (not result) (< (float-time) deadline))
          (accept-process-output nil 0.1)))
      (should (equal (plist-get result :status) "ok")))))

(ert-deftest builder-test/mcp-test-child-failure-calls-back ()
  "A child that exits or fails to spawn reports an error once."
  (let* ((tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                        "builder_run_tests")))
    (dolist (prog '("/bin/false" "/nonexistent-builder-emacs-binary"))
      (let ((count 0) result)
        (cl-letf (((symbol-function 'builder-emacs-conf--emacs-program)
                   (lambda () prog)))
          (funcall (mcpkit-tool-handler tool) (list :root default-directory)
                   (lambda (err res) (setq count (1+ count) result (or err res)))))
        (let ((deadline (+ (float-time) 10)))
          (while (and (not result) (< (float-time) deadline))
            (accept-process-output nil 0.1)))
        (should (= count 1))
        (should (equal (plist-get result :status) "error"))
        (should (eq (plist-get result :success) :json-false))))))

(ert-deftest builder-test/mcp-run-tests-reports-failures-from-subprocess ()
  "`builder_run_tests' with a root runs the package tests in a subprocess."
  (builder-tools-test--with-dir base
    (let ((tmp (expand-file-name "demo/" base)))
    (builder-tools-test--package tmp "demo")
    (builder-tools-test--write
     (expand-file-name "test/test-demo.el" tmp)
     (concat "(require 'ert)\n(require 'demo)\n"
             "(ert-deftest demo-test/passes () (should (= (demo-fn) 1)))\n"
             "(ert-deftest demo-test/fails () (should (= (demo-fn) 2)))\n"
             "(ert-deftest other-test/passes () (should t))\n"))
    (let ((res (builder-mcp-call-tool 'builder_run_tests (list :root tmp))))
      (should (equal (plist-get res :status) "failed"))
      (should (eq (plist-get res :success) :json-false))
      (should (= (plist-get res :total) 3))
      (should (= (plist-get res :passed) 2))
      (should (= (plist-get res :failed) 1))
      (should (equal (plist-get (aref (plist-get res :failing) 0) :name) "demo-test/fails")))
    (let ((res (builder-mcp-call-tool 'builder_run_tests
                                      (list :directory tmp :prefix "demo-test/passes"))))
      (should (equal (plist-get res :status) "ok"))
      (should (eq (plist-get res :success) t))
      (should (= (plist-get res :total) 1)))
    (let ((res (builder-mcp-call-tool 'builder_run_tests
                                      (list :root tmp :glob "other-*"))))
      (should (= (plist-get res :total) 1)))
    (should (equal (plist-get (builder-mcp-call-tool 'builder_run_tests
                                                     (list :root tmp :selector "nothing-matches"))
                              :status)
                   "failed")))))

(ert-deftest builder-startup-profile-report-test ()
  "The report lists summary lines and the slowest ops, slowest first."
  (require 'builder-isolate-elisp)
  (let ((report (builder-emacs-conf--startup-profile-report
                 (string-join '("[op]: <sprite> [startup] fast: 0.001000s"
                                "[op]: <sprite> [startup] slow: 0.075000s"
                                "[emacs]: <probe> init time 0.03"
                                "unrelated message")
                              "\n"))))
    (should (string-match-p "init time 0.03" report))
    (should (< (string-match "slow:\\|\\[startup\\] slow" report)
               (string-match "\\[startup\\] fast" report)))
    (should-not (string-match-p "unrelated" report))))

(ert-deftest builder-startup-profile-report-logx-events-test ()
  "The report formats structured `logx' startup summary and timed op events."
  (require 'builder-isolate-elisp)
  (let ((report (builder-emacs-conf--startup-profile-report
                 (list :events
                       '((:cat sprite :msg "[startup] fast in 1.00ms" :data (:op fast :duration_s 0.001))
                         (:cat init :msg "<init> [site] all in 80.00ms" :data (:phase all :duration_s 0.080))
                         (:cat sprite :msg "<probe> startup init=0.030s wall=0.110s"
                          :data (:cause startup-complete :init_s 0.030 :user_s 0.090 :wall_s 0.110)))
                       :messages ""))))
    (should (string-match-p "init time 0.030000" report))
    (should (string-match-p "wall time 0.110000" report))
    (should (< (string-match "<init> <init> \\[site\\] all" report)
               (string-match "<sprite> fast" report)))))

(ert-deftest builder-feature-file-table-test ()
  "Each entry maps a loaded feature's name to its providing file."
  (require 'builder-isolate-elisp)
  (let ((table (builder-emacs-conf--feature-file-table)))
    (should (stringp (map-elt table "builder-core")))
    (should (string-match-p "builder-core" (map-elt table "builder-core")))
    (should (equal (seq-map #'car table) (sort (seq-map #'car table) #'string<)))))

(ert-deftest builder-library-dir-skips-deleted-feature-file-test ()
  "Fall back to `locate-library' when `feature-file' points to a deleted dir."
  (require 'builder-isolate-elisp)
  (let* ((tmp (make-temp-file "builder-live-" t))
         (live-lib (expand-file-name "builder.el" tmp)))
    (unwind-protect
        (progn
          (write-region ";; stub\n" nil live-lib nil 'silent)
          (cl-letf (((symbol-function 'feature-file)
                     (lambda (_feat) "/nonexistent/elpa/builder-0000/builder-isolate-elisp.elc"))
                    ((symbol-function 'locate-library)
                     (lambda (name &rest _)
                       (when (equal name "builder") live-lib))))
            (should (equal (builder-emacs-conf--builder-library-dir)
                           (file-name-as-directory tmp)))))
      (delete-directory tmp t))))

;;; Task-Augmented Builder MCP Tests

(defun builder-tools-test--http-post (port body-plist &optional session-id)
  "Send JSON-RPC BODY-PLIST to localhost:PORT/mcp with optional SESSION-ID."
  (require 'url)
  (let* ((url-request-method "POST")
         (url-request-extra-headers
          (delq nil
                (list '("Content-Type" . "application/json; charset=utf-8")
                      (when session-id (cons "Mcp-Session-Id" session-id)))))
         (url-request-data
          (encode-coding-string (mcpkit--serialize-response body-plist) 'utf-8))
         (buf (url-retrieve-synchronously
               (format "http://127.0.0.1:%d/mcp" port) t t 10)))
    (unless buf (error "No HTTP response from localhost:%d" port))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (let ((sid (when (re-search-forward "^Mcp-Session-Id:[[:space:]]*\\([^\r\n]+\\)" nil t)
                       (string-trim (match-string 1)))))
            (goto-char (point-min))
            (re-search-forward "\r?\n\r?\n")
            (list :session sid
                  :body (mcpkit--parse-request
                         (buffer-substring-no-properties (point) (point-max))))))
      (kill-buffer buf))))

(defmacro builder-tools-test--with-mcp-tasks (&rest body)
  "Run BODY against an isolated `mcpkit' HTTP server hosting `builder'."
  (declare (indent 0))
  `(progn
     (skip-unless (boundp 'mcpkit-enable-tasks))
     (let ((mcpkit-enable-tasks t)
           (mcpkit--active-services nil)
           (mcpkit--active-server nil)
           (mcpkit--active-port nil)
           (mcpkit--sessions (make-hash-table :test #'equal))
           (mcpkit-tasks--default-store (mcpkit-tasks-make-store)))
       (unwind-protect
           (progn
             (mcpkit-start-service 'builder :port t :on-collision 'namespace)
             ,@body)
         (mcpkit-stop-all-services)
         (mcpkit-tasks-shutdown mcpkit-tasks--default-store)))))

(ert-deftest builder-test/mcp-tasks-success-failure-and-concurrent-http ()
  "Builder task calls yield handle, preserve isError=false, and overlap."
  (builder-tools-test--with-dir base
    (let ((ok-root (expand-file-name "okpkg/" base))
          (bad-root (expand-file-name "badpkg/" base)))
      (builder-tools-test--package ok-root "okpkg")
      (builder-tools-test--write
       (expand-file-name "test/test-okpkg.el" ok-root)
       "(require 'ert)\n(require 'okpkg)\n(ert-deftest okpkg-t () (should (= (okpkg-fn) 1)))\n")
      (builder-tools-test--package bad-root "badpkg")
      (builder-tools-test--write
       (expand-file-name "test/test-badpkg.el" bad-root)
       "(require 'ert)\n(require 'badpkg)\n(ert-deftest badpkg-t () (should (= (badpkg-fn) 2)))\n")
      (builder-tools-test--with-mcp-tasks
        (let* ((port (mcpkit-active-port))
               (init (builder-tools-test--http-post
                      port
                      '(:jsonrpc "2.0" :id 1 :method "initialize"
                        :params (:protocolVersion "2026-07-28"
                                 :capabilities (:extensions (:io.modelcontextprotocol/tasks ()))))))
               (sid (plist-get init :session))
               ;; 1. Non-isolated elisp_preflight runs synchronously (no task handle)
               (sync-pre (builder-tools-test--http-post
                          port
                          `(:jsonrpc "2.0" :id 2 :method "tools/call"
                            :params (:name "builder__elisp_preflight"
                                     :arguments (:directory ,ok-root :isolated :json-false :tools ["parens"])))
                          sid))
               ;; 2. Isolated elisp_preflight returns task handle
               (iso-pre (builder-tools-test--http-post
                         port
                         `(:jsonrpc "2.0" :id 3 :method "tools/call"
                           :params (:name "builder__elisp_preflight"
                                    :arguments (:directory ,ok-root :isolated t :tools ["parens"])))
                         sid))
               ;; 3. Concurrent builder_run_tests (failing) + elisp_validate (passing)
               (run-bad (builder-tools-test--http-post
                         port
                         `(:jsonrpc "2.0" :id 4 :method "tools/call"
                           :params (:name "builder__builder_run_tests"
                                    :arguments (:root ,bad-root)))
                         sid))
               (val-ok (builder-tools-test--http-post
                        port
                        `(:jsonrpc "2.0" :id 5 :method "tools/call"
                          :params (:name "builder__elisp_validate"
                                   :arguments (:directory ,ok-root :strict :json-false)))
                        sid)))
          (should (equal (plist-get (plist-get (plist-get sync-pre :body) :result) :resultType)
                         "complete"))
          (should (equal (plist-get (plist-get (plist-get iso-pre :body) :result) :resultType)
                         "task"))
          (let ((tid-pre (plist-get (plist-get (plist-get iso-pre :body) :result) :taskId))
                (tid-bad (plist-get (plist-get (plist-get run-bad :body) :result) :taskId))
                (tid-val (plist-get (plist-get (plist-get val-ok :body) :result) :taskId)))
            (should (stringp tid-pre))
            (should (stringp tid-bad))
            (should (stringp tid-val))
            ;; Second normal HTTP call succeeds immediately while tasks run
            (let* ((ping (builder-tools-test--http-post
                          port
                          `(:jsonrpc "2.0" :id 6 :method "tools/call"
                            :params (:name "builder__builder_check_parens"
                                     :arguments (:file ,(expand-file-name "okpkg.el" ok-root))))
                          sid))
                   (ping-res (plist-get (plist-get ping :body) :result)))
              (should (plist-member ping-res :isError))
              (should-not (plist-get ping-res :isError)))
            ;; Wait for all three tasks and check structured payloads + isError=false
            (let* ((ack-pre (plist-get (plist-get (builder-tools-test--http-post
                                                   port
                                                   `(:jsonrpc "2.0" :id 7 :method "tasks/get"
                                                     :params (:taskId ,tid-pre :wait t))
                                                   sid)
                                                  :body)
                                       :result))
                   (ack-bad (plist-get (plist-get (builder-tools-test--http-post
                                                   port
                                                   `(:jsonrpc "2.0" :id 8 :method "tasks/get"
                                                     :params (:taskId ,tid-bad :wait t))
                                                   sid)
                                                  :body)
                                       :result))
                   (ack-val (plist-get (plist-get (builder-tools-test--http-post
                                                   port
                                                   `(:jsonrpc "2.0" :id 9 :method "tasks/get"
                                                     :params (:taskId ,tid-val :wait t))
                                                   sid)
                                                  :body)
                                       :result)))
              (should (equal (plist-get ack-pre :status) "completed"))
              (should (plist-member (plist-get ack-pre :result) :isError))
              (should-not (plist-get (plist-get ack-pre :result) :isError))
              (should (equal (plist-get ack-bad :status) "completed"))
              (should (plist-member (plist-get ack-bad :result) :isError))
              (should-not (plist-get (plist-get ack-bad :result) :isError))
              (let* ((bad-text (plist-get (aref (plist-get (plist-get ack-bad :result) :content) 0)
                                          :text))
                     (bad-payload (json-parse-string bad-text
                                                     :object-type 'plist
                                                     :false-object :json-false
                                                     :null-object nil)))
                (should (equal (plist-get bad-payload :status) "failed")))
              (should (equal (plist-get ack-val :status) "completed"))
              (should (plist-member (plist-get ack-val :result) :isError))
              (should-not (plist-get (plist-get ack-val :result) :isError)))))))))

(ert-deftest builder-test/mcp-tasks-spawn-failure-and-cancellation ()
  "Task spawn failures report clean payloads and cancellation kills only own child."
  (builder-tools-test--with-dir base
    (let ((slow-root (expand-file-name "slowpkg/" base)))
      (builder-tools-test--package slow-root "slowpkg")
      (builder-tools-test--write
       (expand-file-name "test/test-slowpkg.el" slow-root)
       "(require 'ert)\n(ert-deftest slowpkg-t () (sleep-for 5) (should t))\n")
      (builder-tools-test--with-mcp-tasks
        (let* ((port (mcpkit-active-port))
               (init (builder-tools-test--http-post
                      port
                      '(:jsonrpc "2.0" :id 1 :method "initialize"
                        :params (:protocolVersion "2026-07-28"
                                 :capabilities (:extensions (:io.modelcontextprotocol/tasks ()))))))
               (sid (plist-get init :session)))
          ;; 1. Spawn failure completes task with error status payload
          (cl-letf (((symbol-function 'builder-emacs-conf--emacs-program)
                     (lambda () "/nonexistent-builder-emacs-binary")))
            (let* ((call (builder-tools-test--http-post
                          port
                          `(:jsonrpc "2.0" :id 2 :method "tools/call"
                            :params (:name "builder__builder_run_tests"
                                     :arguments (:root ,slow-root)))
                          sid))
                   (tid (plist-get (plist-get (plist-get call :body) :result) :taskId))
                   (ack (plist-get (plist-get (builder-tools-test--http-post
                                               port
                                               `(:jsonrpc "2.0" :id 3 :method "tasks/get"
                                                 :params (:taskId ,tid :wait t))
                                               sid)
                                              :body)
                                   :result)))
              (should (equal (plist-get ack :status) "completed"))
              (let* ((err-text (plist-get (aref (plist-get (plist-get ack :result) :content) 0)
                                          :text))
                     (err-payload (json-parse-string err-text
                                                     :object-type 'plist
                                                     :false-object :json-false
                                                     :null-object nil)))
                (should (equal (plist-get err-payload :status) "error")))))
          ;; 2. Cancel builder_run_tests kills owned child process
          (let* ((spawned nil)
                 (orig-async (symbol-function 'builder-emacs-conf--fast-batch-eval-async)))
            (cl-letf (((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
                       (lambda (form cb)
                         (let ((p (funcall orig-async form cb)))
                           (push p spawned)
                           p))))
              (let* ((call (builder-tools-test--http-post
                            port
                            `(:jsonrpc "2.0" :id 4 :method "tools/call"
                              :params (:name "builder__builder_run_tests"
                                       :arguments (:root ,slow-root)))
                            sid))
                     (tid (plist-get (plist-get (plist-get call :body) :result) :taskId))
                     (job (car spawned)))
                (should (sprite-worker-job-p job))
                (should (sprite-worker-job-live-p job))
                (let ((cancel-ack (plist-get
                                   (plist-get
                                    (builder-tools-test--http-post
                                     port
                                     `(:jsonrpc "2.0" :id 5 :method "tasks/cancel"
                                       :params (:taskId ,tid))
                                     sid)
                                    :body)
                                   :result)))
                  (should (equal (plist-get cancel-ack :status) "cancelled"))
                  (accept-process-output nil 0.1)
                  (should-not (sprite-worker-job-live-p job))))))
          ;; 3. Cancel elisp_validate during phase 1 skips phase 2 tests
          (let ((phase2-called nil)
                (spawned nil)
                (orig-async (symbol-function 'builder-emacs-conf--fast-batch-eval-async)))
            (cl-letf (((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
                       (lambda (_form cb)
                         (let ((p (make-process :name "mock-preflight"
                                                :command '("sleep" "5")
                                                :noquery t
                                                :sentinel (lambda (_proc _ev)
                                                            (funcall cb '(:status "ok"))))))
                           (push p spawned)
                           p)))
                      ((symbol-function 'builder-emacs-conf-package-test-report-async)
                       (lambda (&rest _)
                         (setq phase2-called t)
                         nil)))
              (let* ((call (builder-tools-test--http-post
                            port
                            `(:jsonrpc "2.0" :id 6 :method "tools/call"
                              :params (:name "builder__elisp_validate"
                                       :arguments (:directory ,slow-root)))
                            sid))
                     (tid (plist-get (plist-get (plist-get call :body) :result) :taskId))
                     (proc (car spawned)))
                (should (processp proc))
                (should (process-live-p proc))
                (let ((cancel-ack (plist-get
                                   (plist-get
                                    (builder-tools-test--http-post
                                     port
                                     `(:jsonrpc "2.0" :id 7 :method "tasks/cancel"
                                       :params (:taskId ,tid))
                                     sid)
                                    :body)
                                   :result)))
                  (should (equal (plist-get cancel-ack :status) "cancelled"))
                  (accept-process-output nil 0.1)
                  (should-not (process-live-p proc))
                  (should-not phase2-called)))
              (ignore orig-async))))))))

;;;; AST flow-control complexity and style checks

(ert-deftest builder-test/complexity-flags-deep-nesting-and-exempts-root-let ()
  "Flags control-flow depth > 4 while exempting outer `let*' wrappers."
  (with-temp-buffer
    (insert ";;; demo.el --- Demo -*- lexical-binding: t; -*-\n"
            "(defun demo-shallow (x)\n"
            "  \"Shallow with root let*.\"\n"
            "  (let* ((a x)\n"
            "         (b (1+ a)))\n"
            "    (with-current-buffer (current-buffer)\n"
            "      (when a\n"
            "        (if b\n"
            "            (cond ((> a 0) a)\n"
            "                  (t b))\n"
            "          0)))))\n"
            "(defun demo-deep (a b c d e)\n"
            "  \"Six nested control forms.\"\n"
            "  (when a\n"
            "    (when b\n"
            "      (when c\n"
            "        (when d\n"
            "          (when e\n"
            "            1))))))\n")
    (let* ((findings (builder-elisp-check-complexity (current-buffer)))
           (rules (mapcar (lambda (f) (plist-get f :rule)) findings)))
      (should (equal rules '(max-nesting-depth)))
      (should (string-match-p "demo-deep" (plist-get (car findings) :message)))
      (should (string-match-p "depth 5" (plist-get (car findings) :message)))
      (should (= (plist-get (car findings) :line) 12)))))

(ert-deftest builder-test/complexity-flags-boolean-soup-and-complex-let ()
  "Flags deep boolean trees, over-long clauses, and complex `let*' bindings."
  (with-temp-buffer
    (insert ";;; demo.el --- Demo -*- lexical-binding: t; -*-\n"
            "(defun demo-guards (a b c d e)\n"
            "  \"Boolean soup and heavy let*.\"\n"
            "  (let* ((val (cond\n"
            "               (a 1)\n"
            "               (b 2))))\n"
            "    (when (or a (and b (not (or c d e))))\n"
            "      val)))\n"
            "(defun demo-five-clauses (a b c d e)\n"
            "  \"Five-clause guard.\"\n"
            "  (when (and a b c d e) t))\n")
    (let* ((findings (builder-elisp-check-complexity (current-buffer)))
           (rules (mapcar (lambda (f) (plist-get f :rule)) findings)))
      (should (memq 'complex-let-binding rules))
      (should (memq 'boolean-complexity rules))
      (should (= (seq-count (lambda (r) (eq r 'boolean-complexity)) rules) 2)))))

(ert-deftest builder-test/complexity-flags-branches-style-and-honors-ignore ()
  "Flags cyclomatic branches, style rules, and honors `builder-lint: ignore'."
  (with-temp-buffer
    (insert ";;; demo.el --- Demo -*- lexical-binding: t; -*-\n"
            "(defun demo-style (tbl xs)\n"
            "  \"Multiple style violations.\"\n"
            "  (when-let ((v (gethash 'k tbl)))\n"
            "    (if v (while xs (setq xs (append xs nil))))))\n"
            ";; builder-lint: ignore max-nesting-depth\n"
            "(defun demo-suppressed (a b c d e)\n"
            "  \"Suppressed nesting warning.\"\n"
            "  (when a (when b (when c (when d (when e 1))))))\n")
    (let* ((findings (builder-elisp-check-complexity (current-buffer)))
           (rules (mapcar (lambda (f) (plist-get f :rule)) findings)))
      (should (memq 'style-deprecated-let rules))
      (should (memq 'style-gethash rules))
      (should (memq 'style-if-without-else rules))
      (should (memq 'style-append-in-loop rules))
      (should-not (memq 'max-nesting-depth rules)))))

(ert-deftest builder-test/check-package-surfaces-static-complexity-warnings ()
  "`builder-elisp-check-package' emits advisory info findings for complexity."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package
     tmp "demo"
     "(defun demo-nest (a b c d e)\n  \"Too deep.\"\n  (when a (when b (when c (when d (when e 1))))))")
    (let* ((builder-elisp-check-use-cache nil)
           (res (builder-elisp-check-package tmp :tools '(static)))
           (findings (builder-tools-test--tools res "static"))
           (summary (append (plist-get res :style_summary) nil)))
      ;; Advisory complexity checks carry severity "info" and do not fail.
      (should (equal (plist-get res :status) "ok"))
      (should (= (plist-get res :errors) 0))
      (should (= (plist-get res :warnings) 0))
      (should (>= (plist-get res :style_warnings) 1))
      (should (= (plist-get res :truncated_findings) 0))
      (should (seq-some (lambda (f)
                          (and (equal (plist-get f :severity) "info")
                               (equal (plist-get f :rule) "max-nesting-depth")
                               (> (plist-get f :line) 0)
                               (string-match-p "max-nesting-depth" (plist-get f :message))))
                        findings))
      (should (seq-some (lambda (g)
                          (and (equal (plist-get g :rule) "max-nesting-depth")
                               (equal (plist-get g :severity) "info")
                               (= (plist-get g :count) 1)
                               (= (length (plist-get g :samples)) 1)))
                        summary)))))

(ert-deftest builder-test/check-package-strict-separates-info-from-errors ()
  "Under `:strict t', advisory info findings do not fail while errors do."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package
     tmp "demo"
     "(defun demo-nest (a b c d e)\n  \"Too deep.\"\n  (when a (when b (when c (when d (when e 1))))))")
    (let* ((builder-elisp-check-use-cache nil)
           (ok-res (builder-elisp-check-package
                    tmp :tools '(parens compile static) :strict t)))
      (should (equal (plist-get ok-res :status) "ok"))
      (should (= (plist-get ok-res :errors) 0))
      (should (= (plist-get ok-res :warnings) 0))
      (should (>= (plist-get ok-res :style_warnings) 1))
      (should (seq-some (lambda (g)
                          (equal (plist-get g :rule) "max-nesting-depth"))
                        (append (plist-get ok-res :style_summary) nil))))
    ;; Add a real CI-gating static error (wide docstring) alongside complexity.
    (builder-tools-test--package
     tmp "demo"
     (format "(defun demo-nest (a b c d e)\n  \"%s\"\n  (when a (when b (when c (when d (when e 1))))))"
             (make-string 90 ?w)))
    (let* ((builder-elisp-check-use-cache nil)
           (bad-res (builder-elisp-check-package
                     tmp :tools '(static) :strict t :summary t))
           (findings (append (plist-get bad-res :findings) nil)))
      (should (equal (plist-get bad-res :status) "failed"))
      (should (>= (plist-get bad-res :errors) 1))
      (should (>= (plist-get bad-res :style_warnings) 1))
      (should (seq-some (lambda (f)
                          (and (equal (plist-get f :severity) "error")
                               (equal (plist-get f :rule) "docstrings-wide")))
                        findings))
      (should-not (seq-some (lambda (f)
                              (equal (plist-get f :severity) "info"))
                            findings))
      (should (seq-some (lambda (g)
                          (equal (plist-get g :rule) "max-nesting-depth"))
                        (append (plist-get bad-res :style_summary) nil))))
    ;; Real compiler warning remains "warning" when not strict.
    (builder-tools-test--package
     tmp "demo"
     "(defun demo-nest (a b c d e)\n  \"Too deep.\"\n  (demo-unknown-sym)\n  (when a (when b (when c (when d (when e 1))))))")
    (let* ((builder-elisp-check-use-cache nil)
           (warn-res (builder-elisp-check-package
                      tmp :tools '(compile static) :strict nil)))
      (should (equal (plist-get warn-res :status) "ok"))
      (should (= (plist-get warn-res :errors) 0))
      (should (= (plist-get warn-res :warnings) 1))
      (should (>= (plist-get warn-res :style_warnings) 1)))))

(ert-deftest builder-test/check-package-static-ci-and-test-rules ()
  "Package-level static errors carry `:severity \"error\"' and rule names."
  (builder-tools-test--with-dir base
    (let ((tmp (expand-file-name "demo/" base)))
      (builder-tools-test--write
       (expand-file-name "demo.el" tmp)
       ";;; demo.el --- Demo -*- lexical-binding: t; -*-\n;; Package-Requires: ((emacs \"29.1\") (mcpkit \"0.1\"))\n(provide 'demo)\n")
      (builder-tools-test--write
       (expand-file-name ".github/workflows/ci.yml" tmp)
       "steps:\n  - uses: tychoish/elisp-ci@main\n")
      (builder-tools-test--write
       (expand-file-name "test/test-helper.el" tmp)
       "(provide 'test-helper)\n")
      (builder-tools-test--write
       (expand-file-name "test/test-bad.el" tmp)
       "(require 'ert)\n(require 'test-helper)\n")
      (let* ((builder-elisp-check-use-cache nil)
             (res (builder-elisp-check-package tmp :tools '(static)))
             (findings (builder-tools-test--tools res "static")))
        (should (equal (plist-get res :status) "failed"))
        (should (= (plist-get res :errors) 2))
        (should (seq-some (lambda (f)
                            (and (equal (plist-get f :severity) "error")
                                 (equal (plist-get f :rule) "ci-workflow")))
                          findings))
        (should (seq-some (lambda (f)
                            (and (equal (plist-get f :severity) "error")
                                 (equal (plist-get f :rule) "test-helper-load-path")))
                          findings))))))

(ert-deftest builder-test/check-package-filters-static-rules ()
  "`builder-elisp-check-package' honors `:rules' and preserves rule IDs."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package
     tmp "demo"
     "(defun demo-mix (k tbl xs)\n  \"Mixed style.\"\n  (when-let ((v (gethash k tbl)))\n    (if v (while xs (setq xs (append xs nil))))))")
    (let* ((builder-elisp-check-use-cache nil)
           (res (builder-elisp-check-package
                 tmp :tools '(static) :rules '(style-gethash)))
           (findings (builder-tools-test--tools res "static"))
           (rules (seq-map (lambda (f) (plist-get f :rule)) findings)))
      (should (equal rules '("style-gethash"))))))

(ert-deftest builder-test/check-package-summary-min-severity-and-samples ()
  "`:summary', `:min-severity', and `:max-samples' shape compact output."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package
     tmp "demo"
     (string-join
      '("(defun demo-a (a b c d e) \"Doc.\" (when a (when b (when c (when d (when e 1))))))"
        "(defun demo-b (a b c d e) \"Doc.\" (when a (when b (when c (when d (when e 1))))))"
        "(defun demo-c (a b c d e) \"Doc.\" (when a (when b (when c (when d (when e 1))))))"
        "(defun demo-d (a b c d e) \"Doc.\" (when a (when b (when c (when d (when e 1))))))")
      "\n"))
    (let* ((builder-elisp-check-use-cache nil)
           (compact (builder-elisp-check-package
                     tmp :tools '(static) :rules '(max-nesting-depth) :summary t))
           (one (builder-elisp-check-package
                 tmp :tools '(static) :rules '(max-nesting-depth) :summary t :max-samples 1))
           (zero (builder-elisp-check-package
                  tmp :tools '(static) :rules '(max-nesting-depth) :summary t :max-samples 0))
           (full (builder-elisp-check-package
                  tmp :tools '(static) :rules '(max-nesting-depth) :summary t :min-severity "info"))
           (group (car (append (plist-get compact :style_summary) nil)))
           (group-one (car (append (plist-get one :style_summary) nil)))
           (group-zero (car (append (plist-get zero :style_summary) nil))))
      (should (= (length (plist-get compact :findings)) 0))
      (should (= (plist-get compact :style_warnings) 4))
      (should (equal (plist-get group :rule) "max-nesting-depth"))
      (should (= (plist-get group :count) 4))
      (should (= (length (plist-get group :samples)) 3))
      (should (= (length (plist-get group-one :samples)) 1))
      (should (= (length (plist-get group-zero :samples)) 0))
      (should (= (length (plist-get full :findings)) 4)))))

(ert-deftest builder-test/check-package-max-findings-preserves-errors ()
  "`:max-findings' keeps all error findings before truncating lower severities."
  (builder-tools-test--with-dir tmp
    (builder-tools-test--package
     tmp "demo"
     (format (concat "(defun demo-e1 () \"%s\" (demo-miss-1))\n"
                     "(defun demo-e2 () \"%s\" (demo-miss-2))\n"
                     "(defun demo-i1 (a b c d e) \"Doc.\" (when a (when b (when c (when d (when e 1))))))\n")
             (make-string 90 ?x)
             (make-string 90 ?y)))
    (let* ((builder-elisp-check-use-cache nil)
           (uncapped (builder-elisp-check-package tmp :tools '(compile static)))
           (err-count (plist-get uncapped :errors))
           (total (length (plist-get uncapped :findings)))
           (cap-tight (builder-elisp-check-package
                       tmp :tools '(compile static) :max-findings 1))
           (cap-mid (builder-elisp-check-package
                     tmp :tools '(compile static) :max-findings (1+ err-count))))
      (should (= err-count 2))
      (should (> total 3))
      (should (= (plist-get uncapped :truncated_findings) 0))
      ;; Even when max-findings < error count, all errors survive.
      (should (= (length (plist-get cap-tight :findings)) err-count))
      (should (seq-every-p (lambda (f) (equal (plist-get f :severity) "error"))
                           (append (plist-get cap-tight :findings) nil)))
      (should (= (plist-get cap-tight :truncated_findings) (- total err-count)))
      ;; When max-findings > error count, warnings are kept before info.
      (should (= (length (plist-get cap-mid :findings)) (1+ err-count)))
      (should (= (plist-get cap-mid :truncated_findings) (- total (1+ err-count))))
      (should (seq-some (lambda (f) (equal (plist-get f :severity) "warning"))
                        (append (plist-get cap-mid :findings) nil)))
      (should-not (seq-some (lambda (f) (equal (plist-get f :severity) "info"))
                            (append (plist-get cap-mid :findings) nil))))))

(ert-deftest builder-test/mcp-compact-output-defaults ()
  "`elisp_validate' defaults to compact output; `elisp_preflight' defaults to full."
  (builder-tools-test--with-dir base
    (let ((tmp (expand-file-name "demo/" base)))
      (builder-tools-test--package
       tmp "demo"
       "(defun demo-nest (a b c d e)\n  \"Too deep.\"\n  (when a (when b (when c (when d (when e 1))))))")
      (let* ((val-default (builder-mcp-call-tool
                           'elisp_validate (list :directory tmp :tests :json-false)))
             (val-full-flag (builder-mcp-call-tool
                             'elisp_validate
                             (list :directory tmp :tests :json-false :summary :json-false)))
             (val-full-sev (builder-mcp-call-tool
                            'elisp_validate
                            (list :directory tmp :tests :json-false :min_severity "info")))
             (pre-default (builder-mcp-call-tool
                           'elisp_preflight
                           (list :directory tmp :isolated :json-false :tools ["static"])))
             (pre-compact (builder-mcp-call-tool
                           'elisp_preflight
                           (list :directory tmp :isolated :json-false
                                 :tools ["static"] :summary t :max_samples 1))))
        (should (equal (plist-get val-default :status) "ok"))
        (should (= (length (plist-get (plist-get val-default :preflight) :findings)) 0))
        (should (>= (plist-get (plist-get val-default :preflight) :style_warnings) 1))
        (should (>= (length (plist-get (plist-get val-full-flag :preflight) :findings)) 1))
        (should (>= (length (plist-get (plist-get val-full-sev :preflight) :findings)) 1))
        (should (>= (length (plist-get pre-default :findings)) 1))
        (should (= (length (plist-get pre-compact :findings)) 0))
        (should (= (length (plist-get (aref (plist-get pre-compact :style_summary) 0) :samples))
                   1))))))

(ert-deftest test-builder-elisp/source-files-skip-backups ()
  (let ((root (make-temp-file "builder-backups" t)))
    (unwind-protect
        (progn
          (dolist (name '("pkg.el" "pkg.el~" "pkg.el.~1~"))
            (write-region "(provide 'pkg)\n" nil (expand-file-name name root) nil 'silent))
          (should (equal (mapcar #'file-name-nondirectory
                                 (builder-elisp-package--source-files root))
                         '("pkg.el"))))
      (delete-directory root t))))

(provide 'test-builder-elisp-tools)
;;; test-builder-elisp-tools.el ends here
