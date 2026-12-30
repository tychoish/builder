;;; test-builder-elisp-lint-sweep.el --- Tests for lint sweep -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Unit and integration tests for `builder-elisp-lint-sweep' and rule
;; `:rg-pattern' metadata.

;;; Code:

(let* ((dir (file-name-directory (or load-file-name buffer-file-name)))
       (root (expand-file-name ".." dir))
       (grepx-dir (expand-file-name "../grepx" root)))
  (add-to-list 'load-path dir)
  (add-to-list 'load-path root)
  (when (file-directory-p grepx-dir)
    (add-to-list 'load-path grepx-dir)))

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'builder-elisp-lint)
(require 'builder-elisp-lint-rules)
(require 'builder-elisp-lint-sweep)

(defun builder-sweep-test--git (dir &rest args)
  "Run git ARGS in DIR and signal on failure."
  (with-temp-buffer
    (let ((exit (apply #'call-process "git" nil t nil "-C" dir
                       "-c" "user.name=t" "-c" "user.email=t@t"
                       "-c" "commit.gpgsign=false" args)))
      (unless (zerop exit)
        (error "git %S failed: %s" args (buffer-string))))))

(defun builder-sweep-test--make-repo (files &optional config)
  "Create throwaway git repo with FILES alist and optional CONFIG plist."
  (let ((dir (make-temp-file "builder-sweep-" t)))
    (builder-sweep-test--git dir "init" "-q" "-b" "main")
    (dolist (pair files)
      (let ((full (expand-file-name (car pair) dir)))
        (make-directory (file-name-directory full) t)
        (with-temp-file full (insert (cdr pair)))))
    (when config
      (with-temp-file (expand-file-name ".builder-lint.eld" dir)
        (prin1 config (current-buffer))))
    (builder-sweep-test--git dir "add" ".")
    (builder-sweep-test--git dir "commit" "-q" "-m" "init")
    dir))

(ert-deftest builder-elisp-lint-sweep/rule-rg-pattern-slot ()
  "Rule `:rg-pattern' lives on rule structs and gates combined regexes."
  (let ((rule (builder-elisp-lint-get-rule 'style-gethash))
        (kw-rule (builder-elisp-lint-get-rule 'style-keyword-key))
        (sym-rule (builder-elisp-lint-get-rule 'style-symbol-value)))
    (should (stringp (builder-elisp-lint-rule-rg-pattern rule)))
    (should (string-match-p "&optional"
                            (builder-elisp-lint-rule-rg-pattern kw-rule)))
    (should-not (builder-elisp-lint-rule-rg-pattern sym-rule))
    (should (stringp (builder-elisp-lint-sweep-prefilter-pattern
                      '(style-gethash header-attribution-email))))
    (should-not (builder-elisp-lint-sweep-prefilter-pattern
                 '(style-gethash max-nesting-depth)))))

(ert-deftest builder-elisp-lint-sweep/per-repo-excludes ()
  "Prune global and per-repository excluded directories."
  (let ((dir (builder-sweep-test--make-repo
              '(("keep.el" . "(provide 'keep)\n")
                ("repos/vendor.el" . "(gethash 'k tbl)\n")
                (".wt/wt.el" . "(gethash 'k tbl)\n")
                ("foo-autoloads.el" . ";; autoloads\n")))))
    (unwind-protect
        (let ((rels (seq-map (lambda (f) (file-relative-name f dir))
                             (builder-elisp-lint-sweep-repo-files
                              dir '("repos")))))
          (should (equal rels '("keep.el"))))
      (delete-directory dir t))))

(ert-deftest builder-elisp-lint-sweep/sweep-cache-missing-and-grepx-prefilter ()
  "Sweep real repos, cache per HEAD/dirty/excludes, handle missing, and prefilter."
  (let* ((builder-elisp-lint-sweep--cache (make-hash-table :test #'equal))
         (engine (builder-elisp-lint-sweep-resolve-engine-dir))
         (sample-src (concat ";;; sample.el --- test -*- lexical-binding: t; -*-\n"
                             ";; Author: sam <old@example.com>\n"
                             "(defun sample-fn (tbl k) (gethash k tbl))\n"))
         (repo-a (builder-sweep-test--make-repo
                  `(("sample.el" . ,sample-src)
                    ("vendor/skip.el" . "(gethash 'x tbl)\n"))
                  '(:email-replacements (("old@example.com" . "new@example.com")))))
         (repo-b (builder-sweep-test--make-repo
                  '(("clean.el" . ";;; clean.el --- ok -*- lexical-binding: t; -*-\n(provide 'clean)\n"))))
         (missing (expand-file-name "does-not-exist-builder-sweep" temporary-file-directory))
         (targets (list (list :name "alpha" :path repo-a :exclude-dirs '("vendor"))
                        (list :name "beta" :path repo-b)
                        (list :name "ghost" :path missing))))
    (unwind-protect
        (progn
          (when (locate-library "grepx-multi")
            (require 'grepx-multi))
          (let* ((s1 (builder-elisp-lint-sweep
                      targets
                      :rules '(header-attribution-email style-gethash)
                      :engine-dir engine))
                 (alpha (seq-find (lambda (r) (equal (plist-get r :repo) "alpha"))
                                  (plist-get s1 :repos)))
                 (ghost (seq-find (lambda (r) (equal (plist-get r :repo) "ghost"))
                                  (plist-get s1 :repos))))
            (should (= (plist-get s1 :repo-count) 3))
            (should (= (plist-get s1 :cached-count) 0))
            (should (= (plist-get s1 :error-count) 1))
            (should (equal (plist-get ghost :status) "missing"))
            (should (= (or (map-elt (plist-get alpha :counts)
                                    'header-attribution-email) 0)
                       1))
            (should (= (or (map-elt (plist-get alpha :counts)
                                    'style-gethash) 0)
                       1))
            (when (and (featurep 'grepx-multi) (grepx-multi-available-p))
              (should (plist-get s1 :rg-prefiltered)))

            ;; Prompt generation
            (let ((prompt (builder-elisp-lint-sweep-generate-prompt
                           alpha :rules '(header-attribution-email))))
              (should (string-match-p "alpha" prompt))
              (should (string-match-p "header-attribution-email" prompt))
              (should-not (string-match-p "style-gethash" prompt))))

          ;; Cache hit on repeat
          (let ((s2 (builder-elisp-lint-sweep
                     targets
                     :rules '(header-attribution-email style-gethash)
                     :engine-dir engine)))
            (should (= (plist-get s2 :cached-count) 2)))

          ;; Dirtying repo-a invalidates only alpha
          (with-temp-file (expand-file-name "sample.el" repo-a)
            (insert sample-src ";; dirty\n"))
          (let ((s3 (builder-elisp-lint-sweep
                     targets
                     :rules '(header-attribution-email style-gethash)
                     :engine-dir engine)))
            (should (= (plist-get s3 :cached-count) 1))))
      (delete-directory repo-a t)
      (delete-directory repo-b t))))

(ert-deftest builder-elisp-lint-sweep/preview-fix-dry-run ()
  "Dry-run preview returns edits and never modifies files on disk."
  (let* ((orig (concat ";;; fixme.el --- test -*- lexical-binding: t; -*-\n"
                       ";; Author: sam <old@example.com>\n"
                       "(provide 'fixme)\n"))
         (repo (builder-sweep-test--make-repo
                `(("fixme.el" . ,orig))
                '(:email-replacements (("old@example.com" . "new@example.com")))))
         (file (expand-file-name "fixme.el" repo)))
    (unwind-protect
        (let ((res (builder-elisp-lint-sweep-preview-fix
                    repo '(header-attribution-email))))
          (should (equal (plist-get res :status) "ok"))
          (should (eq (plist-get res :dry_run) t))
          (should (= (plist-get res :applied) 0))
          (should (>= (plist-get res :edit_count) 1))
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         orig)))
      (delete-directory repo t))))

(ert-deftest builder-elisp-lint-sweep/dispatch-prompt-uses-agent-shell-queue-enqueue ()
  "Enqueue dispatch calls real `agent-shell-queue-enqueue' (not dead `asq-enqueue')."
  (let ((captured nil))
    (cl-letf (((symbol-function 'agent-shell-queue-enqueue)
               (lambda (prompt &rest _args) (setq captured prompt))))
      (let ((res (builder-elisp-lint-sweep-dispatch-prompt
                  "fix it" :title "demo" :enqueue t)))
        (should (plist-get res :enqueued))
        (should (equal captured "fix it"))
        (when (buffer-live-p (plist-get res :buffer))
          (kill-buffer (plist-get res :buffer)))))))

(ert-deftest builder-elisp-lint-sweep/ui-render-and-toggle ()
  "Render matrix view and toggle to rule summary."
  (let* ((snap (builder-elisp-lint-sweep--make-snapshot
                '(:name "demo" :path "/tmp/demo")
                :status "ok" :files-scanned 1
                :counts '((style-gethash . 2))
                :meta '((style-gethash . (:severity "info" :category "style" :fixable nil)))
                :samples '((style-gethash . ((:file "/tmp/demo/a.el" :line 3 :severity "info" :message "use map-elt"))))))
         (summary (builder-elisp-lint-sweep--aggregate
                   (list snap) "/tmp/b" nil t (float-time)))
         (buf (get-buffer-create " *test-builder-sweep*")))
    (unwind-protect
        (with-current-buffer buf
          (builder-elisp-lint-sweep-mode)
          (builder-elisp-lint-sweep--render buf summary)
          (should (string-match-p "demo" (buffer-string)))
          (builder-elisp-lint-sweep-toggle-view)
          (should (eq builder-elisp-lint-sweep--view-mode 'rules))
          (should (string-match-p "style-gethash" (buffer-string))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(provide 'test-builder-elisp-lint-sweep)
;;; test-builder-elisp-lint-sweep.el ends here
