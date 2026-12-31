;;; test-builder-generators.el --- Generator and Org-Babel tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Deterministic ERT tests for candidate generators (Makefiles, Elisp batch
;; quoting, Go, Rust, Justfile, Org-Babel) and Org-Babel execution helpers.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'map)
(require 'f)
(require 'builder)

(defvar argi)
(defvar command-line-args-left)
(defvar org-confirm-babel-evaluate)

(defun builder-generators-test--make-temp-dir (prefix)
  "Create a temporary directory using PREFIX and return its path."
  (file-name-as-directory (make-temp-file prefix t)))

(defun builder-generators-test--write-file (path content)
  "Create parent directories for PATH and write CONTENT to it."
  (make-directory (file-name-directory path) t)
  (with-temp-file path
    (insert content)))

;;; Makefiles generator (fix-makefiles-format-template)

(ert-deftest builder-generators-test/makefiles-spaces-and-percent-and-variants ()
  "Test `makefiles' generator with spaces, percent signs, and all flags."
  (let* ((root (builder-generators-test--make-temp-dir "builder-mk-"))
         (sub-dir (file-name-as-directory (expand-file-name "100% build" root)))
         (makefile (expand-file-name "Makefile" sub-dir))
         (tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (builder-generators-test--write-file makefile "all:\n\t@echo ok\n")
          (cl-letf (((symbol-function 'process-lines)
                     (lambda (&rest _args) '("all" "test"))))
            (let ((default-directory root))
              (builder-candidates-for-makefiles
               root "demo" (list (directory-file-name sub-dir)) tbl)))
          (should (= (map-length tbl) 8))
          (let ((candidates (map-values tbl))
                (expected-dir (shell-quote-argument (directory-file-name sub-dir))))
            (dolist (target '("all" "test"))
              (dolist (flag '("" "-k " "-B " "-k -B "))
                (let ((cand (seq-find
                             (lambda (c)
                               (string-equal
                                (builder-candidate-command c)
                                (format "make %s-C %s %s"
                                        flag expected-dir target)))
                             candidates)))
                  (should cand)
                  (should (f-equal-p (builder-candidate-directory cand) sub-dir))
                  (should (string-match-p (regexp-quote "100% build")
                                          (builder-candidate-annotation cand)))))))
          ;; Current directory branch omits -C flag.
          (let ((cur-tbl (make-hash-table :test #'equal)))
            (cl-letf (((symbol-function 'process-lines)
                       (lambda (&rest _args) '("all"))))
              (let ((default-directory sub-dir))
                (builder-candidates-for-makefiles
                 root "demo" (list (directory-file-name sub-dir)) cur-tbl)))
            (should (= (map-length cur-tbl) 4))
            (should (equal (builder-candidate-command (map-elt cur-tbl "make all"))
                           "make all"))
            (should (equal (builder-candidate-command (map-elt cur-tbl "make -k all"))
                           "make -k all")))
          ;; Make failure output produces no candidates.
          (let ((err-tbl (make-hash-table :test #'equal)))
            (cl-letf (((symbol-function 'process-lines)
                       (lambda (&rest _args) '("make: *** No targets.  Stop."))))
              (builder-candidates-for-makefiles
               root "demo" (list (directory-file-name sub-dir)) err-tbl))
            (should (= (map-length err-tbl) 0))))
      (delete-directory root t))))

;;; Elisp batch candidate generators (fix-elisp-candidate-batch-quoting)

(ert-deftest builder-generators-test/elisp-batch-load-flags-quoting ()
  "Verify `builder--elisp-batch-load-flags' includes and quotes -L dirs."
  (let* ((fake-emacs (builder-generators-test--make-temp-dir "builder-emacs-"))
         (fake-lisp (expand-file-name "lisp" fake-emacs))
         (fake-builder (builder-generators-test--make-temp-dir "builder lib dir "))
         (root (builder-generators-test--make-temp-dir "my elisp & 'proj' "))
         (proj-lisp (expand-file-name "lisp" root)))
    (unwind-protect
        (progn
          (make-directory fake-lisp t)
          (make-directory proj-lisp t)
          (let ((user-emacs-directory fake-emacs))
            (cl-letf (((symbol-function 'builder-emacs-conf--builder-library-dir)
                       (lambda () fake-builder)))
              (let ((flags-no-builder (builder--elisp-batch-load-flags root))
                    (flags-with-builder (builder--elisp-batch-load-flags root t)))
                (should (string-match-p
                         (regexp-quote (format "-L %s" (shell-quote-argument fake-lisp)))
                         flags-no-builder))
                (should (string-match-p
                         (regexp-quote (format "-L %s" (shell-quote-argument root)))
                         flags-no-builder))
                (should (string-match-p
                         (regexp-quote (format "-L %s" (shell-quote-argument proj-lisp)))
                         flags-no-builder))
                (should-not (string-match-p
                             (regexp-quote (shell-quote-argument fake-builder))
                             flags-no-builder))
                (should (string-match-p
                         (regexp-quote (format "-L %s" (shell-quote-argument fake-builder)))
                         flags-with-builder))))))
      (delete-directory fake-emacs t)
      (delete-directory fake-builder t)
      (delete-directory root t))))

(ert-deftest builder-generators-test/elisp-file-and-project-batch-quoting ()
  "Verify `emacs-lisp-file' and `emacs-lisp-project' quote paths properly."
  (let* ((fake-emacs (builder-generators-test--make-temp-dir "builder-emacs-"))
         (root (builder-generators-test--make-temp-dir "elisp proj '1' & 2 "))
         (proj-lisp (expand-file-name "lisp" root))
         (file-a (expand-file-name "alpha & beta.el" root))
         (file-b (expand-file-name "second file.el" root))
         (file-tbl (make-hash-table :test #'equal))
         (proj-tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lisp" fake-emacs) t)
          (make-directory proj-lisp t)
          (builder-generators-test--write-file file-a "(provide 'alpha)\n")
          (builder-generators-test--write-file file-b "(provide 'second)\n")
          (let ((user-emacs-directory fake-emacs)
                (quoted-root (shell-quote-argument root))
                (quoted-lisp (shell-quote-argument proj-lisp))
                (quoted-a (shell-quote-argument file-a))
                (quoted-b (shell-quote-argument file-b)))
            (with-temp-buffer
              (emacs-lisp-mode)
              (setq buffer-file-name file-a)
              (builder-candidates-for-emacs-lisp-file
               root "elisp-proj" (list root) file-tbl)
              (builder-candidates-for-emacs-lisp-project
               root "elisp-proj" (list root) proj-tbl))
            (should (= (map-length file-tbl) 5))
            (dolist (name '("byte-compile alpha & beta.el"
                            "relint alpha & beta.el"
                            "package-lint alpha & beta.el"
                            "elisp-lint alpha & beta.el"
                            "elsa alpha & beta.el"))
              (let ((cand (map-elt file-tbl name)))
                (should cand)
                (should (string-match-p
                         (regexp-quote (format "-L %s" quoted-root))
                         (builder-candidate-command cand)))
                (should (string-match-p
                         (regexp-quote (format "-L %s" quoted-lisp))
                         (builder-candidate-command cand)))
                (should (string-suffix-p
                         quoted-a (builder-candidate-command cand)))))
            (should (= (map-length proj-tbl) 5))
            (dolist (name '("byte-compile <elisp-proj>"
                            "relint <elisp-proj>"
                            "package-lint <elisp-proj>"
                            "elisp-lint <elisp-proj>"
                            "elsa <elisp-proj>"))
              (let ((cand (map-elt proj-tbl name)))
                (should cand)
                (should (string-match-p
                         (regexp-quote (format "-L %s" quoted-root))
                         (builder-candidate-command cand)))
                (should (string-match-p
                         (regexp-quote (format "-L %s" quoted-lisp))
                         (builder-candidate-command cand)))
                (should (string-match-p
                         (regexp-quote quoted-a)
                         (builder-candidate-command cand)))
                (should (string-match-p
                         (regexp-quote quoted-b)
                         (builder-candidate-command cand)))))))
      (delete-directory fake-emacs t)
      (delete-directory root t))))

(ert-deftest builder-generators-test/elisp-package-and-test-batch-quoting ()
  "Verify package, test-file, and project-test batch generators quote args."
  (let* ((fake-emacs (builder-generators-test--make-temp-dir "builder-emacs-"))
         (fake-builder (builder-generators-test--make-temp-dir "builder dir 'q' "))
         (pkg-parent (builder-generators-test--make-temp-dir "builder-pkg-parent-"))
         (pkg-root (file-name-as-directory
                    (expand-file-name "pkg space & 'q'" pkg-parent)))
         (pkg-main (expand-file-name "pkg space & 'q'.el" pkg-root))
         (pkg-test (expand-file-name "test/test-my file.el" pkg-root))
         (plain-parent (builder-generators-test--make-temp-dir "builder-plain-parent-"))
         (plain-root (file-name-as-directory
                      (expand-file-name "plain proj 'x'" plain-parent)))
         (plain-test (expand-file-name "test/test-suite.el" plain-root))
         (pkg-tbl (make-hash-table :test #'equal))
         (tests-tbl (make-hash-table :test #'equal))
         (pkg-proj-test-tbl (make-hash-table :test #'equal))
         (plain-proj-test-tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lisp" fake-emacs) t)
          (builder-generators-test--write-file pkg-main ";;; pkg\n")
          (builder-generators-test--write-file pkg-test ";;; test\n")
          (builder-generators-test--write-file plain-test ";;; plain test\n")
          (let ((user-emacs-directory fake-emacs)
                (quoted-builder (shell-quote-argument fake-builder))
                (quoted-pkg-root (shell-quote-argument pkg-root))
                (quoted-plain-root (shell-quote-argument plain-root)))
            (cl-letf (((symbol-function 'builder-emacs-conf--builder-library-dir)
                       (lambda () fake-builder)))
              (with-temp-buffer
                (emacs-lisp-mode)
                (builder-candidates-for-emacs-lisp-package
                 pkg-root "pkg space & 'q'" (list pkg-root) pkg-tbl)
                (builder-candidates-for-emacs-lisp-test-files
                 pkg-root "pkg space & 'q'" (list pkg-root) tests-tbl)
                (builder-candidates-for-emacs-lisp-project-test
                 pkg-root "pkg space & 'q'" (list pkg-root) pkg-proj-test-tbl)
                (builder-candidates-for-emacs-lisp-project-test
                 plain-root "plain proj 'x'" (list plain-root) plain-proj-test-tbl)))
            ;; emacs-lisp-package
            (should (= (map-length pkg-tbl) 7))
            (dolist (op '("check-package" "preflight-package" "test-package"
                          "compile-package" "lint-package" "build-package"
                          "clean-package"))
              (let ((cand (map-elt pkg-tbl (format "%s-<pkg space & 'q'>" op))))
                (should cand)
                (should (string-match-p
                         (regexp-quote (format "-L %s" quoted-pkg-root))
                         (builder-candidate-command cand)))
                (should (string-match-p
                         (regexp-quote (format "-L %s" quoted-builder))
                         (builder-candidate-command cand)))))
            ;; emacs-lisp-test-files
            (should (= (map-length tests-tbl) 1))
            (let ((cand (map-elt tests-tbl "ert-test-file <test/test-my file.el>")))
              (should cand)
              (should (string-match-p
                       (regexp-quote (format "-L %s" quoted-pkg-root))
                       (builder-candidate-command cand)))
              (should (string-match-p
                       (regexp-quote (format "-L %s" quoted-builder))
                       (builder-candidate-command cand)))
              (should (string-match-p
                       (regexp-quote (shell-quote-argument
                                      (format "(progn (add-to-list 'load-path %S) (when (file-directory-p %S) (add-to-list 'load-path %S)) (load %S) (ert-run-tests-batch-and-exit))"
                                              pkg-root
                                              (expand-file-name "test" pkg-root)
                                              (expand-file-name "test" pkg-root)
                                              pkg-test)))
                       (builder-candidate-command cand))))
            ;; emacs-lisp-project-test skips packages and runs for non-packages.
            (should (= (map-length pkg-proj-test-tbl) 0))
            (should (= (map-length plain-proj-test-tbl) 1))
            (let ((cand (map-elt plain-proj-test-tbl
                                 "test-project-ert-all-<plain proj 'x'>")))
              (should cand)
              (should (string-match-p
                       (regexp-quote (format "-L %s" quoted-plain-root))
                       (builder-candidate-command cand)))
              (should (string-match-p
                       (regexp-quote (format "-L %s" quoted-builder))
                       (builder-candidate-command cand)))
              (should (string-match-p
                       "-f builder-elisp-package-test"
                       (builder-candidate-command cand))))))
      (delete-directory fake-emacs t)
      (delete-directory fake-builder t)
      (delete-directory pkg-parent t)
      (delete-directory plain-parent t))))

;;; Go, Rust, and Justfile generators (test-org-babel-and-generators)

(ert-deftest builder-generators-test/go-packages-and-modules ()
  "Verify `go-packages' and `go-modules' candidate generation."
  (let* ((root (builder-generators-test--make-temp-dir "builder-go-"))
         (sub-dir (file-name-as-directory (expand-file-name "sub" root)))
         (pkg-tbl (make-hash-table :test #'equal))
         (single-mod-tbl (make-hash-table :test #'equal))
         (multi-mod-tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (builder-generators-test--write-file
           (expand-file-name "go.mod" root) "module example.com/demo\n")
          (builder-generators-test--write-file
           (expand-file-name "main.go" root) "package main\n")
          (builder-generators-test--write-file
           (expand-file-name "go.mod" sub-dir) "module example.com/demo/sub\n")
          (builder-generators-test--write-file
           (expand-file-name "lib.go" sub-dir) "package sub\n")
          ;; go-packages
          (builder-candidates-for-go-packages
           root "demo" (list (directory-file-name root)) pkg-tbl)
          (should (map-elt pkg-tbl "go build <demo>/..."))
          (should (equal (builder-candidate-command
                          (map-elt pkg-tbl "go build <demo>/..."))
                         "go build ./..."))
          (should (map-elt pkg-tbl "go build +tests <demo>/..."))
          (should (map-elt pkg-tbl "go test +race +coverage +gaps <demo>/"))
          (let ((cov-cand (map-elt pkg-tbl "go test +cov2lcov <demo>/")))
            (should cov-cand)
            (should (functionp (builder-candidate-hook cov-cand))))
          (should (map-elt pkg-tbl "go test -race 30s <demo>/..."))
          (should (map-elt pkg-tbl "lint revive <demo>/"))
          ;; go-modules: single module excludes <mod> | xargs candidates.
          (builder-candidates-for-go-modules
           root "demo" (list (directory-file-name root)) single-mod-tbl)
          (should (map-elt single-mod-tbl "lint run"))
          (should (map-elt single-mod-tbl "go mod tidy"))
          (should (map-elt single-mod-tbl "<pkgs> | go test +cov2lcov"))
          (should-not (map-elt single-mod-tbl "<mod> | xargs go test -race"))
          (should-not (map-elt single-mod-tbl "<mod> | xargs go build ./..."))
          ;; go-modules: multiple modules include <mod> | xargs candidates.
          (builder-candidates-for-go-modules
           root "demo"
           (list (directory-file-name root) (directory-file-name sub-dir))
           multi-mod-tbl)
          (should (map-elt multi-mod-tbl "<mod> | xargs go test -race"))
          (should (map-elt multi-mod-tbl "<mod> | xargs go build ./...")))
      (delete-directory root t))))

(ert-deftest builder-generators-test/rust-project-single-and-workspace ()
  "Verify `rust-project' candidates for single-crate and workspace projects."
  (let* ((single-root (builder-generators-test--make-temp-dir "builder-rust-single-"))
         (ws-root (builder-generators-test--make-temp-dir "builder-rust-ws-"))
         (single-tbl (make-hash-table :test #'equal))
         (ws-tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (builder-generators-test--write-file
           (expand-file-name "Cargo.toml" single-root)
           "[package]\nname = \"demo-crate\"\nversion = \"0.1.0\"\n")
          (builder-candidates-for-rust-project
           single-root "single" (list single-root) single-tbl)
          (should (map-elt single-tbl "cargo build"))
          (should (map-elt single-tbl "cargo test"))
          (should (map-elt single-tbl "cargo check"))
          (should (map-elt single-tbl "cargo clippy"))
          (should-not (map-elt single-tbl "cargo build --workspace"))
          (should (equal (builder-candidate-command
                          (map-elt single-tbl "cargo test <demo-crate>"))
                         "cargo test -p demo-crate"))
          (should (map-elt single-tbl "cargo build --all-targets"))
          (should (map-elt single-tbl "cargo check --libs"))
          ;; Workspace project
          (builder-generators-test--write-file
           (expand-file-name "Cargo.toml" ws-root)
           "[workspace]\nmembers = [\"crates/alpha\"]\n")
          (builder-generators-test--write-file
           (expand-file-name "crates/alpha/Cargo.toml" ws-root)
           "[package]\nname = \"alpha\"\nversion = \"0.1.0\"\n")
          (builder-candidates-for-rust-project
           ws-root "ws" (list ws-root) ws-tbl)
          (should (map-elt ws-tbl "cargo build --workspace"))
          (should (map-elt ws-tbl "cargo test --workspace"))
          (should (map-elt ws-tbl "cargo check --workspace"))
          (should (map-elt ws-tbl "cargo clippy --workspace"))
          (should (equal (builder-candidate-command
                          (map-elt ws-tbl "cargo build --workspace --rel..."))
                         "cargo build --workspace --release"))
          (should (equal (builder-candidate-command
                          (map-elt ws-tbl "cargo clippy <alpha>"))
                         "cargo clippy -p alpha")))
      (delete-directory single-root t)
      (delete-directory ws-root t))))

(ert-deftest builder-generators-test/justfile ()
  "Verify `justfile' candidate generator parses `just --summary' output."
  (let* ((root (builder-generators-test--make-temp-dir "builder-just-"))
         (other-dir (file-name-as-directory (expand-file-name "other" root)))
         (tbl (make-hash-table :test #'equal))
         (empty-tbl (make-hash-table :test #'equal))
         (seen-calls nil))
    (unwind-protect
        (progn
          (builder-generators-test--write-file
           (expand-file-name "justfile" root) "build:\n\techo build\n")
          (make-directory other-dir t)
          (builder-generators-test--write-file
           (expand-file-name "README.md" other-dir) "# empty\n")
          (cl-letf (((symbol-function 'shell-command-to-string)
                     (lambda (cmd)
                       (push (cons default-directory cmd) seen-calls)
                       "build test fmt\n")))
            (builder-candidates-for-justfile
             root "just-proj"
             (list (directory-file-name root) (directory-file-name other-dir))
             tbl))
          (should (= (length seen-calls) 1))
          (should (equal (cdar seen-calls) "just --summary"))
          (should (f-equal-p (caar seen-calls) root))
          (should (= (map-length tbl) 3))
          (dolist (target '("build" "test" "fmt"))
            (let ((cand (map-elt tbl (format "just %s" target))))
              (should cand)
              (should (f-equal-p (builder-candidate-directory cand) root))
              (should (string-match-p (regexp-quote target)
                                      (builder-candidate-annotation cand)))))
          ;; Empty summary produces zero candidates.
          (cl-letf (((symbol-function 'shell-command-to-string)
                     (lambda (_cmd) "")))
            (builder-candidates-for-justfile
             root "just-proj" (list (directory-file-name root)) empty-tbl))
          (should (= (map-length empty-tbl) 0)))
      (delete-directory root t))))

;;; Org-Babel execution and candidate generators (test-org-babel-and-generators)

(ert-deftest builder-generators-test/org-babel-execute-file ()
  "Verify `builder-org-babel-execute-file' buffer lifecycle and confirm flag."
  (let* ((root (builder-generators-test--make-temp-dir "builder-org-"))
         (org-file (expand-file-name "sample.org" root))
         (executed nil))
    (unwind-protect
        (progn
          (builder-generators-test--write-file org-file "* Heading\n")
          ;; Closed file: executed with confirm nil, then killed.
          (let ((org-confirm-babel-evaluate t))
            (cl-letf (((symbol-function 'org-babel-execute-buffer)
                       (lambda ()
                         (push (list (current-buffer)
                                     (buffer-file-name)
                                     org-confirm-babel-evaluate)
                               executed))))
              (builder-org-babel-execute-file org-file)))
          (should (= (length executed) 1))
          (should (f-equal-p (nth 1 (car executed)) org-file))
          (should-not (nth 2 (car executed)))
          (should-not (find-buffer-visiting org-file))
          ;; Already-open file: executed in existing buffer and kept open.
          (setq executed nil)
          (let ((existing (find-file-noselect org-file))
                (org-confirm-babel-evaluate t))
            (unwind-protect
                (progn
                  (cl-letf (((symbol-function 'org-babel-execute-buffer)
                             (lambda ()
                               (push (list (current-buffer)
                                           (buffer-file-name)
                                           org-confirm-babel-evaluate)
                                     executed))))
                    (builder-org-babel-execute-file org-file))
                  (should (= (length executed) 1))
                  (should (eq (nth 0 (car executed)) existing))
                  (should-not (nth 2 (car executed)))
                  (should (buffer-live-p existing)))
              (when (buffer-live-p existing)
                (kill-buffer existing))))
          ;; Nil FILE in current org-mode buffer uses current buffer and keeps it.
          (setq executed nil)
          (let ((buf (find-file-noselect org-file))
                (org-confirm-babel-evaluate t))
            (unwind-protect
                (with-current-buffer buf
                  (cl-letf (((symbol-function 'org-babel-execute-buffer)
                             (lambda ()
                               (push (list (current-buffer)
                                           (buffer-file-name)
                                           org-confirm-babel-evaluate)
                                     executed))))
                    (builder-org-babel-execute-file))
                  (should (= (length executed) 1))
                  (should (eq (nth 0 (car executed)) buf))
                  (should-not (nth 2 (car executed)))
                  (should (buffer-live-p buf)))
              (when (buffer-live-p buf)
                (kill-buffer buf)))))
      (delete-directory root t))))

(ert-deftest builder-generators-test/org-babel-execute-directory ()
  "Verify `builder-org-babel-execute-directory' runs on nested .org files."
  (let* ((root (builder-generators-test--make-temp-dir "builder-org-dir-"))
         (top-org (expand-file-name "top.org" root))
         (mid-org (expand-file-name "nested/mid.org" root))
         (leaf-org (expand-file-name "nested/deep/leaf.org" root))
         (txt-file (expand-file-name "nested/readme.txt" root))
         (executed nil))
    (unwind-protect
        (progn
          (builder-generators-test--write-file top-org "* Top\n")
          (builder-generators-test--write-file mid-org "* Mid\n")
          (builder-generators-test--write-file leaf-org "* Leaf\n")
          (builder-generators-test--write-file txt-file "ignored\n")
          (let ((open-buf (find-file-noselect top-org))
                (org-confirm-babel-evaluate t))
            (unwind-protect
                (progn
                  (cl-letf (((symbol-function 'org-babel-execute-buffer)
                             (lambda ()
                               (should-not org-confirm-babel-evaluate)
                               (push (buffer-file-name) executed))))
                    (builder-org-babel-execute-directory root))
                  (should (= (length executed) 3))
                  (should (seq-some (lambda (f) (f-equal-p f top-org)) executed))
                  (should (seq-some (lambda (f) (f-equal-p f mid-org)) executed))
                  (should (seq-some (lambda (f) (f-equal-p f leaf-org)) executed))
                  (should-not (seq-some (lambda (f) (f-equal-p f txt-file)) executed))
                  (should (buffer-live-p open-buf))
                  (should-not (find-buffer-visiting mid-org))
                  (should-not (find-buffer-visiting leaf-org)))
              (when (buffer-live-p open-buf)
                (kill-buffer open-buf)))))
      (delete-directory root t))))

(ert-deftest builder-generators-test/org-babel-candidate-generators ()
  "Verify `org-babel-file' and `org-babel-directory' candidate generators."
  (let* ((root (builder-generators-test--make-temp-dir "builder-org-cands-"))
         (org-file (expand-file-name "notes.org" root))
         (sub-org (expand-file-name "sub/child.org" root))
         (file-tbl (make-hash-table :test #'equal))
         (dir-tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (builder-generators-test--write-file org-file "* Notes\n")
          (builder-generators-test--write-file sub-org "* Child\n")
          (let ((buf (find-file-noselect org-file)))
            (unwind-protect
                (with-current-buffer buf
                  (builder-candidates-for-org-babel-file
                   root "org-proj" (list root) file-tbl)
                  (builder-candidates-for-org-babel-directory
                   root "org-proj" (list root) dir-tbl))
              (when (buffer-live-p buf)
                (kill-buffer buf))))
          (should (= (map-length file-tbl) 2))
          (should (equal (builder-candidate-command
                          (map-elt file-tbl "org-babel-execute notes.org (emacsclient)"))
                         (format "emacsclient --eval '(builder-org-babel-execute-file \"%s\")'"
                                 org-file)))
          (should (equal (builder-candidate-command
                          (map-elt file-tbl "org-babel-execute notes.org (fresh emacs)"))
                         (format "emacs --org-exec %s" (shell-quote-argument org-file))))
          (should (= (map-length dir-tbl) 2))
          (should (equal (builder-candidate-command
                          (map-elt dir-tbl "org-babel-execute <org-proj> (emacsclient)"))
                         (format "emacsclient --eval '(builder-org-babel-execute-directory \"%s\")'"
                                 root)))
          (should (equal (builder-candidate-command
                          (map-elt dir-tbl "org-babel-execute <org-proj> (fresh emacs)"))
                         (format "emacs --org-exec-dir %s" (shell-quote-argument root)))))
      (delete-directory root t))))

(ert-deftest builder-generators-test/org-exec-clix-flags ()
  "Verify `--org-exec' and `--org-exec-dir' clix flags are registered and executable."
  (should (fboundp 'cli/org-exec))
  (should (fboundp 'cli/org-exec-dir))
  (should (memq 'cli/org-exec command-line-functions))
  (should (memq 'cli/org-exec-dir command-line-functions))
  (let ((called nil)
        (exits nil))
    (cl-letf (((symbol-function 'builder-org-babel-execute-file)
               (lambda (file) (push (list 'file file) called)))
              ((symbol-function 'builder-org-babel-execute-directory)
               (lambda (dir) (push (list 'dir dir) called)))
              ((symbol-function 'kill-emacs)
               (lambda (code &rest _) (push code exits))))
      (dlet ((argi "--org-exec")
             (command-line-args-left '("/tmp/test.org")))
        (should (cli/org-exec)))
      (dlet ((argi "--org-exec-dir")
             (command-line-args-left '("/tmp/org-dir")))
        (should (cli/org-exec-dir))))
    (should (equal (reverse called) '((file "/tmp/test.org") (dir "/tmp/org-dir"))))
    (should (equal exits '(0 0)))))

(ert-deftest test-builder-eliscript-candidates ()
  (let ((root (make-temp-file "builder-eli-" t))
        (consumer (make-temp-file "builder-eli-app-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "test/frontend" root) t)
          (make-directory (expand-file-name "test/browser-cdp" root) t)
          (with-temp-file (expand-file-name "eliscript.json" root) (insert "{}"))
          (with-temp-file (expand-file-name "webx-build.el" root) (insert ""))
          (with-temp-file (expand-file-name "test/frontend/dom.test.eli" root) (insert ""))
          (with-temp-file (expand-file-name "test/browser-cdp/test-app-cdp.el" root) (insert ""))
          (with-temp-file (expand-file-name "eliscript.json" consumer) (insert "{}"))
          (with-temp-file (expand-file-name "playwright.config.mjs" consumer) (insert ""))
          (let* ((root-cands (builder--eliscript-candidates-for-dir root))
                 (root-names (mapcar #'builder-candidate-name root-cands))
                 (build-cmd (builder-candidate-command
                             (car (seq-filter (lambda (c)
                                                (string= (builder-candidate-name c) "eliscript build"))
                                              root-cands))))
                 (test-cmd (builder-candidate-command
                            (car (seq-filter (lambda (c)
                                               (string= (builder-candidate-name c) "eliscript test"))
                                             root-cands))))
                 (app-cands (builder--eliscript-candidates-for-dir consumer))
                 (app-names (mapcar #'builder-candidate-name app-cands))
                 (app-cmd (builder-candidate-command
                           (car (seq-filter (lambda (c)
                                              (string= (builder-candidate-name c) "eliscript build"))
                                            app-cands)))))
            (should (member "eliscript build" root-names))
            (should (member "eliscript check" root-names))
            (should (member "eliscript lint" root-names))
            (should (member "eliscript build-tests" root-names))
            (should (member "eliscript test" root-names))
            (should (member "eliscript test-node" root-names))
            (should (member "eliscript test-cdp" root-names))
            (should-not (member "eliscript test-browser" root-names))
            (should (string-match-p "-L " build-cmd))
            (should (string-match-p "webx-test-frontend-browser" test-cmd))
            (should (member "eliscript build" app-names))
            (should (member "eliscript test-browser" app-names))
            (should-not (member "eliscript build-tests" app-names))
            (should-not (member "eliscript test" app-names))
            (should-not (member "eliscript test-cdp" app-names))
            (should (string-match-p "package-initialize" app-cmd))))
      (delete-directory root t)
      (delete-directory consumer t))))

(provide 'test-builder-generators)
;;; test-builder-generators.el ends here
