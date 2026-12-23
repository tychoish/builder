;;; test-builder.el --- ERT tests for builder.el -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; Tests for compilation candidate structs, table operations,
;; directory helpers, registration macro, and cache management.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'map)
(require 'subr-x)

(require 'builder)

(ert-deftest builder-test-mcp-provider ()
  "The builder provider contributes its service."
  (let ((mcpkit-registry nil))
    (should (equal (builder-mcp-provider) '(builder)))
    (should (mcpkit-get-service 'builder))))

(require 'sprite)
(require 'sprite-daemon)
(require 'sprite-direct)

(defvar cov-coverage-mode nil)
(defvar cov-lcov-file-name nil)
(defvar cov-coverage-file-paths nil)
(defvar builder-test-cov-mode-hook nil)
(defvar go-ts-mode-hook nil)
(defvar go-ts-mode-map)

(ert-deftest builder-test/coverage-configuration-lifecycle ()
  "Builder installs configured coverage hooks and sets buffer-local cov settings."
  (let ((builder-mode nil)
        (builder-mode--saved-settings nil)
        (builder-coverage-modes '(builder-test-cov-mode))
        (builder-coverage-display 'both)
        (builder-coverage-lcov-file "my/lcov.info")
        (builder-coverage-search-paths '("reports"))
        (builder-test-cov-mode-hook nil)
        (go-ts-mode-hook nil)
        (builder-mode-enable-colorization nil)
        (builder-mode-enable-finish-alerts nil)
        (builder-mode-override-read-command nil)
        (builder-mode-enable-language-modes nil)
        (compilation-error-regexp-alist nil)
        (compilation-error-regexp-alist-alist nil)
        (cov-coverage-mode 'previous)
        (cov-lcov-file-name "old")
        (cov-coverage-file-paths '("old")))
    (unwind-protect
        (progn
          (builder-mode 1)
          (should (memq #'builder--install-go-coverage-key go-ts-mode-hook))
          (should (memq #'builder--enable-cov builder-test-cov-mode-hook))
          (with-temp-buffer
            (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) "cov.el"))
                      ((symbol-function 'cov-mode) #'ignore))
              (builder--enable-cov)
              (should (eq cov-coverage-mode 'both))
              (should (equal cov-lcov-file-name "my/lcov.info"))
              (should (equal cov-coverage-file-paths '("reports")))))
          (should (eq (default-value 'cov-coverage-mode) 'previous))
          (should (equal (default-value 'cov-lcov-file-name) "old"))
          (setq builder-coverage-modes nil)
          (builder-mode -1)
          (should-not (memq #'builder--install-go-coverage-key go-ts-mode-hook))
          (should-not (memq #'builder--enable-cov builder-test-cov-mode-hook)))
      (when builder-mode (builder-mode -1)))))

(ert-deftest builder-test/go-coverage-key-lifecycle ()
  "Builder preserves a prior Go coverage key binding."
  (let ((go-ts-mode-map (make-sparse-keymap))
        (builder--go-coverage-key-saved nil))
    (keymap-set go-ts-mode-map "C-c C-t c" #'ignore)
    (builder--install-go-coverage-key)
    (should (eq (keymap-lookup go-ts-mode-map "C-c C-t c")
                #'builder-go-coverage-and-convert))
    (builder--remove-go-coverage-key)
    (should (eq (keymap-lookup go-ts-mode-map "C-c C-t c") #'ignore))))

(ert-deftest builder-test/coverage-hook-skips-missing-cov ()
  "Missing cov is reported instead of causing a load error."
  (let (reported)
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) nil))
              ((symbol-function 'message) (lambda (format-string &rest _) (setq reported format-string))))
      (builder--enable-cov)
      (should (string-match-p "cov.*not installed" reported)))))

(ert-deftest builder-test/go-coverage-key-preserves-later-change ()
  "Disabling Builder leaves a subsequent user's Go binding intact."
  (let ((go-ts-mode-map (make-sparse-keymap))
        (builder--go-coverage-key-saved nil))
    (builder--install-go-coverage-key)
    (keymap-set go-ts-mode-map "C-c C-t c" #'ignore)
    (builder--remove-go-coverage-key)
    (should (eq (keymap-lookup go-ts-mode-map "C-c C-t c") #'ignore))))

(ert-deftest builder-test/go-coverage-key-skips-occupied-prefix ()
  "An occupied Go prefix remains unchanged and does not break setup."
  (let ((go-ts-mode-map (make-sparse-keymap))
        (builder--go-coverage-key-saved nil))
    (keymap-set go-ts-mode-map "C-c C-t" #'ignore)
    (builder--install-go-coverage-key)
    (should (eq (keymap-lookup go-ts-mode-map "C-c C-t") #'ignore))
    (should-not builder--go-coverage-key-saved)))

(ert-deftest builder-test/coverage-hook-enables-mode ()
  "Coverage hook explicitly enables cov-mode."
  (let (called)
    (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) "cov.el"))
              ((symbol-function 'cov-mode) (lambda (arg) (setq called arg))))
      (builder--enable-cov)
      (should (equal called 1)))))

(ert-deftest builder-test/coverage-set-overlays-noop-without-data ()
  "cov-set-overlays is a noop when no coverage data exists for the buffer."
  (let ((builder-mode nil)
        (builder-mode--saved-settings nil)
        (builder-coverage-modes nil)
        (builder-mode-enable-colorization nil)
        (builder-mode-enable-finish-alerts nil)
        (builder-mode-override-read-command nil)
        (builder-mode-enable-language-modes nil)
        (compilation-error-regexp-alist nil)
        (compilation-error-regexp-alist-alist nil)
        (go-ts-mode-hook nil)
        (called 0)
        (cov-lines nil))
    (unwind-protect
        (cl-letf (((symbol-function 'cov--get-buffer-coverage)
                   (lambda () cov-lines))
                  ((symbol-function 'cov-set-overlays)
                   (lambda () (cl-incf called))))
          (builder-mode 1)
          (should (advice-member-p #'builder--ad-cov-set-overlays 'cov-set-overlays))
          (cov-set-overlays)
          (should (= called 0))
          (setq cov-lines '((1 1)))
          (cov-set-overlays)
          (should (= called 1))
          (builder-mode -1)
          (should-not (advice-member-p #'builder--ad-cov-set-overlays 'cov-set-overlays)))
      (when builder-mode
        (builder-mode -1)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-candidate struct

(ert-deftest builder-test/candidate-make-with-command ()
  "make-builder-candidate sets :command and derives :name from it."
  (let ((c (make-builder-candidate :command "go build ./...")))
    (should (builder-candidate-p c))
    (should (equal "go build ./..." (builder-candidate-command c)))
    (should (stringp (builder-candidate-name c)))))

(ert-deftest builder-test/candidate-explicit-name ()
  ":name overrides the default derived from :command."
  (let ((c (make-builder-candidate :command "make all" :name "build")))
    (should (equal "build" (builder-candidate-name c)))
    (should (equal "make all" (builder-candidate-command c)))))

(ert-deftest builder-test/candidate-name-truncated ()
  "Long commands are truncated in the default :name."
  (let* ((cmd (make-string 64 ?x))
         (c (make-builder-candidate :command cmd)))
    (should (<= (length (builder-candidate-name c)) 35))))

(ert-deftest builder-test/candidate-default-directory ()
  ":directory defaults to `default-directory'."
  (let* ((default-directory "/tmp/")
         (c (make-builder-candidate :command "echo hi")))
    (should (equal "/tmp/" (builder-candidate-directory c)))))

(ert-deftest builder-test/candidate-explicit-directory ()
  "Explicit :directory is stored verbatim."
  (let ((c (make-builder-candidate :command "echo" :directory "/home/user/")))
    (should (equal "/home/user/" (builder-candidate-directory c)))))

(ert-deftest builder-test/candidate-default-annotation ()
  "Default annotation is non-nil and a string."
  (let ((c (make-builder-candidate :command "cargo test")))
    (should (stringp (builder-candidate-annotation c)))))

(ert-deftest builder-test/candidate-explicit-annotation ()
  "Explicit :annotation overrides the default."
  (let ((c (make-builder-candidate :command "cargo test" :annotation "run tests")))
    (should (equal "run tests" (builder-candidate-annotation c)))))

(ert-deftest builder-test/candidate-default-hook-is-nil ()
  "Default :hook value is nil."
  (let ((c (make-builder-candidate :command "make")))
    (should (null (builder-candidate-hook c)))))

(ert-deftest builder-test/candidate-hook-stored ()
  "Stored :hook is retrievable."
  (let* ((fn (lambda () nil))
         (c (make-builder-candidate :command "make" :hook fn)))
    (should (eq fn (builder-candidate-hook c)))))

(ert-deftest builder-test/candidate-default-notification-threshold ()
  ":notification-threshold defaults to 30."
  (let ((c (make-builder-candidate :command "make")))
    (should (equal 30 (builder-candidate-notification-threshold c)))))

(ert-deftest builder-test/candidate-predicate ()
  "`builder-candidate-p' returns t for structs and nil for other values."
  (should (builder-candidate-p (make-builder-candidate :command "x")))
  (should-not (builder-candidate-p nil))
  (should-not (builder-candidate-p "string"))
  (should-not (builder-candidate-p 42))
  (should-not (builder-candidate-p '(a b c))))

(ert-deftest builder-test/candidate-annotation-differs-when-name-differs ()
  "When name != command, annotation embeds the command string."
  (let ((c (make-builder-candidate :command "go build ./..." :name "build")))
    (should (string-match-p "go build" (builder-candidate-annotation c)))))

(ert-deftest builder-test/candidate-annotation-same-when-name-equals-command ()
  "When name equals command, annotation is just the command itself."
  (let ((c (make-builder-candidate :command "make" :name "make")))
    (should (equal "make" (builder-candidate-annotation c)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder--add-candidate / builder--add-candidates

(ert-deftest builder-test/add-candidate-inserts-by-name ()
  "Adding a candidate stores it under its name key."
  (let ((tbl (make-hash-table :test #'equal))
        (c (make-builder-candidate :command "make" :name "build")))
    (builder--add-candidate tbl c)
    (should (map-elt tbl "build"))
    (should (eq c (map-elt tbl "build")))))

(ert-deftest builder-test/add-candidate-overwrites-existing ()
  "Adding a candidate with an existing name replaces the previous entry."
  (let ((tbl (make-hash-table :test #'equal))
        (c1 (make-builder-candidate :command "make" :name "build"))
        (c2 (make-builder-candidate :command "make -j4" :name "build")))
    (builder--add-candidate tbl c1)
    (builder--add-candidate tbl c2)
    (should (eq c2 (map-elt tbl "build")))))

(ert-deftest builder-test/add-candidates-filters-non-candidates ()
  "Non-candidate values in the list are silently ignored."
  (let ((tbl (make-hash-table :test #'equal))
        (c (make-builder-candidate :command "make" :name "build")))
    (builder--add-candidates tbl (list c nil "not-a-candidate" 42))
    (should (= 1 (map-length tbl)))
    (should (map-elt tbl "build"))))

(ert-deftest builder-test/add-candidates-all-valid ()
  "All valid candidates are inserted."
  (let ((tbl (make-hash-table :test #'equal))
        (c1 (make-builder-candidate :command "make" :name "build"))
        (c2 (make-builder-candidate :command "make test" :name "test"))
        (c3 (make-builder-candidate :command "make lint" :name "lint")))
    (builder--add-candidates tbl (list c1 c2 c3))
    (should (= 3 (map-length tbl)))
    (should (map-elt tbl "build"))
    (should (map-elt tbl "test"))
    (should (map-elt tbl "lint"))))

(ert-deftest builder-test/add-candidates-empty-list ()
  "Empty input list leaves the table unchanged."
  (let ((tbl (make-hash-table :test #'equal)))
    (builder--add-candidates tbl nil)
    (should (= 0 (map-length tbl)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder--project-compilation-buffers

(ert-deftest builder-test/project-compilation-buffers-returns-hash ()
  "`builder--project-compilation-buffers' returns a hash table."
  (should (hash-table-p (builder--project-compilation-buffers))))

(ert-deftest builder-test/project-compilation-buffers-has-default-names ()
  "Default buffer name patterns are present in the returned table."
  (let* ((project "test-proj")
         (tbl (builder--project-compilation-buffers :project project))
         (keys (map-keys tbl)))
    (should (seq-some (lambda (k) (string-match-p "test" k)) keys))
    (should (seq-some (lambda (k) (string-match-p "build" k)) keys))))

(ert-deftest builder-test/project-compilation-buffers-includes-name ()
  "When :name is provided, a buffer with that name is included."
  (let* ((tbl (builder--project-compilation-buffers :name "mycmd" :project "p"))
         (keys (map-keys tbl)))
    (should (seq-some (lambda (k) (string-match-p "mycmd" k)) keys))))

(ert-deftest builder-test/project-compilation-buffers-annotations-are-strings ()
  "All annotations in the table are strings."
  (let ((tbl (builder--project-compilation-buffers :project "p")))
    (map-do (lambda (_k v) (should (stringp v))) tbl)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-register-candidates macro

(ert-deftest builder-test/register-candidates-defines-function ()
  "The macro defines a function named `builder-candidates-for-<name>'."
  (let ((builder-candidate-functions builder-candidate-functions))
    (builder-register-candidates
     :name "test-reg-simple"
     :pipeline (list (make-builder-candidate :command "echo hi" :name "hi")))
    (should (fboundp 'builder-candidates-for-test-reg-simple))))

(ert-deftest builder-test/register-candidates-function-populates-table ()
  "The generated function adds candidates to the provided table."
  (let ((builder-candidate-functions builder-candidate-functions))
    (builder-register-candidates
     :name "test-reg-pop"
     :pipeline (list (make-builder-candidate :command "echo pop" :name "pop")))
    (let ((tbl (make-hash-table :test #'equal)))
      (builder-candidates-for-test-reg-pop "/" "proj" (list "/") tbl)
      (should (map-elt tbl "pop")))))

(ert-deftest builder-test/register-candidates-returns-t ()
  "The generated function always returns t."
  (let ((builder-candidate-functions builder-candidate-functions))
    (builder-register-candidates
     :name "test-reg-ret"
     :pipeline nil)
    (let ((tbl (make-hash-table :test #'equal)))
      (should (eq t (builder-candidates-for-test-reg-ret "/" "proj" (list "/") tbl))))))

(ert-deftest builder-test/register-candidates-with-false-predicate ()
  "When predicate is nil, no candidates are added to the table."
  (let ((builder-candidate-functions builder-candidate-functions))
    (builder-register-candidates
     :name "test-reg-pred"
     :predicate nil
     :pipeline (list (make-builder-candidate :command "never" :name "never")))
    (let ((tbl (make-hash-table :test #'equal)))
      (builder-candidates-for-test-reg-pred "/" "proj" (list "/") tbl)
      (should (= 0 (map-length tbl))))))

(ert-deftest builder-test/register-candidates-adds-to-global-hook-no-hooks ()
  "Without :hooks, the candidate function is added to `builder-candidate-functions'."
  (let ((builder-candidate-functions nil))
    (builder-register-candidates
     :name "test-reg-glob"
     :pipeline nil)
    (should (memq 'builder-candidates-for-test-reg-glob builder-candidate-functions))))

(ert-deftest builder-test/register-candidates-with-hooks-defines-registrar ()
  "With :hooks, a registrar function named `builder-candidate-registrar-for-<name>' is defined."
  (let ((some-hook nil))
    (builder-register-candidates
     :name "test-reg-hook"
     :hooks '(some-hook)
     :pipeline nil)
    (should (fboundp 'builder-candidate-registrar-for-test-reg-hook))))

(ert-deftest builder-test/register-candidates-multiple-candidates ()
  "Multiple candidates from pipeline are all added."
  (let ((builder-candidate-functions builder-candidate-functions))
    (builder-register-candidates
     :name "test-reg-multi"
     :pipeline (list (make-builder-candidate :command "cmd1" :name "c1")
                     (make-builder-candidate :command "cmd2" :name "c2")
                     (make-builder-candidate :command "cmd3" :name "c3")))
    (let ((tbl (make-hash-table :test #'equal)))
      (builder-candidates-for-test-reg-multi "/" "proj" (list "/") tbl)
      (should (= 3 (map-length tbl)))
      (should (map-elt tbl "c1"))
      (should (map-elt tbl "c2"))
      (should (map-elt tbl "c3")))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-candidate :priority slot

(ert-deftest builder-test/candidate-default-priority ()
  "Default :priority is 2."
  (let ((c (make-builder-candidate :command "make")))
    (should (= 2 (builder-candidate-priority c)))))

(ert-deftest builder-test/candidate-explicit-priority ()
  "Explicit :priority is stored verbatim."
  (let ((c (make-builder-candidate :command "vale --output=line f.org" :priority 0)))
    (should (= 0 (builder-candidate-priority c)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder--candidate-priority

(ert-deftest builder-test/candidate-priority-from-table ()
  "Returns the candidate's priority when the name is in the table."
  (let ((tbl (make-hash-table :test #'equal))
        (c (make-builder-candidate :command "make" :name "build" :priority 1)))
    (setf (map-elt tbl "build") c)
    (should (= 1 (builder--candidate-priority tbl "build")))))

(ert-deftest builder-test/candidate-priority-default-when-missing ()
  "Returns 2 for names not present in the table."
  (should (= 2 (builder--candidate-priority (make-hash-table :test #'equal) "unknown"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder--make-sort-fn

(ert-deftest builder-test/make-sort-fn-returns-function ()
  "`builder--make-sort-fn' returns a callable function."
  (should (functionp (builder--make-sort-fn (make-hash-table :test #'equal) 'test-key))))

(ert-deftest builder-test/make-sort-fn-history-before-non-history ()
  "Items present in history sort before items not in history."
  (let* ((annotated-completing-read-history (make-hash-table :test #'equal))
         (tbl (make-hash-table :test #'equal)))
    (setf (map-elt tbl "fresh") (make-builder-candidate :command "x" :name "fresh" :priority 2))
    (setf (map-elt tbl "prior") (make-builder-candidate :command "y" :name "prior" :priority 2))
    (setf (map-elt annotated-completing-read-history 'h) '("prior"))
    (let ((sorted (funcall (builder--make-sort-fn tbl 'h) '("fresh" "prior"))))
      (should (equal "prior" (car sorted))))))

(ert-deftest builder-test/make-sort-fn-history-recency-order ()
  "More recent history entries (lower index) sort before older ones."
  (let* ((annotated-completing-read-history (make-hash-table :test #'equal))
         (tbl (make-hash-table :test #'equal)))
    (setf (map-elt tbl "a") (make-builder-candidate :command "a" :name "a" :priority 2))
    (setf (map-elt tbl "b") (make-builder-candidate :command "b" :name "b" :priority 2))
    ;; history list: index 0 = most recent = "a", index 1 = "b"
    (setf (map-elt annotated-completing-read-history 'h) '("a" "b"))
    (let ((sorted (funcall (builder--make-sort-fn tbl 'h) '("b" "a"))))
      (should (equal "a" (car sorted))))))

(ert-deftest builder-test/make-sort-fn-priority-order-among-non-history ()
  "Lower priority number sorts first among items not in history."
  (let* ((annotated-completing-read-history (make-hash-table :test #'equal))
         (tbl (make-hash-table :test #'equal)))
    (setf (map-elt tbl "tier0") (make-builder-candidate :command "a" :name "tier0" :priority 0))
    (setf (map-elt tbl "tier2") (make-builder-candidate :command "b" :name "tier2" :priority 2))
    (setf (map-elt tbl "tier3") (make-builder-candidate :command "c" :name "tier3" :priority 3))
    (let ((sorted (funcall (builder--make-sort-fn tbl 'empty) '("tier3" "tier2" "tier0"))))
      (should (equal "tier0" (car sorted)))
      (should (equal "tier3" (car (last sorted)))))))

(ert-deftest builder-test/make-sort-fn-length-tiebreaker ()
  "Among same-priority non-history items, shorter key sorts first."
  (let* ((annotated-completing-read-history (make-hash-table :test #'equal))
         (tbl (make-hash-table :test #'equal)))
    (setf (map-elt tbl "short") (make-builder-candidate :command "x" :name "short" :priority 2))
    (setf (map-elt tbl "longer-name") (make-builder-candidate :command "y" :name "longer-name" :priority 2))
    (let ((sorted (funcall (builder--make-sort-fn tbl 'empty) '("longer-name" "short"))))
      (should (equal "short" (car sorted))))))

(ert-deftest builder-test/make-sort-fn-does-not-mutate-input ()
  "The input list is not mutated (uses copy-sequence internally)."
  (let* ((annotated-completing-read-history (make-hash-table :test #'equal))
         (tbl (make-hash-table :test #'equal))
         (input (list "b" "a")))
    (setf (map-elt tbl "a") (make-builder-candidate :command "a" :name "a"))
    (setf (map-elt tbl "b") (make-builder-candidate :command "b" :name "b"))
    (funcall (builder--make-sort-fn tbl 'empty) input)
    (should (equal "b" (car input)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-add-candidates

(ert-deftest builder-test/add-candidates-registers-fn ()
  "`builder-add-candidates' adds the function to `builder-candidate-functions'."
  (let ((builder-candidate-functions nil))
    (defun builder-test--gen-reg (root name dirs table)
      (ignore root name dirs table) t)
    (builder-add-candidates #'builder-test--gen-reg)
    (should (memq #'builder-test--gen-reg builder-candidate-functions))))

(ert-deftest builder-test/add-candidates-multiple-independent ()
  "Multiple `builder-add-candidates' calls each register independently."
  (let ((builder-candidate-functions nil))
    (defun builder-test--gen-x (root name dirs table) (ignore root name dirs table) t)
    (defun builder-test--gen-y (root name dirs table) (ignore root name dirs table) t)
    (builder-add-candidates #'builder-test--gen-x)
    (builder-add-candidates #'builder-test--gen-y)
    (should (memq #'builder-test--gen-x builder-candidate-functions))
    (should (memq #'builder-test--gen-y builder-candidate-functions))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; buffer-local candidate cache

(ert-deftest builder-test/candidate-cache-p-false-when-empty ()
  "`builder--candidate-cache-p' returns nil when buffer has no cached candidates."
  (with-temp-buffer
    (setq-local builder--cached-candidates nil)
    (should-not (builder--candidate-cache-p (current-buffer)))))

(ert-deftest builder-test/candidate-cache-p-true-when-set ()
  "`builder--candidate-cache-p' returns t when buffer has cached candidates."
  (with-temp-buffer
    (setq-local builder--cached-candidates (make-hash-table :test #'equal))
    (should (builder--candidate-cache-p (current-buffer)))))

(ert-deftest builder-test/clear-candidate-cache-removes-entry ()
  "`builder--clear-candidate-cache' clears cached candidates for the buffer."
  (with-temp-buffer
    (setq-local builder--cached-candidates (make-hash-table :test #'equal))
    (builder--clear-candidate-cache (current-buffer))
    (should-not (buffer-local-value 'builder--cached-candidates (current-buffer)))))

(ert-deftest builder-test/clear-candidate-cache-leaves-other-buffers ()
  "Clearing cache in one buffer does not affect another buffer's cache."
  (let ((buf-a (generate-new-buffer " *builder-test-a*"))
        (buf-b (generate-new-buffer " *builder-test-b*")))
    (unwind-protect
        (progn
          (with-current-buffer buf-a
            (setq-local builder--cached-candidates (make-hash-table :test #'equal)))
          (with-current-buffer buf-b
            (setq-local builder--cached-candidates (make-hash-table :test #'equal)))
          (builder--clear-candidate-cache buf-a)
          (should-not (buffer-local-value 'builder--cached-candidates buf-a))
          (should (buffer-local-value 'builder--cached-candidates buf-b)))
      (kill-buffer buf-a)
      (kill-buffer buf-b))))

(ert-deftest builder-test/clear-all-caches-clears-all-buffers ()
  "`builder-clear-all-caches' clears cached candidates in every buffer that has them."
  (let ((buf-a (generate-new-buffer " *builder-test-a*"))
        (buf-b (generate-new-buffer " *builder-test-b*")))
    (unwind-protect
        (progn
          (with-current-buffer buf-a
            (setq-local builder--cached-candidates (make-hash-table :test #'equal)))
          (with-current-buffer buf-b
            (setq-local builder--cached-candidates (make-hash-table :test #'equal)))
          (builder-clear-all-caches)
          (should-not (buffer-local-value 'builder--cached-candidates buf-a))
          (should-not (buffer-local-value 'builder--cached-candidates buf-b)))
      (kill-buffer buf-a)
      (kill-buffer buf-b))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder--buffer-ran-command-p / builder--buffer-for-command

(ert-deftest builder-test/buffer-ran-command-p-true-when-matches ()
  "Returns t when `compilation-arguments' matches the command."
  (with-temp-buffer
    (setq-local compilation-arguments '("make test"))
    (should (builder--buffer-ran-command-p (current-buffer) "make test"))))

(ert-deftest builder-test/buffer-ran-command-p-false-when-different ()
  "Returns nil when `compilation-arguments' holds a different command."
  (with-temp-buffer
    (setq-local compilation-arguments '("make build"))
    (should-not (builder--buffer-ran-command-p (current-buffer) "make test"))))

(ert-deftest builder-test/buffer-ran-command-p-trims-whitespace ()
  "Leading/trailing whitespace is ignored in the comparison."
  (with-temp-buffer
    (setq-local compilation-arguments '("  make test  "))
    (should (builder--buffer-ran-command-p (current-buffer) "make test"))))

(ert-deftest builder-test/buffer-ran-command-p-nil-args ()
  "Returns nil when `compilation-arguments' is nil."
  (with-temp-buffer
    (setq-local compilation-arguments nil)
    (should-not (builder--buffer-ran-command-p (current-buffer) "make test"))))

(ert-deftest builder-test/buffer-for-command-nil-when-no-match ()
  "`builder--buffer-for-command' returns nil when no buffer ran the command."
  (cl-letf (((symbol-function 'builder--mode-buffers-for-project) (lambda (&rest _) nil)))
    (should (null (builder--buffer-for-command "make test")))))

(ert-deftest builder-test/buffer-for-command-returns-name-of-matching-buffer ()
  "Returns the buffer name when a compilation buffer ran the command."
  (with-temp-buffer
    (let ((buf (current-buffer)))
      (rename-buffer "*test-compile*" t)
      (setq-local compilation-arguments '("cargo test"))
      (cl-letf (((symbol-function 'builder--mode-buffers-for-project)
                 (lambda (&rest _) (list buf))))
        (should (equal "*test-compile*" (builder--buffer-for-command "cargo test")))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder--read-command (unit: table construction path)

(ert-deftest builder-test/read-command-cons-pair-from-existing-table ()
  "`builder--read-command' with an explicit table returns a cons of
the selected candidate (resolved via ACR's target support) and the table."
  (let* ((tbl (make-hash-table :test #'equal))
         (c (make-builder-candidate :command "make" :name "build")))
    (setf (map-elt tbl "build") c)
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (_tbl &rest _) c)))
      (let ((result (builder--read-command nil tbl)))
        (should (consp result))
        (should (eq c (car result)))
        (should (eq tbl (cdr result)))))))

(ert-deftest builder-test/read-command-unknown-selection-adds-candidate ()
  "When the user types a string not in the table, a new candidate is created."
  (let* ((tbl (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (_tbl &rest _) "custom-cmd"))
              ((symbol-function 'builder--get-candidates)
               (lambda (&rest _) tbl)))
      (let ((result (builder--read-command nil tbl)))
        (should (consp result))
        (should (builder-candidate-p (car result)))
        (should (equal "custom-cmd" (builder-candidate-command (car result))))
        (should (map-elt (cdr result) "custom-cmd"))))))

(ert-deftest builder-test/read-command-unknown-long-selection-name-matches-key ()
  "Regression: for a typed command over 32 chars, the new candidate is stored
under its truncated name and the same candidate object is returned directly,
so callers no longer need to look it back up with `map-elt'."
  (let* ((tbl (make-hash-table :test #'equal))
         (long-cmd (make-string 64 ?x)))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (_tbl &rest _) long-cmd))
              ((symbol-function 'builder--get-candidates)
               (lambda (&rest _) tbl)))
      (let* ((result (builder--read-command nil tbl))
             (candidate (car result))
             (candidates (cdr result))
             (name (builder-candidate-name candidate)))
        (should (map-elt candidates name))
        (should (eq candidate (map-elt candidates name)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-reset-finish-hooks

(ert-deftest builder-test/reset-finish-hooks-clears-local-hooks ()
  "`builder-reset-finish-hooks' clears `compilation-finish-functions' locally."
  (with-temp-buffer
    (compilation-mode)
    (setq-local compilation-finish-functions (list (lambda () nil)))
    (cl-letf (((symbol-function 'builder--mode-buffers)
               (lambda (_mode) (list (current-buffer)))))
      (builder-reset-finish-hooks))
    (should (null compilation-finish-functions))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; isolated subprocess checks (byte-compile/load/test)

(defun builder-test--write-temp-el (contents)
  "Write CONTENTS to a fresh temp .el file and return its absolute path.
Since it is already absolute, `expand-file-name' against
`user-emacs-directory' (as callers do with FILE) leaves it unchanged."
  (make-temp-file "builder-test-isolated-" nil ".el"
                  (concat ";; -*- lexical-binding: t; -*-\n" contents)))

(ert-deftest builder-test/report-log-creates-and-replaces-buffer ()
  "`builder-emacs-conf--report-log' (re)populates a named buffer with OUTPUT."
  (unwind-protect
      (progn
        (builder-emacs-conf--report-log "*builder-test-log*" "first")
        (should (equal "first" (with-current-buffer "*builder-test-log*" (buffer-string))))
        (builder-emacs-conf--report-log "*builder-test-log*" "second")
        (should (equal "second" (with-current-buffer "*builder-test-log*" (buffer-string)))))
    (kill-buffer "*builder-test-log*")))

(ert-deftest builder-test/report-log-works-on-read-only-buffer ()
  "Regression: a real `*Compile-Log*' is left read-only by `byte-compile-file',
so `builder-emacs-conf--report-log' must not error out on one."
  (unwind-protect
      (progn
        (with-current-buffer (get-buffer-create "*builder-test-log*")
          (setq buffer-read-only t))
        (builder-emacs-conf--report-log "*builder-test-log*" "replaced")
        (should (equal "replaced" (with-current-buffer "*builder-test-log*" (buffer-string)))))
    (kill-buffer "*builder-test-log*")))

(ert-deftest builder-test/byte-compile-and-delete-artifact-still-compiles-no-byte-compile-file ()
  "A file declaring `no-byte-compile: t' is still validated, not silently skipped."
  (let ((file (make-temp-file "builder-test-nbc-" nil ".el"
                              ";; -*- lexical-binding: t; no-byte-compile: t; -*-\n(defun builder-test-nbc-fn () (undefined-and-unmatched-paren\n")))
    (unwind-protect
        (should-not (builder-emacs-conf-byte-compile-and-delete-artifact file))
      (delete-file file))))

(ert-deftest builder-test/byte-compile-and-delete-artifact-passes-clean-file ()
  "A file with no compile errors returns t and leaves no .elc behind."
  (let ((file (builder-test--write-temp-el "(defun builder-test-clean-fn (x) (+ x 1))\n(provide 'builder-test-clean)\n")))
    (unwind-protect
        (progn
          (should (builder-emacs-conf-byte-compile-and-delete-artifact file))
          (should-not (file-exists-p (concat (file-name-sans-extension
                                              (expand-file-name file user-emacs-directory))
                                             ".elc"))))
      (delete-file (expand-file-name file user-emacs-directory)))))

(ert-deftest builder-test/byte-compile-and-delete-artifact-fails-on-syntax-error ()
  "A file with invalid read syntax returns nil, and the log is populated."
  (let ((file (builder-test--write-temp-el "(defun builder-test-broken-fn (x (+ x 1))\n")))
    (unwind-protect
        (progn
          (should-not (builder-emacs-conf-byte-compile-and-delete-artifact file))
          (should (> (length (with-current-buffer "*Compile-Log*" (buffer-string))) 0)))
      (delete-file (expand-file-name file user-emacs-directory)))))

(ert-deftest builder-test/load-check-passes-clean-file ()
  "A file that loads without error returns t."
  (let ((file (builder-test--write-temp-el "(defun builder-test-load-ok-fn () t)\n(provide 'builder-test-load-ok)\n")))
    (unwind-protect
        (should (builder-emacs-conf-load-check file))
      (delete-file (expand-file-name file user-emacs-directory)))))

(ert-deftest builder-test/load-check-fails-on-undefined-function-call ()
  "A file that calls an undefined function at load time returns nil.
This is the isolation regression case: the isolated subprocess has none
of this session's already-loaded features, so a call to a function this
file never requires fails to load instead of silently succeeding."
  (let ((file (builder-test--write-temp-el "(builder-test-totally-undefined-fn-xyz)\n")))
    (unwind-protect
        (progn
          (should-not (builder-emacs-conf-load-check file))
          (should (string-match-p "builder-test-totally-undefined-fn-xyz"
                                  (with-current-buffer "*builder-load-check-log*" (buffer-string)))))
      (delete-file (expand-file-name file user-emacs-directory)))))

(ert-deftest builder-test/elisp-package-test-isolated-passes-and-fails ()
  "Runs a throwaway elisp package's ERT suite in isolation, both ways."
  (let* ((root (file-name-as-directory (make-temp-file "builder-test-pkg-" t)))
         (test-dir (expand-file-name "test" root)))
    (unwind-protect
        (progn
          (make-directory test-dir t)
          (with-temp-file (expand-file-name (concat (file-name-nondirectory (directory-file-name root)) ".el") root)
            (insert ";; -*- lexical-binding: t; -*-\n(defun builder-test-pkg-add (a b) (+ a b))\n(provide '"
                    (file-name-nondirectory (directory-file-name root)) ")\n"))
          (with-temp-file (expand-file-name "test-pkg.el" test-dir)
            (insert "(ert-deftest builder-test-pkg/add () (should (= 3 (builder-test-pkg-add 1 2))))\n"))
          (should (builder-emacs-conf-elisp-package-test-isolated root))

          (with-temp-file (expand-file-name "test-pkg.el" test-dir)
            (insert "(ert-deftest builder-test-pkg/add () (should (= 4 (builder-test-pkg-add 1 2))))\n"))
          (should-not (builder-emacs-conf-elisp-package-test-isolated root)))
      (delete-directory root t))))

(ert-deftest builder-test/isolated-batch-eval-without-lisp-or-package-user-dir ()
  "Isolated checks succeed when packages live only on `load-path'.
Simulates preflight environments where `user-emacs-directory' has no
lisp/ subdirectory and `package-user-dir' does not exist."
  (let* ((empty-dir (file-name-as-directory (make-temp-file "builder-empty-emacs-" t)))
         (user-emacs-directory empty-dir)
         (package-user-dir (expand-file-name "elpa" empty-dir))
         (clean-file (builder-test--write-temp-el "(defun builder-test-bare-env-fn () t)\n(provide 'builder-test-bare-env)\n"))
         (bad-file (builder-test--write-temp-el "(builder-test-bare-undefined-fn)\n")))
    (unwind-protect
        (progn
          (should (builder-emacs-conf-byte-compile-and-delete-artifact clean-file))
          (should (builder-emacs-conf-load-check clean-file))
          (should-not (builder-emacs-conf-load-check bad-file))
          (should (string-match-p "builder-test-bare-undefined-fn"
                                  (with-current-buffer "*builder-load-check-log*" (buffer-string)))))
      (delete-file clean-file)
      (delete-file bad-file)
      (delete-directory empty-dir t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; sprite transport (mocked -- no live daemon; see the `sprite' package's
;; own integration suite for real socket coverage of `sprite-direct')

(ert-deftest builder-test/sprite-eval-resolves-target-and-wraps-form ()
  "`builder-emacs-conf-sprite-eval' opens the sprite's target and sends
FORM wrapped in `(progn (require \\='builder) FORM)'."
  (let (sent-target sent-form
        (fake-sprite (sprite--make :name "worker-0")))
    (cl-letf (((symbol-function 'sprite-get-or-create-next) (lambda () fake-sprite))
              ((symbol-function 'sprite-direct-open)
               (lambda (target) (setq sent-target target) target))
              ((symbol-function 'sprite-direct-eval-non-blocking)
               (lambda (conn form) (setq sent-form form) (list 'promise conn form))))
      (let ((promise (builder-emacs-conf-sprite-eval '(+ 1 2))))
        (should (equal "worker-0" sent-target))
        (should (equal '(progn (require 'builder) (+ 1 2)) sent-form))
        (should (equal '(promise "worker-0" (progn (require 'builder) (+ 1 2))) promise))))))

(ert-deftest builder-test/sprite-eval-callback-wired-via-promise-then ()
  "CALLBACK is wired via `sprite-direct-promise-then' when given, and left
untouched when omitted."
  (let (then-called
        (fake-sprite (sprite--make :name "worker-0")))
    (cl-letf (((symbol-function 'sprite-get-or-create-next) (lambda () fake-sprite))
              ((symbol-function 'sprite-direct-open) #'identity)
              ((symbol-function 'sprite-direct-eval-non-blocking) (lambda (&rest _) 'fake-promise))
              ((symbol-function 'sprite-direct-promise-then)
               (lambda (promise callback) (setq then-called (list promise callback)))))
      (builder-emacs-conf-sprite-eval '(+ 1 1))
      (should-not then-called)
      (let ((cb (lambda (_state _value) nil)))
        (builder-emacs-conf-sprite-eval '(+ 1 1) :callback cb)
        (should (equal (list 'fake-promise cb) then-called))))))

(ert-deftest builder-test/sprite-byte-compile-check-sends-do-check-form ()
  "`builder-emacs-conf-sprite-byte-compile-check' evaluates
`builder-emacs-conf--do-byte-compile-check' with the expanded file path."
  (let (sent-form)
    (cl-letf (((symbol-function 'builder-emacs-conf-sprite-eval)
               (lambda (form &rest _) (setq sent-form form) 'fake-promise)))
      (should (eq 'fake-promise (builder-emacs-conf-sprite-byte-compile-check "lisp/foo.el")))
      (should (equal `(builder-emacs-conf--do-byte-compile-check
                       ,(expand-file-name "lisp/foo.el" user-emacs-directory))
                     sent-form)))))

(ert-deftest builder-test/sprite-load-check-sends-do-check-form ()
  "`builder-emacs-conf-sprite-load-check' evaluates
`builder-emacs-conf--do-load-check' with the expanded file path."
  (let (sent-form)
    (cl-letf (((symbol-function 'builder-emacs-conf-sprite-eval)
               (lambda (form &rest _) (setq sent-form form) 'fake-promise)))
      (should (eq 'fake-promise (builder-emacs-conf-sprite-load-check "lisp/foo.el")))
      (should (equal `(builder-emacs-conf--do-load-check
                       ,(expand-file-name "lisp/foo.el" user-emacs-directory))
                     sent-form)))))

(ert-deftest builder-test/sprite-test-check-sends-do-check-form-with-root ()
  "`builder-emacs-conf-sprite-test-check' evaluates
`builder-emacs-conf--do-elisp-package-test-check' with the expanded root."
  (let (sent-form)
    (cl-letf (((symbol-function 'builder-emacs-conf-sprite-eval)
               (lambda (form &rest _) (setq sent-form form) 'fake-promise)))
      (should (eq 'fake-promise (builder-emacs-conf-sprite-test-check "external/foo")))
      (should (equal `(builder-emacs-conf--do-elisp-package-test-check
                       ,(expand-file-name "external/foo"))
                     sent-form)))))

(ert-deftest builder-test/sprite-check-callback-reports-log-and-passes ()
  "The default sprite-check callback populates BUFFER-NAME and reports success."
  (let (alert-message)
    (cl-letf (((symbol-function 'alert) (lambda (msg &rest _kw) (setq alert-message msg))))
      (unwind-protect
          (progn
            (funcall (builder-emacs-conf--sprite-check-callback "*builder-test-sprite-log*" "some-file")
                     :resolved (cons t "all good"))
            (should (equal "all good" (with-current-buffer "*builder-test-sprite-log*" (buffer-string))))
            (should (string-match-p "passed" alert-message)))
        (kill-buffer "*builder-test-sprite-log*")))))

(ert-deftest builder-test/sprite-check-callback-reports-failure ()
  "The default sprite-check callback reports FAILED on a rejected promise
or a resolved-but-unsuccessful result alike."
  (let (alert-message)
    (cl-letf (((symbol-function 'alert) (lambda (msg &rest _kw) (setq alert-message msg))))
      (unwind-protect
          (progn
            (funcall (builder-emacs-conf--sprite-check-callback "*builder-test-sprite-log*" "some-file")
                     :rejected (cons nil "boom"))
            (should (string-match-p "FAILED" alert-message)))
        (kill-buffer "*builder-test-sprite-log*")))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; elisp test file discovery and candidate generators

(ert-deftest builder-test/elisp-package-test-files-discovery ()
  "Test that `builder-elisp-package--test-files` finds tests in test/, tests/, and root."
  (let ((temp-dir (make-temp-file "builder-test-dir-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "test" temp-dir) t)
          (make-directory (expand-file-name "tests" temp-dir) t)
          (with-temp-file (expand-file-name "test/test-foo.el" temp-dir) (insert ";; test"))
          (with-temp-file (expand-file-name "tests/bar-test.el" temp-dir) (insert ";; test"))
          (with-temp-file (expand-file-name "root-tests.el" temp-dir) (insert ";; test"))
          (with-temp-file (expand-file-name "helper.el" temp-dir) (insert ";; not a test"))
          (let ((files (builder-elisp-package--test-files temp-dir)))
            (should (= (length files) 3))
            (should (seq-some (lambda (f) (string-suffix-p "test-foo.el" f)) files))
            (should (seq-some (lambda (f) (string-suffix-p "bar-test.el" f)) files))
            (should (seq-some (lambda (f) (string-suffix-p "root-tests.el" f)) files))))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/elisp-test-files-candidate-generator ()
  "Test that candidate generator `builder-candidates-for-emacs-lisp-test-files` registers test file targets."
  (let ((temp-dir (make-temp-file "builder-test-dir-" t))
        (tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "test" temp-dir) t)
          (with-temp-file (expand-file-name "test/test-demo.el" temp-dir) (insert ";; test"))
          (with-temp-buffer
            (emacs-lisp-mode)
            (builder-candidates-for-emacs-lisp-test-files temp-dir "demo" (list temp-dir) tbl))
          (should (seq-some (lambda (k) (string-match-p "ert-test-file.*test-demo\\.el" k)) (map-keys tbl))))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/elisp-project-test-runner-candidate-generator ()
  "Test candidate generator `builder-candidates-for-emacs-lisp-project-test` for non-package projects."
  (let ((temp-dir (make-temp-file "builder-test-dir-" t))
        (tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "test" temp-dir) t)
          (with-temp-file (expand-file-name "test/test-demo.el" temp-dir) (insert ";; test"))
          (with-temp-buffer
            (emacs-lisp-mode)
            (builder-candidates-for-emacs-lisp-project-test temp-dir "demo" (list temp-dir) tbl))
          (should (seq-some (lambda (k) (string-match-p "test-project-ert-all" k)) (map-keys tbl))))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/ert-results-update-stats-display-advice ()
  "Ensure `builder--ert-results-update-stats-display-advice' switches to ewoc buffer."
  (let* ((buf (generate-new-buffer " *builder-test-ewoc*"))
         (mock-ewoc (cons 'mock-ewoc buf))
         called-in-buf)
    (unwind-protect
        (cl-letf (((symbol-function 'ewoc-buffer) (lambda (ewoc) (cdr ewoc))))
          (builder--ert-results-update-stats-display-advice
           (lambda (_ewoc _stats)
             (setq called-in-buf (current-buffer)))
           mock-ewoc
           'dummy-stats)
          (should (eq called-in-buf buf)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest builder-test/ert-no-focus-advice ()
  "Ensure `builder--ert-no-focus-advice' preserves selected window and intercepts pop-to-buffer."
  (let* ((orig-window (selected-window))
         (results-buf (generate-new-buffer "*ert-test-results*"))
         (normal-buf (generate-new-buffer "*normal-buf*"))
         pop-called-with
         display-called-with)
    (unwind-protect
        (with-current-buffer results-buf
          (ert-results-mode)
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (buf &optional _action)
                       (setq display-called-with buf)
                       nil))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buf &optional _action _norecord)
                       (setq pop-called-with buf)
                       nil)))
            (builder--ert-no-focus-advice
             (lambda ()
               (pop-to-buffer results-buf)
               (pop-to-buffer normal-buf)))
            (should (eq display-called-with results-buf))
            (should (eq pop-called-with normal-buf))
            (should (eq (selected-window) orig-window))))
      (when (buffer-live-p results-buf)
        (kill-buffer results-buf))
      (when (buffer-live-p normal-buf)
        (kill-buffer normal-buf)))))

(ert-deftest builder-test/elisp-package-reload-success ()
  "Test that `builder-elisp-package-reload' loads and reloads package definitions."
  (let* ((temp-dir (make-temp-file "builder-pkg-test-" t))
         (pkg-file (expand-file-name (concat (file-name-nondirectory temp-dir) ".el") temp-dir))
         (orig-load-path load-path))
    (unwind-protect
        (progn
          (with-temp-file pkg-file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun builder-test--reload-marker () 'version-1)\n"
                    (format "(provide '%s)\n" (file-name-nondirectory temp-dir))))
          (let ((count (builder-elisp-package-reload temp-dir)))
            (should (= count 1))
            (should (equal (builder-test--reload-marker) 'version-1))
            (should (featurep (intern (file-name-nondirectory temp-dir))))
            (should (member (file-name-as-directory temp-dir) load-path)))
          ;; Update file and reload to verify in-session update
          (with-temp-file pkg-file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun builder-test--reload-marker () 'version-2)\n"
                    (format "(provide '%s)\n" (file-name-nondirectory temp-dir))))
          (let ((count (builder-elisp-package-reload temp-dir)))
            (should (= count 1))
            (should (equal (builder-test--reload-marker) 'version-2))))
      (setq load-path orig-load-path)
      (delete-directory temp-dir t))))

(ert-deftest builder-test/elisp-package-reload-pkg-subdirectory ()
  "Test that `builder-elisp-package-reload' works with packages structured under pkg/."
  (let* ((temp-dir (make-temp-file "builder-pkg-sub-" t))
         (name (file-name-nondirectory temp-dir))
         (pkg-dir (expand-file-name "pkg" temp-dir))
         (main-file (expand-file-name (concat name ".el") pkg-dir))
         (sub-file (expand-file-name "sub.el" pkg-dir))
         (orig-load-path load-path))
    (unwind-protect
        (progn
          (make-directory pkg-dir t)
          (with-temp-file main-file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun builder-test--sub-main () 'main-ok)\n"
                    (format "(provide '%s)\n" name)))
          (with-temp-file sub-file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun builder-test--sub-helper () 'helper-ok)\n"))
          (let ((count (builder-elisp-package-reload temp-dir)))
            (should (= count 2))
            (should (equal (builder-test--sub-main) 'main-ok))
            (should (equal (builder-test--sub-helper) 'helper-ok))
            (should (featurep (intern name)))))
      (setq load-path orig-load-path)
      (delete-directory temp-dir t))))

(ert-deftest builder-test/elisp-package-reload-error-on-invalid-dir ()
  "Test that `builder-elisp-package-reload' errors on non-existent or empty directories."
  (let ((non-existent (make-temp-name "/tmp/non-existent-dir-")))
    (should-error (builder-elisp-package-reload non-existent) :type 'user-error))
  (let ((empty-dir (make-temp-file "builder-empty-" t)))
    (unwind-protect
        (should-error (builder-elisp-package-reload empty-dir) :type 'user-error)
      (delete-directory empty-dir t))))

(ert-deftest builder-test/elisp-package-path-resolvers-custom ()
  "Test that custom functions added to `builder-elisp-package-path-resolvers' resolve package files."
  (let* ((temp-dir (make-temp-file "builder-pkg-custom-" t))
         (name (file-name-nondirectory temp-dir))
         (custom-dir (expand-file-name "custom-lisp" temp-dir))
         (main-file (expand-file-name (concat name ".el") custom-dir))
         (builder-elisp-package-path-resolvers (copy-sequence builder-elisp-package-path-resolvers)))
    (unwind-protect
        (progn
          (make-directory custom-dir t)
          (with-temp-file main-file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    (format "(provide '%s)\n" name)))
          ;; Before registering custom resolver, main file is nil
          (should-not (builder-elisp-package--main-file temp-dir))
          ;; Register custom resolver lambda
          (builder-register-elisp-package-path-resolver
           (lambda (root &optional _name) (expand-file-name "custom-lisp" root)))
          ;; Now main-file and directories resolve correctly
          (should (equal (builder-elisp-package--main-file temp-dir) main-file))
          (should (member custom-dir (builder-elisp-package-directories temp-dir name))))
      (delete-directory temp-dir t))))
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; emacs-conf CI tasks & elc cleanup

(ert-deftest builder-test/emacs-conf-clean-elc-deletes-elc-files ()
  "builder-emacs-conf-clean-elc deletes all .elc files under specified directory."
  (let ((temp-dir (make-temp-file "builder-test-clean-" t)))
    (unwind-protect
        (let ((elc-file (expand-file-name "test.elc" temp-dir))
              (el-file (expand-file-name "test.el" temp-dir)))
          (with-temp-file elc-file (insert ";; compiled"))
          (with-temp-file el-file (insert ";; source"))
          (should (file-exists-p elc-file))
          (builder-emacs-conf-clean-elc temp-dir)
          (should-not (file-exists-p elc-file))
          (should (file-exists-p el-file)))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/emacs-conf-ci-tasks-candidate-generator ()
  "Test candidate generator `builder-candidates-for-emacs-conf-ci-tasks` produces CI targets."
  (let ((tbl (make-hash-table :test #'equal)))
    (builder-candidates-for-emacs-conf-ci-tasks user-emacs-directory "dot-emacs" (list user-emacs-directory) tbl)
    (should (map-elt tbl "ci-run-tests"))
    (should (map-elt tbl "ci-clean-elc"))
    (should (map-elt tbl "ci-docker-tests"))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Go coverage and convert tests

(ert-deftest builder-test/go-project-root-finds-mod-and-work ()
  "builder-go-project-root finds go.mod and go.work files in parent directories."
  (let ((temp-dir (make-temp-file "builder-go-root-" t)))
    (unwind-protect
        (let ((sub-dir (expand-file-name "pkg/sub" temp-dir)))
          (make-directory sub-dir t)
          (should-not (builder-go-project-root sub-dir))
          ;; Add go.mod
          (with-temp-file (expand-file-name "go.mod" temp-dir)
            (insert "module example.com/test\n"))
          (should (equal (file-name-as-directory (file-truename temp-dir))
                         (file-name-as-directory (file-truename (builder-go-project-root sub-dir)))))
          ;; Add go.work higher up
          (let ((work-dir (make-temp-file "builder-go-work-" t)))
            (unwind-protect
                (let ((nested-mod (expand-file-name "nested" work-dir)))
                  (make-directory nested-mod t)
                  (with-temp-file (expand-file-name "go.work" work-dir)
                    (insert "go 1.22\nuse ./nested\n"))
                  (with-temp-file (expand-file-name "go.mod" nested-mod)
                    (insert "module example.com/nested\n"))
                  ;; go.work is chosen over go.mod if found
                  (should (equal (file-name-as-directory (file-truename work-dir))
                                 (file-name-as-directory (file-truename (builder-go-project-root nested-mod))))))
              (delete-directory work-dir t))))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/go-ensure-git-exclude ()
  "builder-go-coverage--ensure-git-exclude adds coverage/ to .git/info/exclude."
  (let ((temp-dir (make-temp-file "builder-git-test-" t)))
    (unwind-protect
        (let* ((git-dir (expand-file-name ".git" temp-dir))
               (info-dir (expand-file-name "info" git-dir))
               (exclude-file (expand-file-name "exclude" info-dir)))
          (make-directory git-dir t)
          ;; First run creates exclude file with coverage/
          (builder-go-coverage--ensure-git-exclude temp-dir)
          (should (file-exists-p exclude-file))
          (let ((content (with-temp-buffer
                           (insert-file-contents exclude-file)
                           (buffer-string))))
            (should (string-match-p "coverage/" content)))
          ;; Second run does not duplicate coverage/
          (builder-go-coverage--ensure-git-exclude temp-dir)
          (let ((content2 (with-temp-buffer
                            (insert-file-contents exclude-file)
                            (buffer-string))))
            (should (= 1 (seq-count (lambda (line) (string-match-p "coverage/" line))
                                    (split-string content2 "\n" t))))))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/go-coverage-error-outside-project ()
  "builder-go-coverage-and-convert signals user-error when outside Go project."
  (let ((temp-dir (make-temp-file "builder-no-go-" t)))
    (unwind-protect
        (let ((default-directory temp-dir))
          (should-error (builder-go-coverage-and-convert) :type 'user-error))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/go-coverage-error-missing-binaries ()
  "builder-go-coverage-and-convert signals user-error when go or gcov2lcov is missing."
  (let ((temp-dir (make-temp-file "builder-go-bin-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "go.mod" temp-dir)
            (insert "module example.com/test\n"))
          (let ((default-directory temp-dir))
            ;; Test missing 'go' executable
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (name)
                         (if (string-equal name "go") nil "/usr/bin/mock"))))
              (should-error (builder-go-coverage-and-convert) :type 'user-error))
            ;; Test missing 'gcov2lcov' executable
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (name)
                         (if (string-equal name "gcov2lcov") nil "/usr/bin/mock"))))
              (should-error (builder-go-coverage-and-convert) :type 'user-error))))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/go-coverage-starts-compilation ()
  "builder-go-coverage-and-convert invokes compilation-start with expected command and directory."
  (let ((temp-dir (make-temp-file "builder-go-comp-" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "go.mod" temp-dir)
            (insert "module example.com/test\n"))
          (let ((default-directory temp-dir)
                comp-cmd
                comp-dir)
            (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/mock"))
                      ((symbol-function 'compilation-start)
                       (lambda (cmd &optional _mode _name-fn)
                         (setq comp-cmd cmd)
                         (setq comp-dir default-directory)
                         (get-buffer-create "*mock-go-coverage*"))))
              (let ((buf (builder-go-coverage-and-convert "./...")))
                (should (bufferp buf))
                (should (string-match-p "go test -coverprofile=" comp-cmd))
                (should (string-match-p "gcov2lcov -infile" comp-cmd))
                (should (string-match-p "lcov\\.info" comp-cmd))
                (should (file-directory-p (expand-file-name "coverage" temp-dir)))))))
      (delete-directory temp-dir t))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-mode

(ert-deftest builder-test/mode-lifecycle ()
  "Enabling and disabling `builder-mode' toggles error regexps and hooks."
  (let ((was-on (bound-and-true-p builder-mode)))
    (unwind-protect
        (progn
          (when was-on (builder-mode -1))
          (should-not builder-mode)
          (should-not (memq #'builder-colorize-compilation-buffer compilation-filter-hook))

          (builder-mode 1)
          (should builder-mode)
          (should (memq #'builder-colorize-compilation-buffer compilation-filter-hook))
          (should (assq 'go-test compilation-error-regexp-alist-alist))
          (should (memq 'go-test compilation-error-regexp-alist))
          (should (assq 'rust-pretty-logfile compilation-error-regexp-alist-alist))

          ;; Revert
          (builder-mode -1)
          (should-not builder-mode)
          (should-not (memq #'builder-colorize-compilation-buffer compilation-filter-hook)))
      (if was-on
          (builder-mode 1)
        (when (bound-and-true-p builder-mode)
          (builder-mode -1))))))

(ert-deftest builder-test/mode-managed-settings ()
  "Enabling and disabling `builder-mode' applies and reverts managed settings."
  (let ((was-on (bound-and-true-p builder-mode)))
    (unwind-protect
        (progn
          (when was-on (builder-mode -1))
          (let ((compilation-scroll-output nil)
                (compilation-max-output-line-length 500)
                (warning-suppress-log-types nil)
                (warning-suppress-types nil))
            (builder-mode 1)
            (should (eq compilation-scroll-output t))
            (should (null compilation-max-output-line-length))
            (should (member '(frameset) warning-suppress-log-types))
            (should (member '(files missing-lexbind-cookie) warning-suppress-types))
            (builder-mode -1)
            (should (null compilation-scroll-output))
            (should (eq compilation-max-output-line-length 500))
            (should-not (member '(frameset) warning-suppress-log-types))
            (should-not (member '(files missing-lexbind-cookie) warning-suppress-types))))
      (if was-on
          (builder-mode 1)
        (when (bound-and-true-p builder-mode)
          (builder-mode -1))))))

(ert-deftest builder-test/global-mode-alias ()
  "Verify `builder-global-mode' is an alias for `builder-mode'."
  (should (eq (symbol-function 'builder-global-mode) #'builder-mode)))

(ert-deftest builder-test/elisp-mode-lifecycle ()
  "Enabling `builder-elisp-mode' sets local warnings and checkdoc flags."
  (with-temp-buffer
    (emacs-lisp-mode)
    (builder-elisp-mode 1)
    (should (bound-and-true-p builder-elisp-mode))
    (should-not (cadr (assq 'builder-elisp-mode minor-mode-alist)))
    (should (equal byte-compile-warnings builder-elisp-byte-compile-warnings))
    (should (eq checkdoc-force-docstrings-flag nil))
    (should (eq checkdoc-spellcheck-documentation-flag t))
    (builder-elisp-mode -1)
    (should-not (bound-and-true-p builder-elisp-mode))
    (should-not (local-variable-p 'byte-compile-warnings))
    (should-not (local-variable-p 'checkdoc-force-docstrings-flag))
    (should-not (local-variable-p 'checkdoc-spellcheck-documentation-flag))))

(ert-deftest builder-test/mode-elisp-integration ()
  "Enabling `builder-mode' registers `builder-elisp-mode' on `emacs-lisp-mode-hook'."
  (require 'bytecomp)
  (require 'checkdoc)
  (let ((was-on (bound-and-true-p builder-mode))
        (builder-mode-enable-language-modes t)
        (orig-hook emacs-lisp-mode-hook)
        (orig-warnings (default-value 'byte-compile-warnings)))
    (unwind-protect
        (progn
          (when was-on (builder-mode -1))
          (builder-mode 1)
          (should (memq #'builder-elisp-mode emacs-lisp-mode-hook))
          (should (advice-member-p #'builder--ert-no-focus-advice 'ert-run-tests-interactively))
          ;; builder-mode does not pollute the global default of byte-compile-warnings
          (should (equal (default-value 'byte-compile-warnings) orig-warnings))
          ;; In an emacs-lisp-mode buffer, builder-elisp-mode is activated and sets local warnings
          (with-temp-buffer
            (emacs-lisp-mode)
            (should (bound-and-true-p builder-elisp-mode))
            (should (equal byte-compile-warnings builder-elisp-byte-compile-warnings)))
          (builder-mode -1)
          (should-not (memq #'builder-elisp-mode emacs-lisp-mode-hook))
          (unless (seq-some (lambda (buf)
                              (buffer-local-value 'builder-elisp-mode buf))
                            (buffer-list))
            (should-not (advice-member-p #'builder--ert-no-focus-advice 'ert-run-tests-interactively))))
      (setq emacs-lisp-mode-hook orig-hook)
      (if was-on
          (builder-mode 1)
        (when (bound-and-true-p builder-mode)
          (builder-mode -1))))))

(ert-deftest builder-test/candidate-functions-pre-populated ()
  "Verify default `builder-candidate-functions' has the 24 candidate generators."
  (should (= (length builder-candidate-functions) 24))
  (should (memq 'builder-candidates-for-current-buffer-text-file builder-candidate-functions))
  (should (memq 'builder-candidates-for-elpaish-build-tasks builder-candidate-functions)))

(ert-deftest builder-test/compile-add-error-syntax ()
  "`builder-compile-add-error-syntax' registers pattern in alist and alist-alist."
  (builder-compile-add-error-syntax 'custom-test-syntax "^custom:\([0-9]+\)" 1 2)
  (should (assq 'custom-test-syntax compilation-error-regexp-alist-alist))
  (should (memq 'custom-test-syntax compilation-error-regexp-alist)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-mcp

(ert-deftest builder-test/mcp-discover-tasks ()
  "MCP tool `discover_tasks' returns structured candidate plists."
  (let ((tasks (builder-mcp-call-tool 'discover_tasks `(:directory ,default-directory))))
    (should (listp tasks))))

(ert-deftest builder-test/mcp-read-buffer-missing ()
  "MCP tool `read_buffer' reports missing buffer cleanly."
  (let ((res (builder-mcp-call-tool 'read_buffer '(:buffer_name "*non-existent-compilation*"))))
    (should-not (plist-get res :exists))
    (should (string-equal (plist-get res :error) "Buffer not found"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-rust

(ert-deftest builder-test/rust-workspace-discovery ()
  "Test Rust workspace detection and package discovery."
  (let* ((tmp-dir (make-temp-file "builder-rust-ws-" t))
         (cargo-ws (f-join tmp-dir "Cargo.toml"))
         (crate-dir (f-join tmp-dir "crates" "my-crate"))
         (cargo-crate (f-join crate-dir "Cargo.toml"))
         (src-dir (f-join crate-dir "src"))
         (main-rs (f-join src-dir "main.rs")))
    (unwind-protect
        (progn
          (f-write-text "[workspace]\nmembers = [\"crates/*\"]\n" 'utf-8 cargo-ws)
          (make-directory src-dir t)
          (f-write-text "[package]\nname = \"my-crate\"\nversion = \"0.1.0\"\n" 'utf-8 cargo-crate)
          (f-write-text "fn main() {}\n" 'utf-8 main-rs)
          (should (builder-rust-workspace-p tmp-dir))
          (should (member "my-crate" (builder-rust-packages tmp-dir)))
          (should (member "my-crate" (builder-rust-binaries tmp-dir))))
      (f-delete tmp-dir t))))

(ert-deftest builder-test/candidate-id-and-action ()
  "Test candidate structure with id and action symbols."
  (let ((cand (make-builder-candidate
               :id 'my-custom-test
               :action 'test
               :command "cargo test"
               :name "my-test")))
    (should (eq (builder-candidate-id cand) 'my-custom-test))
    (should (eq (builder-candidate-action cand) 'test))))

(ert-deftest builder-test/find-candidate-by-symbol-and-action ()
  "Test builder--find-candidate resolution by id and action."
  (let ((table (make-hash-table :test #'equal))
        (c1 (make-builder-candidate :id 'rust-test-ws :action 'test :command "cargo test --workspace" :name "test-ws" :priority 1))
        (c2 (make-builder-candidate :id 'rust-build-ws :action 'build :command "cargo build --workspace" :name "build-ws" :priority 2)))
    (builder--add-candidate table c1)
    (builder--add-candidate table c2)
    ;; Find by exact ID
    (should (eq (builder--find-candidate 'rust-test-ws table) c1))
    (should (eq (builder--find-candidate 'rust-build-ws table) c2))
    ;; Find by semantic action
    (should (eq (builder--find-candidate 'test table) c1))
    (should (eq (builder--find-candidate 'build table) c2))))

(ert-deftest builder-test/mcp-discover-tasks-has-id-and-action ()
  "MCP tool `discover_tasks' returns :id and :action metadata."
  (let ((tasks (builder-mcp-call-tool 'discover_tasks `(:directory ,default-directory))))
    (should (listp tasks))
    (when-let* ((first-task (car tasks)))
      (should (plist-member first-task :id))
      (should (plist-member first-task :action)))))

(ert-deftest builder-test/mcp-elisp-developer-tools ()
  "Test MCP tools builder_check_parens and builder_load_file."
  (let ((tmp-balanced (make-temp-file "builder-test-parens-bal-" nil ".el"))
        (tmp-unbalanced (make-temp-file "builder-test-parens-unbal-" nil ".el"))
        (tmp-load (make-temp-file "builder-test-load-" nil ".el")))
    (unwind-protect
        (progn
          ;; 1. Balanced file
          (with-temp-file tmp-balanced
            (insert ";;; balanced -*- lexical-binding: t; -*-\n(defun test-fn () (+ 1 2))\n"))
          (let ((res (builder-mcp-call-tool 'builder_check_parens (list :file tmp-balanced))))
            (should (equal (plist-get res :status) "ok"))
            (should (plist-get res :balanced)))

          ;; 2. Unbalanced file
          (with-temp-file tmp-unbalanced
            (insert ";;; unbalanced -*- lexical-binding: t; -*-\n(defun test-fn () (+ 1 2)\n"))
          (let ((res (builder-mcp-call-tool 'builder_check_parens (list :file tmp-unbalanced))))
            (should (equal (plist-get res :status) "error"))
            (should (eq (plist-get res :balanced) :json-false))
            (should (plist-member res :line)))

          ;; 3. Load file
          (with-temp-file tmp-load
            (insert ";;; loadable -*- lexical-binding: t; -*-\n(defvar test-loadable-var 12345)\n"))
          (let ((res (builder-mcp-call-tool 'builder_load_file (list :file tmp-load))))
            (should (equal (plist-get res :status) "ok"))
            (should (plist-get res :loaded))
            (should (boundp 'test-loadable-var))
            (should (= (symbol-value 'test-loadable-var) 12345))))
      (ignore-errors (delete-file tmp-balanced))
      (ignore-errors (delete-file tmp-unbalanced))
      (ignore-errors (delete-file tmp-load)))))

(ert-deftest builder-test/vale-insert-statistics-key-argument ()
  "Verify `builder--vale-insert-statistics' accepts `:filename' via `cl-defun'."
  (with-temp-buffer
    (let ((buf (current-buffer)))
      (cl-letf (((symbol-function 'shell-command-to-string)
                 (lambda (cmd)
                   (should (string-match-p "test-doc\\.org" cmd))
                   "{\"words\": 42, \"paragraphs\": 3}")))
        (builder--vale-insert-statistics buf "finished" :filename "/tmp/test-doc.org")
        (should (string-match-p "statistics for /tmp/test-doc\\.org" (buffer-string)))
        (should (string-match-p "words:42" (buffer-string)))))))

(ert-deftest builder-test/compile-project-end-to-end ()
  "Test `builder-compile-project' end-to-end with mocked completion and compilation-start."
  (let* ((cand (make-builder-candidate :command "echo hello" :name "echo" :directory "/tmp/"))
         (comp-buf (generate-new-buffer " *test-comp-buf*"))
         started-cmd
         started-dir)
    (unwind-protect
        (cl-letf (((symbol-function 'builder--project-root) (lambda () "/tmp/"))
                  ((symbol-function 'builder--read-command)
                   (lambda (&rest _) (cons cand (make-hash-table :test #'equal))))
                  ((symbol-function 'read-from-minibuffer)
                   (lambda (_prompt initial &rest _) initial))
                  ((symbol-function 'builder--buffer-for-command) (lambda (_) nil))
                  ((symbol-function 'builder--project-compilation-buffers)
                   (lambda (&rest _) (make-hash-table :test #'equal)))
                  ((symbol-function 'annotated-completing-read)
                   (lambda (_tbl &rest _) (buffer-name comp-buf)))
                  ((symbol-function 'save-some-buffers) (lambda (&rest _) nil))
                  ((symbol-function 'compilation-start)
                   (lambda (cmd _mode _name-fn)
                     (setq started-cmd cmd
                           started-dir default-directory)
                     comp-buf))
                  ((symbol-function 'switch-to-buffer-other-window) #'ignore))
          (builder-compile-project)
          (should (equal started-cmd "echo hello"))
          (should (equal started-dir "/tmp/")))
      (when (buffer-live-p comp-buf)
        (kill-buffer comp-buf)))))

(ert-deftest builder-test/python-and-cask-candidate-generators ()
  "Test language-specific candidate generators beyond elisp-test-files."
  (let ((temp-dir (make-temp-file "builder-lang-gen-" t))
        (tbl (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "pyproject.toml" temp-dir) (insert "[project]\nname = \"demo\"\n"))
          (with-temp-file (expand-file-name "Cask" temp-dir) (insert "(source gnu)\n"))
          (builder-candidates-for-py-projects temp-dir "demo" (list temp-dir) tbl)
          (builder-candidates-for-emacs-lisp-cask temp-dir "demo" (list temp-dir) tbl)
          (should (map-elt tbl "ruff check"))
          (should (map-elt tbl "ruff format"))
          (should (map-elt tbl "cask-test <demo>"))
          (should (map-elt tbl "cask-build <demo>")))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/elisp-package-compile-and-clean ()
  "Test `builder-elisp-package-compile' and `builder-elisp-package-clean'."
  (let* ((temp-dir (file-name-as-directory (make-temp-file "builder-pkg-ops-" t)))
         (pkg-name (file-name-nondirectory (directory-file-name temp-dir)))
         (main-file (expand-file-name (concat pkg-name ".el") temp-dir))
         (elc-file (concat (file-name-sans-extension main-file) ".elc"))
         (build-dir (expand-file-name "build" temp-dir))
         (noninteractive nil))
    (unwind-protect
        (cl-letf (((symbol-function 'builder--project-root) (lambda () temp-dir)))
          (with-temp-file main-file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun builder-test-pkg-op-fn (x) (1+ x))\n"
                    (format "(provide '%s)\n" pkg-name)))
          (make-directory build-dir t)
          (should (builder-elisp-package-compile))
          (should (file-exists-p elc-file))
          (builder-elisp-package-clean)
          (should-not (file-exists-p elc-file))
          (should-not (file-directory-p build-dir)))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/elisp-package-lint-and-build ()
  "Test `builder-elisp-package-lint' and `builder-elisp-package-build' with mocked external tools."
  (require 'checkdoc)
  (require 'package-lint nil t)
  (require 'package-build nil t)
  (require 'package-recipe nil t)
  (let* ((temp-dir (file-name-as-directory (make-temp-file "builder-pkg-lb-" t)))
         (pkg-name (file-name-nondirectory (directory-file-name temp-dir)))
         (main-file (expand-file-name (concat pkg-name ".el") temp-dir))
         (noninteractive nil)
         (had-pkg-lint (featurep 'package-lint))
         (had-pkg-build (featurep 'package-build))
         (had-pkg-recipe (featurep 'package-recipe))
         built-archive)
    (unwind-protect
        (cl-letf (((symbol-function 'builder--project-root) (lambda () temp-dir))
                  ((symbol-function 'checkdoc-current-buffer) #'ignore)
                  ((symbol-function 'package-lint-buffer) (lambda () nil))
                  ((symbol-function 'call-process) (lambda (&rest _) 0))
                  ((symbol-function 'package-build-archive)
                   (lambda (name) (setq built-archive name))))
          (provide 'package-lint)
          (provide 'package-build)
          (provide 'package-recipe)
          (with-temp-file main-file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun builder-test-pkg-lb-fn (x) (1+ x))\n"
                    (format "(provide '%s)\n" pkg-name)))
          (make-directory (expand-file-name ".git" temp-dir) t)
          (should (builder-elisp-package-lint))
          (when-let* ((buf (find-buffer-visiting main-file)))
            (kill-buffer buf))
          (builder-elisp-package-build)
          (should (equal built-archive pkg-name))
          (should (file-exists-p (expand-file-name (concat "build/recipes/" pkg-name) temp-dir))))
      (unless had-pkg-lint (setq features (delq 'package-lint features)))
      (unless had-pkg-build (setq features (delq 'package-build features)))
      (unless had-pkg-recipe (setq features (delq 'package-recipe features)))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/package-deps-closure-and-unused ()
  "Test `builder-package-deps-map', `builder-package-deps-closure', and `builder-package-unused'."
  (let* ((temp-elpa (make-temp-file "builder-elpa-" t))
         (package-user-dir temp-elpa)
         (package-alist
          (list (list 'pkg-a (package-desc-create :name 'pkg-a :version '(1 0) :reqs '((pkg-b (1 0)) (emacs (29 1)))))
                (list 'pkg-b (package-desc-create :name 'pkg-b :version '(1 0) :reqs nil)))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "pkg-a-1.0" temp-elpa) t)
          (make-directory (expand-file-name "pkg-b-1.0" temp-elpa) t)
          (make-directory (expand-file-name "pkg-orphan-0.5" temp-elpa) t)
          (make-directory (expand-file-name "archives" temp-elpa) t)
          (let ((deps-map (builder-package-deps-map '(pkg-a pkg-b))))
            (should (equal (map-elt deps-map 'pkg-a) '(pkg-b)))
            (should (null (map-elt deps-map 'pkg-b))))
          (let ((closure (builder-package-deps-closure '(pkg-a local-pkg))))
            (should (memq 'pkg-a closure))
            (should (memq 'pkg-b closure))
            (should (memq 'local-pkg closure)))
          (cl-letf (((symbol-function 'builder-package--declared-use-packages) (lambda (&optional _) nil)))
            (should (equal (builder-package-unused '(pkg-a)) '(pkg-orphan)))))
      (delete-directory temp-elpa t))))

(ert-deftest builder-test/native-compile-queue-and-byte-recompile ()
  "Test `builder--native-compile-process-queue' and `builder-emacs-conf-byte-recompile-directory'."
  (let* ((builder--native-compile-queue (list "/tmp/a.el" "/tmp/b.el"))
         (builder--native-compile-chunk-size 1)
         (builder--native-compile-idle-timer nil)
         compiled-chunks)
    (cl-letf (((symbol-function 'builder--native-compile-stale-p) (lambda (_) t))
              ((symbol-function 'native-compile-async)
               (lambda (files) (push files compiled-chunks))))
      (builder--native-compile-process-queue)
      (should (= (length builder--native-compile-queue) 1))
      (should (= (length compiled-chunks) 1))
      (builder--native-compile-process-queue)
      (should (null builder--native-compile-queue))))
  (let* ((temp-emacs (file-name-as-directory (make-temp-file "builder-recompile-" t)))
         (user-emacs-directory temp-emacs)
         (sub-dir (expand-file-name "lisp" temp-emacs))
         (el-file (expand-file-name "sample.el" sub-dir))
         recompiled
         native-compiled)
    (unwind-protect
        (progn
          (make-directory sub-dir t)
          (with-temp-file el-file (insert ";; sample\n"))
          (cl-letf (((symbol-function 'byte-recompile-file)
                     (lambda (f _force &optional _arg) (push f recompiled) t))
                    ((symbol-function 'native-compile-async)
                     (lambda (files) (setq native-compiled files))))
            (let ((res (builder-emacs-conf-byte-recompile-directory)))
              (should (member el-file res))
              (should (member el-file recompiled)))))
      (delete-directory temp-emacs t))))

(ert-deftest builder-test/recompile-all-and-candidate-files ()
  "Test `builder--emacs-conf-candidate-files' and `builder-emacs-conf-recompile-all'."
  (let* ((temp-emacs (file-name-as-directory (make-temp-file "builder-recompile-all-" t)))
         (user-emacs-directory temp-emacs)
         (system-configuration-features "NATIVE_COMP")
         (root-file (expand-file-name "early-init.el" temp-emacs))
         (lisp-dir (expand-file-name "lisp" temp-emacs))
         (lisp-file (expand-file-name "core.el" lisp-dir))
         (user-dir (expand-file-name "user" temp-emacs))
         (user-file (expand-file-name "custom.el" user-dir))
         (elpa-dir (expand-file-name "elpa" temp-emacs))
         (pkg-dir (expand-file-name "pkg-1.0" elpa-dir))
         (pkg-file (expand-file-name "pkg.el" pkg-dir))
         (hidden-file (expand-file-name ".#lock.el" lisp-dir))
         recompiled
         native-queued
         wait-called)
    (unwind-protect
        (progn
          (make-directory lisp-dir t)
          (make-directory user-dir t)
          (make-directory pkg-dir t)
          (with-temp-file root-file (insert ";; root\n"))
          (with-temp-file lisp-file (insert ";; lisp\n"))
          (with-temp-file user-file (insert ";; user\n"))
          (with-temp-file pkg-file (insert ";; pkg\n"))
          (with-temp-file hidden-file (insert ";; lock\n"))
          (let ((candidates (builder--emacs-conf-candidate-files)))
            (should (member root-file candidates))
            (should (member lisp-file candidates))
            (should (member user-file candidates))
            (should (member pkg-file candidates))
            (should-not (member hidden-file candidates)))
          (cl-letf (((symbol-function 'byte-recompile-file)
                     (lambda (f _force &optional _arg) (push f recompiled) t))
                    ((symbol-function 'builder--native-compile-stale-p)
                     (lambda (f) (string-match-p "pkg\\.el" f)))
                    ((symbol-function 'native-compile-async)
                     (lambda (files) (setq native-queued files)))
                    ((symbol-function 'builder-native-compile-wait)
                     (lambda (&optional _timeout) (setq wait-called t)))
                    ((symbol-function 'native-compile-prune-cache) #'ignore))
            (let ((res (builder-emacs-conf-recompile-all nil t)))
              (should (member root-file recompiled))
              (should (member lisp-file recompiled))
              (should (member user-file recompiled))
              (should-not (member pkg-file recompiled))
              (should (member root-file native-queued))
              (should (member pkg-file native-queued))
              (should wait-called)
              (should (equal res native-queued)))))
      (delete-directory temp-emacs t))))

(ert-deftest builder-test/elisp-check-alias-order ()
  "Test `builder-elisp-check-alias-order' catches aliases declared after defcustoms."
  (with-temp-buffer
    (insert "(defcustom test-var nil \"doc\" :type 'boolean)\n"
            "(defvaralias 'test-alias 'test-var)\n")
    (let ((errs (builder-elisp-check-alias-order (current-buffer))))
      (should (= (length errs) 1))
      (should (string-match-p "test-alias" (car errs)))))
  (with-temp-buffer
    (insert "(defvaralias 'test-alias 'test-var)\n"
            "(defcustom test-var nil \"doc\" :type 'boolean)\n")
    (should (null (builder-elisp-check-alias-order (current-buffer))))))

(ert-deftest builder-test/elisp-check-docstrings ()
  "Test `builder-elisp-check-docstrings' catches lines exceeding 80 characters."
  (with-temp-buffer
    (insert "(defcustom test-wide nil\n"
            "  \"This is an excessively long first line in a docstring that goes beyond eighty columns.\"\n"
            "  :type 'boolean)\n")
    (let ((errs (builder-elisp-check-docstrings (current-buffer))))
      (should (= (length errs) 1))
      (should (string-match-p "exceeds 80 characters" (car errs)))))
  (with-temp-buffer
    (insert "(defcustom test-wide-line2 nil\n"
            "  \"First line short.\n"
            "This second line in the defcustom is way too long and extends past eighty columns limit.\"\n"
            "  :type 'boolean)\n")
    (let ((errs (builder-elisp-check-docstrings (current-buffer))))
      (should (= (length errs) 1))
      (should (string-match-p "line 2 exceeds 80 characters" (car errs)))))
  (with-temp-buffer
    (insert "(defun test-ok ()\n"
            "  \"Short docstring.\"\n"
            "  nil)\n")
    (should (null (builder-elisp-check-docstrings (current-buffer))))))

(ert-deftest builder-test/elisp-check-ci-workflows ()
  "Test `builder-elisp-check-ci-workflows' flags missing elpaish configuration."
  (let* ((temp-dir (file-name-as-directory (make-temp-file "builder-ci-test-" t)))
         (wf-dir (expand-file-name ".github/workflows" temp-dir))
         (wf-file (expand-file-name "ci.yml" wf-dir)))
    (unwind-protect
        (progn
          (make-directory wf-dir t)
          (with-temp-file wf-file
            (insert "name: CI\njobs:\n  test:\n    steps:\n      - uses: actions/checkout@v5\n"))
          (cl-letf (((symbol-function 'builder-elisp-package--read-deps)
                     (lambda (_) '(hitl seq))))
            (let ((errs (builder-elisp-check-ci-workflows temp-dir)))
              (should (= (length errs) 1))
              (should (string-match-p "ELPAish" (car errs)))))
          (with-temp-file wf-file
            (insert "jobs:\n  test:\n    with:\n      elpaish: \"true\"\n"))
          (cl-letf (((symbol-function 'builder-elisp-package--read-deps)
                     (lambda (_) '(hitl seq))))
            (should (null (builder-elisp-check-ci-workflows temp-dir))))
          (with-temp-file wf-file
            (insert "name: CI\njobs:\n  test:\n    env:\n      ELISP_CI_ELPAISH: \"true\"\n"))
          (cl-letf (((symbol-function 'builder-elisp-package--read-deps)
                     (lambda (_) '(hitl seq))))
            (should (null (builder-elisp-check-ci-workflows temp-dir)))))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/elisp-package-preflight ()
  "Test `builder-elisp-package-preflight' succeeds on clean packages and fails on violations."
  (let* ((temp-dir (file-name-as-directory (make-temp-file "builder-preflight-" t)))
         (pkg-name (file-name-nondirectory (directory-file-name temp-dir)))
         (main-file (expand-file-name (concat pkg-name ".el") temp-dir)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" temp-dir) t)
          (with-temp-file main-file
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun test-fn ()\n  \"Docstring.\"\n  t)\n"
                    (format "(provide '%s)\n" pkg-name)))
          (cl-letf (((symbol-function 'builder--project-root) (lambda () temp-dir))
                    ((symbol-function 'byte-compile-file) (lambda (_) t)))
            (should (builder-elisp-package-preflight temp-dir))))
      (when-let* ((buf (find-buffer-visiting main-file)))
        (kill-buffer buf))
      (delete-directory temp-dir t))))

(ert-deftest builder-test/get-candidates-requires-builder-tasks ()
  "`builder--get-candidates' loads `builder-tasks' before running generators."
  (with-temp-buffer
    (let* ((events nil)
           (builder--cache-bypass nil)
           (builder-candidate-functions
            (list (lambda (&rest _) (push 'generator events))))
           (orig-require (symbol-function 'require)))
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest args)
                   (push (list 'require feature) events)
                   (apply orig-require feature args)))
                ((symbol-function 'builder--project-root)
                 (lambda () default-directory))
                ((symbol-function 'builder--project-buffers)
                 (lambda () nil))
                ((symbol-function 'annotated-completing-read--directory-parents)
                 (lambda (dir _root) (list dir))))
        (builder--get-candidates default-directory)
        (should (equal (nreverse events)
                       '((require builder-tasks) generator)))
        (setq events nil)
        (builder--get-candidates default-directory)
        (should (null events))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Project helpers (7a6b7)

(ert-deftest builder-test/project-helpers-with-project-el ()
  "Project helpers use `project-current' when `projectile' is absent."
  (let* ((tmp-root (file-name-as-directory
                    (make-temp-file "builder-proj-el-" t)))
         (sub-dir (expand-file-name "sub" tmp-root))
         (proj-buf (generate-new-buffer " *builder-test-proj-el*"))
         (other-buf (generate-new-buffer " *builder-test-other-el*"))
         (orig-featurep (symbol-function 'featurep))
         (fake-proj (cons 'transient tmp-root)))
    (unwind-protect
        (progn
          (make-directory sub-dir t)
          (with-current-buffer proj-buf
            (emacs-lisp-mode)
            (setq default-directory sub-dir))
          (with-current-buffer other-buf
            (text-mode)
            (setq default-directory temporary-file-directory))
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature &optional subfeature)
                       (unless (eq feature 'projectile)
                         (funcall orig-featurep feature subfeature))))
                    ((symbol-function 'project-current)
                     (lambda (&optional _maybe-prompt _dir) fake-proj))
                    ((symbol-function 'project-root)
                     (lambda (_proj) tmp-root))
                    ((symbol-function 'project-buffers)
                     (lambda (_proj) (list proj-buf other-buf))))
            (let ((default-directory sub-dir))
              (should (equal (builder--project-root) tmp-root))
              (should (equal (builder--project-name)
                             (file-name-nondirectory
                              (directory-file-name tmp-root))))
              (should (equal (builder--project-buffers)
                             (list proj-buf other-buf)))
              (should (memq proj-buf (builder--mode-buffers 'prog-mode)))
              (should-not (memq other-buf (builder--mode-buffers 'prog-mode)))
              (with-current-buffer proj-buf
                (should (memq proj-buf (builder--mode-buffers)))
                (should (equal (builder--mode-buffers-for-project 'prog-mode)
                               (list proj-buf)))
                (should (equal (builder--mode-buffers-for-project)
                               (list proj-buf)))))))
      (when (buffer-live-p proj-buf) (kill-buffer proj-buf))
      (when (buffer-live-p other-buf) (kill-buffer other-buf))
      (delete-directory tmp-root t))))

(ert-deftest builder-test/project-helpers-fallback-to-default-directory ()
  "Project helpers fall back to `default-directory' without project backends."
  (let* ((tmp-dir (file-name-as-directory
                   (make-temp-file "builder-proj-fallback-" t)))
         (in-buf (generate-new-buffer " *builder-test-in-dir*"))
         (out-buf (generate-new-buffer " *builder-test-out-dir*"))
         (orig-featurep (symbol-function 'featurep)))
    (unwind-protect
        (progn
          (with-current-buffer in-buf
            (prog-mode)
            (setq default-directory tmp-dir))
          (with-current-buffer out-buf
            (prog-mode)
            (setq default-directory temporary-file-directory))
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature &optional subfeature)
                       (unless (eq feature 'projectile)
                         (funcall orig-featurep feature subfeature))))
                    ((symbol-function 'project-current)
                     (lambda (&optional _maybe-prompt _dir) nil)))
            (let ((default-directory tmp-dir))
              (should (equal (builder--project-root)
                             (expand-file-name tmp-dir)))
              (should (equal (builder--project-name)
                             (file-name-nondirectory
                              (directory-file-name
                               (expand-file-name tmp-dir)))))
              (let ((bufs (builder--project-buffers)))
                (should (memq in-buf bufs))
                (should-not (memq out-buf bufs)))
              (let ((mode-bufs (builder--mode-buffers-for-project 'prog-mode)))
                (should (memq in-buf mode-bufs))
                (should-not (memq out-buf mode-bufs))))))
      (when (buffer-live-p in-buf) (kill-buffer in-buf))
      (when (buffer-live-p out-buf) (kill-buffer out-buf))
      (delete-directory tmp-dir t))))

(ert-deftest builder-test/project-helpers-with-projectile ()
  "Project helpers prefer `projectile' when the feature is loaded."
  (let* ((tmp-root (file-name-as-directory
                    (make-temp-file "builder-proj-tile-" t)))
         (lisp-buf (generate-new-buffer " *builder-test-tile-lisp*"))
         (text-buf (generate-new-buffer " *builder-test-tile-text*"))
         (orig-featurep (symbol-function 'featurep)))
    (unwind-protect
        (progn
          (with-current-buffer lisp-buf
            (emacs-lisp-mode))
          (with-current-buffer text-buf
            (text-mode))
          (cl-letf (((symbol-function 'featurep)
                     (lambda (feature &optional subfeature)
                       (or (eq feature 'projectile)
                           (funcall orig-featurep feature subfeature))))
                    ((symbol-function 'projectile-project-root)
                     (lambda () (concat "  " tmp-root "  ")))
                    ((symbol-function 'projectile-project-name)
                     (lambda () " --my-proj-- "))
                    ((symbol-function 'projectile-project-buffers)
                     (lambda () (list lisp-buf text-buf)))
                    ((symbol-function 'project-current)
                     (lambda (&optional _maybe-prompt _dir)
                       (error "project-current should not run when projectile handles it"))))
            (should (equal (builder--project-root) tmp-root))
            (should (equal (builder--project-name) "my-proj"))
            (should (equal (builder--project-buffers)
                           (list lisp-buf text-buf)))
            (should (equal (builder--mode-buffers-for-project 'emacs-lisp-mode)
                           (list lisp-buf)))))
      (when (buffer-live-p lisp-buf) (kill-buffer lisp-buf))
      (when (buffer-live-p text-buf) (kill-buffer text-buf))
      (delete-directory tmp-root t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Compile post-hook regex & thresholds (7a14a1)

(ert-deftest builder-test/compile-post-hook-regex-stripping ()
  "`builder--compile-post-hook' strips headers and handles no-match buffers."
  (let ((now '(0 1000 0 0))
        (started '(0 999 0 0)))
    (cl-letf (((symbol-function 'current-time) (lambda () now))
              ((symbol-function 'current-idle-time) (lambda () nil))
              ((symbol-function 'alert) #'ignore))
      ;; Buffer with a Compilation header and blank line.
      (with-temp-buffer
        (compilation-mode)
        (setq-local compilation-arguments '("make test"))
        (let ((inhibit-read-only t))
          (insert "Compilation started at Sat Dec 19 21:00:00\n\n"
                  "Running tests...\n"))
        (builder--compile-post-hook (current-buffer) "finished\n" started)
        (let ((content (buffer-string)))
          (should-not (string-match-p "^Compilation started" content))
          (should (string-match-p "Running tests\\.\\.\\." content))
          (should (string-match-p "--- finished completed in 1\\.000000s at" content))
          (should buffer-read-only)))
      ;; Buffer without any Compilation header or double newlines.
      (with-temp-buffer
        (compilation-mode)
        (setq-local compilation-arguments '("make lint"))
        (let ((inhibit-read-only t))
          (insert "Single line output\n"))
        (builder--compile-post-hook (current-buffer) "finished" started)
        (let ((content (buffer-string)))
          (should (string-match-p "Single line output" content))
          (should (string-match-p "--- finished completed in 1\\.000000s at" content)))))))

(ert-deftest builder-test/compile-post-hook-thresholds ()
  "`builder--compile-post-hook' emits direct alerts without spawning sardis."
  (let ((now '(0 1000 0 0))
        alert-calls
        proc-calls)
    (cl-letf (((symbol-function 'current-time) (lambda () now))
              ((symbol-function 'alert)
               (lambda (msg &rest args)
                 (push (list msg args) alert-calls)))
              ((symbol-function 'start-process)
               (lambda (&rest args)
                 (push args proc-calls)
                 nil))
              ((symbol-function 'async-start-process)
               (lambda (&rest args)
                 (push args proc-calls)
                 nil)))
      (with-temp-buffer
        (compilation-mode)
        (setq-local compilation-arguments '("cargo test"))
        ;; 1. Active user (idle=nil), short duration (1s): does not fire.
        (cl-letf (((symbol-function 'current-idle-time) (lambda () nil)))
          (builder--compile-post-hook
           (current-buffer) "finished" '(0 999 0 0)
           :alert-threshold 60 :notification-threshold 120)
          (should (null alert-calls))
          (should-not builder--post-hook-alerted))
        ;; 2. Active user (idle=nil), duration > alert-threshold (70s), < notify (120s).
        (setq alert-calls nil)
        (cl-letf (((symbol-function 'current-idle-time) (lambda () nil)))
          (builder--compile-post-hook
           (current-buffer) "finished" '(0 930 0 0)
           :alert-threshold 60 :notification-threshold 120)
          (should (= (length alert-calls) 1))
          (let ((plist (cadr (car alert-calls))))
            (should (eq (plist-get plist :category) 'builder))
            (should (eq (plist-get plist :severity) 'normal))
            (should-not (plist-get plist :persistent)))
          (should builder--post-hook-alerted))
        ;; 3. Active user (idle=nil), duration > notification-threshold (130s): persistent.
        (setq alert-calls nil builder--post-hook-alerted nil)
        (cl-letf (((symbol-function 'current-idle-time) (lambda () nil)))
          (builder--compile-post-hook
           (current-buffer) "exited abnormally with code 1" '(0 870 0 0)
           :alert-threshold 60 :notification-threshold 120)
          (should (= (length alert-calls) 1))
          (let ((plist (cadr (car alert-calls))))
            (should (eq (plist-get plist :category) 'builder))
            (should (eq (plist-get plist :severity) 'high))
            (should (plist-get plist :persistent))))
        ;; 4. Idle > 30s (35s) and <= 60s, short duration (1s): non-persistent alert.
        (setq alert-calls nil builder--post-hook-alerted nil)
        (cl-letf (((symbol-function 'current-idle-time)
                   (lambda () (seconds-to-time 35))))
          (builder--compile-post-hook
           (current-buffer) "finished" '(0 999 0 0)
           :alert-threshold 60 :notification-threshold 120)
          (should (= (length alert-calls) 1))
          (should-not (plist-get (cadr (car alert-calls)) :persistent)))
        ;; 5. Idle > 60s (65s), short duration (1s): persistent alert.
        (setq alert-calls nil builder--post-hook-alerted nil)
        (cl-letf (((symbol-function 'current-idle-time)
                   (lambda () (seconds-to-time 65))))
          (builder--compile-post-hook
           (current-buffer) "finished" '(0 999 0 0)
           :alert-threshold 60 :notification-threshold 120)
          (should (= (length alert-calls) 1))
          (should (plist-get (cadr (car alert-calls)) :persistent)))
        (should (null proc-calls))))))

(ert-deftest builder-test/compile-post-hook-deduplicates-mode-alert ()
  "`builder-alert-after-finish-in-background' skips buffers already alerted."
  (let (alert-calls)
    (cl-letf (((symbol-function 'alert)
               (lambda (msg &rest args)
                 (push (cons msg args) alert-calls)))
              ((symbol-function 'get-buffer-window) (lambda (&rest _) nil)))
      (with-temp-buffer
        (compilation-mode)
        (setq-local compilation-arguments '("make check"))
        ;; When post-hook already alerted, builder-mode skips duplicate.
        (setq-local builder--post-hook-alerted t)
        (builder-alert-after-finish-in-background (current-buffer) "finished")
        (should (null alert-calls))
        (should-not builder--post-hook-alerted)
        ;; Subsequent plain compilation (or after clear) alerts normally.
        (builder--clear-post-hook-alerted)
        (builder-alert-after-finish-in-background (current-buffer) "finished")
        (should (= (length alert-calls) 1))
        (should (eq (plist-get (cdr (car alert-calls)) :category) 'builder))))))

(ert-deftest builder-test/select-forwards-notification-threshold ()
  "`builder-select' forwards `:notification-threshold' to `builder--compile-post-hook'."
  (let* ((tmp-dir (file-name-as-directory (make-temp-file "builder-sel-thresh-" t)))
         (buf-name "*builder-test-thresh*")
         (compile-buf (generate-new-buffer buf-name))
         (cand (make-builder-candidate
                :id 'custom-thresh
                :name "custom-thresh"
                :command "echo ok"
                :directory tmp-dir
                :notification-threshold 42))
         (table (make-hash-table :test #'equal))
         captured-threshold)
    (builder--add-candidate table cand)
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'builder--project-root) (lambda () tmp-dir))
                    ((symbol-function 'builder--project-name) (lambda () "proj"))
                    ((symbol-function 'builder--get-candidates) (lambda (&rest _) table))
                    ((symbol-function 'builder--buffer-for-command) (lambda (_) nil))
                    ((symbol-function 'builder--project-compilation-buffers)
                     (lambda (&rest _) (make-hash-table :test #'equal)))
                    ((symbol-function 'save-some-buffers) #'ignore)
                    ((symbol-function 'compilation-start)
                     (lambda (&rest _) compile-buf))
                    ((symbol-function 'builder--compile-post-hook)
                     (lambda (_buf _msg _start &rest plist)
                       (setq captured-threshold
                             (plist-get plist :notification-threshold)))))
            (let ((active (builder-select 'custom-thresh
                                          :force t
                                          :directory tmp-dir
                                          :buffer-name buf-name)))
              (should (eq active compile-buf))
              (builder--run-finish-hook-callbacks active "finished")
              (should (eql captured-threshold 42)))))
      (when (buffer-live-p compile-buf) (kill-buffer compile-buf))
      (delete-directory tmp-dir t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Rust manifest parsing (7a14a1)

(ert-deftest builder-test/rust-manifest-parsing-multi-section ()
  "Test `builder-rust-packages' and `builder-rust-binaries' on multi-section Cargo.toml."
  (let* ((tmp-dir (make-temp-file "builder-rust-multi-" t))
         (cargo-toml (f-join tmp-dir "Cargo.toml"))
         (src-dir (f-join tmp-dir "src"))
         (bin-dir (f-join src-dir "bin")))
    (unwind-protect
        (progn
          (make-directory bin-dir t)
          (f-write-text
           (concat "[workspace]\n"
                   "name = \"dep-pkg\"\n\n"
                   "[[bin]]\n"
                   "path = \"src/unnamed.rs\"\n\n"
                   "[dependencies]\n"
                   "name = \"dep-pkg\"\n\n"
                   "[[bin]]\n"
                   "name = \"custom-cli\"\n"
                   "path = \"src/bin/custom-cli.rs\"\n\n"
                   "[package]\n"
                   "name = \"my-app\"\n"
                   "version = \"0.1.0\"\n")
           'utf-8 cargo-toml)
          (f-write-text "fn main() {}\n" 'utf-8 (f-join src-dir "main.rs"))
          (f-write-text "fn main() {}\n" 'utf-8 (f-join bin-dir "tool.rs"))
          (f-write-text "fn main() {}\n" 'utf-8 (f-join bin-dir "custom-cli.rs"))
          (should (equal (builder-rust-packages tmp-dir) '("my-app")))
          (let ((bins (builder-rust-binaries tmp-dir)))
            (should-not (member "dep-pkg" bins))
            (should (= (length bins) 3))
            (should (equal (sort (copy-sequence bins) #'string<)
                           '("custom-cli" "my-app" "tool")))))
      (f-delete tmp-dir t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; builder-select & builder--find-candidate (7a14a1)

(ert-deftest builder-test/find-candidate-edge-cases ()
  "Test `builder--find-candidate' struct, string, priority, and nil cases."
  (let* ((table (make-hash-table :test #'equal))
         (c-low (make-builder-candidate
                 :id 'unit-low
                 :action 'test
                 :name "low-prio-test"
                 :command "cargo test --low"
                 :priority 4))
         (c-high (make-builder-candidate
                  :id 'unit-high
                  :action 'test
                  :name "high-prio-test"
                  :command "cargo test --high"
                  :priority 1)))
    (builder--add-candidate table c-low)
    (builder--add-candidate table c-high)
    ;; Struct pass-through and nil.
    (should (eq (builder--find-candidate c-low (make-hash-table :test #'equal))
                c-low))
    (should (null (builder--find-candidate nil table)))
    ;; Priority ordering across multiple action matches.
    (should (eq (builder--find-candidate 'test table) c-high))
    ;; Command string match when name differs.
    (should (eq (builder--find-candidate "cargo test --low" table) c-low))
    ;; String-to-interned-symbol fallback for id and action.
    (should (eq (builder--find-candidate "unit-low" table) c-low))
    (should (eq (builder--find-candidate "test" table) c-high))
    ;; Unmatched string returns nil.
    (should (null (builder--find-candidate "builder-nonexistent-cand-xyz" table)))))

(ert-deftest builder-test/select-options-recompile-and-hook ()
  "Test `builder-select' options, recompile vs new start, and candidate hook."
  (let* ((tmp-dir (file-name-as-directory (make-temp-file "builder-select-" t)))
         (sub-dir (file-name-as-directory (expand-file-name "sub" tmp-dir)))
         (buf-name "*builder-test-select*")
         (existing-buf (generate-new-buffer buf-name))
         (new-buf (generate-new-buffer "*builder-test-select-new*"))
         hook-calls
         (cand (make-builder-candidate
                :id 'sel-test
                :name "sel-test"
                :command "make test"
                :directory sub-dir
                :hook (lambda (b msg) (push (list b msg) hook-calls))))
         (table (make-hash-table :test #'equal))
         minibuffer-calls
         acr-calls
         compile-start-calls
         recompile-calls)
    (make-directory sub-dir t)
    (builder--add-candidate table cand)
    (unwind-protect
        (with-temp-buffer
          (with-current-buffer existing-buf
            (compilation-mode)
            (setq-local compilation-arguments '("make test")))
          (cl-letf (((symbol-function 'builder--project-root) (lambda () tmp-dir))
                    ((symbol-function 'builder--project-name) (lambda () "selproj"))
                    ((symbol-function 'builder--get-candidates) (lambda (&rest _) table))
                    ((symbol-function 'builder--buffer-for-command) (lambda (_) nil))
                    ((symbol-function 'builder--project-compilation-buffers)
                     (lambda (&rest _) (make-hash-table :test #'equal)))
                    ((symbol-function 'save-some-buffers) #'ignore)
                    ((symbol-function 'read-from-minibuffer)
                     (lambda (prompt initial &rest _)
                       (push (list prompt initial) minibuffer-calls)
                       "make test --edited"))
                    ((symbol-function 'annotated-completing-read)
                     (lambda (_cands &rest plist)
                       (push plist acr-calls)
                       buf-name))
                    ((symbol-function 'recompile)
                     (lambda (&rest _)
                       (push (current-buffer) recompile-calls)))
                    ((symbol-function 'compilation-start)
                     (lambda (cmd mode name-fn)
                       (push (list cmd mode (funcall name-fn nil) default-directory)
                             compile-start-calls)
                       new-buf)))
            ;; 1. Matching existing buffer + :force + no prefix arg -> recompile.
            (let ((current-prefix-arg nil))
              (should (eq (builder-select 'sel-test
                                          :force t
                                          :directory tmp-dir
                                          :buffer-name buf-name)
                          existing-buf))
              (should (equal recompile-calls (list existing-buf)))
              (should (null compile-start-calls))
              (should (null minibuffer-calls))
              (should (null acr-calls)))
            ;; Candidate hook runs once when compilation finishes.
            (cl-letf (((symbol-function 'builder--compile-post-hook) #'ignore))
              (builder--run-finish-hook-callbacks existing-buf "finished\n")
              (should (equal hook-calls (list (list existing-buf "finished\n"))))
              (builder--run-finish-hook-callbacks existing-buf "again\n")
              (should (= (length hook-calls) 1)))
            ;; 2. Non-nil prefix arg forces fresh `compilation-start'.
            (setq recompile-calls nil compile-start-calls nil)
            (let ((current-prefix-arg '(4)))
              (should (eq (builder-select 'sel-test
                                          :force t
                                          :directory tmp-dir
                                          :buffer-name buf-name)
                          new-buf))
              (should (null recompile-calls))
              (should (= (length compile-start-calls) 1))
              (should (equal (car compile-start-calls)
                             (list "make test" 'compilation-mode buf-name sub-dir))))
            ;; 3. :edit t prompts via minibuffer, command differs -> compilation-start.
            (setq recompile-calls nil compile-start-calls nil
                  minibuffer-calls nil acr-calls nil)
            (let ((current-prefix-arg nil))
              (should (eq (builder-select 'sel-test
                                          :force t
                                          :edit t
                                          :directory tmp-dir
                                          :buffer-name buf-name)
                          new-buf))
              (should (= (length minibuffer-calls) 1))
              (should (null acr-calls))
              (should (null recompile-calls))
              (should (equal (car compile-start-calls)
                             (list "make test --edited" 'compilation-mode
                                   buf-name sub-dir))))
            ;; 4. Without :force or :buffer-name, uses `annotated-completing-read'.
            (setq compile-start-calls nil acr-calls nil)
            (let ((current-prefix-arg nil))
              (with-current-buffer existing-buf
                (setq-local compilation-arguments '("other-cmd")))
              (builder-select 'sel-test :directory tmp-dir)
              (should (= (length acr-calls) 1))
              (should (= (length compile-start-calls) 1)))))
      (when (buffer-live-p existing-buf) (kill-buffer existing-buf))
      (when (buffer-live-p new-buf) (kill-buffer new-buf))
      (delete-directory tmp-dir t))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; ERT prefix/glob runners & after-load helpers (7a14a1)

(ert-deftest builder-test/ert-prefix-and-glob-runners ()
  "Test ERT prefix extraction, candidates, and prefix/glob test runners."
  (should (equal (builder--ert-test-name-prefixes "foo-bar/baz--qux")
                 '("foo-" "foo-bar/" "foo-bar/baz--")))
  (should (null (builder--ert-test-name-prefixes "singleword")))
  (let ((fake-names '("alpha-one" "alpha-two" "beta/sub-a" "beta/sub-b" "solo-test"))
        ran-selectors)
    (cl-letf (((symbol-function 'builder--ert-test-names)
               (lambda () fake-names))
              ((symbol-function 'ert)
               (lambda (selector) (push selector ran-selectors))))
      (should (equal (builder--ert-known-prefixes)
                     '("alpha-" "beta/" "beta/sub-")))
      (should (equal (builder--ert-prefix-candidates)
                     '(("alpha-" . "2 tests")
                       ("beta/" . "2 tests")
                       ("beta/sub-" . "2 tests"))))
      (should (equal (builder--ert-prefix-candidates "*")
                     '(("alpha-*" . "2 tests")
                       ("beta/*" . "2 tests")
                       ("beta/sub-*" . "2 tests"))))
      (builder-run-ert-tests-with-prefix "alpha-")
      (should (equal (car ran-selectors) '(member alpha-one alpha-two)))
      (should-error (builder-run-ert-tests-with-prefix "missing-")
                    :type 'user-error)
      (builder-run-ert-tests-with-glob "beta/*-b")
      (should (equal (car ran-selectors) '(member beta/sub-b)))
      (should-error (builder-run-ert-tests-with-glob "nope-*")
                    :type 'user-error))))

(ert-deftest builder-test/after-load-alist-options-and-remove ()
  "Test `builder--after-load-alist-options' and `builder-remove-eval-after-load'."
  (let ((sentinel (copy-alist after-load-alist)))
    (let ((after-load-alist
           (list (list 'foo-feature (lambda () 1))
                 (list "bar\\.el" (lambda () 1) (lambda () 2)))))
      (let ((opts (builder--after-load-alist-options)))
        (should (equal opts
                       (list (list (format "%S" 'foo-feature)
                                   'foo-feature
                                   "1 pending form")
                             (list (format "%S" "bar\\.el")
                                   "bar\\.el"
                                   "2 pending forms")))))
      (cl-letf (((symbol-function 'annotated-completing-read)
                 (lambda (table &rest _)
                   (should (equal (assoc (format "%S" 'foo-feature) table)
                                  (cons (format "%S" 'foo-feature) "1 pending form")))
                   (format "%S" 'foo-feature))))
        (builder-remove-eval-after-load)
        (should-not (assq 'foo-feature after-load-alist))
        (should (assoc "bar\\.el" after-load-alist))))
    ;; Global `after-load-alist' remains unmodified outside the `let'.
    (should (equal after-load-alist sentinel))))

(provide 'test-builder)
;;; test-builder.el ends here
