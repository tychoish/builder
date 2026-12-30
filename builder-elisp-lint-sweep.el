;;; builder-elisp-lint-sweep.el --- Multi-repo AST lint sweep and triage -*- lexical-binding: t; -*-

;; Author: sam kleinman <garen@tychoish.com>
;; Maintainer: sam kleinman <garen@tychoish.com>
;; Keywords: tools, lisp, convenience
;; URL: https://github.com/tychoish/builder

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Multi-repository Elisp lint sweep orchestrator, cache, scoped fix-prompt
;; generator, dry-run autofix preview, and triage dashboard for `builder'.
;;
;; Uses `grepx-multi' (when loaded) for fast multi-repo ripgrep pattern
;; sweeps and candidate-file prefiltering derived directly from each rule's
;; `:rg-pattern' slot in `builder-elisp-lint-rules'.  Executes exact AST
;; checks and dry-run autofix previews in isolated `emacs -Q --batch'
;; subprocesses.  All sweeps and previews are strictly read-only.

;;; Code:

(require 'cl-lib)
(require 'compile)
(require 'map)
(require 'pcase)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'builder-elisp-lint)
(require 'builder-elisp-lint-rules)

(declare-function grepx-multi-available-p "grepx-multi")
(declare-function grepx-multi-find-files-matching "grepx-multi")
(declare-function grepx-multi-search-async "grepx-multi")
(declare-function grepx-multi-grep "grepx-multi")
(declare-function agent-shell-queue-enqueue "agent-shell-queue-ui")
(declare-function diff-mode "diff-mode")

;;;; Customization

(defgroup builder-elisp-lint-sweep nil
  "Multi-repository Elisp lint sweep and triage."
  :group 'builder-elisp-lint
  :prefix "builder-elisp-lint-sweep-")

(defcustom builder-elisp-lint-sweep-max-concurrency 4
  "Maximum number of concurrent isolated batch lint workers."
  :type 'integer
  :group 'builder-elisp-lint-sweep)

(defcustom builder-elisp-lint-sweep-max-samples 5
  "Maximum sample findings retained per rule per repository."
  :type 'integer
  :group 'builder-elisp-lint-sweep)

(defcustom builder-elisp-lint-sweep-excluded-dirs
  '(".git" ".wt" ".deps" "elpa" "node_modules")
  "Directory basenames skipped across all repositories during AST sweeps."
  :type '(repeat string)
  :group 'builder-elisp-lint-sweep)

(defcustom builder-elisp-lint-sweep-excluded-file-patterns
  '("-autoloads\\.el\\'" "-pkg\\.el\\'")
  "Filename regexps skipped when collecting Elisp files."
  :type '(repeat regexp)
  :group 'builder-elisp-lint-sweep)

(defcustom builder-elisp-lint-sweep-repo-excludes nil
  "Alist mapping repository names or expanded paths to extra excluded dirs.
Each entry is (NAME-OR-PATH . (DIR ...)), e.g. skipping vendored trees."
  :type '(alist :key-type string :value-type (repeat string))
  :group 'builder-elisp-lint-sweep)

(defcustom builder-elisp-lint-sweep-matrix-max-rules 6
  "Maximum rule columns displayed in the repo-by-rule triage matrix."
  :type 'integer
  :group 'builder-elisp-lint-sweep)

(defconst builder-elisp-lint-sweep--marker "BUILDER-LINT-SWEEP-RESULT:"
  "Prefix line printed by isolated batch lint/fix subprocesses.")

(defconst builder-elisp-lint-sweep--error-statuses '("error" "missing")
  "Snapshot `:status' wire values counted as sweep errors.")

(defconst builder-elisp-lint-sweep-buffer-name "*builder-lint-sweep*"
  "Default buffer name for the lint triage matrix.")

(defvar builder-elisp-lint-sweep--cache (make-hash-table :test #'equal)
  "Cache mapping expanded repository paths to snapshot plists.")

(defvar builder-elisp-lint-sweep--last-sweep nil
  "Most recent fleet sweep summary plist.")

(defvar-local builder-elisp-lint-sweep--sweep-data nil
  "Sweep summary plist displayed in the current triage buffer.")

(defvar-local builder-elisp-lint-sweep--view-mode 'matrix
  "Current triage buffer orientation: `matrix' or `rules'.")

(defvar-local builder-elisp-lint-sweep--active-repos nil
  "Repository target list associated with the active sweep buffer.")

(defvar-local builder-elisp-lint-sweep--active-rules nil
  "Rule ID symbol list restricting the active sweep buffer, or nil.")

;;;; Shared helpers

(defun builder-elisp-lint-sweep--await (starter timeout label)
  "Invoke STARTER with a completion callback and wait up to TIMEOUT seconds.
LABEL names the operation in timeout errors."
  (let ((done nil)
        (result nil)
        (deadline (+ (float-time) timeout)))
    (funcall starter
             (lambda (value)
               (setq result value
                     done t)))
    (while (and (not done) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless done
      (error "%s timed out after %ds" label timeout))
    result))

(defun builder-elisp-lint-sweep-resolve-engine-dir (&optional override)
  "Return directory holding standalone `builder-elisp-lint.el'.
Uses OVERRIDE when non-nil, otherwise `locate-library'."
  (let* ((located (when-let* ((lib (locate-library "builder-elisp-lint")))
                    (file-name-directory lib)))
         (candidates (delq nil (list override located)))
         (found (seq-find
                 (lambda (dir)
                   (let ((d (expand-file-name dir)))
                     (and (file-regular-p
                           (expand-file-name "builder-elisp-lint.el" d))
                          (file-regular-p
                           (expand-file-name "builder-elisp-lint-rules.el" d)))))
                 candidates)))
    (unless found
      (user-error "Cannot locate builder-elisp-lint.el on `load-path'"))
    (file-name-as-directory (expand-file-name found))))

(defun builder-elisp-lint-sweep--raw-repo-path (item)
  "Extract raw path string from sweep repo descriptor ITEM."
  (cond ((stringp item) (string-trim item))
        ((and (listp item) (plist-get item :path)) (plist-get item :path))
        (t (user-error "Invalid sweep repo: %S" item))))

(defun builder-elisp-lint-sweep--normalize-repo (item)
  "Normalize ITEM (path string or plist) into target plist.
Keys are `:name', `:path', and `:exclude-dirs'."
  (let* ((raw-path (builder-elisp-lint-sweep--raw-repo-path item))
         (path (expand-file-name raw-path))
         (name (or (and (listp item) (plist-get item :name))
                   (file-name-nondirectory (directory-file-name path))))
         (configured (or (map-elt builder-elisp-lint-sweep-repo-excludes path)
                         (map-elt builder-elisp-lint-sweep-repo-excludes name)))
         (explicit (and (listp item) (plist-get item :exclude-dirs))))
    (list :name name
          :path path
          :exclude-dirs (seq-uniq (append explicit configured)))))

(defun builder-elisp-lint-sweep-normalize-repos (repos)
  "Normalize and deduplicate REPOS (list or vector)."
  (let* ((items (if (vectorp repos) (append repos nil) repos))
         (norm (seq-map #'builder-elisp-lint-sweep--normalize-repo items)))
    (seq-uniq norm
              (lambda (a b)
                (equal (directory-file-name (plist-get a :path))
                       (directory-file-name (plist-get b :path)))))))

(defun builder-elisp-lint-sweep--normalize-rules (rules)
  "Normalize RULES (symbols, strings, or vector) into sorted symbol list."
  (when rules
    (let* ((items (if (vectorp rules) (append rules nil) rules))
           (syms (seq-map (lambda (r) (if (stringp r) (intern r) r)) items)))
      (seq-sort (lambda (a b) (string< (symbol-name a) (symbol-name b)))
                (seq-uniq syms)))))

(defun builder-elisp-lint-sweep--excluded-file-p (path)
  "Return non-nil when PATH matches an excluded filename pattern."
  (let ((name (file-name-nondirectory path)))
    (seq-some (lambda (re) (string-match-p re name))
              builder-elisp-lint-sweep-excluded-file-patterns)))

(defun builder-elisp-lint-sweep-repo-files (root &optional extra-excludes)
  "Return sorted `.el' files under ROOT, pruning excluded directories.
EXTRA-EXCLUDES adds per-repository directory basenames to skip."
  (let ((dir (expand-file-name root))
        (excluded (append builder-elisp-lint-sweep-excluded-dirs extra-excludes))
        (stack nil)
        (found nil))
    (when (file-directory-p dir)
      (push dir stack)
      (while stack
        (let* ((cur (pop stack))
               (entries (condition-case nil
                            (directory-files cur t "\\`[^.]" t)
                          (file-error nil))))
          (seq-do
           (lambda (entry)
             (let ((base (file-name-nondirectory entry)))
               (cond
                ((file-symlink-p entry) nil)
                ((file-directory-p entry)
                 (unless (member base excluded)
                   (push entry stack)))
                ((and (string-suffix-p ".el" base)
                      (not (builder-elisp-lint-sweep--excluded-file-p entry)))
                 (push entry found)))))
           entries))))
    (sort found #'string<)))

(defun builder-elisp-lint-sweep--git-lines (dir &rest args)
  "Run git ARGS in DIR and return trimmed stdout on success, or nil."
  (let ((default-directory (file-name-as-directory (expand-file-name dir))))
    (condition-case nil
        (with-temp-buffer
          (when (zerop (apply #'call-process "git" nil t nil args))
            (string-trim (buffer-string))))
      (error nil))))

(defun builder-elisp-lint-sweep--repo-fingerprint (path)
  "Return (:head SHA :dirty SIG :dirty-p BOOL) for PATH, or nil."
  (let ((dir (expand-file-name path)))
    (when (and (file-directory-p dir) (file-readable-p dir))
      (let* ((head (builder-elisp-lint-sweep--git-lines dir "rev-parse" "HEAD"))
             (status (when head
                       (builder-elisp-lint-sweep--git-lines
                        dir "status" "--porcelain" "--untracked-files=normal")))
             (dirty-p (and status (not (string-empty-p status))))
             (sig (if dirty-p (secure-hash 'sha1 status) "clean")))
        (list :head (or head "no-git")
              :dirty sig
              :dirty-p (and dirty-p t))))))

(defun builder-elisp-lint-sweep--engine-signature (engine-dir)
  "Return a lightweight mtime/size signature for engine files in ENGINE-DIR."
  (mapconcat
   (lambda (name)
     (let* ((file (expand-file-name name engine-dir))
            (attrs (file-attributes file)))
       (if attrs
           (format "%s:%s:%s"
                   name
                   (file-attribute-size attrs)
                   (float-time (file-attribute-modification-time attrs)))
         (concat name ":missing"))))
   '("builder-elisp-lint.el" "builder-elisp-lint-rules.el")
   "|"))

(defun builder-elisp-lint-sweep--cache-key (fingerprint rules engine-sig excludes)
  "Return cache key from FINGERPRINT, RULES, ENGINE-SIG, and EXCLUDES."
  (list (plist-get fingerprint :head)
        (plist-get fingerprint :dirty)
        rules
        engine-sig
        excludes))

(defun builder-elisp-lint-sweep-clear-cache ()
  "Clear cached multi-repo lint snapshots."
  (interactive)
  (clrhash builder-elisp-lint-sweep--cache))

;;;; grepx-multi integration (rule-owned :rg-pattern prefilters)

(defun builder-elisp-lint-sweep--grepx-available-p ()
  "Return non-nil when `grepx-multi' search is loaded and usable."
  (and (fboundp 'grepx-multi-available-p)
       (fboundp 'grepx-multi-find-files-matching)
       (grepx-multi-available-p)))

(defun builder-elisp-lint-sweep-prefilter-pattern (rules)
  "Return combined ripgrep OR pattern for RULES from rule `:rg-pattern' slots.
Returns nil when RULES is empty or any rule lacks a safe `:rg-pattern'."
  (when rules
    (let ((patterns (seq-map (lambda (id)
                               (when-let* ((rule (builder-elisp-lint-get-rule id)))
                                 (builder-elisp-lint-rule-rg-pattern rule)))
                             rules)))
      (unless (seq-some #'null patterns)
        (mapconcat (lambda (p) (format "(?:%s)" p)) patterns "|")))))

(defun builder-elisp-lint-sweep--rg-prefilter (rules repos on-done)
  "Use `grepx-multi' to find candidate files across REPOS matching RULES.
Calls ON-DONE with nil when unavailable or unsupported; otherwise calls
ON-DONE with (TARGET-PATH . CANDIDATE-FILES) alist."
  (let ((pattern (and (builder-elisp-lint-sweep--grepx-available-p)
                      (builder-elisp-lint-sweep-prefilter-pattern rules))))
    (if (not pattern)
        (funcall on-done nil)
      (grepx-multi-find-files-matching
       pattern repos on-done
       :glob "*.el"
       :exclude-dirs builder-elisp-lint-sweep-excluded-dirs))))

(cl-defun builder-elisp-lint-sweep-rg-async
    (pattern repos on-done &key (glob "*.el") max-count (max-samples 5))
  "Run an aggregated ripgrep sweep for PATTERN across REPOS via `grepx-multi'.
Signals `user-error' if `grepx-multi' is not loaded.  Calls ON-DONE with
the summary plist.  GLOB, MAX-COUNT, and MAX-SAMPLES are forwarded."
  (unless (fboundp 'grepx-multi-search-async)
    (user-error "`grepx-multi' is not loaded; load grepx-multi.el first"))
  (let ((norm (builder-elisp-lint-sweep-normalize-repos repos)))
    (grepx-multi-search-async
     pattern norm on-done
     :glob glob
     :max-count max-count
     :max-samples max-samples
     :exclude-dirs builder-elisp-lint-sweep-excluded-dirs)))

;;;; Isolated batch runner and snapshot builder

(cl-defun builder-elisp-lint-sweep--make-snapshot
    (repo-entry &key fingerprint cache-key status cached rg-prefiltered
                (files-scanned 0) (elapsed-ms 0) counts meta samples
                fixable-rules config-file errors)
  "Build a normalized snapshot plist for REPO-ENTRY.
FINGERPRINT, CACHE-KEY, STATUS, CACHED, RG-PREFILTERED, FILES-SCANNED,
ELAPSED-MS, COUNTS, META, SAMPLES, FIXABLE-RULES, CONFIG-FILE, and
ERRORS populate snapshot fields."
  (list :repo (plist-get repo-entry :name)
        :path (plist-get repo-entry :path)
        :head (and fingerprint (plist-get fingerprint :head))
        :dirty (and fingerprint (plist-get fingerprint :dirty))
        :dirty-p (and fingerprint (plist-get fingerprint :dirty-p))
        :cache-key cache-key
        :status (or status "ok")
        :cached (and cached t)
        :rg-prefiltered (and rg-prefiltered t)
        :files-scanned files-scanned
        :elapsed-ms elapsed-ms
        :counts counts
        :meta meta
        :samples samples
        :fixable-rules fixable-rules
        :config-file config-file
        :errors errors
        :timestamp (float-time)))

(defun builder-elisp-lint-sweep--batch-eval-form
    (engine-dir repo-path files rules max-samples)
  "Return quoted batch Elisp form linting FILES in REPO-PATH.
Loads engine from ENGINE-DIR, filters to RULES, and caps MAX-SAMPLES."
  `(progn
     (add-to-list 'load-path ,engine-dir)
     (require 'seq)
     (require 'map)
     (require 'builder-elisp-lint)
     (require 'builder-elisp-lint-rules)
     (let* ((counts (make-hash-table :test #'eq))
            (meta (make-hash-table :test #'eq))
            (samples (make-hash-table :test #'eq))
            (errors nil)
            (scanned 0)
            (cfg-file (builder-elisp-lint-find-config ,repo-path))
            (limit ,max-samples))
       (seq-do
        (lambda (file)
          (condition-case err
              (let ((findings (builder-elisp-lint-file-findings
                               file :rules ',rules)))
                (setq scanned (1+ scanned))
                (seq-do
                 (lambda (f)
                   (let* ((rule (plist-get f :rule))
                          (sev (or (plist-get f :severity) "info"))
                          (cat (plist-get f :category))
                          (fixable (and (plist-get f :fixable) t))
                          (cur-n (or (map-elt counts rule) 0))
                          (cur-s (map-elt samples rule)))
                     (setf (map-elt counts rule) (1+ cur-n))
                     (unless (map-elt meta rule)
                       (setf (map-elt meta rule)
                             (list :severity sev
                                   :category (if (symbolp cat)
                                                 (symbol-name cat)
                                               cat)
                                   :fixable fixable)))
                     (when (< (length cur-s) limit)
                       (setf (map-elt samples rule)
                             (cons (list :file file
                                         :line (or (plist-get f :line) 0)
                                         :severity sev
                                         :message (plist-get f :message)
                                         :fixable fixable)
                                   cur-s)))))
                 findings))
            (error
             (push (list :file file :error (error-message-string err))
                   errors))))
        ',files)
       (let (counts-alist meta-alist samples-alist fixable)
         (map-do (lambda (k v) (push (cons k v) counts-alist)) counts)
         (map-do (lambda (k v)
                   (push (cons k v) meta-alist)
                   (when (plist-get v :fixable) (push k fixable)))
                 meta)
         (map-do (lambda (k v) (push (cons k (nreverse v)) samples-alist))
                 samples)
         (princ
          (concat "\n" ,builder-elisp-lint-sweep--marker
                  (prin1-to-string
                   (list :ok
                         (list :files-scanned scanned
                               :config-file cfg-file
                               :counts counts-alist
                               :meta meta-alist
                               :samples samples-alist
                               :fixable-rules
                               (sort fixable
                                     (lambda (a b)
                                       (string< (symbol-name a)
                                                (symbol-name b))))
                               :errors (nreverse errors))))
                  "\n"))))))

(defun builder-elisp-lint-sweep--parse-marker (output)
  "Extract readable plist after result marker in OUTPUT, or nil."
  (when (and (stringp output)
             (string-match
              (concat "^" (regexp-quote builder-elisp-lint-sweep--marker))
              output))
    (ignore-errors (car (read-from-string output (match-end 0))))))

(defun builder-elisp-lint-sweep--run-batch (form on-done)
  "Evaluate FORM in an isolated `emacs --batch -Q' subprocess.
Calls ON-DONE with (:ok VALUE) or (:error MESSAGE)."
  (let* ((out (generate-new-buffer " *builder-lint-sweep-batch*"))
         (err (generate-new-buffer " *builder-lint-sweep-batch-err*"))
         (default-directory temporary-file-directory))
    (make-process
     :name "builder-lint-sweep-batch"
     :buffer out
     :noquery t
     :connection-type 'pipe
     :stderr err
     :command (list (expand-file-name invocation-name invocation-directory)
                    "--batch" "-Q" "--eval" (prin1-to-string form))
     :sentinel
     (lambda (proc _event)
       (when (memq (process-status proc) '(exit signal))
         (let* ((output (if (buffer-live-p out)
                            (with-current-buffer out (buffer-string))
                          ""))
                (stderr-text (if (buffer-live-p err)
                                 (with-current-buffer err (buffer-string))
                               ""))
                (parsed (builder-elisp-lint-sweep--parse-marker output)))
           (seq-do (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
                   (list out err))
           (cond
            ((or (eq (car-safe parsed) :ok)
                 (eq (car-safe parsed) :error))
             (funcall on-done parsed))
            (t
             (let ((msg (string-trim (if (string-empty-p stderr-text)
                                         output
                                       stderr-text))))
               (funcall on-done
                        (list :error
                              (format "batch lint %s: %s"
                                      (process-status proc)
                                      (substring msg 0 (min 300 (length msg)))))))))))))))

(defun builder-elisp-lint-sweep--scan-repo-async
    (repo engine-dir engine-sig rules files-override max-samples on-done)
  "Lint one REPO asynchronously and call ON-DONE with its snapshot.
ENGINE-DIR and ENGINE-SIG identify the lint engine; RULES filters rules;
FILES-OVERRIDE overrides discovery (`none' skips); MAX-SAMPLES caps
samples per rule."
  (let* ((path (plist-get repo :path))
         (excludes (plist-get repo :exclude-dirs))
         (start (float-time))
         (fp (builder-elisp-lint-sweep--repo-fingerprint path))
         (key (and fp (builder-elisp-lint-sweep--cache-key
                       fp rules engine-sig excludes))))
    (if (null fp)
        (funcall on-done
                 (builder-elisp-lint-sweep--make-snapshot
                  repo :status "missing"
                  :errors (list (list :file path
                                      :error "Directory missing or unreadable"))))
      (let ((files (if (eq files-override 'none)
                       nil
                     (or files-override
                         (builder-elisp-lint-sweep-repo-files path excludes)))))
        (if (null files)
            (let ((snap (builder-elisp-lint-sweep--make-snapshot
                         repo :fingerprint fp :cache-key key
                         :status "ok" :rg-prefiltered (and files-override t)
                         :elapsed-ms (round (* 1000 (- (float-time) start)))
                         :config-file (builder-elisp-lint-find-config path))))
              (setf (map-elt builder-elisp-lint-sweep--cache path) snap)
              (funcall on-done snap))
          (builder-elisp-lint-sweep--run-batch
           (builder-elisp-lint-sweep--batch-eval-form
            engine-dir path files rules max-samples)
           (lambda (res)
             (let ((elapsed (round (* 1000 (- (float-time) start)))))
               (if (eq (car-safe res) :ok)
                   (let* ((data (cadr res))
                          (snap (builder-elisp-lint-sweep--make-snapshot
                                 repo :fingerprint fp :cache-key key
                                 :status "ok"
                                 :rg-prefiltered (and files-override t)
                                 :files-scanned (or (plist-get data :files-scanned) 0)
                                 :elapsed-ms elapsed
                                 :counts (plist-get data :counts)
                                 :meta (plist-get data :meta)
                                 :samples (plist-get data :samples)
                                 :fixable-rules (plist-get data :fixable-rules)
                                 :config-file (plist-get data :config-file)
                                 :errors (plist-get data :errors))))
                     (setf (map-elt builder-elisp-lint-sweep--cache path) snap)
                     (funcall on-done snap))
                 (funcall on-done
                          (builder-elisp-lint-sweep--make-snapshot
                           repo :fingerprint fp :status "error"
                           :elapsed-ms elapsed
                           :errors (list (list :file path
                                               :error (or (cadr res)
                                                          "Unknown lint error"))))))))))))))

(defun builder-elisp-lint-sweep--aggregate
    (snapshots engine-dir rules rg-prefiltered start-time)
  "Aggregate per-repo SNAPSHOTS into a sweep summary plist.
Records ENGINE-DIR, RULES, RG-PREFILTERED, and elapsed time from START-TIME."
  (let ((counts (make-hash-table :test #'eq))
        (repo-counts (make-hash-table :test #'eq))
        (meta (make-hash-table :test #'eq))
        (samples (make-hash-table :test #'eq))
        (total-findings 0)
        (cached-count 0)
        (error-count 0)
        (sorted (seq-sort (lambda (a b)
                            (string< (plist-get a :repo)
                                     (plist-get b :repo)))
                          snapshots)))
    (seq-do
     (lambda (snap)
       (when (plist-get snap :cached) (setq cached-count (1+ cached-count)))
       (when (member (plist-get snap :status)
                     builder-elisp-lint-sweep--error-statuses)
         (setq error-count (1+ error-count)))
       (seq-do
        (pcase-lambda (`(,rule . ,cnt))
          (setq total-findings (+ total-findings cnt))
          (setf (map-elt counts rule) (+ (or (map-elt counts rule) 0) cnt))
          (setf (map-elt repo-counts rule)
                (1+ (or (map-elt repo-counts rule) 0)))
          (unless (map-elt meta rule)
            (setf (map-elt meta rule)
                  (map-elt (plist-get snap :meta) rule)))
          (unless (map-elt samples rule)
            (when-let* ((first (car (map-elt (plist-get snap :samples) rule))))
              (setf (map-elt samples rule) first))))
        (plist-get snap :counts)))
     sorted)
    (let (rules-summary)
      (map-do (lambda (rule cnt)
                (let ((rm (map-elt meta rule)))
                  (push (list :rule rule
                              :count cnt
                              :repo-count (or (map-elt repo-counts rule) 0)
                              :severity (or (plist-get rm :severity) "info")
                              :category (or (plist-get rm :category) "style")
                              :fixable (and (plist-get rm :fixable) t)
                              :sample (map-elt samples rule))
                        rules-summary)))
              counts)
      (setq rules-summary
            (seq-sort (lambda (a b)
                        (let ((ca (plist-get a :count))
                              (cb (plist-get b :count)))
                          (if (= ca cb)
                              (string< (symbol-name (plist-get a :rule))
                                       (symbol-name (plist-get b :rule)))
                            (> ca cb))))
                      rules-summary))
      (list :mode "ast-lint"
            :timestamp (float-time)
            :rules rules
            :engine-dir engine-dir
            :rg-prefiltered (and rg-prefiltered t)
            :elapsed-ms (round (* 1000 (- (float-time) start-time)))
            :repo-count (length sorted)
            :cached-count cached-count
            :error-count error-count
            :total-findings total-findings
            :rules-summary rules-summary
            :repos sorted))))

(defun builder-elisp-lint-sweep--build-work-items (uncached rg-map)
  "Pair each repo in UNCACHED with candidate files from RG-MAP."
  (seq-map (lambda (repo)
             (let ((cands (and rg-map (map-elt rg-map (plist-get repo :path)))))
               (cons repo (cond ((null rg-map) nil)
                                ((null cands) 'none)
                                (t cands)))))
           uncached))

(defun builder-elisp-lint-sweep--partition-cached
    (targets rules engine-sig refresh)
  "Split TARGETS into (CACHED-SNAPS . UNCACHED-REPOS).
Matches cache entries against RULES and ENGINE-SIG unless REFRESH is set."
  (let (cached uncached)
    (seq-do
     (lambda (repo)
       (let* ((path (plist-get repo :path))
              (fp (unless refresh
                    (builder-elisp-lint-sweep--repo-fingerprint path)))
              (key (and fp (builder-elisp-lint-sweep--cache-key
                            fp rules engine-sig
                            (plist-get repo :exclude-dirs))))
              (hit (and key (map-elt builder-elisp-lint-sweep--cache path))))
         (if (and hit (equal (plist-get hit :cache-key) key))
             (push (plist-put (copy-sequence hit) :cached t) cached)
           (push repo uncached))))
     targets)
    (cons (nreverse cached) (nreverse uncached))))

(defun builder-elisp-lint-sweep--run-queue
    (work-items concurrency engine-dir engine-sig rules max-samples
                on-progress on-all-done)
  "Run WORK-ITEMS with bounded CONCURRENCY.
Passes ENGINE-DIR, ENGINE-SIG, RULES, and MAX-SAMPLES to each worker.
Calls ON-PROGRESS after each repo and ON-ALL-DONE with all snapshots."
  (let ((pending (copy-sequence work-items))
        (in-flight 0)
        (results nil)
        (total (length work-items))
        (done-count 0)
        (limit (max 1 (or concurrency 1)))
        dispatch)
    (setq dispatch
          (lambda ()
            (while (and pending (< in-flight limit))
              (pcase-let ((`(,repo . ,files-override) (pop pending)))
                (setq in-flight (1+ in-flight))
                (builder-elisp-lint-sweep--scan-repo-async
                 repo engine-dir engine-sig rules files-override max-samples
                 (lambda (snap)
                   (setq in-flight (1- in-flight)
                         done-count (1+ done-count))
                   (push snap results)
                   (when on-progress
                     (funcall on-progress snap done-count total))
                   (if (and (null pending) (zerop in-flight))
                       (funcall on-all-done results)
                     (funcall dispatch))))))))
    (if (null pending)
        (funcall on-all-done nil)
      (funcall dispatch))))

(cl-defun builder-elisp-lint-sweep-async
    (repos on-done &key rules refresh max-samples concurrency
           engine-dir on-progress)
  "Run an asynchronous read-only lint sweep across REPOS.
Uses `grepx-multi' candidate prefiltering when loaded and every rule in
RULES defines `:rg-pattern'.  REFRESH bypasses cache; MAX-SAMPLES caps
per-rule samples; CONCURRENCY bounds worker count; ENGINE-DIR overrides
the lint engine location.  ON-PROGRESS gets (SNAP DONE TOTAL); ON-DONE
receives the aggregated summary plist."
  (let* ((start (float-time))
         (eff-engine (builder-elisp-lint-sweep-resolve-engine-dir engine-dir))
         (engine-sig (builder-elisp-lint-sweep--engine-signature eff-engine))
         (eff-rules (builder-elisp-lint-sweep--normalize-rules rules))
         (eff-samples (or max-samples builder-elisp-lint-sweep-max-samples))
         (eff-conc (or concurrency builder-elisp-lint-sweep-max-concurrency))
         (targets (builder-elisp-lint-sweep-normalize-repos repos))
         (finish (lambda (snaps prefiltered)
                   (let ((summary (builder-elisp-lint-sweep--aggregate
                                   snaps eff-engine eff-rules
                                   prefiltered start)))
                     (setq builder-elisp-lint-sweep--last-sweep summary)
                     (funcall on-done summary)))))
    (pcase-let ((`(,cached-snaps . ,uncached)
                 (builder-elisp-lint-sweep--partition-cached
                  targets eff-rules engine-sig refresh)))
      (if (null uncached)
          (funcall finish cached-snaps nil)
        (builder-elisp-lint-sweep--rg-prefilter
         eff-rules uncached
         (lambda (rg-map)
           (let ((work (builder-elisp-lint-sweep--build-work-items
                        uncached rg-map)))
             (builder-elisp-lint-sweep--run-queue
              work eff-conc eff-engine engine-sig eff-rules eff-samples
              on-progress
              (lambda (fresh)
                (funcall finish (append cached-snaps fresh)
                         (and rg-map t)))))))))))

(cl-defun builder-elisp-lint-sweep
    (repos &key rules refresh max-samples concurrency engine-dir (timeout 180))
  "Synchronous wrapper around `builder-elisp-lint-sweep-async'.
Sweeps REPOS with RULES, REFRESH, MAX-SAMPLES, CONCURRENCY, and
ENGINE-DIR.  Waits up to TIMEOUT seconds."
  (builder-elisp-lint-sweep--await
   (lambda (cb)
     (builder-elisp-lint-sweep-async
      repos cb
      :rules rules :refresh refresh :max-samples max-samples
      :concurrency concurrency :engine-dir engine-dir))
   timeout
   "Lint sweep"))

;;;; Fix-prompt generator and dry-run preview

(defun builder-elisp-lint-sweep--format-prompt-rule (rule snapshot max-samples)
  "Format prompt bullet section for RULE in SNAPSHOT.
Emits up to MAX-SAMPLES finding locations."
  (let* ((count (or (map-elt (plist-get snapshot :counts) rule) 0))
         (meta (map-elt (plist-get snapshot :meta) rule))
         (sev (or (plist-get meta :severity) "info"))
         (fixable (if (plist-get meta :fixable) "yes" "no"))
         (samples (seq-take (map-elt (plist-get snapshot :samples) rule)
                            max-samples))
         (sample-lines
          (seq-map
           (lambda (s)
             (let* ((file (plist-get s :file))
                    (rel (if (and file (plist-get snapshot :path))
                             (file-relative-name file (plist-get snapshot :path))
                           (or file "<unknown>")))
                    (line (or (plist-get s :line) 0))
                    (msg (or (plist-get s :message) "")))
               (format "  - `%s:%d`: %s" rel line msg)))
           samples)))
    (string-join
     (append (list (format "- `%s` (%d finding%s, severity `%s`, autofixable: %s)"
                           rule count (if (= count 1) "" "s") sev fixable))
             sample-lines)
     "\n")))

(cl-defun builder-elisp-lint-sweep-generate-prompt
    (snapshot &key rules (max-samples 5))
  "Generate a scoped agent fix prompt string for SNAPSHOT.
When RULES is non-nil, restrict output to those rule IDs.  MAX-SAMPLES
caps sample locations emitted per rule."
  (let* ((repo (or (plist-get snapshot :repo) "unknown"))
         (path (or (plist-get snapshot :path) ""))
         (head (or (plist-get snapshot :head) "unknown"))
         (cfg (plist-get snapshot :config-file))
         (wanted (builder-elisp-lint-sweep--normalize-rules rules))
         (avail (seq-map #'car (plist-get snapshot :counts)))
         (target-rules (if wanted
                           (seq-filter (lambda (r) (memq r avail)) wanted)
                         (seq-sort (lambda (a b)
                                     (string< (symbol-name a) (symbol-name b)))
                                   avail)))
         (sections (seq-map
                    (lambda (r)
                      (builder-elisp-lint-sweep--format-prompt-rule
                       r snapshot max-samples))
                    target-rules)))
    (string-join
     (list
      (format "# Lint cleanup: %s" repo)
      ""
      (format "- Repository: `%s`" repo)
      (format "- Path: `%s`" path)
      (format "- HEAD: `%s` (%s)"
              head (if (plist-get snapshot :dirty-p) "dirty" "clean"))
      (format "- Config: %s"
              (if cfg (format "`%s`" cfg) "none (`.builder-lint.eld` absent)"))
      ""
      "## Targeted Rules"
      ""
      (if sections
          (string-join sections "\n\n")
        "- No matching lint findings recorded for the selected rules.")
      ""
      "## Scope & Constraints"
      ""
      "- Fix only the listed rules in this repository; do not modify sibling checkouts."
      "- Keep rule severities advisory (`info`); do not promote rules in CI as part of this cleanup."
      "- Prefer `.builder-lint.eld` or a scoped `;; builder-lint: ignore` pragma with a reason for intentional exceptions."
      "- Preview deterministic autofixes with dry-run first before applying edits."
      ""
      "## Validation Gate"
      ""
      (format "- Run `elisp_validate` on `%s` (or isolated `emacs -Q --batch` check + ERT tests) after the final edit." path))
     "\n")))

(defun builder-elisp-lint-sweep--fix-eval-form (engine-dir target files rules)
  "Return quoted batch form computing dry-run autofix preview for TARGET.
Loads engine from ENGINE-DIR; restricts edits to FILES and RULES."
  `(progn
     (add-to-list 'load-path ,engine-dir)
     (require 'builder-elisp-lint)
     (require 'builder-elisp-lint-rules)
     (let ((res (condition-case err
                    (list :ok (builder-elisp-lint-fix
                               ,target
                               :files ',files
                               :rules ',rules
                               :dry-run t))
                  (error (list :error (error-message-string err))))))
       (princ (concat "\n" ,builder-elisp-lint-sweep--marker
                      (prin1-to-string res) "\n")))))

(cl-defun builder-elisp-lint-sweep-preview-fix-async
    (repo-path rules on-done &key files engine-dir exclude-dirs)
  "Compute a dry-run autofix preview for REPO-PATH and RULES asynchronously.
Never writes to disk.  FILES restricts files; ENGINE-DIR overrides engine
path; EXCLUDE-DIRS adds per-repo exclusions.  ON-DONE receives the result."
  (let* ((eff-engine (builder-elisp-lint-sweep-resolve-engine-dir engine-dir))
         (eff-rules (builder-elisp-lint-sweep--normalize-rules rules))
         (expanded (expand-file-name repo-path))
         (target-files (if files
                           (seq-map (lambda (f) (expand-file-name f expanded))
                                    files)
                         (builder-elisp-lint-sweep-repo-files
                          expanded exclude-dirs))))
    (builder-elisp-lint-sweep--run-batch
     (builder-elisp-lint-sweep--fix-eval-form
      eff-engine expanded target-files eff-rules)
     (lambda (res)
       (if (eq (car-safe res) :ok)
           (funcall on-done (cadr res))
         (funcall on-done
                  (list :status "error"
                        :dry_run t
                        :edit_count 0
                        :applied 0
                        :edits []
                        :skipped_edits []
                        :errors (vector (list :file expanded
                                              :error (or (cadr res)
                                                         "Preview failed")))
                        :preview "")))))))

(cl-defun builder-elisp-lint-sweep-preview-fix
    (repo-path rules &key files engine-dir exclude-dirs (timeout 60))
  "Synchronous wrapper around `builder-elisp-lint-sweep-preview-fix-async'.
Always executes with `:dry-run t' (never writes to disk).  Forwards
REPO-PATH, RULES, FILES, ENGINE-DIR, and EXCLUDE-DIRS; waits TIMEOUT."
  (builder-elisp-lint-sweep--await
   (lambda (cb)
     (builder-elisp-lint-sweep-preview-fix-async
      repo-path rules cb
      :files files :engine-dir engine-dir :exclude-dirs exclude-dirs))
   timeout
   "Dry-run fix preview"))

(cl-defun builder-elisp-lint-sweep-dispatch-prompt
    (prompt &key title copy enqueue)
  "Display PROMPT in a buffer titled by TITLE.
Optionally COPY to kill ring or ENQUEUE via `agent-shell-queue-enqueue'
when loaded.  Returns a plist describing the actions performed."
  (let ((buf (get-buffer-create (format "*builder-lint-prompt: %s*"
                                        (or title "sweep"))))
        (enqueued nil))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert prompt)
        (goto-char (point-min)))
      (special-mode))
    (when copy
      (kill-new prompt))
    (when (and enqueue (fboundp 'agent-shell-queue-enqueue))
      (funcall #'agent-shell-queue-enqueue prompt)
      (setq enqueued t))
    (list :buffer buf :copied (and copy t) :enqueued enqueued)))

;;;; Dashboard UI view

(defun builder-elisp-lint-sweep--abbrev-rule (rule)
  "Return compact column header label for RULE symbol."
  (let ((short (thread-last (symbol-name rule)
                            (replace-regexp-in-string "\\`style-" "")
                            (replace-regexp-in-string "\\`header-" "")
                            (replace-regexp-in-string "\\`max-" ""))))
    (if (> (length short) 12) (substring short 0 12) short)))

(defun builder-elisp-lint-sweep--repo-total (snapshot)
  "Return total finding count across all rules in SNAPSHOT."
  (let ((total 0))
    (seq-do (pcase-lambda (`(,_rule . ,cnt))
              (setq total (+ total cnt)))
            (plist-get snapshot :counts))
    total))

(defun builder-elisp-lint-sweep--status-label (snap)
  "Return compact display status string for repo snapshot SNAP."
  (cond ((plist-get snap :cached) "cached")
        ((plist-get snap :rg-prefiltered) "rg+ast")
        (t (or (plist-get snap :status) "ok"))))

(defun builder-elisp-lint-sweep--matrix-format (summary)
  "Return (FORMAT . TOP-RULES) for matrix view of SUMMARY."
  (let* ((top-rules (seq-map (lambda (r) (plist-get r :rule))
                             (seq-take (plist-get summary :rules-summary)
                                       builder-elisp-lint-sweep-matrix-max-rules)))
         (cols (append
                (list (list "Repo" 22 t)
                      (list "Total" 6 t :right-align t))
                (seq-map (lambda (rule)
                           (list (builder-elisp-lint-sweep--abbrev-rule rule)
                                 12 t :right-align t))
                         top-rules)
                (list (list "Status" 8 t)))))
    (cons (vconcat cols) top-rules)))

(defun builder-elisp-lint-sweep--matrix-entries (summary top-rules)
  "Build `tabulated-list-entries' rows for matrix view of SUMMARY.
Renders one column per rule in TOP-RULES."
  (seq-map
   (lambda (snap)
     (let* ((total (builder-elisp-lint-sweep--repo-total snap))
            (counts (plist-get snap :counts))
            (status (builder-elisp-lint-sweep--status-label snap))
            (cells (seq-map (lambda (r)
                              (let ((c (or (map-elt counts r) 0)))
                                (if (zerop c) "." (number-to-string c))))
                            top-rules)))
       (list snap
             (vconcat (append (list (or (plist-get snap :repo) "?")
                                    (number-to-string total))
                              cells
                              (list status))))))
   (plist-get summary :repos)))

(defun builder-elisp-lint-sweep--rules-entries (summary)
  "Build `tabulated-list-entries' rows for rule summary view of SUMMARY."
  (seq-map
   (lambda (row)
     (let* ((sample (plist-get row :sample))
            (sample-str (if sample
                            (format "%s:%d"
                                    (file-name-nondirectory
                                     (or (plist-get sample :file) ""))
                                    (or (plist-get sample :line) 0))
                          "")))
       (list row
             (vector (symbol-name (plist-get row :rule))
                     (or (plist-get row :severity) "info")
                     (if (plist-get row :fixable) "yes" "no")
                     (number-to-string (or (plist-get row :repo-count) 0))
                     (number-to-string (or (plist-get row :count) 0))
                     sample-str))))
   (plist-get summary :rules-summary)))

(defun builder-elisp-lint-sweep--render (buffer summary)
  "Render sweep SUMMARY into triage BUFFER."
  (with-current-buffer buffer
    (setq builder-elisp-lint-sweep--sweep-data summary)
    (setq header-line-format
          (format " repos:%d cached:%d errors:%d findings:%d %dms%s | [RET]inspect [f]preview [p]prompt [s]rg [t]toggle [g]refresh"
                  (or (plist-get summary :repo-count) 0)
                  (or (plist-get summary :cached-count) 0)
                  (or (plist-get summary :error-count) 0)
                  (or (plist-get summary :total-findings) 0)
                  (or (plist-get summary :elapsed-ms) 0)
                  (if (plist-get summary :rg-prefiltered) " [rg]" "")))
    (if (eq builder-elisp-lint-sweep--view-mode 'rules)
        (progn
          (setq tabulated-list-format
                [("Rule" 26 t)
                 ("Severity" 9 t)
                 ("Fixable" 8 t)
                 ("Repos" 6 t :right-align t)
                 ("Total" 7 t :right-align t)
                 ("Sample" 28 t)])
          (setq tabulated-list-entries
                (builder-elisp-lint-sweep--rules-entries summary)))
      (pcase-let ((`(,fmt . ,top-rules)
                   (builder-elisp-lint-sweep--matrix-format summary)))
        (setq tabulated-list-format fmt)
        (setq tabulated-list-entries
              (builder-elisp-lint-sweep--matrix-entries summary top-rules))))
    (tabulated-list-init-header)
    (tabulated-list-print t)))

(defun builder-elisp-lint-sweep-toggle-view ()
  "Toggle between repo-by-rule matrix and rule summary views."
  (interactive)
  (setq builder-elisp-lint-sweep--view-mode
        (if (eq builder-elisp-lint-sweep--view-mode 'matrix) 'rules 'matrix))
  (when builder-elisp-lint-sweep--sweep-data
    (builder-elisp-lint-sweep--render (current-buffer)
                                      builder-elisp-lint-sweep--sweep-data)))

(defun builder-elisp-lint-sweep-inspect ()
  "Open a detail buffer listing sample findings for the entry at point."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless id
      (user-error "No entry at point"))
    (let ((buf (get-buffer-create "*builder-lint-sweep-detail*")))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (if (eq builder-elisp-lint-sweep--view-mode 'rules)
              (let ((rule (plist-get id :rule)))
                (insert (format "Rule: %s (severity: %s, fixable: %s, total: %d)\n\n"
                                rule (plist-get id :severity)
                                (if (plist-get id :fixable) "yes" "no")
                                (plist-get id :count)))
                (seq-do
                 (lambda (snap)
                   (when-let* ((samples (map-elt (plist-get snap :samples) rule)))
                     (insert (format "== %s (%d) ==\n"
                                     (plist-get snap :repo)
                                     (or (map-elt (plist-get snap :counts) rule) 0)))
                     (seq-do
                      (lambda (s)
                        (insert (format "%s:%d: [%s] %s\n"
                                        (plist-get s :file)
                                        (or (plist-get s :line) 0)
                                        (or (plist-get s :severity) "info")
                                        (or (plist-get s :message) ""))))
                      samples)
                     (insert "\n")))
                 (plist-get builder-elisp-lint-sweep--sweep-data :repos)))
            (insert (format "Repository: %s (%s)\nHEAD: %s  Config: %s\n\n"
                            (plist-get id :repo) (plist-get id :path)
                            (or (plist-get id :head) "unknown")
                            (or (plist-get id :config-file) "none")))
            (seq-do
             (pcase-lambda (`(,rule . ,cnt))
               (insert (format "== %s (%d) ==\n" rule cnt))
               (seq-do
                (lambda (s)
                  (insert (format "%s:%d: [%s] %s\n"
                                  (plist-get s :file)
                                  (or (plist-get s :line) 0)
                                  (or (plist-get s :severity) "info")
                                  (or (plist-get s :message) ""))))
                (map-elt (plist-get id :samples) rule))
               (insert "\n"))
             (plist-get id :counts)))
          (goto-char (point-min)))
        (compilation-minor-mode 1)
        (view-mode 1))
      (display-buffer buf))))

(defun builder-elisp-lint-sweep-prompt-at-point ()
  "Generate and copy a scoped fix prompt for the repository at point."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless id (user-error "No entry at point"))
    (when (eq builder-elisp-lint-sweep--view-mode 'rules)
      (user-error "Switch to repo matrix view (`t') to generate a repo prompt"))
    (let* ((prompt (builder-elisp-lint-sweep-generate-prompt id))
           (res (builder-elisp-lint-sweep-dispatch-prompt
                 prompt :title (plist-get id :repo) :copy t)))
      (display-buffer (plist-get res :buffer))
      (message "Copied fix prompt for %s to kill ring" (plist-get id :repo)))))

(defun builder-elisp-lint-sweep-preview-at-point ()
  "Run a dry-run autofix preview for the repository at point."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (unless id (user-error "No entry at point"))
    (when (eq builder-elisp-lint-sweep--view-mode 'rules)
      (user-error "Switch to repo matrix view (`t') to preview repo autofixes"))
    (let ((path (plist-get id :path))
          (repo (plist-get id :repo))
          (fixable (plist-get id :fixable-rules)))
      (unless fixable
        (user-error "No autofixable findings recorded for %s" repo))
      (message "Computing dry-run autofix preview for %s..." repo)
      (builder-elisp-lint-sweep-preview-fix-async
       path fixable
       (lambda (res)
         (let ((buf (get-buffer-create
                     (format "*builder-lint-preview: %s*" repo))))
           (with-current-buffer buf
             (let ((inhibit-read-only t))
               (erase-buffer)
               (insert (format "Dry-run autofix preview for %s (applied: %d, edits: %d)\n\n"
                               repo
                               (or (plist-get res :applied) 0)
                               (or (plist-get res :edit_count) 0)))
               (insert (let ((p (plist-get res :preview)))
                         (if (and (stringp p) (not (string-empty-p p)))
                             p
                           "No deterministic autofix edits proposed.")))
               (goto-char (point-min)))
             (diff-mode)
             (view-mode 1))
           (display-buffer buf)))))))

(defun builder-elisp-lint-sweep-grep (&optional pattern)
  "Search PATTERN across active sweep repos via `grepx-multi-grep'."
  (interactive
   (list (read-string "Multi-repo rg pattern: " (thing-at-point 'symbol))))
  (unless (fboundp 'grepx-multi-grep)
    (user-error "`grepx-multi' is not loaded; load grepx-multi.el first"))
  (unless builder-elisp-lint-sweep--active-repos
    (user-error "No repositories configured in this sweep buffer"))
  (grepx-multi-grep pattern builder-elisp-lint-sweep--active-repos
                    :exclude-dirs builder-elisp-lint-sweep-excluded-dirs))

(defun builder-elisp-lint-sweep-refresh (&optional force)
  "Re-run the lint sweep for the active triage buffer.
With prefix argument FORCE, bypass cached snapshots."
  (interactive "P")
  (let ((buf (current-buffer))
        (repos builder-elisp-lint-sweep--active-repos)
        (rules builder-elisp-lint-sweep--active-rules))
    (unless repos
      (user-error "No repositories configured in this sweep buffer"))
    (setq header-line-format (format " Sweeping %d repositories..." (length repos)))
    (builder-elisp-lint-sweep-async
     repos
     (lambda (summary)
       (when (buffer-live-p buf)
         (builder-elisp-lint-sweep--render buf summary)))
     :rules rules
     :refresh (and force t)
     :on-progress
     (lambda (_snap done total)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (setq header-line-format
                 (format " Sweeping repositories... (%d/%d)" done total))))))))

(defvar-keymap builder-elisp-lint-sweep-mode-map
  :doc "Keymap for `builder-elisp-lint-sweep-mode'."
  :parent tabulated-list-mode-map
  "RET" #'builder-elisp-lint-sweep-inspect
  "i" #'builder-elisp-lint-sweep-inspect
  "f" #'builder-elisp-lint-sweep-preview-at-point
  "p" #'builder-elisp-lint-sweep-prompt-at-point
  "s" #'builder-elisp-lint-sweep-grep
  "/" #'builder-elisp-lint-sweep-grep
  "t" #'builder-elisp-lint-sweep-toggle-view
  "g" #'builder-elisp-lint-sweep-refresh
  "q" #'quit-window)

(define-derived-mode builder-elisp-lint-sweep-mode tabulated-list-mode
  "Builder-Lint-Sweep"
  "Major mode for multi-repository Elisp lint triage."
  (setq tabulated-list-padding 1))

;;;###autoload
(defun builder-elisp-lint-sweep-dashboard (repos &optional rules)
  "Open the multi-repo Elisp lint triage matrix for REPOS.
Optional RULES restricts the sweep to listed rule ID symbols."
  (let ((buf (get-buffer-create builder-elisp-lint-sweep-buffer-name))
        (norm-repos (builder-elisp-lint-sweep-normalize-repos repos))
        (norm-rules (builder-elisp-lint-sweep--normalize-rules rules)))
    (with-current-buffer buf
      (builder-elisp-lint-sweep-mode)
      (setq builder-elisp-lint-sweep--active-repos norm-repos
            builder-elisp-lint-sweep--active-rules norm-rules)
      (builder-elisp-lint-sweep-refresh))
    (pop-to-buffer buf)))

(provide 'builder-elisp-lint-sweep)
;;; builder-elisp-lint-sweep.el ends here
