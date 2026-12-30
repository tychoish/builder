;;; builder-elisp-lint.el --- Declarative AST lint rule engine -*- lexical-binding: t; -*-

;; Author: sam kleinman <garen@tychoish.com>
;; Maintainer: sam kleinman <garen@tychoish.com>
;; Keywords: tools, lisp, convenience

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Declarative, pure-Elisp lint rule registry and runner supporting `file',
;; `form', `defun', and `ast-node' scopes.  Severable from `builder.el':
;; depends only on Emacs 29.1+ built-in libraries (`cl-lib', `map', `pcase',
;; `seq', `subr-x') with zero references to other `builder-*' modules.
;; Project configuration is loaded from `.builder-lint.eld' using `read'
;; only (never `eval').
;;
;; Supports ignore pragmas in comments:
;;   ;; builder-lint: ignore-file <rule> ... [-- reason]
;;   ;; builder-lint: ignore <rule> ... [-- reason]
;;   ;; builder-lint: ignore-next <rule> ... [-- reason]
;;
;; Rule ID `all' suppresses every rule in the pragma's scope.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'pcase)
(require 'seq)
(require 'subr-x)

(defgroup builder-elisp-lint nil
  "Declarative AST lint rules for Emacs Lisp."
  :group 'lisp
  :prefix "builder-elisp-lint-")

(defcustom builder-elisp-lint-disabled-rules nil
  "List of lint rule ID symbols disabled globally."
  :type '(repeat symbol)
  :group 'builder-elisp-lint)

(defcustom builder-elisp-lint-rule-severities nil
  "Alist mapping lint rule ID symbols to severity overrides.
Each severity must be `error', `warning', or `info'."
  :type '(alist :key-type symbol
                :value-type (choice (const error)
                                    (const warning)
                                    (const info)))
  :group 'builder-elisp-lint)

(defcustom builder-elisp-lint-rule-files nil
  "Trusted Emacs Lisp files providing additional lint rule definitions.
Loaded explicitly via `builder-elisp-lint-load-rule-files', never from
untrusted per-repository configuration."
  :type '(repeat file)
  :group 'builder-elisp-lint)

(defconst builder-elisp-lint-scopes '(file form defun ast-node)
  "Valid scopes for registered lint rules.")

(defconst builder-elisp-lint-severities '(error warning info)
  "Valid severity symbols for registered lint rules.")

(defconst builder-elisp-lint-config-file ".builder-lint.eld"
  "Filename for per-project data-only lint configuration.")

(defconst builder-elisp-lint--config-keys
  '(:disabled :severities :email-replacements :nth-allowed-sources)
  "Allowed plist keys in `.builder-lint.eld'.")

(defconst builder-elisp-lint--defun-heads
  '(defun cl-defun defmacro cl-defmacro)
  "Definition heads recognized as `defun' scope.")

(defconst builder-elisp-lint--quote-heads
  '(quote backquote function \` \, \,@)
  "Reader-expanded wrapper heads skipped when tracking call context.")

(cl-defstruct (builder-elisp-lint-rule
               (:constructor builder-elisp-lint-rule--create))
  "Metadata and callbacks for one declarative lint rule."
  id
  scope
  severity
  category
  enabled-p
  check
  fix
  doc
  examples
  pattern)

(defvar builder-elisp-lint-rules (make-hash-table :test #'eq)
  "Hash table mapping rule ID symbols to `builder-elisp-lint-rule' structs.")

;;;; Registration and introspection

(defun builder-elisp-lint--validate-rule-args
    (id scope severity category check fix doc &optional pattern)
  "Validate rule ID, SCOPE, SEVERITY, CATEGORY, CHECK, FIX, DOC, and PATTERN.
Arguments mirror `builder-elisp-define-rule'."
  (unless (and (symbolp id) id)
    (user-error "Lint rule ID must be a non-nil symbol: %S" id))
  (unless (memq scope builder-elisp-lint-scopes)
    (user-error "Invalid scope %S for rule `%s' (expected %S)"
                scope id builder-elisp-lint-scopes))
  (unless (memq severity builder-elisp-lint-severities)
    (user-error "Invalid severity %S for rule `%s' (expected %S)"
                severity id builder-elisp-lint-severities))
  (unless (and (symbolp category) category)
    (user-error "Category must be a non-nil symbol for rule `%s': %S"
                id category))
  (unless (functionp check)
    (user-error "Rule `%s' requires a :check function, got %S" id check))
  (when (and fix (not (functionp fix)))
    (user-error "Rule `%s' :fix must be nil or a function, got %S" id fix))
  (unless (stringp doc)
    (user-error "Rule `%s' requires a docstring string, got %S" id doc))
  (when (and pattern (not (stringp pattern)))
    (user-error "Rule `%s' :pattern must be nil or a string, got %S"
                id pattern)))

(cl-defun builder-elisp-define-rule
    (id &key scope (severity 'info) (category 'style)
        (enabled t) check fix doc examples pattern)
  "Register a declarative lint rule under ID in `builder-elisp-lint-rules'.
SCOPE is one of `file', `form', `defun', or `ast-node'.
SEVERITY is one of `error', `warning', or `info' (default `info').
CATEGORY is a symbol such as `style', `complexity', `correctness',
`attribution', or `api'.
CHECK is a function receiving a context plist and returning nil or a
list of finding plists (:line :message and optional :rule :severity).
FIX is an optional function receiving the context plist and returning
nil or an edit plist (:start :end :replacement :description).
DOC is a required docstring.  EXAMPLES is an optional plist with
`:bad' and `:good' lists of source code strings.
ENABLED controls whether the rule starts active (default t).
PATTERN is an optional safe superset ripgrep regex for candidate file
prefiltering."
  (builder-elisp-lint--validate-rule-args
   id scope severity category check fix doc pattern)
  (let ((rule (builder-elisp-lint-rule--create
               :id id
               :scope scope
               :severity severity
               :category category
               :enabled-p (and enabled t)
               :check check
               :fix fix
               :doc doc
               :examples examples
               :pattern pattern)))
    (setf (map-elt builder-elisp-lint-rules id) rule)
    rule))

(defun builder-elisp-lint-get-rule (id)
  "Return the registered `builder-elisp-lint-rule' for ID, or nil."
  (map-elt builder-elisp-lint-rules id))

(defun builder-elisp-lint-list-rules (&optional predicate)
  "Return registered lint rules sorted by ID name.
When PREDICATE is non-nil, keep only rules matching PREDICATE."
  (thread-last (map-values builder-elisp-lint-rules)
               (seq-filter (or predicate #'identity))
               (seq-sort (lambda (a b)
                           (string< (symbol-name (builder-elisp-lint-rule-id a))
                                    (symbol-name (builder-elisp-lint-rule-id b)))))))

(defun builder-elisp-lint-load-rule-files ()
  "Load trusted rule modules listed in `builder-elisp-lint-rule-files'."
  (seq-do (lambda (file)
            (let ((path (expand-file-name file)))
              (unless (file-readable-p path)
                (user-error "Lint rule file is not readable: %s" path))
              (load path nil t)))
          builder-elisp-lint-rule-files))

;;;; Safe configuration loader (.builder-lint.eld)

(defun builder-elisp-lint--symbol-list-p (value)
  "Return non-nil if VALUE is a proper list of symbols."
  (and (listp value)
       (seq-every-p #'symbolp value)))

(defun builder-elisp-lint--severity-alist-p (value)
  "Return non-nil if VALUE is an alist of (SYMBOL . SEVERITY)."
  (and (listp value)
       (seq-every-p (lambda (entry)
                      (and (consp entry)
                           (symbolp (car entry))
                           (memq (cdr entry) builder-elisp-lint-severities)))
                    value)))

(defun builder-elisp-lint--string-alist-p (value)
  "Return non-nil if VALUE is an alist of (STRING . STRING)."
  (and (listp value)
       (seq-every-p (lambda (entry)
                      (and (consp entry)
                           (stringp (car entry))
                           (stringp (cdr entry))))
                    value)))

;; builder-lint: ignore style-symbol-value -- plist key dispatch
(defun builder-elisp-lint--validate-config-entry (key val file)
  "Validate one KEY/VAL pair from `.builder-lint.eld' at FILE."
  (unless (memq key builder-elisp-lint--config-keys)
    (user-error "Unknown key %S in %s" key file))
  (pcase key
    (:disabled
     (unless (builder-elisp-lint--symbol-list-p val)
       (user-error "Key :disabled in %s must be a list of symbols: %S" file val)))
    (:severities
     (unless (builder-elisp-lint--severity-alist-p val)
       (user-error "Key :severities in %s must be an alist of (SYM . error|warning|info): %S"
                   file val)))
    (:email-replacements
     (unless (builder-elisp-lint--string-alist-p val)
       (user-error "Key :email-replacements in %s must be an alist of (OLD . NEW) strings: %S"
                   file val)))
    (:nth-allowed-sources
     (unless (builder-elisp-lint--symbol-list-p val)
       (user-error "Key :nth-allowed-sources in %s must be a list of symbols: %S"
                   file val)))))

(defun builder-elisp-lint--validate-config (data file)
  "Validate parsed DATA plist from config FILE."
  (unless (and (listp data) (plistp data))
    (user-error "Config %s must contain a plist of data, got %S" file data))
  (let ((cur data))
    (while cur
      (builder-elisp-lint--validate-config-entry (car cur) (cadr cur) file)
      (setq cur (cddr cur))))
  data)

(defun builder-elisp-lint-find-config (file-or-dir)
  "Locate `.builder-lint.eld' for FILE-OR-DIR, or return nil."
  (when (and (stringp file-or-dir) (not (string-empty-p file-or-dir)))
    (let ((expanded (expand-file-name file-or-dir)))
      (cond
       ((and (file-regular-p expanded)
             (equal (file-name-nondirectory expanded)
                    builder-elisp-lint-config-file))
        expanded)
       ((when-let* ((root (locate-dominating-file
                           expanded builder-elisp-lint-config-file)))
          (expand-file-name builder-elisp-lint-config-file root)))))))

(defun builder-elisp-lint-load-config (file-or-dir)
  "Load and validate `.builder-lint.eld' for FILE-OR-DIR using `read' only.
Never evaluates code.  Returns nil when no config file exists."
  (when-let* ((config-file (builder-elisp-lint-find-config file-or-dir)))
    (with-temp-buffer
      (insert-file-contents config-file)
      (goto-char (point-min))
      (with-syntax-table emacs-lisp-mode-syntax-table
        (let ((data (condition-case err
                        (read (current-buffer))
                      (error
                       (user-error "Failed to read lint config %s: %s"
                                   config-file (error-message-string err))))))
          (forward-comment most-positive-fixnum)
          (unless (eobp)
            (user-error "Config %s must contain exactly one plist form"
                        config-file))
          (builder-elisp-lint--validate-config data config-file))))))

(defun builder-elisp-lint--merge-alists (base override)
  "Merge alist OVERRIDE on top of BASE without mutating either."
  (let ((out (copy-alist base)))
    (seq-do (lambda (entry)
              (setf (map-elt out (car entry)) (cdr entry)))
            override)
    out))

(defun builder-elisp-lint-effective-config (&optional file override)
  "Return merged lint config plist for FILE with optional OVERRIDE plist."
  (let* ((project (when (and (not override) file)
                    (builder-elisp-lint-load-config file)))
         (cfg (or override project))
         (base-emails (and (boundp 'builder-elisp-lint-email-replacements)
                           builder-elisp-lint-email-replacements))
         (base-nth (if (boundp 'builder-elisp-lint-nth-allowed-sources)
                       builder-elisp-lint-nth-allowed-sources
                     '(org-heading-components syntax-ppss)))
         (ignore-tests (if (boundp 'builder-elisp-lint-nth-ignore-tests)
                           builder-elisp-lint-nth-ignore-tests
                         t)))
    (list :disabled (seq-uniq (append builder-elisp-lint-disabled-rules
                                      (plist-get cfg :disabled)))
          :severities (builder-elisp-lint--merge-alists
                       builder-elisp-lint-rule-severities
                       (plist-get cfg :severities))
          :email-replacements (builder-elisp-lint--merge-alists
                               base-emails
                               (plist-get cfg :email-replacements))
          :nth-allowed-sources (if (plist-member cfg :nth-allowed-sources)
                                   (plist-get cfg :nth-allowed-sources)
                                 base-nth)
          :nth-ignore-tests (if (plist-member cfg :nth-ignore-tests)
                                (plist-get cfg :nth-ignore-tests)
                              ignore-tests))))

;;;; Ignore pragmas

(defun builder-elisp-lint--parse-rule-tokens (text)
  "Parse rule ID symbols from pragma TEXT, stopping at `--' reason marker."
  (let* ((reason-pos (string-match "[[:space:]]--" text))
         (rule-part (if reason-pos (substring text 0 reason-pos) text)))
    (seq-map #'intern (split-string rule-part nil t))))

(defun builder-elisp-lint--parse-ignore-rules (comment)
  "Return form-level suppressed rule symbols from COMMENT above a form."
  (let (chunks)
    (when (stringp comment)
      (let ((start 0))
        (while (string-match
                "builder-lint:[[:space:]]*ignore\\([[:space:]]+\\([^\n]*\\)\\)"
                comment start)
          (setq start (match-end 0))
          (push (builder-elisp-lint--parse-rule-tokens
                 (match-string 2 comment))
                chunks))))
    (seq-uniq (apply #'append (nreverse chunks)))))

(defun builder-elisp-lint--line-has-code-p ()
  "Return non-nil when the current line contains code before comments."
  (save-excursion
    (beginning-of-line)
    (skip-chars-forward " \t")
    (not (eq (char-after) ?\;))))

(defun builder-elisp-lint--record-line-ignores (line-ignores line tokens)
  "Append TOKENS to LINE-IGNORES hash table entry for LINE."
  (setf (map-elt line-ignores line)
        (append (map-elt line-ignores line) tokens)))

(defun builder-elisp-lint--collect-buffer-ignores ()
  "Return (FILE-IGNORES . LINE-IGNORES) for the current buffer.
FILE-IGNORES is a list of symbols from `ignore-file' comments.
LINE-IGNORES is a hash table mapping line numbers to rule lists from
`ignore-next' (targeting next line) and inline `ignore' comments."
  (let ((file-chunks nil)
        (line-ignores (make-hash-table :test #'eql)))
    (save-excursion
      (goto-char (point-min))
      (with-syntax-table emacs-lisp-mode-syntax-table
        (while (re-search-forward
                "builder-lint:[[:space:]]*\\(ignore-file\\|ignore-next\\|ignore\\)[[:space:]]+\\([^\n]*\\)"
                nil t)
          (let* ((beg (match-beginning 0))
                 (end (match-end 0))
                 (kind (match-string-no-properties 1))
                 (tokens (builder-elisp-lint--parse-rule-tokens
                          (match-string-no-properties 2)))
                 (line (line-number-at-pos beg))
                 (in-comment (save-excursion
                               (nth 4 (syntax-ppss beg)))))
            (goto-char end)
            (when (and in-comment tokens)
              (cond
               ((equal kind "ignore-file")
                (push tokens file-chunks))
               ((equal kind "ignore-next")
                (builder-elisp-lint--record-line-ignores
                 line-ignores (1+ line) tokens))
               ((and (equal kind "ignore")
                     (builder-elisp-lint--line-has-code-p))
                (builder-elisp-lint--record-line-ignores
                 line-ignores line tokens))))))))
    (cons (seq-uniq (apply #'append (nreverse file-chunks)))
          line-ignores)))

(defun builder-elisp-lint--rule-ignored-p (rule-id file-ignores form-ignores line-ignores line)
  "Return non-nil if RULE-ID is suppressed at LINE.
Checks FILE-IGNORES, FORM-IGNORES, and LINE-IGNORES."
  (let ((at-line (and line-ignores (map-elt line-ignores line))))
    (or (memq 'all file-ignores)
        (memq rule-id file-ignores)
        (memq 'all form-ignores)
        (memq rule-id form-ignores)
        (memq 'all at-line)
        (memq rule-id at-line))))

;;;; Form and AST span reading

(defun builder-elisp-lint--skip-ws-and-comments ()
  "Advance point past whitespace and comments without error."
  (forward-comment most-positive-fixnum))

(defun builder-elisp-lint--read-forms ()
  "Read top-level forms from current buffer.
Each element is (LINE START END IGNORE-RULES FORM)."
  (save-excursion
    (with-syntax-table emacs-lisp-mode-syntax-table
      (goto-char (point-min))
      (let (entries done)
        (while (not done)
          (let ((comment-start (point)))
            (builder-elisp-lint--skip-ws-and-comments)
            (let* ((ignore (builder-elisp-lint--parse-ignore-rules
                            (buffer-substring-no-properties comment-start (point))))
                   (start (point))
                   (line (line-number-at-pos start))
                   (form (condition-case nil
                             (read (current-buffer))
                           (end-of-file (setq done t) nil)
                           (invalid-read-syntax (setq done t) nil)))
                   (end (point)))
              (when form
                (push (list line start end ignore form) entries)))))
        (nreverse entries)))))

(defun builder-elisp-lint--skip-reader-prefix ()
  "Skip reader macro prefix at point and return non-nil if skipped."
  (cond
   ((looking-at-p ",@") (forward-char 2) t)
   ((looking-at-p "#'") (forward-char 2) t)
   ((memq (char-after) '(?' ?` ?,)) (forward-char 1) t)
   (t nil)))

(defun builder-elisp-lint--list-child-spans (list-start)
  "Return vector of (START . END) buffer spans for elements of list at LIST-START.
Returns nil when LIST-START does not begin an ordinary `(' list or when
scanning fails."
  (save-excursion
    (goto-char list-start)
    (when (eq (char-after) ?\()
      (condition-case nil
          (let ((spans nil))
            (forward-char 1)
            (builder-elisp-lint--skip-ws-and-comments)
            (while (and (not (eobp)) (not (eq (char-after) ?\))))
              (if (and (eq (char-after) ?.)
                       (memq (char-after (1+ (point))) '(?\s ?\t ?\n ?\( ?\;)))
                  (progn
                    (forward-char 1)
                    (builder-elisp-lint--skip-ws-and-comments))
                (let ((beg (point)))
                  (forward-sexp 1)
                  (push (cons beg (point)) spans)
                  (builder-elisp-lint--skip-ws-and-comments))))
            (nreverse spans))
        (error nil)))))

(defun builder-elisp-lint--unwrap-prefix-span (pos)
  "Return the inner expression start after any reader prefix at POS."
  (save-excursion
    (goto-char pos)
    (when (builder-elisp-lint--skip-reader-prefix)
      (builder-elisp-lint--skip-ws-and-comments)
      (point))))

;;;; Context helpers

(defun builder-elisp-lint-test-file-p (file)
  "Return non-nil when FILE looks like an ERT test file."
  (when (stringp file)
    (let ((name (file-name-nondirectory file))
          (norm (replace-regexp-in-string "\\\\" "/" file)))
      (or (and (string-match-p "/test/test-" norm)
               (string-suffix-p ".el" name))
          (string-prefix-p "test-" name)
          (string-match-p "-tests?\\.el\\'" name)))))

(defun builder-elisp-lint-defun-info (form)
  "Return (SYM ARGS . BODY) when FORM defines a function or macro."
  (pcase form
    (`(,(or 'defun 'cl-defun 'defmacro 'cl-defmacro) ,sym ,args . ,rest)
     (when (and (symbolp sym) (listp rest))
       (when (stringp (car rest))
         (setq rest (cdr rest)))
       (while (and (consp (car rest))
                   (memq (car (car rest)) '(declare interactive)))
         (setq rest (cdr rest)))
       (cons sym (cons args rest))))
    (_ nil)))

;;;; Running rules

(defun builder-elisp-lint--effective-severity (rule config)
  "Return string severity for RULE under CONFIG."
  (let* ((id (builder-elisp-lint-rule-id rule))
         (override (map-elt (plist-get config :severities) id))
         (sym (or override (builder-elisp-lint-rule-severity rule))))
    (symbol-name sym)))

(defun builder-elisp-lint--rule-active-p (rule config rules-filter)
  "Return non-nil when RULE should execute under CONFIG and RULES-FILTER."
  (let ((id (builder-elisp-lint-rule-id rule)))
    (and (builder-elisp-lint-rule-enabled-p rule)
         (not (memq id (plist-get config :disabled)))
         (or (null rules-filter) (memq id rules-filter)))))

(defun builder-elisp-lint--normalize-severity (value default-sev)
  "Normalize finding severity VALUE to a string, falling back to DEFAULT-SEV."
  (cond
   ((symbolp value) (if value (symbol-name value) default-sev))
   ((stringp value) value)
   (t default-sev)))

(defun builder-elisp-lint--normalize-findings (raw rule config file default-line
                                                   file-ignores form-ignores
                                                   line-ignores)
  "Normalize RAW findings returned by RULE for FILE under CONFIG.
Uses DEFAULT-LINE when a finding lacks `:line' and filters against
FILE-IGNORES, FORM-IGNORES, and LINE-IGNORES."
  (let ((id (builder-elisp-lint-rule-id rule))
        (default-sev (builder-elisp-lint--effective-severity rule config))
        (category (builder-elisp-lint-rule-category rule))
        (fix-p (and (builder-elisp-lint-rule-fix rule) t)))
    (thread-last raw
                 (seq-keep
                  (lambda (item)
                    (let ((rid (or (plist-get item :rule) id))
                          (line (or (plist-get item :line) default-line 0))
                          (sev (builder-elisp-lint--normalize-severity
                                (plist-get item :severity) default-sev)))
                      (unless (builder-elisp-lint--rule-ignored-p
                               rid file-ignores form-ignores line-ignores line)
                        (list :line line
                              :rule rid
                              :severity sev
                              :category (or (plist-get item :category) category)
                              :message (plist-get item :message)
                              :file file
                              :fixable fix-p))))))))

(defun builder-elisp-lint--run-rules (active-rules ctx config file default-line
                                                   file-ignores form-ignores
                                                   line-ignores)
  "Execute ACTIVE-RULES with CTX for FILE under CONFIG.
Uses DEFAULT-LINE as fallback line and filters against FILE-IGNORES,
FORM-IGNORES, and LINE-IGNORES."
  (seq-mapcat
   (lambda (rule)
     (let ((id (builder-elisp-lint-rule-id rule)))
       (unless (builder-elisp-lint--rule-ignored-p
                id file-ignores form-ignores line-ignores default-line)
         (when-let* ((raw (funcall (builder-elisp-lint-rule-check rule) ctx)))
           (builder-elisp-lint--normalize-findings
            raw rule config file default-line
            file-ignores form-ignores line-ignores)))))
   active-rules))

(defun builder-elisp-lint--child-context (state head arg-idx)
  "Return updated AST walk STATE plist for child ARG-IDX under HEAD."
  (let ((in-while (or (plist-get state :in-while) (eq head 'while)))
        (in-setf (or (plist-get state :in-setf)
                     (and (memq head '(setf cl-psetf)) (= arg-idx 0))))
        (in-quote (or (plist-get state :in-quote) (eq head 'quote)))
        (in-backquote (or (plist-get state :in-backquote)
                          (memq head '(backquote \`))))
        (in-pcase-pat (or (plist-get state :in-pcase-pat)
                          (and (memq head '(pcase-let pcase-let*))
                               (= arg-idx 0))
                          (and (eq head 'pcase) (>= arg-idx 1)))))
    (list :in-while in-while
          :in-setf in-setf
          :in-quote in-quote
          :in-backquote in-backquote
          :in-pcase-pat in-pcase-pat)))

(defun builder-elisp-lint--walk-ast (form span state ast-rules ctx-base visit)
  "Walk FORM with buffer SPAN and STATE, calling VISIT on each cons node.
CTX-BASE holds file/buffer/config/sym/defun-body/test-file-p metadata.
AST-RULES is used only to decide whether to continue descending."
  (when (and ast-rules (consp form))
    (let* ((start (car-safe span))
           (end (cdr-safe span))
           (head (car form))
           (line (if start (line-number-at-pos start) (plist-get ctx-base :line)))
           (ctx (append
                 (list :form form
                       :form-start start
                       :form-end end
                       :line line
                       :head head
                       :parent (plist-get state :parent)
                       :in-while (plist-get state :in-while)
                       :in-setf (plist-get state :in-setf)
                       :in-quote (plist-get state :in-quote)
                       :in-backquote (plist-get state :in-backquote)
                       :in-pcase-pat (plist-get state :in-pcase-pat))
                 ctx-base)))
      (funcall visit ctx)
      (unless (and (eq head 'quote) (not (plist-get state :in-backquote)))
        (builder-elisp-lint--walk-children
         form start state ast-rules ctx-base visit)))))

(defun builder-elisp-lint--walk-prefix-child (form list-start state ast-rules
                                                   ctx-base visit)
  "Walk reader-prefixed child of FORM at LIST-START.
Threads STATE, AST-RULES, CTX-BASE, and VISIT; returns non-nil if handled."
  (when-let* ((_ list-start)
              (_ (memq (car form) '(quote backquote function \` \, \,@)))
              (_ (= (safe-length form) 2))
              (inner-start (builder-elisp-lint--unwrap-prefix-span list-start)))
    (let ((inner-end (save-excursion
                       (goto-char inner-start)
                       (ignore-errors (forward-sexp 1) (point))))
          (next-state (append (list :parent form)
                              (builder-elisp-lint--child-context
                               state (car form) 0))))
      (when (consp (cadr form))
        (builder-elisp-lint--walk-ast
         (cadr form) (cons inner-start inner-end)
         next-state ast-rules ctx-base visit))
      t)))

(defun builder-elisp-lint--walk-pcase-arm (arm cspan state ast-rules ctx-base
                                               visit)
  "Walk a `pcase' ARM at CSPAN with pattern and body contexts.
Threads STATE, AST-RULES, CTX-BASE, and VISIT."
  (let* ((arm-spans (and (car-safe cspan)
                         (builder-elisp-lint--list-child-spans (car cspan))))
         (base-while (plist-get state :in-while))
         (pat-state (list :parent arm :in-while base-while
                          :in-setf nil :in-quote nil
                          :in-backquote nil :in-pcase-pat t))
         (body-state (list :parent arm :in-while base-while
                           :in-setf nil :in-quote nil
                           :in-backquote nil :in-pcase-pat nil))
         (bidx 1)
         (bcur (cdr arm)))
    (when (consp (car arm))
      (builder-elisp-lint--walk-ast
       (car arm) (car-safe arm-spans) pat-state ast-rules ctx-base visit))
    (while (consp bcur)
      (when (consp (car bcur))
        (builder-elisp-lint--walk-ast
         (car bcur) (and arm-spans (nth bidx arm-spans))
         body-state ast-rules ctx-base visit))
      (setq bidx (1+ bidx))
      (setq bcur (cdr bcur)))))

(defun builder-elisp-lint--walk-head-sym-p (idx head)
  "Return non-nil when child IDX of HEAD is a symbol in operator position."
  (and (zerop idx) (symbolp head)))

(defun builder-elisp-lint--walk-children (form list-start state ast-rules ctx-base visit)
  "Descend into FORM's children starting at LIST-START.
Threads STATE, AST-RULES, CTX-BASE, and VISIT with synchronized spans."
  (let* ((head (car form))
         (child-spans (and list-start
                           (builder-elisp-lint--list-child-spans list-start)))
         (idx 0)
         (cur (unless (builder-elisp-lint--walk-prefix-child
                       form list-start state ast-rules ctx-base visit)
                form)))
    (while (consp cur)
      (let* ((child (car cur))
             (cspan (and child-spans (nth idx child-spans)))
             (arg-idx (if (symbolp head) (1- idx) idx))
             (next-state
              (if (zerop idx)
                  (append (list :parent form) state)
                (append (list :parent form)
                        (builder-elisp-lint--child-context
                         state head (max 0 arg-idx))))))
        (cond
         ((or (not (consp child))
              (builder-elisp-lint--walk-head-sym-p idx head))
          nil)
         ((and (eq head 'pcase) (> idx 1))
          (builder-elisp-lint--walk-pcase-arm
           child cspan state ast-rules ctx-base visit))
         (t
          (builder-elisp-lint--walk-ast
           child cspan next-state ast-rules ctx-base visit))))
      (setq idx (1+ idx))
      (setq cur (cdr cur)))))

(defun builder-elisp-lint--collect-by-scope (active-rules)
  "Partition ACTIVE-RULES into an alist keyed by scope symbol."
  (let (file-r form-r defun-r ast-r)
    (seq-do (lambda (rule)
              (pcase (builder-elisp-lint-rule-scope rule)
                ('file (push rule file-r))
                ('form (push rule form-r))
                ('defun (push rule defun-r))
                ('ast-node (push rule ast-r))))
            active-rules)
    (list (cons 'file (nreverse file-r))
          (cons 'form (nreverse form-r))
          (cons 'defun (nreverse defun-r))
          (cons 'ast-node (nreverse ast-r)))))

(cl-defun builder-elisp-lint-buffer (buffer &key file config rules)
  "Run registered lint rules over BUFFER and return structured findings.
FILE overrides the filename (defaults to BUFFER's visited filename).
CONFIG overrides `.builder-lint.eld'.  RULES restricts execution to
listed rule ID symbols."
  (with-current-buffer buffer
    (let* ((eff-file (or file (buffer-file-name buffer)))
           (eff-config (builder-elisp-lint-effective-config eff-file config))
           (test-p (builder-elisp-lint-test-file-p eff-file))
           (active (builder-elisp-lint-list-rules
                    (lambda (r) (builder-elisp-lint--rule-active-p
                                 r eff-config rules))))
           (scoped (builder-elisp-lint--collect-by-scope active))
           (file-rules (map-elt scoped 'file))
           (form-rules (map-elt scoped 'form))
           (defun-rules (map-elt scoped 'defun))
           (ast-rules (map-elt scoped 'ast-node))
           (findings nil))
      (pcase-let ((`(,file-ignores . ,line-ignores)
                   (builder-elisp-lint--collect-buffer-ignores)))
        (when file-rules
          (let ((ctx (list :file eff-file
                           :buffer buffer
                           :line 1
                           :config eff-config
                           :test-file-p test-p)))
            (setq findings
                  (append findings
                          (builder-elisp-lint--run-rules
                           file-rules ctx eff-config eff-file 1
                           file-ignores nil line-ignores)))))
        (when (or form-rules defun-rules ast-rules)
          (seq-do
           (pcase-lambda (`(,line ,start ,end ,form-ignores ,form))
             (let* ((info (builder-elisp-lint-defun-info form))
                    (sym (car-safe info))
                    (body (cddr info))
                    (form-ctx (list :file eff-file
                                    :buffer buffer
                                    :line line
                                    :config eff-config
                                    :form form
                                    :form-start start
                                    :form-end end
                                    :sym sym
                                    :test-file-p test-p)))
               (when form-rules
                 (setq findings
                       (append findings
                               (builder-elisp-lint--run-rules
                                form-rules form-ctx eff-config eff-file line
                                file-ignores form-ignores line-ignores))))
               (when (and defun-rules info)
                 (let ((dctx (append (list :args (cadr info) :body body)
                                     form-ctx)))
                   (setq findings
                         (append findings
                                 (builder-elisp-lint--run-rules
                                  defun-rules dctx eff-config eff-file line
                                  file-ignores form-ignores line-ignores)))))
               (when ast-rules
                 (let ((ctx-base (list :file eff-file
                                       :buffer buffer
                                       :line line
                                       :config eff-config
                                       :sym sym
                                       :defun-body body
                                       :test-file-p test-p)))
                   (builder-elisp-lint--walk-ast
                    form (cons start end) nil ast-rules ctx-base
                    (lambda (node-ctx)
                      (let ((found (builder-elisp-lint--run-rules
                                    ast-rules node-ctx eff-config eff-file
                                    (plist-get node-ctx :line)
                                    file-ignores form-ignores line-ignores)))
                        (when found
                          (setq findings (append findings found))))))))))
           (builder-elisp-lint--read-forms))))
      findings)))

(cl-defun builder-elisp-lint-file-findings (file-or-buffer &key config rules)
  "Run registered lint rules on FILE-OR-BUFFER.
Accepts a file path or live buffer.  CONFIG and RULES match
`builder-elisp-lint-buffer'."
  (if (bufferp file-or-buffer)
      (builder-elisp-lint-buffer file-or-buffer :config config :rules rules)
    (let ((expanded (expand-file-name file-or-buffer)))
      (with-temp-buffer
        (insert-file-contents expanded)
        (delay-mode-hooks (emacs-lisp-mode))
        (builder-elisp-lint-buffer
         (current-buffer) :file expanded :config config :rules rules)))))

;;;; Autofix engine

(defun builder-elisp-lint--edit-items (raw)
  "Normalize RAW edit return value into a list of edit plists."
  (cond
   ((null raw) nil)
   ((keywordp (car-safe raw)) (list raw))
   ((listp raw) raw)
   (t nil)))

(defun builder-elisp-lint--normalize-edits (raw rule file)
  "Normalize RAW edit descriptor(s) from RULE on FILE into a list."
  (let ((items (builder-elisp-lint--edit-items raw))
        (id (symbol-name (builder-elisp-lint-rule-id rule))))
    (thread-last items
                 (seq-filter (lambda (e)
                               (and (listp e)
                                    (integerp (plist-get e :start))
                                    (integerp (plist-get e :end))
                                    (stringp (plist-get e :replacement)))))
                 (seq-map (lambda (e)
                            (let ((s (plist-get e :start))
                                  (end (plist-get e :end)))
                              (list :file file
                                    :rule id
                                    :start s
                                    :end end
                                    :line (or (plist-get e :line)
                                              (line-number-at-pos s))
                                    :old (buffer-substring-no-properties s end)
                                    :replacement (plist-get e :replacement)
                                    :description (or (plist-get e :description)
                                                     (format "Fix %s" id)))))))))

(defun builder-elisp-lint--run-fix-rules (rules ctx file line file-ignores
                                                form-ignores line-ignores)
  "Collect normalized fix edits from RULES for CTX in FILE at LINE.
Skips rules matched by FILE-IGNORES, FORM-IGNORES, or LINE-IGNORES."
  (seq-mapcat
   (lambda (rule)
     (unless (builder-elisp-lint--rule-ignored-p
              (builder-elisp-lint-rule-id rule)
              file-ignores form-ignores line-ignores line)
       (when-let* ((raw (funcall (builder-elisp-lint-rule-fix rule) ctx)))
         (builder-elisp-lint--normalize-edits raw rule file))))
   rules))

(defun builder-elisp-lint--collect-fix-edits (buffer file eff-config rules)
  "Collect normalized fix edits for BUFFER (path FILE).
Applies EFF-CONFIG and active RULES."
  (with-current-buffer buffer
    (let* ((test-p (builder-elisp-lint-test-file-p file))
           (active (builder-elisp-lint-list-rules
                    (lambda (r)
                      (and (builder-elisp-lint-rule-fix r)
                           (builder-elisp-lint--rule-active-p r eff-config rules)))))
           (scoped (builder-elisp-lint--collect-by-scope active))
           (file-rules (map-elt scoped 'file))
           (form-rules (map-elt scoped 'form))
           (defun-rules (map-elt scoped 'defun))
           (ast-rules (map-elt scoped 'ast-node))
           (edits nil))
      (pcase-let ((`(,file-ignores . ,line-ignores)
                   (builder-elisp-lint--collect-buffer-ignores)))
        (when file-rules
          (let ((ctx (list :file file :buffer buffer :line 1
                           :config eff-config :test-file-p test-p)))
            (setq edits (builder-elisp-lint--run-fix-rules
                         file-rules ctx file 1 file-ignores nil line-ignores))))
        (when (or form-rules defun-rules ast-rules)
          (seq-do
           (pcase-lambda (`(,line ,start ,end ,form-ignores ,form))
             (let* ((info (builder-elisp-lint-defun-info form))
                    (sym (car-safe info))
                    (body (cddr info))
                    (form-ctx (list :file file :buffer buffer :line line
                                    :config eff-config :form form
                                    :form-start start :form-end end
                                    :sym sym :test-file-p test-p)))
               (when form-rules
                 (setq edits (append edits
                                     (builder-elisp-lint--run-fix-rules
                                      form-rules form-ctx file line
                                      file-ignores form-ignores line-ignores))))
               (when (and defun-rules info)
                 (setq edits (append edits
                                     (builder-elisp-lint--run-fix-rules
                                      defun-rules
                                      (append (list :args (cadr info) :body body)
                                              form-ctx)
                                      file line
                                      file-ignores form-ignores line-ignores))))
               (when ast-rules
                 (builder-elisp-lint--walk-ast
                  form (cons start end) nil ast-rules
                  (list :file file :buffer buffer :line line
                        :config eff-config :sym sym
                        :defun-body body :test-file-p test-p)
                  (lambda (node-ctx)
                    (when-let* ((found (builder-elisp-lint--run-fix-rules
                                        ast-rules node-ctx file
                                        (plist-get node-ctx :line)
                                        file-ignores form-ignores line-ignores)))
                      (setq edits (append edits found))))))))
           (builder-elisp-lint--read-forms))))
      edits)))

(defun builder-elisp-lint--partition-edits (edits)
  "Sort EDITS descending by :start and split overlaps.
Returns (ACCEPTED . SKIPPED)."
  (let* ((sorted (seq-sort (lambda (a b)
                             (let ((sa (plist-get a :start))
                                   (sb (plist-get b :start)))
                               (if (= sa sb)
                                   (> (plist-get a :end) (plist-get b :end))
                                 (> sa sb))))
                           edits))
         (min-start most-positive-fixnum)
         accepted
         skipped)
    (seq-do (lambda (edit)
              (let ((s (plist-get edit :start))
                    (e (plist-get edit :end)))
                (if (and (>= s 1) (<= s e) (<= e min-start))
                    (progn
                      (setq min-start s)
                      (push edit accepted))
                  (push (plist-put (copy-sequence edit)
                                   :reason "Overlaps another edit")
                        skipped))))
            sorted)
    (cons (nreverse accepted) (nreverse skipped))))

(defun builder-elisp-lint--format-edit-preview (edits)
  "Format EDITS into a compact unified-style preview string."
  (mapconcat (lambda (e)
               (format "%s:%d [%s] %s\n- %s\n+ %s"
                       (or (plist-get e :file) "<buffer>")
                       (plist-get e :line)
                       (plist-get e :rule)
                       (plist-get e :description)
                       (plist-get e :old)
                       (plist-get e :replacement)))
             edits "\n\n"))

(defun builder-elisp-lint--apply-edits-to-string (text edits)
  "Apply non-overlapping bottom-up EDITS to TEXT and verify parens.
Returns (OK . RESULT-OR-ERROR)."
  (with-temp-buffer
    (insert text)
    (delay-mode-hooks (emacs-lisp-mode))
    (seq-do (lambda (edit)
              (let ((s (plist-get edit :start))
                    (e (plist-get edit :end)))
                (when (and (>= s (point-min)) (<= e (point-max)))
                  (delete-region s e)
                  (goto-char s)
                  (insert (plist-get edit :replacement)))))
            edits)
    (condition-case err
        (progn
          (goto-char (point-min))
          (check-parens)
          (cons t (buffer-string)))
      (error (cons nil (error-message-string err))))))

(defun builder-elisp-lint--write-fixed-target (target file is-buf text)
  "Write fixed TEXT back to TARGET (live buffer when IS-BUF) or FILE."
  (if is-buf
      (with-current-buffer target
        (let ((pos (point)))
          (erase-buffer)
          (insert text)
          (goto-char (min pos (point-max)))))
    (with-temp-file file
      (insert text))))

(defun builder-elisp-lint--fix-one-target (target rules config dry-run)
  "Run autofix on a single file path or live buffer TARGET.
Applies RULES under CONFIG; when DRY-RUN is non-nil, leaves TARGET
unchanged.  Returns a plist (:file :edits :skipped :error)."
  (let* ((is-buf (bufferp target))
         (file (if is-buf (buffer-file-name target) (expand-file-name target)))
         (eff-config (builder-elisp-lint-effective-config file config))
         (orig-text (if is-buf
                        (with-current-buffer target (buffer-string))
                      (with-temp-buffer
                        (insert-file-contents file)
                        (buffer-string))))
         (buf (generate-new-buffer " *builder-lint-fix*")))
    (unwind-protect
        (cl-block fix-target
          (with-current-buffer buf
            (insert orig-text)
            (delay-mode-hooks (emacs-lisp-mode))
            (when-let* ((paren-err (condition-case err
                                       (progn (goto-char (point-min))
                                              (check-parens) nil)
                                     (error (error-message-string err)))))
              (cl-return-from fix-target
                (list :file file :edits nil :skipped nil
                      :error (format "Unbalanced parens: %s" paren-err))))
            (pcase-let* ((raw (builder-elisp-lint--collect-fix-edits
                               buf file eff-config rules))
                         (`(,accepted . ,skipped)
                          (builder-elisp-lint--partition-edits raw)))
              (when (null accepted)
                (cl-return-from fix-target
                  (list :file file :edits nil :skipped skipped :error nil)))
              (pcase-let ((`(,ok . ,result)
                           (builder-elisp-lint--apply-edits-to-string
                            orig-text accepted)))
                (unless ok
                  (cl-return-from fix-target
                    (list :file file :edits nil :skipped skipped
                          :error (format "Autofix broke parens: %s" result))))
                (unless dry-run
                  (builder-elisp-lint--write-fixed-target
                   target file is-buf result))
                (list :file file :edits accepted
                      :skipped skipped :error nil)))))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(defun builder-elisp-lint--resolve-fix-targets (target files)
  "Resolve TARGET and optional FILES list into files or a buffer."
  (cond
   ((bufferp target) (list target))
   ((and (stringp target) (file-directory-p target))
    (let ((root (file-name-as-directory (expand-file-name target))))
      (if files
          (seq-map (lambda (f) (expand-file-name f root)) files)
        (directory-files root t "\\`[^.#].*\\.el\\'"))))
   ((stringp target) (list (expand-file-name target)))
   (t (user-error "Invalid lint fix target: %S" target))))

(cl-defun builder-elisp-lint-fix (target &key files rules config (dry-run t))
  "Compute and optionally apply safe lint autofixes on TARGET.
TARGET may be a file path, directory path, or live buffer.
FILES restricts directory runs to the listed paths.  RULES restricts
execution to listed rule ID symbols.  CONFIG overrides
`.builder-lint.eld'.  DRY-RUN defaults to t (no files modified).
Returns a JSON-serializable summary plist."
  (let* ((targets (builder-elisp-lint--resolve-fix-targets target files))
         (norm-rules (when rules
                       (seq-map (lambda (r) (if (stringp r) (intern r) r))
                                rules)))
         all-edits
         all-skipped
         all-errors
         processed)
    (seq-do (lambda (item)
              (let ((res (builder-elisp-lint--fix-one-target
                          item norm-rules config dry-run)))
                (push (or (plist-get res :file)
                          (and (bufferp item) (buffer-name item)))
                      processed)
                (setq all-edits (append all-edits (plist-get res :edits)))
                (setq all-skipped (append all-skipped (plist-get res :skipped)))
                (when-let* ((err (plist-get res :error)))
                  (push (list :file (plist-get res :file) :error err)
                        all-errors))))
            targets)
    (list :status (if all-errors "error" "ok")
          :dry_run (if dry-run t :json-false)
          :files (vconcat (nreverse processed))
          :edit_count (length all-edits)
          :applied (if dry-run 0 (length all-edits))
          :edits (vconcat all-edits)
          :skipped_edits (vconcat all-skipped)
          :errors (vconcat (nreverse all-errors))
          :preview (builder-elisp-lint--format-edit-preview all-edits))))

(provide 'builder-elisp-lint)
;;; builder-elisp-lint.el ends here
