;;; builder-elisp-lint-rules.el --- Built-in AST lint rules -*- lexical-binding: t; -*-

;; Author: sam kleinman <garen@tychoish.com>
;; Maintainer: sam kleinman <garen@tychoish.com>
;; Keywords: tools, lisp, convenience

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;; Built-in declarative lint rules registered into `builder-elisp-lint-rules'.
;; Severable from `builder.el': depends only on Emacs 29.1+ built-in
;; libraries and `builder-elisp-lint'.  Covers the static gating rules
;; (`alias-order', `docstrings-wide') and complexity/style AST rules.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'pcase)
(require 'seq)
(require 'subr-x)
(require 'builder-elisp-lint)

(defcustom builder-elisp-max-nesting-depth 4
  "Maximum recommended control-flow nesting depth inside a function."
  :type 'integer
  :group 'builder-elisp-lint)

(defcustom builder-elisp-max-boolean-depth 2
  "Maximum recommended nesting depth of `and'/`or'/`not' in a guard."
  :type 'integer
  :group 'builder-elisp-lint)

(defcustom builder-elisp-max-boolean-clauses 4
  "Maximum recommended operand count in one `and'/`or' guard expression."
  :type 'integer
  :group 'builder-elisp-lint)

(defcustom builder-elisp-max-cyclomatic-branches 12
  "Maximum recommended decision branches in a single function."
  :type 'integer
  :group 'builder-elisp-lint)

(defcustom builder-elisp-lint-complexity-severity 'warning
  "Severity emitted by complexity and style lint checks.
Set to `error' to fail `builder-elisp-check-package' on violations."
  :type '(choice (const warning) (const error))
  :group 'builder-elisp-lint)

(defcustom builder-elisp-lint-email-replacements nil
  "Alist mapping outdated author/maintainer emails to replacements.
Each entry is (OLD-EMAIL . NEW-EMAIL).  Defaults to nil so public
packages remain generic; configure per repo in `.builder-lint.eld'."
  :type '(alist :key-type string :value-type string)
  :group 'builder-elisp-lint)

(defcustom builder-elisp-lint-nth-allowed-sources
  '(org-heading-components syntax-ppss)
  "Emacs stdlib functions whose fixed-tuple returns may use literal `nth'.
Only functions lacking named accessors belong here."
  :type '(repeat symbol)
  :group 'builder-elisp-lint)

(defcustom builder-elisp-lint-nth-ignore-tests t
  "Non-nil means `style-positional-nth' skips test files."
  :type 'boolean
  :group 'builder-elisp-lint)

(defconst builder-elisp-lint--control-flow-heads
  '(if when unless cond pcase pcase-let pcase-let* when-let when-let*
       if-let if-let* while dolist dotimes condition-case catch cl-case)
  "Special forms and macros counted toward control-flow nesting depth.")

(defconst builder-elisp-lint--transparent-root-heads
  '(let let* with-current-buffer save-excursion save-restriction
        unwind-protect progn)
  "Outer wrapper forms exempt from root-level control-flow depth counting.")

(defconst builder-elisp-lint--banned-cl-forms
  '(cl-flet cl-labels cl-loop cl-some cl-every cl-find-if
            cl-remove-if cl-remove-if-not cl-reduce)
  "Disallowed `cl-lib' forms under repo Elisp style guidelines.")

(defconst builder-elisp-lint--complexity-rule-ids
  '(max-nesting-depth
    cyclomatic-branches
    boolean-complexity
    complex-let-binding
    style-if-without-else
    style-deprecated-let
    style-banned-cl
    style-gethash
    style-append-in-loop)
  "Rule IDs governed by `builder-elisp-lint-complexity-severity'.")

;;;; Shared AST metric helpers

(defun builder-elisp-lint--code-node-p (ctx)
  "Return non-nil when AST node CTX represents executable code."
  (and (not (plist-get ctx :in-quote))
       (not (plist-get ctx :in-pcase-pat))
       (symbolp (plist-get ctx :head))))

(defun builder-elisp-lint--list-max (items fn)
  "Return the maximum integer returned by FN across proper/dotted ITEMS."
  (let ((best 0)
        (cur items))
    (while (consp cur)
      (setq best (max best (funcall fn (car cur))))
      (setq cur (cdr cur)))
    (if cur
        (max best (funcall fn cur))
      best)))

(defun builder-elisp-lint--ast-max-depth (form &optional depth root-p)
  "Return maximum control-flow nesting depth inside FORM.
DEPTH is the enclosing control-flow level; ROOT-P exempts outer
binding wrappers from adding depth."
  (let ((d (or depth 0)))
    (cond
     ((or (not (consp form)) (eq (car form) 'quote))
      d)
     ((memq (car form) builder-elisp-lint--control-flow-heads)
      (builder-elisp-lint--list-max
       (cdr form)
       (lambda (sub) (builder-elisp-lint--ast-max-depth sub (1+ d) nil))))
     ((and root-p (memq (car form) builder-elisp-lint--transparent-root-heads))
      (builder-elisp-lint--list-max
       (cdr form)
       (lambda (sub) (builder-elisp-lint--ast-max-depth sub d t))))
     (t
      (builder-elisp-lint--list-max
       (cdr form)
       (lambda (sub) (builder-elisp-lint--ast-max-depth sub d nil)))))))

(defun builder-elisp-lint--ast-boolean-metrics (expr)
  "Return (DEPTH . MAX-CLAUSES) for boolean expression EXPR."
  (if (or (not (consp expr)) (eq (car expr) 'quote))
      (cons 0 0)
    (let ((head (car expr))
          (tail (cdr expr)))
      (if (memq head '(and or not))
          (let ((sub-depth 0)
                (max-clauses (if (memq head '(and or)) (safe-length tail) 0))
                (cur tail))
            (while (consp cur)
              (pcase-let ((`(,cd . ,cc)
                           (builder-elisp-lint--ast-boolean-metrics (car cur))))
                (setq sub-depth (max sub-depth cd))
                (setq max-clauses (max max-clauses cc)))
              (setq cur (cdr cur)))
            (cons (1+ sub-depth) max-clauses))
        (cons 0 0)))))

(defun builder-elisp-lint--ast-if-depth (form)
  "Return maximum nested `if' depth inside FORM."
  (cond
   ((or (not (consp form)) (eq (car form) 'quote)) 0)
   ((eq (car form) 'if)
    (1+ (builder-elisp-lint--list-max
         (cdr form) #'builder-elisp-lint--ast-if-depth)))
   (t
    (builder-elisp-lint--list-max
     (cdr form) #'builder-elisp-lint--ast-if-depth))))

(defun builder-elisp-lint--ast-has-complex-rhs-p (form)
  "Return non-nil if binding initializer FORM contains branching or loops."
  (when (and (consp form) (not (eq (car form) 'quote)))
    (or (memq (car form) '(cond pcase while dolist seq-do))
        (>= (builder-elisp-lint--ast-if-depth form) 2)
        (let ((cur (cdr form))
              (hit nil))
          (while (and (consp cur) (not hit))
            (setq hit (builder-elisp-lint--ast-has-complex-rhs-p (car cur)))
            (setq cur (cdr cur)))
          hit))))

(defun builder-elisp-lint--ast-form-branches (head form)
  "Count decision branches contributed directly by HEAD in FORM."
  (pcase head
    ((or 'if 'when 'unless 'while 'condition-case) 1)
    ((or 'cond 'pcase 'cl-case)
     (let ((n 0)
           (arms (if (eq head 'cond) (cdr form) (cddr form))))
       (when (listp arms)
         (seq-do (lambda (arm)
                   (when (and (consp arm) (not (memq (car arm) '(t _))))
                     (setq n (1+ n))))
                 arms))
       n))
    (_ 0)))

(defun builder-elisp-lint--ast-branch-count (form)
  "Count control-flow decision branches in FORM."
  (if (or (not (consp form)) (eq (car form) 'quote))
      0
    (let ((head (car form))
          (sub 0)
          (cur (if (consp (car form)) form (cdr form))))
      (while (consp cur)
        (setq sub (+ sub (builder-elisp-lint--ast-branch-count (car cur))))
        (setq cur (cdr cur)))
      (+ (builder-elisp-lint--ast-form-branches head form) sub))))

(defun builder-elisp-lint--check-guard (expr line sym)
  "Return boolean-complexity finding if EXPR at LINE in SYM exceeds limits."
  (pcase-let ((`(,bdepth . ,bclauses)
               (builder-elisp-lint--ast-boolean-metrics expr)))
    (when (or (> bdepth builder-elisp-max-boolean-depth)
              (> bclauses builder-elisp-max-boolean-clauses))
      (list (list :line line
                  :message (format "Guard in `%s' has boolean depth %d and %d clauses (consider extracting a `-p' predicate)"
                                   sym bdepth bclauses))))))

(defun builder-elisp-lint--quoted-or-sym (form)
  "Extract symbol from quoted FORM or plain symbol FORM."
  (cond
   ((and (consp form) (eq (car form) 'quote)) (cadr form))
   ((symbolp form) form)
   (t nil)))

;;;; Static gating checks (reused by builder-elisp.el)

(defun builder-elisp-lint--check-alias-order-buffer (buffer)
  "Return alias-order findings for BUFFER."
  (let (defcustoms findings)
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (let ((form nil)
              (line 0))
          (while (progn
                   (forward-comment most-positive-fixnum)
                   (setq line (line-number-at-pos))
                   (setq form (ignore-errors (read (current-buffer)))))
            (pcase form
              (`(defcustom ,sym . ,_)
               (push sym defcustoms))
              (`(defvaralias ,alias ,referent . ,_)
               (let ((ref-sym (builder-elisp-lint--quoted-or-sym referent))
                     (alias-sym (builder-elisp-lint--quoted-or-sym alias)))
                 (when (and ref-sym (memq ref-sym defcustoms))
                   (push (list :line line
                               :message (format "Alias `%s' should be declared before referent defcustom `%s'"
                                                alias-sym ref-sym))
                         findings)))))))))
    (nreverse findings)))

(defun builder-elisp-lint--check-docstring-text (type sym doc line limit)
  "Return docstring width findings for TYPE SYM's DOC at LINE over LIMIT."
  (let (out)
    (when (stringp doc)
      (seq-do-indexed
       (lambda (doc-line idx)
         (when (> (length doc-line) limit)
           (push (list :line line
                       :message
                       (if (zerop idx)
                           (format "Docstring first line for `%s' exceeds %d characters (%d chars)"
                                   sym limit (length doc-line))
                         (format "%s `%s' docstring line %d exceeds %d characters (%d chars)"
                                 (capitalize (symbol-name type))
                                 sym (1+ idx) limit (length doc-line))))
                 out)))
       (split-string doc "\n")))
    (nreverse out)))

(defun builder-elisp-lint--check-docstrings-buffer (buffer &optional max-col)
  "Return docstrings-wide findings for BUFFER with line limit MAX-COL."
  (let ((limit (or max-col 80))
        findings)
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (let ((form nil)
              (line 0))
          (while (progn
                   (forward-comment most-positive-fixnum)
                   (setq line (line-number-at-pos))
                   (setq form (ignore-errors (read (current-buffer)))))
            (pcase form
              (`(,(and type (or 'defcustom 'defvar 'defun 'defmacro
                                'cl-defun 'cl-defmacro))
                 ,sym . ,_)
               (when-let* ((hits (builder-elisp-lint--check-docstring-text
                                  type sym (car-safe (cdddr form)) line limit)))
                 (setq findings (nconc (nreverse hits) findings)))))))))
    (nreverse findings)))

;;;; Rule definitions: static gating rules

(builder-elisp-define-rule
 'alias-order
 :scope 'file
 :severity 'error
 :category 'correctness
 :pattern "\\bdefvaralias\\b"
 :doc "Ensure `defvaralias' declarations precede their `defcustom' referents."
 :check (lambda (ctx)
          (builder-elisp-lint--check-alias-order-buffer
           (plist-get ctx :buffer)))
 :examples (list :bad '("(defcustom foo-new 1 \"Doc.\")\n(defvaralias 'foo-old 'foo-new)")
                 :good '("(defvaralias 'foo-old 'foo-new)\n(defcustom foo-new 1 \"Doc.\")")))

(builder-elisp-define-rule
 'docstrings-wide
 :scope 'file
 :severity 'error
 :category 'style
 :doc "Ensure every line of every docstring fits within 80 columns."
 :check (lambda (ctx)
          (builder-elisp-lint--check-docstrings-buffer
           (plist-get ctx :buffer)))
 :examples (list :bad (list (format "(defun f ()\n  \"%s\"\n  1)" (make-string 85 ?x)))
                 :good '("(defun f ()\n  \"Short docstring.\"\n  1)")))

;;;; Rule definitions: complexity rules

(builder-elisp-define-rule
 'max-nesting-depth
 :scope 'defun
 :severity 'info
 :category 'complexity
 :doc "Flag functions whose control-flow nesting exceeds the configured limit."
 :check (lambda (ctx)
          (let ((depth (builder-elisp-lint--ast-max-depth
                        (cons 'progn (plist-get ctx :body)) 0 t)))
            (when (> depth builder-elisp-max-nesting-depth)
              (list (list :line (plist-get ctx :line)
                          :message (format "Function `%s' has control-flow nesting depth %d (limit %d)"
                                           (plist-get ctx :sym)
                                           depth
                                           builder-elisp-max-nesting-depth))))))
 :examples (list :bad '("(defun f (a b c d e)\n  (when a (when b (when c (when d (when e 1))))))")
                 :good '("(defun f (a b)\n  (let ((x a))\n    (when x (when b 1))))")))

(builder-elisp-define-rule
 'cyclomatic-branches
 :scope 'defun
 :severity 'info
 :category 'complexity
 :doc "Flag functions exceeding the configured decision-branch limit."
 :check (lambda (ctx)
          (let ((branches (builder-elisp-lint--ast-branch-count
                           (cons 'progn (plist-get ctx :body)))))
            (when (> branches builder-elisp-max-cyclomatic-branches)
              (list (list :line (plist-get ctx :line)
                          :message (format "Function `%s' has %d decision branches (limit %d)"
                                           (plist-get ctx :sym)
                                           branches
                                           builder-elisp-max-cyclomatic-branches))))))
 :examples (list :bad '("(defun f (x)\n  (cond ((= x 1) 1) ((= x 2) 2) ((= x 3) 3) ((= x 4) 4)\n        ((= x 5) 5) ((= x 6) 6) ((= x 7) 7) ((= x 8) 8)\n        ((= x 9) 9) ((= x 10) 10) ((= x 11) 11) ((= x 12) 12)\n        ((= x 13) 13)))")
                 :good '("(defun f (x)\n  (if x 1 2))")))

;;;; Rule definitions: migrated AST style rules

(builder-elisp-define-rule
 'boolean-complexity
 :scope 'ast-node
 :severity 'info
 :category 'complexity
 :doc "Flag deeply nested or over-long boolean guard expressions."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (plist-get ctx :sym))
            (let ((head (plist-get ctx :head))
                  (tail (cdr (plist-get ctx :form)))
                  (line (plist-get ctx :line))
                  (sym (plist-get ctx :sym)))
              (cond
               ((and (memq head '(if when unless while)) (consp tail))
                (builder-elisp-lint--check-guard (car tail) line sym))
               ((eq head 'cond)
                (seq-mapcat (lambda (arm)
                              (when (consp arm)
                                (builder-elisp-lint--check-guard
                                 (car arm) line sym)))
                            tail))))))
 :examples (list :bad '("(defun f (a b c d e)\n  (when (and a b c d e) t))")
                 :good '("(defun f (a b)\n  (when (and a b) t))")))

(builder-elisp-define-rule
 'complex-let-binding
 :scope 'ast-node
 :severity 'info
 :category 'complexity
 :doc "Flag `let'-style bindings whose initializer embeds branches or loops."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (plist-get ctx :sym)
                     (memq (plist-get ctx :head)
                           '(let let* when-let* if-let* pcase-let*)))
            (let ((bindings (car-safe (cdr (plist-get ctx :form))))
                  (line (plist-get ctx :line))
                  (sym (plist-get ctx :sym))
                  out)
              (when (listp bindings)
                (seq-do (lambda (entry)
                          (when (and (consp entry)
                                     (consp (cdr entry))
                                     (symbolp (car entry))
                                     (builder-elisp-lint--ast-has-complex-rhs-p
                                      (cadr entry)))
                            (push (list :line line
                                        :message (format "Binding `%s' in `%s' embeds multi-branch logic or loops; extract a helper"
                                                         (car entry) sym))
                                  out)))
                        bindings))
              (nreverse out))))
 :examples (list :bad '("(defun f (a b)\n  (let ((x (cond (a 1) (b 2)))) x))")
                 :good '("(defun f (a)\n  (let ((x (1+ a))) x))")))

(builder-elisp-define-rule
 'style-if-without-else
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\(if([[:space:]]|$)"
 :doc "Flag single-branch `if' forms that should use `when' or `unless'."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (eq (plist-get ctx :head) 'if)
                     (= (safe-length (cdr (plist-get ctx :form))) 2))
            (list (list :line (plist-get ctx :line)
                        :message (format "`%s' uses single-branch `if'; use `when' or `unless'"
                                         (or (plist-get ctx :sym) "form"))))))
 :examples (list :bad '("(defun f (x) (if x (message \"hi\")))")
                 :good '("(defun f (x) (when x (message \"hi\")))")))

(builder-elisp-define-rule
 'style-deprecated-let
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\b(when-let|if-let)\\b"
 :doc "Flag deprecated `when-let' and `if-let' forms lacking `*'."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (memq (plist-get ctx :head) '(when-let if-let)))
            (let ((head (plist-get ctx :head)))
              (list (list :line (plist-get ctx :line)
                          :message (format "`%s' uses deprecated `%s'; use `%s*'"
                                           (or (plist-get ctx :sym) "form")
                                           head head))))))
 :examples (list :bad '("(defun f (x) (when-let ((v x)) v))")
                 :good '("(defun f (x) (when-let* ((v x)) v))")))

(builder-elisp-define-rule
 'style-banned-cl
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\bcl-(flet|labels|loop|some|every|find-if|remove-if|remove-if-not|reduce)\\b"
 :doc "Flag disallowed `cl-lib' iteration and local-function forms."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (memq (plist-get ctx :head)
                           builder-elisp-lint--banned-cl-forms))
            (let ((head (plist-get ctx :head)))
              (list (list :line (plist-get ctx :line)
                          :message (format "`%s' uses disallowed `%s'; prefer `seq' or named functions"
                                           (or (plist-get ctx :sym) "form")
                                           head))))))
 :examples (list :bad '("(defun f (xs) (cl-remove-if #'null xs))")
                 :good '("(defun f (xs) (seq-remove #'null xs))")))

(builder-elisp-define-rule
 'style-gethash
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\b(gethash|puthash|remhash|maphash|clrhash)\\b"
 :doc "Flag direct `gethash'/`puthash' calls; prefer `map-elt'."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (memq (plist-get ctx :head) '(gethash puthash)))
            (let ((head (plist-get ctx :head)))
              (list (list :line (plist-get ctx :line)
                          :message (format "`%s' uses `%s'; use `map-elt'"
                                           (or (plist-get ctx :sym) "form")
                                           head))))))
 :examples (list :bad '("(defun f (k tbl) (gethash k tbl))")
                 :good '("(defun f (k tbl) (map-elt tbl k))")))

(builder-elisp-define-rule
 'style-append-in-loop
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\bappend\\b"
 :doc "Flag quadratic `(setq var (append var ...))' accumulation in `while'."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (plist-get ctx :in-while))
            (pcase (plist-get ctx :form)
              (`(setq ,var (append ,target . ,_))
               (when (and (symbolp var) (eq var target))
                 (list (list :line (plist-get ctx :line)
                             :message (format "`%s' accumulates via `append' in `while'; use `push'+`nreverse' or `seq-mapcat'"
                                              (or (plist-get ctx :sym) "form")))))))))
 :examples (list :bad '("(defun f (xs) (while xs (setq xs (append xs nil))))")
                 :good '("(defun f (xs) (seq-mapcat #'list xs))")))

;;;; Rule: header-attribution-email

(defun builder-elisp-lint--header-line-matches (eol line-num replacements)
  "Collect outdated email matches between point and EOL at LINE-NUM.
REPLACEMENTS maps outdated email strings to their replacement values."
  (let (out)
    (while (re-search-forward "<\\([^>\n]+\\)>" eol t)
      (let* ((email (match-string-no-properties 1))
             (replacement (map-elt replacements email)))
        (when replacement
          (push (list :line line-num
                      :start (match-beginning 1)
                      :end (match-end 1)
                      :old email
                      :new replacement)
                out))))
    (nreverse out)))

(defun builder-elisp-lint--header-email-matches (buffer config)
  "Return outdated email matches in leading header lines of BUFFER.
Reads `:email-replacements' from CONFIG.  Only scans `;;' `Author:' and
`Maintainer:' headers (and RFC-style folded continuation lines) before
`;;; Commentary:' or `;;; Code:'.  Each match is a plist with `:line',
`:start', `:end', `:old', and `:new'."
  (let ((replacements (plist-get config :email-replacements))
        matches)
    (when replacements
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-min))
          (let ((in-header nil)
                (done nil))
            (while (and (not done) (not (eobp)))
              (let* ((bol (line-beginning-position))
                     (eol (line-end-position))
                     (line-text (buffer-substring-no-properties bol eol))
                     (line-num (line-number-at-pos bol)))
                (cond
                 ((string-match-p "^;;;+[[:space:]]*\\(Commentary\\|Code\\):" line-text)
                  (setq done t))
                 ((string-match-p "^;;; " line-text)
                  (setq in-header nil))
                 ((string-match-p "^;;[[:space:]]+\\(Author\\|Maintainer\\):" line-text)
                  (setq in-header t))
                 ((and in-header (string-match-p "^;;[[:space:]]\\{2,\\}[^[:space:]]" line-text))
                  nil)
                 ((string-match-p "^;;" line-text)
                  (setq in-header nil))
                 ((string-match-p "^[[:space:]]*$" line-text)
                  (setq in-header nil))
                 (t
                  (setq done t)))
                (when (and (not done) in-header)
                  (when-let* ((line-hits (builder-elisp-lint--header-line-matches
                                          eol line-num replacements)))
                    (setq matches (nconc (nreverse line-hits) matches))))
                (forward-line 1)))))))
    (nreverse matches)))

(builder-elisp-define-rule
 'header-attribution-email
 :scope 'file
 :severity 'info
 :category 'attribution
 :pattern "^;;.*(Author|Maintainer):.*@"
 :doc "Flag configured outdated emails in leading Author/Maintainer headers."
 :check (lambda (ctx)
          (seq-map
           (lambda (m)
             (list :line (plist-get m :line)
                   :message (format "Header uses outdated email <%s>; replace with <%s>"
                                    (plist-get m :old)
                                    (plist-get m :new))))
           (builder-elisp-lint--header-email-matches
            (plist-get ctx :buffer) (plist-get ctx :config))))
 :fix (lambda (ctx)
        (seq-map
         (lambda (m)
           (list :start (plist-get m :start)
                 :end (plist-get m :end)
                 :line (plist-get m :line)
                 :replacement (plist-get m :new)
                 :description (format "Replace <%s> with <%s>"
                                      (plist-get m :old)
                                      (plist-get m :new))))
         (builder-elisp-lint--header-email-matches
          (plist-get ctx :buffer) (plist-get ctx :config))))
 :examples
 (list :config '(:email-replacements (("old@example.com" . "new@example.com")))
       :bad '(";;; demo.el --- Demo -*- lexical-binding: t; -*-\n;; Author: Ada <old@example.com>\n;;; Code:\n(provide 'demo)\n")
       :good '(";;; demo.el --- Demo -*- lexical-binding: t; -*-\n;; Author: Ada <new@example.com>\n;;; Commentary:\n;; Historical note: old@example.com\n;;; Code:\n(defvar demo-note \"<old@example.com>\")\n")))

;;;; Rule: style-keyword-key and style-symbol-value

(defconst builder-elisp-lint--plist-key-fns
  '(plist-get plist-put plist-member lax-plist-get lax-plist-put)
  "Plist functions whose key argument should be a keyword.")

(defconst builder-elisp-lint--bool-optional-names
  '(dry-run force strict quiet isolated verbose apply-p)
  "Optional parameter names treated as boolean flags by `style-keyword-key'.")

(defconst builder-elisp-lint--json-sentinels
  '(:json-false :null :json-null)
  "Keyword sentinels reserved for JSON serialization boundaries.")

(defun builder-elisp-lint--bool-param-name-p (param)
  "Return non-nil when lambda parameter PARAM names a boolean flag."
  (let ((sym (if (consp param) (car param) param)))
    (and (symbolp sym)
         (or (memq sym builder-elisp-lint--bool-optional-names)
             (string-suffix-p "-p" (symbol-name sym))))))

(defun builder-elisp-lint--extract-optional-params (args)
  "Return the `&optional' parameter list from lambda list ARGS."
  (let ((in-opt nil)
        (out nil))
    (when (listp args)
      (seq-do (lambda (item)
                (cond
                 ((eq item '&optional) (setq in-opt t))
                 ((and (symbolp item)
                       (string-prefix-p "&" (symbol-name item)))
                  (setq in-opt nil))
                 (in-opt (push item out))))
              args))
    (nreverse out)))

(defun builder-elisp-lint--non-keyword-quoted-p (expr)
  "Return quoted symbol if EXPR is a non-keyword, non-boolean quoted symbol."
  (pcase expr
    (`(quote ,sym)
     (when (and (symbolp sym)
                (not (keywordp sym))
                (not (memq sym '(nil t))))
       sym))))

(defun builder-elisp-lint--check-optional-signature (form line)
  "Return advisory finding at LINE if FORM's `&optional' should use `&key'."
  (when-let* ((info (builder-elisp-lint-defun-info form)))
    (let* ((sym (car info))
           (opts (builder-elisp-lint--extract-optional-params (cadr info)))
           (count (length opts))
           (tail2 (and (>= count 2) (last opts 2)))
           (bool-tail-p (and tail2
                             (seq-every-p #'builder-elisp-lint--bool-param-name-p
                                          tail2))))
      (when (or (>= count 3) bool-tail-p)
        (list (list :line line
                    :message (format "`%s' has %d `&optional' parameters; consider `cl-defun' with `&key'"
                                     sym count)))))))

(builder-elisp-define-rule
 'style-keyword-key
 :scope 'ast-node
 :severity 'info
 :category 'api
 :pattern "\\b(plist-get|plist-put|plist-member|lax-plist-get|lax-plist-put)\\b|&optional\\b"
 :doc "Prefer :keyword plist keys and `&key' over flag-heavy `&optional'."
 :check (lambda (ctx)
          (when (builder-elisp-lint--code-node-p ctx)
            (let ((head (plist-get ctx :head))
                  (form (plist-get ctx :form))
                  (line (plist-get ctx :line)))
              (cond
               ((memq head builder-elisp-lint--plist-key-fns)
                (when-let* ((key (builder-elisp-lint--non-keyword-quoted-p
                                  (car-safe (cddr form)))))
                  (list (list :line line
                              :message (format "`%s' uses quoted symbol '%s as plist key; use :%s"
                                               head key key)))))
               ((memq head '(defun cl-defun defmacro cl-defmacro))
                (builder-elisp-lint--check-optional-signature form line))))))
 :examples (list :bad '("(defun f (opts) (plist-get opts 'strict))")
                 :good '("(defun f (opts) (plist-get opts :strict))"
                         "(defun f (tbl) (gethash 'k tbl))"
                         "(defun f (s) (get s 'prop))")))

(defun builder-elisp-lint--non-sentinel-keyword-p (x)
  "Return non-nil when X is a keyword other than a JSON sentinel."
  (and (keywordp x)
       (not (memq x builder-elisp-lint--json-sentinels))))

(defun builder-elisp-lint--wire-context-p (ctx)
  "Return non-nil when AST context CTX appears inside a JSON/schema boundary."
  (let* ((body (plist-get ctx :defun-body))
         (text (and body (prin1-to-string body))))
    (and text
         (string-match-p
          "\\(json-serialize\\|json-encode\\|json-parse-string\\|:input-schema\\)"
          text))))

(defun builder-elisp-lint--check-list-keyword-values (args line)
  "Flag keyword literals in value positions of `(list :k v ...)' ARGS at LINE."
  (let ((cur args)
        (out nil))
    (while (and (consp cur) (consp (cdr cur)) (keywordp (car cur)))
      (let ((k (car cur))
            (v (cadr cur)))
        (when (builder-elisp-lint--non-sentinel-keyword-p v)
          (push (list :line line
                      :message (format "Plist key %s uses keyword value %s; prefer '%s"
                                       k v (substring (symbol-name v) 1)))
                out)))
      (setq cur (cddr cur)))
    (nreverse out)))

(defun builder-elisp-lint--check-defcustom-type-keywords (form line)
  "Flag non-sentinel keywords in `defcustom' `:type' of FORM at LINE."
  (let ((type-spec (plist-get (cddddr form) :type))
        (out nil))
    (pcase type-spec
      (`(quote (choice . ,alts))
       (seq-do (lambda (alt)
                 (when (and (consp alt) (eq (car alt) 'const))
                   (let ((val (car-safe (last alt))))
                     (when (builder-elisp-lint--non-sentinel-keyword-p val)
                       (push (list :line line
                                   :message (format "`defcustom' choice uses keyword value %s; prefer '%s"
                                                    val (substring (symbol-name val) 1)))
                             out)))))
               alts)))
    (nreverse out)))

(defun builder-elisp-lint--check-symbol-value-eq (head form line)
  "Flag keyword values compared via HEAD in FORM at LINE."
  (unless (memq (car-safe (cadr form)) '(car car-safe))
    (when-let* ((kw (seq-find #'builder-elisp-lint--non-sentinel-keyword-p
                              (cdr form))))
      (list (list :line line
                  :message (format "`%s' compares against keyword %s; prefer '%s"
                                   head kw (substring (symbol-name kw) 1)))))))

(defun builder-elisp-lint--check-symbol-value-memq (form line)
  "Flag keyword literals checked via `memq' in FORM at LINE."
  (pcase (car-safe (cddr form))
    (`(quote ,items)
     (when (listp items)
       (when-let* ((kw (seq-find #'builder-elisp-lint--non-sentinel-keyword-p
                                 items)))
         (list (list :line line
                     :message (format "`memq' checks keyword literal %s; prefer quoted symbols"
                                      kw))))))))

(defun builder-elisp-lint--check-symbol-value-pcase (form line)
  "Flag bare keyword value arms inside `pcase' FORM at LINE."
  (let (out)
    (seq-do (lambda (arm)
              (when (and (consp arm)
                         (builder-elisp-lint--non-sentinel-keyword-p
                          (car arm)))
                (push (list :line line
                            :message (format "`pcase' matches keyword value %s; prefer '%s"
                                             (car arm)
                                             (substring (symbol-name (car arm)) 1)))
                      out)))
            (cddr form))
    (nreverse out)))

(defun builder-elisp-lint--check-symbol-value-node (ctx)
  "Inspect AST node CTX for keyword or magic-string enum values."
  (let ((head (plist-get ctx :head))
        (form (plist-get ctx :form))
        (line (plist-get ctx :line)))
    (pcase head
      ((or 'eq 'eql)
       (builder-elisp-lint--check-symbol-value-eq head form line))
      ('memq
       (builder-elisp-lint--check-symbol-value-memq form line))
      ('member
       (unless (or (builder-elisp-lint--wire-context-p ctx)
                   (eq (car-safe (cadr form)) 'file-name-extension))
         (pcase (car-safe (cddr form))
           (`(quote ,items)
            (when (and (listp items)
                       (>= (length items) 2)
                       (seq-every-p #'stringp items))
              (list (list :line line
                          :message "`member' checks literal string enum; consider symbols outside wire boundaries")))))))
      ('pcase
       (builder-elisp-lint--check-symbol-value-pcase form line))
      ('list
       (builder-elisp-lint--check-list-keyword-values (cdr form) line))
      ('defcustom
       (builder-elisp-lint--check-defcustom-type-keywords form line)))))

(builder-elisp-define-rule
 'style-symbol-value
 :scope 'ast-node
 :severity 'info
 :category 'api
 :doc "Prefer 'symbol over :keyword or string literals for enum values."
 :check (lambda (ctx)
          (when (builder-elisp-lint--code-node-p ctx)
            (builder-elisp-lint--check-symbol-value-node ctx)))
 :examples (list :bad '("(defun f (s) (eq s :ready))")
                 :good '("(defun f (s) (eq s 'ready))"
                         "(defun f () (list :status 'ready))"
                         "(defun f (v) (eq v :json-false))"
                         "(defun f (x) (pcase x (`(:k ,v) v)))")))

;;;; Rule: style-positional-nth

(defun builder-elisp-lint--count-var-nth (form var)
  "Count literal `(nth N VAR)' calls inside FORM."
  (cond
   ((or (not (consp form)) (eq (car form) 'quote)) 0)
   ((pcase form
      (`(nth ,n ,target)
       (and (integerp n) (>= n 0) (eq target var))))
    1)
   (t
    (let ((count 0)
          (cur form))
      (while (consp cur)
        (setq count (+ count (builder-elisp-lint--count-var-nth (car cur) var)))
        (setq cur (cdr cur)))
      count))))

(defun builder-elisp-lint--nth-target-allowed-p (expr allowed)
  "Return non-nil when EXPR directly calls a source in ALLOWED."
  (and (consp expr)
       (symbolp (car expr))
       (memq (car expr) allowed)))

(defun builder-elisp-lint--nth-match-info (ctx)
  "Return plist for a flagged `style-positional-nth' node CTX, or nil."
  (when (and (builder-elisp-lint--code-node-p ctx)
             (eq (plist-get ctx :head) 'nth)
             (not (plist-get ctx :in-setf)))
    (let* ((cfg (plist-get ctx :config))
           (skip-tests (if (plist-member cfg :nth-ignore-tests)
                           (plist-get cfg :nth-ignore-tests)
                         t))
           (allowed (plist-get cfg :nth-allowed-sources)))
      (unless (and skip-tests (plist-get ctx :test-file-p))
        (pcase (plist-get ctx :form)
          (`(nth ,n ,expr)
           (when (and (integerp n)
                      (>= n 0)
                      (not (builder-elisp-lint--nth-target-allowed-p expr allowed)))
             (let* ((body (plist-get ctx :defun-body))
                    (grouped (and (symbolp expr)
                                  body
                                  (>= (builder-elisp-lint--count-var-nth
                                       (cons 'progn body) expr)
                                      2))))
               (list :n n
                     :expr expr
                     :grouped grouped
                     :line (plist-get ctx :line))))))))))

(builder-elisp-define-rule
 'style-positional-nth
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\bnth\\b"
 :doc "Flag literal positional `nth' calls; prefer `pcase-let' or structs."
 :check (lambda (ctx)
          (when-let* ((info (builder-elisp-lint--nth-match-info ctx)))
            (let ((n (plist-get info :n))
                  (expr (plist-get info :expr))
                  (grouped (plist-get info :grouped)))
              (list (list :line (plist-get info :line)
                          :message
                          (if grouped
                              (format "Literal `(nth %d %S)' is part of multiple positional lookups on `%S'; prefer `pcase-let' destructuring or a `cl-defstruct'/plist"
                                      n expr expr)
                            (format "Literal `(nth %d ...)' uses positional indexing; consider `pcase-let' destructuring or a `cl-defstruct'/plist"
                                    n)))))))
 :examples (list :bad '("(defun f (xs) (nth 2 xs))")
                 :good '("(defun f (i xs) (nth i xs))"
                         "(defun f (xs) (setf (nth 0 xs) 1))"
                         "(defun f () (nth 1 (org-heading-components)))")))

;;;; Rule: style-manual-rest-parsing

(defun builder-elisp-lint--extract-rest-param (args)
  "Return the `&rest' parameter symbol in lambda list ARGS, or nil."
  (let ((found nil)
        (cur args))
    (while (and (consp cur) (not found))
      (when (eq (car cur) '&rest)
        (setq found (and (symbolp (cadr cur)) (cadr cur))))
      (setq cur (cdr cur)))
    found))

(defun builder-elisp-lint--form-parses-rest-p (form rest-sym)
  "Return non-nil when FORM manually parses `&rest' parameter REST-SYM."
  (when (and (consp form) (not (eq (car form) 'quote)))
    (or (pcase form
          (`(,(or 'plist-get 'plist-put 'plist-member
                  'lax-plist-get 'lax-plist-put)
             ,target . ,_)
           (eq target rest-sym))
          (`(,(or 'pop 'cadr 'cddr 'cdar 'caar) ,target)
           (eq target rest-sym))
          (`(while ,cond-expr . ,_)
           (or (eq cond-expr rest-sym)
               (equal cond-expr `(consp ,rest-sym)))))
        (let ((hit nil)
              (cur form))
          (while (and (consp cur) (not hit))
            (setq hit (builder-elisp-lint--form-parses-rest-p
                       (car cur) rest-sym))
            (setq cur (cdr cur)))
          hit))))

(builder-elisp-define-rule
 'style-manual-rest-parsing
 :scope 'defun
 :severity 'info
 :category 'style
 :pattern "&rest\\b"
 :doc "Flag manual parsing of `&rest' args; prefer `cl-defun' with `&key'."
 :check (lambda (ctx)
          (when-let* ((rest-sym (builder-elisp-lint--extract-rest-param
                                 (plist-get ctx :args)))
                      (body (plist-get ctx :body))
                      (_ (builder-elisp-lint--form-parses-rest-p
                          (cons 'progn body) rest-sym)))
            (list (list :line (plist-get ctx :line)
                        :message (format "`%s' manually parses `&rest %s'; consider `cl-defun'/`cl-defmacro' with `&key'"
                                         (plist-get ctx :sym) rest-sym)))))
 :examples (list :bad '("(defun f (&rest args) (plist-get args :foo))")
                 :good '("(defun f (&rest args) (apply #'list args))"
                         "(cl-defun f (&key foo) foo)")))

;;;; Rule: style-collapsible-when-let and style-double-negation

(defun builder-elisp-lint--literal-binding-p (binding)
  "Return non-nil when `let' BINDING assigns only a constant literal."
  (pcase binding
    (`(,_sym ,val)
     (or (booleanp val)
         (numberp val)
         (stringp val)
         (keywordp val)
         (and (consp val) (eq (car val) 'quote))))
    (_ t)))

(builder-elisp-define-rule
 'style-collapsible-when-let
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\(when[[:space:]]"
 :doc "Flag nested `when'/`let'/`when' forms; use `((expr))' guards in `when-let*'."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (eq (plist-get ctx :head) 'when))
            (pcase (plist-get ctx :form)
              (`(when ,_c1 (when ,_c2 . ,_))
               (list (list :line (plist-get ctx :line)
                           :message "Nested `when' forms can combine conditions with `(when (and ...) ...)'")))
              (`(when ,_cond (let ,bindings (when ,_c2 . ,_)))
               (when (and (listp bindings)
                          bindings
                          (not (seq-every-p
                                #'builder-elisp-lint--literal-binding-p
                                bindings)))
                 (list (list :line (plist-get ctx :line)
                             :message "Nested `when'/`let'/`when' can often flatten using `when-let*' (use `((expr))', not `(_ expr)', for guards)"))))
              (`(when ,_cond (let ,bindings . ,_))
               (when (and (listp bindings)
                          (= (length bindings) 1)
                          (not (builder-elisp-lint--literal-binding-p
                                (car bindings))))
                 (list (list :line (plist-get ctx :line)
                             :message "Nested `when'/`let' can often flatten using `when-let*' (use `((expr))', not `(_ expr)', for guards)")))))))
 :examples (list :bad '("(defun f (a b) (when a (when b (message \"hi\"))))"
                        "(defun g (a x) (when a (let ((v x)) (message \"%s\" v))))")
                 :good '("(defun f (a b) (when (and a b) (message \"hi\")))"
                         "(defun g (x) (when-let* ((v x)) (message \"%s\" v)))"
                         "(defun h (c) (when c (let ((save-silently t)) (save-buffer))))"
                         "(defun k (p x) (when-let* (((pred p)) (v x)) v))")))

(builder-elisp-define-rule
 'style-double-negation
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\((not[[:space:]]+\\(not|null[[:space:]]+\\(null)\\b"
 :doc "Flag double-negation forms like `(not (not X))' or `(null (null X))'."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (memq (plist-get ctx :head) '(not null)))
            (pcase (plist-get ctx :form)
              (`(,(and outer (or 'not 'null))
                 (,inner ,_))
               (when (eq outer inner)
                 (list (list :line (plist-get ctx :line)
                             :message (format "Double negation `(%s (%s ...))' can often simplify (or use `(and X t)' to normalize)"
                                              outer inner))))))))
 :examples (list :bad '("(defun f (x) (when (not (not x)) t))"
                        "(defun g (x) (null (null x)))")
                 :good '("(defun f (x) (when x t))"
                         "(defun g (x) (not (null x)))")))

(defconst builder-elisp-lint--org-search-heads
  '(re-search-forward re-search-backward looking-at looking-at-p
                      string-match string-match-p)
  "Regexp matching functions checked by `style-org-raw-heading-regex'.")

(defun builder-elisp-lint--org-heading-pattern-p (arg)
  "Return non-nil when ARG looks like a raw Org heading regexp."
  (or (eq arg 'org-heading-regexp)
      (and (stringp arg)
           (string-match-p "\\`\\^\\\\\\*+" arg))))

(builder-elisp-define-rule
 'style-org-raw-heading-regex
 :scope 'ast-node
 :severity 'info
 :category 'style
 :pattern "\\(?:org-heading-regexp\\|\\^\\\\\\\\\\*\\+\\)"
 :doc "Flag regex searches for Org headings; prefer native Org APIs."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (memq (plist-get ctx :head)
                           builder-elisp-lint--org-search-heads))
            (when-let* ((form (plist-get ctx :form))
                        (arg (cadr form))
                        ((builder-elisp-lint--org-heading-pattern-p arg)))
              (list (list :line (plist-get ctx :line)
                          :message "Avoid raw Org heading regex; use `org-map-entries', `org-element-map', or `org-at-heading-p'")))))
 :examples (list :bad '("(defun f () (re-search-forward org-heading-regexp nil t))"
                        "(defun g () (re-search-forward \"^\\\\*+ \" nil t))")
                 :good '("(defun f () (org-map-entries #'point t nil))"
                         "(defun g () (org-at-heading-p))")))

(defconst builder-elisp-lint--guard-let-heads
  '(when-let* if-let* and-let* when-let if-let)
  "Binding-guard macros checked by `let-underscore-guard'.")

(defun builder-elisp-lint--underscore-guard-bindings (form)
  "Return `(_ expr)' bindings found in binding-guard FORM."
  (let ((bindings (and (consp (cdr form)) (listp (cadr form)) (cadr form)))
        (hits nil))
    (while (consp bindings)
      (let ((binding (pop bindings)))
        (when (and (consp binding)
                   (eq (car binding) '_)
                   (consp (cdr binding)))
          (push binding hits))))
    (nreverse hits)))

(builder-elisp-define-rule
 'let-underscore-guard
 :scope 'ast-node
 :severity 'info
 :category 'correctness
 :pattern "\\b(when-let|if-let|and-let)\\b"
 :doc "Flag `(_ expr)' bindings in `*-let*' forms; use `((expr))' for Emacs 29."
 :check (lambda (ctx)
          (when (and (builder-elisp-lint--code-node-p ctx)
                     (memq (plist-get ctx :head)
                           builder-elisp-lint--guard-let-heads))
            (let ((head (plist-get ctx :head))
                  (line (plist-get ctx :line))
                  (bad (builder-elisp-lint--underscore-guard-bindings
                        (plist-get ctx :form))))
              (seq-map
               (lambda (_)
                 (list :line line
                       :message (format "`%s' binds `_', which fails byte-compile on Emacs 29.4; use `((expr))' instead"
                                        head)))
               bad))))
 :examples (list :bad '("(defun f (p x) (when-let* ((_ (pred p)) (v x)) v))"
                        "(defun g (p x) (if-let* ((_ (pred p)) (v x)) v 0))")
                 :good '("(defun f (p x) (when-let* (((pred p)) (v x)) v))"
                         "(defun g (x) (let* ((_ (side-effect x))) x))")))

(provide 'builder-elisp-lint-rules)
;;; builder-elisp-lint-rules.el ends here
