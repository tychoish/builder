;;; test-builder-elisp-lint.el --- Tests for builder-elisp-lint -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Unit and contract tests for `builder-elisp-lint' registry, safe config
;; loading, ignore pragmas, scopes, and rule examples.

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path (expand-file-name ".." dir))
  (add-to-list 'load-path dir))

(require 'ert)
(require 'map)
(require 'seq)
(require 'builder-elisp-lint)
(require 'builder-elisp-lint-rules)

(defmacro builder-lint-test--with-dir (var &rest body)
  "Run BODY with VAR bound to a temp directory, deleted afterwards."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "builder-lint-test-" t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defmacro builder-lint-test--with-rules (&rest body)
  "Run BODY with an isolated `builder-elisp-lint-rules' table."
  (declare (indent 0))
  `(let ((builder-elisp-lint-rules (make-hash-table :test #'eq))
         (builder-elisp-lint-disabled-rules nil)
         (builder-elisp-lint-rule-severities nil))
     ,@body))

(ert-deftest builder-lint-test/define-rule-validates-inputs ()
  "Rule registration rejects invalid IDs, scopes, severities, and callbacks."
  (builder-lint-test--with-rules
    (should-error
     (builder-elisp-define-rule "bad" :scope 'form :check #'ignore :doc "d")
     :type 'user-error)
    (should-error
     (builder-elisp-define-rule 'bad-scope :scope 'bogus :check #'ignore :doc "d")
     :type 'user-error)
    (should-error
     (builder-elisp-define-rule 'bad-sev :scope 'form :severity 'fatal
                                :check #'ignore :doc "d")
     :type 'user-error)
    (should-error
     (builder-elisp-define-rule 'no-check :scope 'form :doc "d")
     :type 'user-error)
    (should-error
     (builder-elisp-define-rule 'no-doc :scope 'form :check #'ignore)
     :type 'user-error)
    (should-error
     (builder-elisp-define-rule 'bad-fix :scope 'form :check #'ignore
                                :fix "not-fn" :doc "d")
     :type 'user-error)
    (let ((rule (builder-elisp-define-rule
                 'ok-rule :scope 'form :severity 'warning :category 'style
                 :check #'ignore :doc "Valid rule.")))
      (should (builder-elisp-lint-rule-p rule))
      (should (eq (builder-elisp-lint-get-rule 'ok-rule) rule))
      (should (= (length (builder-elisp-lint-list-rules)) 1)))))

(ert-deftest builder-lint-test/runs-all-four-scopes ()
  "Runner executes file, form, defun, and ast-node rules with expected contexts."
  (builder-lint-test--with-rules
    (builder-elisp-define-rule
     't-file :scope 'file :severity 'info :doc "File check."
     :check (lambda (ctx)
              (when (plist-get ctx :file)
                (list (list :line 1 :message "file-hit")))))
    (builder-elisp-define-rule
     't-form :scope 'form :severity 'info :doc "Form check."
     :check (lambda (ctx)
              (when (eq (car-safe (plist-get ctx :form)) 'defvar)
                (list (list :line (plist-get ctx :line) :message "form-hit")))))
    (builder-elisp-define-rule
     't-defun :scope 'defun :severity 'warning :doc "Defun check."
     :check (lambda (ctx)
              (when (eq (plist-get ctx :sym) 'demo-fn)
                (list (list :line (plist-get ctx :line) :message "defun-hit")))))
    (builder-elisp-define-rule
     't-ast :scope 'ast-node :severity 'info :doc "AST check."
     :check (lambda (ctx)
              (when (eq (plist-get ctx :head) 'foo-call)
                (list (list :line (plist-get ctx :line)
                            :message (format "ast:%d-%d"
                                             (plist-get ctx :form-start)
                                             (plist-get ctx :form-end)))))))
    (with-temp-buffer
      (insert "(defvar demo-var 1)\n"
              "(defun demo-fn (x)\n"
              "  \"Doc.\"\n"
              "  (foo-call x))\n")
      (delay-mode-hooks (emacs-lisp-mode))
      (let* ((findings (builder-elisp-lint-buffer
                        (current-buffer) :file "/tmp/demo.el"))
             (rules (seq-map (lambda (f) (plist-get f :rule)) findings)))
        (should (memq 't-file rules))
        (should (memq 't-form rules))
        (should (memq 't-defun rules))
        (should (memq 't-ast rules))
        (let ((ast-f (seq-find (lambda (f) (eq (plist-get f :rule) 't-ast))
                               findings)))
          (should (= (plist-get ast-f :line) 4))
          (should (string-match-p "^ast:[0-9]+-[0-9]+$"
                                  (plist-get ast-f :message))))))))

(ert-deftest builder-lint-test/config-loader-is-safe-data-only ()
  "Config loader reads valid plists and rejects invalid/unsafe files."
  (builder-lint-test--with-dir dir
    (let ((cfg (expand-file-name ".builder-lint.eld" dir))
          (eval-called nil))
      (with-temp-file cfg
        (insert "(:disabled (foo-rule)\n"
                " :severities ((bar-rule . warning))\n"
                " :email-replacements ((\"old@x\" . \"new@x\"))\n"
                " :nth-allowed-sources (org-heading-components))\n"))
      (cl-letf (((symbol-function 'eval)
                 (lambda (&rest _) (setq eval-called t))))
        (let ((parsed (builder-elisp-lint-load-config dir)))
          (should-not eval-called)
          (should (equal (plist-get parsed :disabled) '(foo-rule)))
          (should (equal (plist-get parsed :severities)
                         '((bar-rule . warning))))))
      ;; Reject unknown key
      (with-temp-file cfg (insert "(:eval-this (message \"boom\"))\n"))
      (should-error (builder-elisp-lint-load-config dir) :type 'user-error)
      ;; Reject non-plist
      (with-temp-file cfg (insert "(message \"boom\")\n"))
      (should-error (builder-elisp-lint-load-config dir) :type 'user-error)
      ;; Reject multiple forms
      (with-temp-file cfg (insert "(:disabled (a)) (:disabled (b))\n"))
      (should-error (builder-elisp-lint-load-config dir) :type 'user-error))))

(ert-deftest builder-lint-test/ignore-pragmas-respect-scope ()
  "ignore-file, ignore, ignore-next, and reason suffixes work properly."
  (builder-lint-test--with-rules
    (builder-elisp-define-rule
     'r-a :scope 'ast-node :severity 'info :doc "Flag aaa."
     :check (lambda (ctx)
              (when (eq (plist-get ctx :head) 'aaa)
                (list (list :line (plist-get ctx :line) :message "aaa")))))
    (builder-elisp-define-rule
     'r-b :scope 'ast-node :severity 'info :doc "Flag bbb."
     :check (lambda (ctx)
              (when (eq (plist-get ctx :head) 'bbb)
                (list (list :line (plist-get ctx :line) :message "bbb")))))
    (with-temp-buffer
      (insert ";; builder-lint: ignore-file r-b -- whole file\n"
              "(defun f1 ()\n"
              "  (aaa)\n"
              "  ;; builder-lint: ignore-next r-a -- next line ok\n"
              "  (aaa)\n"
              "  (bbb))\n"
              ";; builder-lint: ignore r-a -- whole form\n"
              "(defun f2 ()\n"
              "  (aaa))\n")
      (delay-mode-hooks (emacs-lisp-mode))
      (let* ((findings (builder-elisp-lint-buffer (current-buffer)))
             (lines (seq-map (lambda (f) (plist-get f :line)) findings))
             (rules (seq-map (lambda (f) (plist-get f :rule)) findings)))
        (should (equal rules '(r-a)))
        (should (equal lines '(3)))))))

(ert-deftest builder-lint-test/disabled-and-severity-overrides ()
  "Config disables rules and overrides severity without mutating registry."
  (builder-lint-test--with-rules
    (builder-elisp-define-rule
     'r-one :scope 'form :severity 'info :doc "One."
     :check (lambda (ctx) (list (list :line (plist-get ctx :line) :message "1"))))
    (builder-elisp-define-rule
     'r-two :scope 'form :severity 'info :doc "Two."
     :check (lambda (ctx) (list (list :line (plist-get ctx :line) :message "2"))))
    (with-temp-buffer
      (insert "(defvar x 1)\n")
      (delay-mode-hooks (emacs-lisp-mode))
      (let ((findings (builder-elisp-lint-buffer
                       (current-buffer)
                       :config '(:disabled (r-one)
                                 :severities ((r-two . warning))))))
        (should (= (length findings) 1))
        (should (eq (plist-get (car findings) :rule) 'r-two))
        (should (equal (plist-get (car findings) :severity) "warning"))))))

(ert-deftest builder-lint-test/span-walker-handles-quote-and-pcase ()
  "AST walker tracks quote, backquote, setf place, and pcase pattern flags."
  (builder-lint-test--with-rules
    (let (seen)
      (builder-elisp-define-rule
       'r-ctx :scope 'ast-node :severity 'info :doc "Capture context."
       :check (lambda (ctx)
                (when (eq (plist-get ctx :head) 'target-fn)
                  (push (list :setf (plist-get ctx :in-setf)
                              :bq (plist-get ctx :in-backquote)
                              :pat (plist-get ctx :in-pcase-pat)
                              :while (plist-get ctx :in-while))
                        seen))
                nil))
      (with-temp-buffer
        (insert "(defun f (x)\n"
                "  (setf (target-fn x) 1)\n"
                "  (while x (target-fn x))\n"
                "  (pcase x ((target-fn y) y))\n"
                "  `(target-fn ,x))\n")
        (delay-mode-hooks (emacs-lisp-mode))
        (builder-elisp-lint-buffer (current-buffer)))
      (should (seq-some (lambda (s) (plist-get s :setf)) seen))
      (should (seq-some (lambda (s) (plist-get s :while)) seen))
      (should (seq-some (lambda (s) (plist-get s :pat)) seen))
      (should (seq-some (lambda (s) (plist-get s :bq)) seen)))))

(ert-deftest builder-lint-test/all-registered-rules-match-examples ()
  "Every registered rule flags all :bad examples and accepts all :good ones."
  (let ((rules (builder-elisp-lint-list-rules)))
    (should (>= (length rules) 11))
    (seq-do
     (lambda (rule)
       (let* ((id (builder-elisp-lint-rule-id rule))
              (examples (builder-elisp-lint-rule-examples rule))
              (bad-list (plist-get examples :bad))
              (good-list (plist-get examples :good))
              (cfg (plist-get examples :config)))
         (should bad-list)
         (should good-list)
         (seq-do
          (lambda (snippet)
            (with-temp-buffer
              (insert snippet)
              (delay-mode-hooks (emacs-lisp-mode))
              (let ((hits (builder-elisp-lint-buffer
                           (current-buffer)
                           :file "/tmp/contract-sample.el"
                           :config cfg
                           :rules (list id))))
                (should (seq-some (lambda (f) (eq (plist-get f :rule) id))
                                  hits)))))
          bad-list)
         (seq-do
          (lambda (snippet)
            (with-temp-buffer
              (insert snippet)
              (delay-mode-hooks (emacs-lisp-mode))
              (let ((hits (builder-elisp-lint-buffer
                           (current-buffer)
                           :file "/tmp/contract-sample.el"
                           :config cfg
                           :rules (list id))))
                (should-not (seq-some (lambda (f) (eq (plist-get f :rule) id))
                                      hits)))))
          good-list)))
     rules)))

(ert-deftest builder-lint-test/header-email-detects-and-fixes-headers-only ()
  "header-attribution-email scans leading headers only and preserves co-authors."
  (builder-lint-test--with-dir dir
    (let ((file (expand-file-name "demo.el" dir))
          (cfg '(:email-replacements (("old@example.com" . "new@example.com")))))
      (with-temp-file file
        (insert ";;; demo.el --- Demo -*- lexical-binding: t; -*-\n"
                ";; Author: Primary <old@example.com>\n"
                ";;   Co Author <co@other.org>, Old Co <old@example.com>\n"
                ";; Maintainer: Primary <old@example.com>\n"
                ";;; Commentary:\n"
                ";; Mentions <old@example.com> in prose.\n"
                ";;; Code:\n"
                "(defvar demo-str \"<old@example.com>\")\n"
                "(provide 'demo)\n"))
      (let* ((findings (builder-elisp-lint-file-findings
                        file :config cfg :rules '(header-attribution-email)))
             (lines (seq-map (lambda (f) (plist-get f :line)) findings)))
        (should (equal lines '(2 3 4))))
      ;; Dry run writes nothing
      (let ((dry (builder-elisp-lint-fix
                  file :config cfg :rules '(header-attribution-email) :dry-run t)))
        (should (eq (plist-get dry :dry_run) t))
        (should (= (plist-get dry :edit_count) 3))
        (should (= (plist-get dry :applied) 0))
        (with-temp-buffer
          (insert-file-contents file)
          (should (string-match-p "Author: Primary <old@example.com>"
                                  (buffer-string)))))
      ;; Apply rewrites headers only
      (let ((res (builder-elisp-lint-fix
                  file :config cfg :rules '(header-attribution-email) :dry-run nil)))
        (should (equal (plist-get res :status) "ok"))
        (should (= (plist-get res :applied) 3))
        (with-temp-buffer
          (insert-file-contents file)
          (let ((text (buffer-string)))
            (should (string-match-p "Author: Primary <new@example.com>" text))
            (should (string-match-p "Co Author <co@other.org>, Old Co <new@example.com>" text))
            (should (string-match-p "Maintainer: Primary <new@example.com>" text))
            (should (string-match-p "Mentions <old@example.com> in prose" text))
            (should (string-match-p "(defvar demo-str \"<old@example.com>\")" text))))))))

(ert-deftest builder-lint-test/autofix-overlap-and-paren-safety ()
  "Autofix skips overlapping edits and aborts when parens would break."
  (let* ((e1 (list :file "a.el" :rule "r" :start 1 :end 5 :line 1
                   :old "abcd" :replacement "X" :description "first"))
         (e2 (list :file "a.el" :rule "r" :start 3 :end 7 :line 1
                   :old "cdef" :replacement "Y" :description "overlap"))
         (e3 (list :file "a.el" :rule "r" :start 10 :end 12 :line 1
                   :old "hi" :replacement "HI" :description "disjoint")))
    (pcase-let ((`(,accepted . ,skipped)
                 (builder-elisp-lint--partition-edits (list e1 e2 e3))))
      (should (= (length accepted) 2))
      (should (= (length skipped) 1))
      ;; Bottom-up ordering keeps start 3..7 ("overlap") and skips 1..5 ("first").
      (should (equal (plist-get (car skipped) :description) "first"))))
  ;; Broken paren result leaves file untouched
  (builder-lint-test--with-rules
    (builder-elisp-define-rule
     'break-paren :scope 'ast-node :severity 'info :doc "Bad fix."
     :check #'ignore
     :fix (lambda (ctx)
            (when (eq (plist-get ctx :head) 'foo)
              (list :start (plist-get ctx :form-start)
                    :end (plist-get ctx :form-end)
                    :replacement "(foo"
                    :description "break")))
     :examples '(:bad ("(foo)") :good ("(bar)")))
    (builder-lint-test--with-dir dir
      (let ((file (expand-file-name "x.el" dir)))
        (with-temp-file file (insert "(foo 1)\n"))
        (let ((res (builder-elisp-lint-fix
                    file :rules '(break-paren) :dry-run nil)))
          (should (equal (plist-get res :status) "error"))
          (should (= (length (plist-get res :errors)) 1))
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal (buffer-string) "(foo 1)\n"))))))))

(ert-deftest builder-lint-test/style-keyword-key-and-exceptions ()
  "style-keyword-key flags plist quoted keys and flag-heavy &optional."
  (with-temp-buffer
    (insert "(defun bad-plist (p) (plist-get p 'strict))\n"
            "(defun bad-opts (a &optional b c d) (list a b c d))\n"
            "(defun bad-flags (a &optional dry-run force) (list a dry-run force))\n"
            "(defun ok-plist (p) (plist-get p :strict))\n"
            "(defun ok-nil (p) (plist-get p 'nil))\n"
            "(defun ok-map (m) (map-elt m 'strict))\n"
            "(defun ok-alist (a) (assq 'strict a))\n"
            "(defun ok-sym (s) (get s 'strict))\n"
            "(defun ok-dyn (p k) (plist-get p k))\n")
    (delay-mode-hooks (emacs-lisp-mode))
    (let* ((hits (builder-elisp-lint-buffer
                  (current-buffer) :rules '(style-keyword-key)))
           (lines (seq-map (lambda (f) (plist-get f :line)) hits)))
      (should (equal lines '(1 2 3))))))

(ert-deftest builder-lint-test/style-symbol-value-and-exceptions ()
  "style-symbol-value flags keyword/string enums while exempting keys and JSON."
  (with-temp-buffer
    (insert "(defun bad-eq (x) (eq x :ready))\n"
            "(defun bad-memq (x) (memq x '(:a :b)))\n"
            "(defun bad-pcase (x) (pcase x (:open 1)))\n"
            "(defun bad-list () (list :status :ready))\n"
            "(defun bad-str (s) (member s '(\"error\" \"warning\")))\n"
            "(defcustom bad-opt 'a \"Doc.\" :type '(choice (const :tag \"A\" :a)))\n"
            "(defun ok-sym (x) (eq x 'ready))\n"
            "(defun ok-json (x) (eq x :json-false))\n"
            "(defun ok-list () (list :status 'ready :flag t))\n"
            "(defun ok-pat (x) (pcase x (`(:k ,v) v)))\n"
            "(defun ok-wire (s) (json-serialize (list :k (member s '(\"a\" \"b\")))))\n")
    (delay-mode-hooks (emacs-lisp-mode))
    (let* ((hits (builder-elisp-lint-buffer
                  (current-buffer) :rules '(style-symbol-value)))
           (lines (seq-map (lambda (f) (plist-get f :line)) hits)))
      (should (equal lines '(1 2 3 4 5 6))))))

(ert-deftest builder-lint-test/style-positional-nth-and-exceptions ()
  "style-positional-nth enforces exceptions, grouping, and pcase-let advice."
  (with-temp-buffer
    (insert "(defun f-ok-dyn (i xs) (nth i xs))\n"
            "(defun f-ok-setf (xs) (setf (nth 0 xs) 1))\n"
            "(defun f-ok-org () (nth 2 (org-heading-components)))\n"
            "(defun f-bad-file (p) (nth 7 (file-attributes p)))\n"
            "(defun f-bad-group (e) (list (nth 0 e) (nth 2 e) (nth 3 e)))\n"
            "(defun f-bad-zero (xs) (nth 0 xs))\n"
            "(defun f-bad-one (xs) (nth 1 xs))\n")
    (delay-mode-hooks (emacs-lisp-mode))
    (let* ((hits (builder-elisp-lint-buffer
                  (current-buffer) :file "/tmp/src/demo.el"
                  :rules '(style-positional-nth)))
           (lines (seq-map (lambda (f) (plist-get f :line)) hits))
           (group-hit (seq-find (lambda (f) (= (plist-get f :line) 5)) hits))
           (zero-hit (seq-find (lambda (f) (= (plist-get f :line) 6)) hits)))
      (should (equal lines '(4 5 5 5 6 7)))
      (should (seq-every-p (lambda (f) (equal (plist-get f :severity) "info")) hits))
      (should (string-match-p "pcase-let" (plist-get group-hit :message)))
      (should (string-match-p "pcase-let" (plist-get zero-hit :message)))
      (should-not (string-match-p "car\\|cadr" (plist-get zero-hit :message))))
    ;; Test files are exempted by default
    (should-not (builder-elisp-lint-buffer
                 (current-buffer) :file "/tmp/pkg/test/test-demo.el"
                 :rules '(style-positional-nth)))
    ;; No car/cadr autofix is registered
    (should-not (builder-elisp-lint-rule-fix
                 (builder-elisp-lint-get-rule 'style-positional-nth)))))

(ert-deftest builder-lint-test/style-manual-rest-parsing ()
  "style-manual-rest-parsing flags plist/loop parsing and exempts forwarding."
  (with-temp-buffer
    (insert "(defun bad-plist (&rest args) (plist-get args :foo))\n"
            "(defun bad-loop (&rest args) (while args (pop args)))\n"
            "(defun ok-fwd (&rest args) (apply #'list args))\n"
            "(defmacro ok-body (&body body) `(progn ,@body))\n"
            "(cl-defun ok-key (&key foo) foo)\n")
    (delay-mode-hooks (emacs-lisp-mode))
    (let* ((hits (builder-elisp-lint-buffer
                  (current-buffer) :rules '(style-manual-rest-parsing)))
           (lines (seq-map (lambda (f) (plist-get f :line)) hits)))
      (should (equal lines '(1 2))))))

(ert-deftest builder-lint-test/style-collapsible-when-let-and-double-negation ()
  "New nesting and double-negation rules flag code and skip noise/data."
  (with-temp-buffer
    (insert "(defun f-nested-when (a b) (when a (when b (message \"hi\"))))\n"
            "(defun f-when-let (a x) (when a (let ((v x)) (message \"%s\" v))))\n"
            "(defun f-when-let-when (a b x) (when a (let ((v x)) (when b v))))\n"
            "(defun f-ok-multi (a b) (when a (message \"1\") (when b 2)))\n"
            "(defun f-ok-dyn (c) (when c (let ((save-silently t)) (save-buffer))))\n"
            "(defun f-ok-when-let (x) (when-let* ((v x)) v))\n"
            "(defun f-quoted () '(when a (when b c)))\n"
            "(defun f-dneg-1 (x) (when (not (not x)) t))\n"
            "(defun f-dneg-2 (x) (null (null x)))\n"
            "(defun f-ok-not-null (x) (not (null x)))\n"
            "(defun f-dneg-quoted () '(not (not x)))\n"
            "(defun f-dneg-ignored (x) (not (not x))) ; builder-lint: ignore style-double-negation -- boolean coercion\n")
    (delay-mode-hooks (emacs-lisp-mode))
    (let* ((when-hits (builder-elisp-lint-buffer
                       (current-buffer)
                       :rules '(style-collapsible-when-let)))
           (when-lines (seq-map (lambda (f) (plist-get f :line)) when-hits))
           (dneg-hits (builder-elisp-lint-buffer
                       (current-buffer)
                       :rules '(style-double-negation)))
           (dneg-lines (seq-map (lambda (f) (plist-get f :line)) dneg-hits)))
      (should (equal when-lines '(1 2 3)))
      (should (seq-every-p (lambda (f) (equal (plist-get f :severity) "info"))
                           when-hits))
      (should (equal dneg-lines '(8 9)))
      (should (seq-every-p (lambda (f) (equal (plist-get f :severity) "info"))
                           dneg-hits)))))

(ert-deftest builder-lint-test/standalone-no-builder-deps ()
  "Lint engine and rules load with zero other `builder-*' dependencies."
  (let ((dir (file-name-directory (locate-library "builder-elisp-lint"))))
    (seq-do
     (lambda (name)
       (with-temp-buffer
         (insert-file-contents (expand-file-name name dir))
         (goto-char (point-min))
         (let (form)
           (while (setq form (ignore-errors (read (current-buffer))))
             (when (and (consp form)
                        (eq (car form) 'require)
                        (consp (cadr form))
                        (eq (car (cadr form)) 'quote))
               (let ((feat (cadr (cadr form))))
                 (when (string-prefix-p "builder-" (symbol-name feat))
                   (should (eq feat 'builder-elisp-lint)))))))))
     '("builder-elisp-lint.el" "builder-elisp-lint-rules.el"))))

(ert-deftest builder-lint-test/style-org-raw-heading-regex ()
  "style-org-raw-heading-regex flags raw Org heading regexes and skips data."
  (with-temp-buffer
    (insert "(defun f-re () (re-search-forward org-heading-regexp nil t))\n"
            "(defun f-str () (re-search-forward \"^\\\\*+ \" nil t))\n"
            "(defun f-ok-api () (org-map-entries #'point t nil))\n"
            "(defun f-ok-other () (re-search-forward \"^foo\" nil t))\n"
            "(defun f-quoted () '(re-search-forward org-heading-regexp nil t))\n"
            "(defun f-ignored () (re-search-forward org-heading-regexp nil t)) ; builder-lint: ignore style-org-raw-heading-regex -- fast pre-scan\n")
    (delay-mode-hooks (emacs-lisp-mode))
    (let* ((hits (builder-elisp-lint-buffer
                  (current-buffer) :rules '(style-org-raw-heading-regex)))
           (lines (seq-map (lambda (f) (plist-get f :line)) hits)))
      (should (equal lines '(1 2)))
      (should (seq-every-p (lambda (f) (equal (plist-get f :severity) "info"))
                           hits)))))

(ert-deftest builder-lint-test/let-underscore-guard ()
  "let-underscore-guard flags `(_ expr)' in `*-let*' forms and skips safe uses."
  (with-temp-buffer
    (insert "(defun f-when-star (p x) (when-let* ((_ (pred p)) (v x)) v))\n"
            "(defun f-if-star (p x) (if-let* ((_ (pred p)) (v x)) v 0))\n"
            "(defun f-and-star (p x) (and-let* ((_ (pred p)) (v x)) v))\n"
            "(defun f-when (p x) (when-let ((_ (pred p))) x))\n"
            "(defun f-if (p x) (if-let ((_ (pred p))) x nil))\n"
            "(defun f-multi (a b) (when-let* ((_ a) (_ b)) t))\n"
            "(defun f-ok-anon (p x) (when-let* (((pred p)) (v x)) v))\n"
            "(defun f-ok-let-star (x) (let* ((_ (side-effect x))) x))\n"
            "(defun f-ok-quoted () '(when-let* ((_ x)) x))\n"
            "(defun f-ok-ignored (p x) (when-let* ((_ (pred p)) (v x)) v)) ; builder-lint: ignore let-underscore-guard -- Emacs 30+ only\n")
    (delay-mode-hooks (emacs-lisp-mode))
    (let* ((hits (builder-elisp-lint-buffer
                  (current-buffer) :rules '(let-underscore-guard)))
           (lines (seq-map (lambda (f) (plist-get f :line)) hits)))
      (should (equal lines '(1 2 3 4 5 6 6)))
      (should (seq-every-p (lambda (f) (equal (plist-get f :severity) "info"))
                           hits)))))

(provide 'test-builder-elisp-lint)
;;; test-builder-elisp-lint.el ends here
