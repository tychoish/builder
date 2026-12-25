;;; test-builder-mcp.el --- Tests for builder-mcp tools -*- lexical-binding: t; -*-

;;; Commentary:
;; Comprehensive ERT tests for the MCP tools registered in `builder-mcp':
;; `discover_tasks', `run_task', `read_buffer', `await_build', `list_buffers',
;; `builder_byte_compile' (and `byte_compile' alias), `builder_package_unused',
;; and `builder-mcp-call-tool' error handling.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'compile)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'mcpkit)
(require 'builder-core)
(require 'builder-elisp)
(require 'builder-isolate-elisp)
(require 'builder-mcp)

(defmacro builder-mcp-test--with-dir (var &rest body)
  "Run BODY with VAR bound to a temporary directory, deleted afterwards."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file "builder-mcp-test-" t))))
     (unwind-protect
         (progn ,@body)
       (ignore-errors (delete-directory ,var t)))))

(defun builder-mcp-test--cleanup-buffer (buf)
  "Terminate any live process in BUF and kill BUF if it is live."
  (when (buffer-live-p buf)
    (when-let* ((proc (get-buffer-process buf)))
      (when (process-live-p proc)
        (ignore-errors (delete-process proc))))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buf))))

(defmacro builder-mcp-test--with-buffer (var name &rest body)
  "Run BODY with VAR bound to fresh buffer NAME, cleaned up afterwards."
  (declare (indent 2))
  `(let ((,var (generate-new-buffer ,name)))
     (unwind-protect
         (progn ,@body)
       (builder-mcp-test--cleanup-buffer ,var))))

;;;; Tool lookup & dispatch

(ert-deftest builder-mcp-test/call-unknown-tool-errors ()
  "Calling an unregistered MCP tool via `builder-mcp-call-tool' signals."
  (should-error (builder-mcp-call-tool 'nonexistent-builder-mcp-tool nil)))

(ert-deftest builder-mcp-test/call-tool-rejects-non-plist-args ()
  "Passing an alist instead of a plist to `builder-mcp-call-tool' signals."
  (should-error (builder-mcp-call-tool 'discover_tasks '((directory . "/tmp/")))))

;;;; discover_tasks

(ert-deftest builder-mcp-test/discover-tasks-format-and-sorting ()
  "`discover_tasks' converts `map-values' to plists sorted by priority."
  (let ((table (make-hash-table :test #'equal))
        captured-dir
        captured-cmd)
    (builder--add-candidate
     table
     (make-builder-candidate
      :id 'low-priority
      :action 'lint
      :name "lint-task"
      :command "cargo clippy"
      :directory "/tmp/proj-a/"
      :priority 20
      :annotation "lint annotation"))
    (builder--add-candidate
     table
     (make-builder-candidate
      :id 'high-priority
      :action 'test
      :name "test-task"
      :command "cargo test"
      :directory "/tmp/proj-a/"
      :priority 5
      :annotation "test annotation"))
    (builder--add-candidate
     table
     (make-builder-candidate
      :id nil
      :action nil
      :name "fallback-task"
      :command nil
      :directory nil
      :priority 10
      :annotation nil))
    (cl-letf (((symbol-function 'builder--get-candidates)
               (lambda (dir cmd)
                 (setq captured-dir dir
                       captured-cmd cmd)
                 table)))
      (let ((res (builder-mcp-call-tool
                  'discover_tasks
                  '(:directory "/tmp/proj-a/" :command "test"))))
        (should (equal captured-dir "/tmp/proj-a/"))
        (should (equal captured-cmd "test"))
        (should (= (length res) 3))
        (should (equal (seq-map (lambda (item) (plist-get item :priority)) res)
                       '(5 10 20)))
        (let ((first (nth 0 res))
              (second (nth 1 res))
              (third (nth 2 res)))
          (should (equal (plist-get first :id) "high-priority"))
          (should (equal (plist-get first :action) "test"))
          (should (equal (plist-get first :name) "test-task"))
          (should (equal (plist-get first :command) "cargo test"))
          (should (equal (plist-get first :directory) "/tmp/proj-a/"))
          (should (equal (plist-get first :annotation) "test annotation"))
          (should-not (plist-get second :id))
          (should-not (plist-get second :action))
          (should (equal (plist-get second :name) "fallback-task"))
          (should (equal (plist-get second :command) "fallback-task"))
          (should (equal (plist-get second :directory) "/tmp/proj-a/"))
          (should (equal (plist-get second :annotation) ""))
          (should (equal (plist-get third :id) "low-priority")))))))

(ert-deftest builder-mcp-test/discover-tasks-defaults-and-empty ()
  "`discover_tasks' defaults directory and returns nil for non-hash-tables."
  (let ((default-directory "/tmp/")
        captured-dir)
    (cl-letf (((symbol-function 'builder--get-candidates)
               (lambda (dir _cmd)
                 (setq captured-dir dir)
                 nil)))
      (should-not (builder-mcp-call-tool 'discover_tasks nil))
      (should (equal captured-dir "/tmp/")))))

;;;; run_task

(ert-deftest builder-mcp-test/run-task-by-target-and-id ()
  "`run_task' dispatches by :target and :id alias via `builder-select'."
  (builder-mcp-test--with-buffer comp-buf " *builder-mcp-run-target*"
    (let (calls)
      (cl-letf (((symbol-function 'builder-select)
                 (lambda (target &rest plist)
                   (push (cons target plist) calls)
                   comp-buf)))
        (let ((res-target (builder-mcp-call-tool
                           'run_task
                           '(:target "rust-test-workspace"
                             :directory "/tmp/ws/"
                             :buffer_name "*custom-target*"))))
          (should (equal (plist-get res-target :buffer_name)
                         (buffer-name comp-buf)))
          (should (equal (plist-get res-target :target) "rust-test-workspace"))
          (should (equal (plist-get res-target :directory) "/tmp/ws/"))
          (should (equal (plist-get res-target :status) "started")))
        (let ((res-id (builder-mcp-call-tool
                       'run_task
                       '(:id "build" :directory "/tmp/ws2/"))))
          (should (equal (plist-get res-id :target) "build"))
          (should (equal (plist-get res-id :directory) "/tmp/ws2/"))
          (should (equal (plist-get res-id :status) "started")))
        (setq calls (nreverse calls))
        (should (equal (nth 0 calls)
                       '(rust-test-workspace :force t :directory "/tmp/ws/"
                                             :buffer-name "*custom-target*")))
        (should (equal (nth 1 calls)
                       '(build :force t :directory "/tmp/ws2/"
                               :buffer-name nil)))))))

(ert-deftest builder-mcp-test/run-task-raw-command ()
  "`run_task' executes a raw :command in a compilation buffer."
  (builder-mcp-test--with-dir dir
    (let ((custom-name "*builder-mcp-test-raw-cmd*")
          (default-name (format "*compilation*<%s>"
                                (file-name-nondirectory
                                 (directory-file-name dir))))
          buf-custom
          buf-default)
      (unwind-protect
          (progn
            (let ((res (builder-mcp-call-tool
                        'run_task
                        (list :command "echo mcp-raw-ok"
                              :directory dir
                              :buffer_name custom-name))))
              (setq buf-custom (get-buffer (plist-get res :buffer_name)))
              (should (buffer-live-p buf-custom))
              (should (equal (plist-get res :buffer_name) custom-name))
              (should (equal (plist-get res :command) "echo mcp-raw-ok"))
              (should (equal (plist-get res :directory) dir))
              (should (equal (plist-get res :status) "started"))
              (builder-mcp-call-tool
               'await_build (list :buffer_name custom-name :timeout_seconds 5))
              (let ((read-res (builder-mcp-call-tool
                               'read_buffer (list :buffer_name custom-name))))
                (should (string-match-p "mcp-raw-ok"
                                        (plist-get read-res :output)))))
            (let ((res2 (builder-mcp-call-tool
                         'run_task
                         (list :command "true" :directory dir))))
              (setq buf-default (get-buffer (plist-get res2 :buffer_name)))
              (should (buffer-live-p buf-default))
              (should (equal (plist-get res2 :buffer_name) default-name))
              (should (equal (plist-get res2 :status) "started"))
              (builder-mcp-call-tool
               'await_build (list :buffer_name default-name :timeout_seconds 5))))
        (builder-mcp-test--cleanup-buffer buf-custom)
        (builder-mcp-test--cleanup-buffer buf-default)))))

(ert-deftest builder-mcp-test/run-task-missing-and-error ()
  "`run_task' errors when neither target/id nor command is given or target fails."
  (should-error (builder-mcp-call-tool 'run_task '(:directory "/tmp/")))
  (cl-letf (((symbol-function 'builder-select)
             (lambda (&rest _) (error "Unknown target"))))
    (should-error (builder-mcp-call-tool 'run_task '(:target "missing")))))

;;;; read_buffer

(ert-deftest builder-mcp-test/read-buffer-missing ()
  "`read_buffer' reports missing buffers without erroring."
  (let ((res (builder-mcp-call-tool
              'read_buffer
              '(:buffer_name "*builder-mcp-definitely-missing*"))))
    (should (equal (plist-get res :buffer_name)
                   "*builder-mcp-definitely-missing*"))
    (should-not (plist-get res :exists))
    (should (equal (plist-get res :error) "Buffer not found"))))

(ert-deftest builder-mcp-test/read-buffer-tail-lines-and-all ()
  "`read_buffer' respects :tail_lines including 0 for the full buffer."
  (builder-mcp-test--with-buffer buf " *builder-mcp-read-tail*"
    (with-current-buffer buf
      (insert "line-1\nline-2\nline-3\nline-4\n"))
    (let ((tail2 (builder-mcp-call-tool
                  'read_buffer
                  (list :buffer_name (buffer-name buf) :tail_lines 2))))
      (should (eq (plist-get tail2 :exists) t))
      (should (equal (plist-get tail2 :status) "finished"))
      (should-not (plist-get tail2 :exit_status))
      (should (= (plist-get tail2 :total_lines) 4))
      (should (equal (plist-get tail2 :output) "line-3\nline-4\n")))
    (let ((all (builder-mcp-call-tool
                'read_buffer
                (list :buffer_name (buffer-name buf) :tail_lines 0))))
      (should (equal (plist-get all :output)
                     "line-1\nline-2\nline-3\nline-4\n")))
    (let ((default-tail (builder-mcp-call-tool
                         'read_buffer
                         (list :buffer_name (buffer-name buf)))))
      (should (equal (plist-get default-tail :output)
                     "line-1\nline-2\nline-3\nline-4\n")))))

(ert-deftest builder-mcp-test/read-buffer-process-statuses ()
  "`read_buffer' reports running, finished, and failed process states."
  (builder-mcp-test--with-buffer buf " *builder-mcp-read-proc*"
    (with-current-buffer buf
      (compilation-mode))
    (start-process "builder-mcp-sleep" buf "sleep" "10")
    (let ((running (builder-mcp-call-tool
                    'read_buffer (list :buffer_name (buffer-name buf)))))
      (should (equal (plist-get running :status) "running"))
      (should-not (plist-get running :exit_status)))
    (cl-letf (((symbol-function 'get-buffer-process) (lambda (_) 'fake-proc))
              ((symbol-function 'process-live-p) (lambda (_) nil))
              ((symbol-function 'process-exit-status) (lambda (_) 0)))
      (let ((finished (builder-mcp-call-tool
                       'read_buffer (list :buffer_name (buffer-name buf)))))
        (should (equal (plist-get finished :status) "finished"))
        (should (= (plist-get finished :exit_status) 0))))
    (cl-letf (((symbol-function 'get-buffer-process) (lambda (_) 'fake-proc))
              ((symbol-function 'process-live-p) (lambda (_) nil))
              ((symbol-function 'process-exit-status) (lambda (_) 2)))
      (let ((failed (builder-mcp-call-tool
                     'read_buffer (list :buffer_name (buffer-name buf)))))
        (should (equal (plist-get failed :status) "failed"))
        (should (= (plist-get failed :exit_status) 2))))))

;;;; Execution mode metadata

(ert-deftest builder-mcp-test/execution-mode-metadata ()
  "Builder MCP tools declare explicit :async or :blocking metadata."
  (let ((tools (mcpkit-service-tools (mcpkit-get-service 'builder))))
    (seq-do (lambda (name)
              (let ((tool (map-elt tools name)))
                (should tool)
                (should (mcpkit-tool-blocking tool))
                (should-not (mcpkit-tool-async tool))))
            '("discover_tasks" "builder_load_file"))
    (seq-do (lambda (name)
              (let ((tool (map-elt tools name)))
                (should tool)
                (should (mcpkit-tool-async tool))
                (should-not (mcpkit-tool-blocking tool))))
            '("await_build" "builder_byte_compile" "builder_run_tests"
              "elisp_preflight" "elisp_validate" "builder_package_build"
              "builder_package_unused" "doc_generate_api" "doc_validate"))))

;;;; await_build

(ert-deftest builder-mcp-test/await-build-yields-async ()
  "`await_build' returns before the awaited process exits and calls back."
  (builder-mcp-test--with-buffer buf " *builder-mcp-await-async*"
    (let* ((tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                          "await_build"))
           result)
      (start-process "builder-mcp-async" buf "sh" "-c" "sleep 0.08; exit 0")
      (funcall (mcpkit-tool-handler tool)
               (list :buffer_name (buffer-name buf) :timeout_seconds 5)
               (lambda (err res) (setq result (or err res))))
      (should-not result)
      (let ((deadline (+ (float-time) 5)))
        (while (and (not result) (< (float-time) deadline))
          (accept-process-output nil 0.05)))
      (should (equal (plist-get result :status) "finished"))
      (should (= (plist-get result :exit_status) 0)))))

(ert-deftest builder-mcp-test/await-build-missing-and-finished ()
  "`await_build' handles missing buffers and buffers without active processes."
  (let ((missing (builder-mcp-call-tool
                  'await_build '(:buffer_name "*builder-mcp-no-such-build*"))))
    (should (equal (plist-get missing :status) "not_found"))
    (should (equal (plist-get missing :error) "Buffer not found")))
  (builder-mcp-test--with-buffer buf " *builder-mcp-await-idle*"
    (let ((done (builder-mcp-call-tool
                 'await_build (list :buffer_name (buffer-name buf)))))
      (should (equal (plist-get done :buffer_name) (buffer-name buf)))
      (should (equal (plist-get done :status) "finished"))
      (should (equal (plist-get done :message) "No active process in buffer")))))

(ert-deftest builder-mcp-test/await-build-exit-and-timeout ()
  "`await_build' reports finished, failed, and timeout for build processes."
  (builder-mcp-test--with-buffer buf-ok " *builder-mcp-await-ok*"
    (start-process "builder-mcp-ok" buf-ok "sh" "-c" "sleep 0.05; exit 0")
    (let ((res (builder-mcp-call-tool
                'await_build
                (list :buffer_name (buffer-name buf-ok) :timeout_seconds 5))))
      (should (equal (plist-get res :status) "finished"))
      (should (= (plist-get res :exit_status) 0))
      (should (numberp (plist-get res :elapsed_seconds)))))
  (builder-mcp-test--with-buffer buf-fail " *builder-mcp-await-fail*"
    (start-process "builder-mcp-fail" buf-fail "sh" "-c" "sleep 0.05; exit 3")
    (let ((res (builder-mcp-call-tool
                'await_build
                (list :buffer_name (buffer-name buf-fail) :timeout_seconds 5))))
      (should (equal (plist-get res :status) "failed"))
      (should (= (plist-get res :exit_status) 3))
      (should (numberp (plist-get res :elapsed_seconds)))))
  (builder-mcp-test--with-buffer buf-slow " *builder-mcp-await-slow*"
    (start-process "builder-mcp-slow" buf-slow "sleep" "10")
    (let ((res (builder-mcp-call-tool
                'await_build
                (list :buffer_name (buffer-name buf-slow) :timeout_seconds 0.05))))
      (should (equal (plist-get res :status) "timeout"))
      (should (string-match-p "Timed out after" (plist-get res :message))))))

;;;; list_buffers

(ert-deftest builder-mcp-test/list-buffers-metadata-and-status ()
  "`list_buffers' returns only `compilation-mode' buffers with status and lines."
  (builder-mcp-test--with-buffer non-comp " *builder-mcp-non-comp*"
    (builder-mcp-test--with-buffer comp-idle " *builder-mcp-comp-idle*"
      (builder-mcp-test--with-buffer comp-run " *builder-mcp-comp-run*"
        (builder-mcp-test--with-buffer comp-done " *builder-mcp-comp-done*"
          (builder-mcp-test--with-buffer comp-fail " *builder-mcp-comp-fail*"
            (with-current-buffer comp-idle
              (compilation-mode)
              (let ((inhibit-read-only t))
                (insert "one\ntwo\nthree\n")))
            (with-current-buffer comp-run
              (compilation-mode))
            (start-process "builder-mcp-list-run" comp-run "sleep" "10")
            (with-current-buffer comp-done
              (compilation-mode)
              (let ((inhibit-read-only t))
                (insert "done\n")))
            (with-current-buffer comp-fail
              (compilation-mode))
            (cl-letf (((symbol-function 'get-buffer-process)
                       (let ((orig (symbol-function 'get-buffer-process)))
                         (lambda (b)
                           (cond
                            ((eq b comp-done) 'fake-done)
                            ((eq b comp-fail) 'fake-fail)
                            (t (funcall orig b))))))
                      ((symbol-function 'process-live-p)
                       (let ((orig (symbol-function 'process-live-p)))
                         (lambda (p)
                           (if (memq p '(fake-done fake-fail))
                               nil
                             (funcall orig p)))))
                      ((symbol-function 'process-exit-status)
                       (let ((orig (symbol-function 'process-exit-status)))
                         (lambda (p)
                           (pcase p
                             ('fake-done 0)
                             ('fake-fail 1)
                             (_ (funcall orig p)))))))
              (let* ((listed (builder-mcp-call-tool 'list_buffers nil))
                     (find-entry (lambda (buf)
                                   (seq-find (lambda (item)
                                               (equal (plist-get item :buffer_name)
                                                      (buffer-name buf)))
                                             listed))))
                (should-not (funcall find-entry non-comp))
                (let ((e-idle (funcall find-entry comp-idle))
                      (e-run (funcall find-entry comp-run))
                      (e-done (funcall find-entry comp-done))
                      (e-fail (funcall find-entry comp-fail)))
                  (should (equal (plist-get e-idle :status) "idle"))
                  (should (= (plist-get e-idle :lines) 3))
                  (should (equal (plist-get e-run :status) "running"))
                  (should (equal (plist-get e-done :status) "finished"))
                  (should (= (plist-get e-done :lines) 1))
                  (should (equal (plist-get e-fail :status) "failed")))))))))))

;;;; builder_byte_compile & byte_compile alias

(ert-deftest builder-mcp-test/byte-compile-wrapper-and-alias ()
  "`builder_byte_compile' formats compile status/log asynchronously and registers alias."
  (should (equal (cdr (assoc "byte_compile" mcpkit-tool-aliases))
                 "builder_byte_compile"))
  (let ((svcs (list (cons (mcpkit-get-service 'builder) 'namespace))))
    (should (equal (mcpkit-resolve-tool-name "byte_compile" svcs)
                   "builder__builder_byte_compile")))
  (let ((had-log (get-buffer "*Compile-Log*"))
        (tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                       "builder_byte_compile"))
        pending)
    (unwind-protect
        (cl-letf (((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
                   (lambda (form cb)
                     (push (cons form cb) pending)
                     nil)))
          (let (ok bad)
            (funcall (mcpkit-tool-handler tool)
                     '(:file "/tmp/good.el")
                     (lambda (err res) (setq ok (or err res))))
            (funcall (mcpkit-tool-handler tool)
                     '(:file "/tmp/bad.el")
                     (lambda (err res) (setq bad (or err res))))
            ;; Non-blocking: neither callback has fired yet.
            (should-not ok)
            (should-not bad)
            (should (= (length pending) 2))
            (funcall (cdr (nth 1 pending)) '(t . "stub compile log line\n"))
            (funcall (cdr (nth 0 pending)) '(nil . "compile failed\n"))
            (should (equal (plist-get ok :file) "/tmp/good.el"))
            (should (equal (plist-get ok :status) "ok"))
            (should (eq (plist-get ok :success) t))
            (should (numberp (plist-get ok :duration_ms)))
            (should (string-match-p "stub compile log line" (plist-get ok :log)))
            (should (equal (plist-get bad :file) "/tmp/bad.el"))
            (should (equal (plist-get bad :status) "error"))
            (should (eq (plist-get bad :success) :json-false))))
      (unless had-log
        (builder-mcp-test--cleanup-buffer (get-buffer "*Compile-Log*"))))))

(ert-deftest builder-mcp-test/byte-compile-transport-error ()
  (let ((tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                       "builder_byte_compile"))
        callback calls)
    (cl-letf (((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
               (lambda (_form cb) (setq callback cb) nil)))
      (dolist (message '("Spawn failed" "No result"))
        (setq calls nil)
        (funcall (mcpkit-tool-handler tool)
                 '(:file "/tmp/test.el")
                 (lambda (err res) (push (cons err res) calls)))
        (funcall callback (list :status "error" :error message))
        (should (= (length calls) 1))
        (should-not (caar calls))
        (should (equal (plist-get (cdar calls) :status) "error"))
        (should (equal (plist-get (cdar calls) :log) message))))))

(ert-deftest builder-mcp-test/batch-transform-error ()
  (let (callback calls)
    (cl-letf (((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
               (lambda (_form cb) (setq callback cb) nil)))
      (builder-mcp--run-batch-async
       '(ignore)
       (lambda (err res) (push (cons err res) calls))
       (lambda (_result) (error "Transform failed")))
      (funcall callback '(t . "log"))
      (should (equal calls '(("Transform failed")))))))

(ert-deftest builder-mcp-test/byte-compile-isolated-file ()
  "`builder_byte_compile' compiles a clean file, fails a broken one, deletes .elc."
  (builder-mcp-test--with-dir tmp
    (let ((user-emacs-directory tmp)
          (good (expand-file-name "good.el" tmp))
          (bad (expand-file-name "bad.el" tmp))
          (had-log (get-buffer "*Compile-Log*")))
      (unwind-protect
          (progn
            (with-temp-file good
              (insert ";;; good.el --- Good -*- lexical-binding: t; -*-\n"
                      "(defun good-fn () \"Return 1.\" 1)\n"
                      "(provide 'good)\n"))
            (with-temp-file bad
              (insert ";;; bad.el --- Bad -*- lexical-binding: t; -*-\n"
                      "(defun bad-fn ()\n"))
            (let ((res-ok (builder-mcp-call-tool
                           'builder_byte_compile (list :file good))))
              (should (equal (plist-get res-ok :status) "ok"))
              (should (eq (plist-get res-ok :success) t))
              (should-not (file-exists-p (expand-file-name "good.elc" tmp))))
            (let ((res-bad (builder-mcp-call-tool
                            'builder_byte_compile (list :file bad))))
              (should (equal (plist-get res-bad :status) "error"))
              (should (eq (plist-get res-bad :success) :json-false))
              (should-not (file-exists-p (expand-file-name "bad.elc" tmp)))))
        (unless had-log
          (builder-mcp-test--cleanup-buffer (get-buffer "*Compile-Log*")))))))

;;;; builder_package_unused

(ert-deftest builder-mcp-test/package-unused-wrapper ()
  "`builder_package_unused' dispatches asynchronously with `package-selected-packages'."
  (let ((package-selected-packages '(alpha beta))
        (tool (map-elt (mcpkit-service-tools (mcpkit-get-service 'builder))
                       "builder_package_unused"))
        captured-form
        captured-cb
        result)
    (cl-letf (((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
               (lambda (form cb)
                 (setq captured-form form
                       captured-cb cb)
                 nil)))
      (funcall (mcpkit-tool-handler tool) nil
               (lambda (err res) (setq result (or err res))))
      (should-not result)
      (should (string-match-p "alpha beta" (prin1-to-string captured-form)))
      (funcall captured-cb '(:status "ok" :unused_count 2 :unused_packages ["gamma" "delta"]))
      (should (equal (plist-get result :status) "ok"))
      (should (= (plist-get result :unused_count) 2))
      (should (equal (plist-get result :unused_packages) ["gamma" "delta"])))))

(ert-deftest builder-mcp-test/async-batch-tools-yield ()
  "`builder_package_build', `doc_generate_api', and `doc_validate' yield asynchronously."
  (let ((tools (mcpkit-service-tools (mcpkit-get-service 'builder))))
    (seq-do (lambda (spec)
              (let ((tool (map-elt tools (car spec)))
                    captured-cb
                    result)
                (cl-letf (((symbol-function 'builder-emacs-conf--fast-batch-eval-async)
                           (lambda (_form cb)
                             (setq captured-cb cb)
                             nil)))
                  (funcall (mcpkit-tool-handler tool) (cdr spec)
                           (lambda (err res) (setq result (or err res))))
                  (should-not result)
                  (should (functionp captured-cb))
                  (funcall captured-cb '(:status "ok"))
                  (should (equal (plist-get result :status) "ok")))))
            '(("builder_package_build" :directory "/tmp/pkg" :action "clean")
              ("doc_generate_api" :directory "/tmp/pkg" :dry_run t)
              ("doc_validate" :directory "/tmp/pkg")))))

(ert-deftest builder-mcp-test/package-unused-isolated-dir ()
  "`builder_package_unused' audits an isolated temporary `package-user-dir'."
  (builder-mcp-test--with-dir tmp
    (let* ((pkg-dir (expand-file-name "elpa/" tmp))
           (lisp-dir (expand-file-name "lisp/" tmp))
           (user-emacs-directory tmp)
           (package-user-dir pkg-dir)
           (package-selected-packages '(keep-pkg))
           (package-alist nil))
      (make-directory (expand-file-name "keep-pkg-1.0" pkg-dir) t)
      (make-directory (expand-file-name "declared-pkg-2.1" pkg-dir) t)
      (make-directory (expand-file-name "orphan-pkg-0.3" pkg-dir) t)
      (make-directory lisp-dir t)
      (with-temp-file (expand-file-name "init-demo.el" lisp-dir)
        (insert "(use-package declared-pkg :ensure nil)\n"))
      (let ((res (builder-mcp-call-tool 'builder_package_unused nil)))
        (should (equal (plist-get res :status) "ok"))
        (should (= (plist-get res :unused_count) 1))
        (should (equal (plist-get res :unused_packages) ["orphan-pkg"]))))))

(provide 'test-builder-mcp)
;;; test-builder-mcp.el ends here
