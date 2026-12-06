;;; claude-code-ide-sessions-test.el --- Tests for claude-code-ide-sessions -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs --batch -L lisp $(for d in straight/build/*/; do printf -- "-L %s " "$d"; done) \
;;     -l ert -l lisp/test/claude-code-ide-sessions-test.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; Sections follow `claude-code-ide-sessions.el': session context, then
;; the dashboard.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'claude-code-ide-sessions)

;;; Helpers

(defun claude-code-ide-sessions-test--git (dir &rest args)
  "Run git with ARGS in DIR, signalling on failure."
  (let ((default-directory (file-name-as-directory dir)))
    (unless (eql 0 (apply #'call-process "git" nil nil nil
                          "-c" "user.name=t" "-c" "user.email=t@t"
                          args))
      (error "git %S failed in %s" args dir))))

(defun claude-code-ide-sessions-test--git-info (dir)
  "Return the git info for DIR, waiting for the asynchronous lookup."
  (let ((done nil) (result nil))
    (claude-code-ide-sessions--git-info-async
     dir (lambda (info) (setq result info done t)))
    (with-timeout (10 (error "git info timed out"))
      (while (not done) (accept-process-output nil 0.05)))
    result))

(defmacro claude-code-ide-sessions-test--with-cache (&rest body)
  "Run BODY with a fresh git cache and no pending lookups."
  (declare (indent 0))
  `(let ((claude-code-ide-sessions--git-cache (make-hash-table :test #'equal))
         (claude-code-ide-sessions--git-pending (make-hash-table :test #'equal)))
     ,@body))

;;; Session Context

(ert-deftest claude-code-ide-sessions-test-parse-branch ()
  (should (equal (claude-code-ide-sessions--parse-git-info
                  "/r" "/r/.git" "/r/.git" "main" "abc1234")
                 '(:repo "/r" :branch "main" :worktree nil))))

(ert-deftest claude-code-ide-sessions-test-parse-worktree-detached ()
  (should (equal (claude-code-ide-sessions--parse-git-info
                  "/r/.claude/worktrees/pr-1" "/r/.git" "/r/.git/worktrees/pr-1"
                  "" "abc1234")
                 '(:repo "/r" :branch "abc1234" :worktree t))))

(ert-deftest claude-code-ide-sessions-test-git-info-real-repo ()
  (let* ((root (file-truename (make-temp-file "ccis-repo" t)))
         (main (expand-file-name "main" root))
         (tree (expand-file-name "tree" root)))
    (unwind-protect
        (progn
          (make-directory main)
          (claude-code-ide-sessions-test--git main "init" "-q" "-b" "main")
          (claude-code-ide-sessions-test--git main "commit" "-q" "--allow-empty" "-m" "x")
          (claude-code-ide-sessions-test--git main "worktree" "add" "-q" "-b" "feat" tree)
          (let ((info (claude-code-ide-sessions-test--git-info main)))
            (should (equal (plist-get info :branch) "main"))
            (should-not (plist-get info :worktree))
            (should (equal (plist-get info :repo) main)))
          (let ((info (claude-code-ide-sessions-test--git-info tree)))
            (should (equal (plist-get info :branch) "feat"))
            (should (plist-get info :worktree))
            (should (equal (plist-get info :repo) main))))
      (delete-directory root t))))

(ert-deftest claude-code-ide-sessions-test-git-info-non-repo ()
  (let ((dir (make-temp-file "ccis-plain" t)))
    (unwind-protect
        (let ((process-environment (cons (format "GIT_CEILING_DIRECTORIES=%s"
                                                 (file-name-directory
                                                  (directory-file-name dir)))
                                         process-environment)))
          (should-not (claude-code-ide-sessions-test--git-info dir)))
      (delete-directory dir t))))

(ert-deftest claude-code-ide-sessions-test-git-info-detached-head ()
  (let ((dir (file-truename (make-temp-file "ccis-detached" t))))
    (unwind-protect
        (progn
          (claude-code-ide-sessions-test--git dir "init" "-q" "-b" "main")
          (claude-code-ide-sessions-test--git dir "commit" "-q" "--allow-empty" "-m" "x")
          (claude-code-ide-sessions-test--git dir "checkout" "-q" "--detach")
          (should (string-match-p "\\`[0-9a-f]\\{7,\\}\\'"
                                  (plist-get (claude-code-ide-sessions-test--git-info dir)
                                             :branch))))
      (delete-directory dir t))))

(ert-deftest claude-code-ide-sessions-test-git-info-missing-dir ()
  (let ((dir (expand-file-name "ccis-gone" (make-temp-file "ccis-parent" t))))
    (should-not (claude-code-ide-sessions-test--git-info dir))))

(ert-deftest claude-code-ide-sessions-test-context-missing-dir-retries ()
  (claude-code-ide-sessions-test--with-cache
    (let* ((dir (expand-file-name "ccis-gone/" (make-temp-file "ccis-parent" t)))
           (session (make-claude-code-ide-mcp-session :project-dir dir)))
      (should-not (claude-code-ide-sessions-context session))
      (with-timeout (5 (error "lookup did not finish"))
        (while (gethash dir claude-code-ide-sessions--git-pending)
          (accept-process-output nil 0.05)))
      (should (gethash dir claude-code-ide-sessions--git-cache)))))

(ert-deftest claude-code-ide-sessions-test-context-merges-extensions ()
  (claude-code-ide-sessions-test--with-cache
    (let ((session (make-claude-code-ide-mcp-session :project-dir "/r/"))
          (claude-code-ide-sessions-context-functions
           (list (lambda (_session) '(:pr 1)))))
      (puthash (expand-file-name "/r/") (cons (float-time) '(:repo "/r" :branch "main" :worktree nil))
               claude-code-ide-sessions--git-cache)
      (let ((context (claude-code-ide-sessions-context session)))
        (should (equal (plist-get context :pr) 1))
        (should (equal (plist-get context :branch) "main"))))))

(ert-deftest claude-code-ide-sessions-test-context-starts-fetch-once ()
  (claude-code-ide-sessions-test--with-cache
    (let ((session (make-claude-code-ide-mcp-session :project-dir "/r/"))
          (calls 0))
      (cl-letf (((symbol-function 'claude-code-ide-sessions--git-info-async)
                 (lambda (_dir _callback) (cl-incf calls))))
        (claude-code-ide-sessions-context session)
        (claude-code-ide-sessions-context session))
      (should (= calls 1)))))

;;; Dashboard

(defmacro claude-code-ide-sessions-test--with-sessions (&rest body)
  "Run BODY with two stub sessions, `session-a' used before `session-b'.
Bound for BODY: `session-a', `session-b', and `contexts', an alist from
session to the context `claude-code-ide-sessions-context' returns.
Titles are idle \"Fix bug\" and recaps \"did X\" for every session."
  (declare (indent 0))
  `(let* ((buffer-a (generate-new-buffer "*claude-code[a]*"))
          (buffer-b (generate-new-buffer "*claude-code[b]*"))
          (session-a (make-claude-code-ide-mcp-session
                      :buffer buffer-a :last-used 1.0 :project-dir "/r/a/"))
          (session-b (make-claude-code-ide-mcp-session
                      :buffer buffer-b :last-used 2.0 :project-dir "/r/b/"))
          (contexts nil))
     (unwind-protect
         (cl-letf (((symbol-function 'claude-code-ide-mcp--active-sessions)
                    (lambda () (list session-a session-b)))
                   ((symbol-function 'claude-code-ide-config--session-title)
                    (lambda (_s) '(idle . "Fix bug")))
                   ((symbol-function 'claude-code-ide-config--session-recap)
                    (lambda (_s) "did X"))
                   ((symbol-function 'claude-code-ide-sessions-context)
                    (lambda (s) (cdr (assq s contexts)))))
           ,@body)
       (dolist (b (list buffer-a buffer-b "*Claude Sessions*"))
         (when (get-buffer b)
           (let ((kill-buffer-query-functions nil)) (kill-buffer b)))))))

(defun claude-code-ide-sessions-test--row (session)
  "Return the dashboard row vector for SESSION."
  (cadr (assq session (claude-code-ide-sessions--entries))))

(defun claude-code-ide-sessions-test--column (session name)
  "Return SESSION's cell in the dashboard column called NAME."
  (aref (claude-code-ide-sessions-test--row session)
        (cl-position name claude-code-ide-sessions-columns
                     :key #'car :test #'equal)))

(ert-deftest claude-code-ide-sessions-test-entries-mru-order ()
  (claude-code-ide-sessions-test--with-sessions
    (should (equal (mapcar #'car (claude-code-ide-sessions--entries))
                   (list session-b session-a)))))

(ert-deftest claude-code-ide-sessions-test-entries-columns ()
  (claude-code-ide-sessions-test--with-sessions
    (push (cons session-a '(:repo "/r" :branch "feat" :worktree t)) contexts)
    (should (equal (claude-code-ide-sessions-test--column session-a "State") "idle"))
    (should (equal (claude-code-ide-sessions-test--column session-a "Branch") "⎇ feat"))
    (should (equal (claude-code-ide-sessions-test--column session-a "Title") "Fix bug"))
    (should (equal (claude-code-ide-sessions-test--column session-a "Recap") "did X"))))

(ert-deftest claude-code-ide-sessions-test-entries-non-repo ()
  (claude-code-ide-sessions-test--with-sessions
    (should (equal (claude-code-ide-sessions-test--column session-a "Branch") ""))))

(ert-deftest claude-code-ide-sessions-test-entries-skip-dead-buffers ()
  (claude-code-ide-sessions-test--with-sessions
    (kill-buffer (claude-code-ide-mcp-session-buffer session-a))
    (should (equal (mapcar #'car (claude-code-ide-sessions--entries))
                   (list session-b)))))

(ert-deftest claude-code-ide-sessions-test-extra-column ()
  (claude-code-ide-sessions-test--with-sessions
    (push (cons session-a '(:pr 7)) contexts)
    (let ((claude-code-ide-sessions-columns
           (append (butlast claude-code-ide-sessions-columns)
                   (list (list "PR" 6 (lambda (_s c) (format "#%s" (plist-get c :pr)))))
                   (last claude-code-ide-sessions-columns))))
      (should (equal (claude-code-ide-sessions-test--column session-a "PR") "#7"))
      (should (equal (claude-code-ide-sessions-test--column session-a "Recap") "did X")))))

(ert-deftest claude-code-ide-sessions-test-empty ()
  (cl-letf (((symbol-function 'claude-code-ide-mcp--active-sessions) #'ignore))
    (unwind-protect
        (progn
          (claude-code-ide-sessions-dashboard)
          (with-current-buffer "*Claude Sessions*"
            (should (derived-mode-p 'claude-code-ide-sessions-mode))
            (should-not tabulated-list-entries)))
      (kill-buffer "*Claude Sessions*"))))

(ert-deftest claude-code-ide-sessions-test-timer-stops-on-kill ()
  (claude-code-ide-sessions-test--with-sessions
    (claude-code-ide-sessions-dashboard)
    (let ((timer (buffer-local-value 'claude-code-ide-sessions--timer
                                     (get-buffer "*Claude Sessions*"))))
      (should (timerp timer))
      (kill-buffer "*Claude Sessions*")
      (should-not (memq timer timer-list)))))

(ert-deftest claude-code-ide-sessions-test-timer-restarts-when-shown ()
  (claude-code-ide-sessions-test--with-sessions
    (claude-code-ide-sessions-dashboard)
    (with-current-buffer "*Claude Sessions*"
      (claude-code-ide-sessions--stop-timer)
      (should (memq #'claude-code-ide-sessions--on-shown window-buffer-change-functions))
      (claude-code-ide-sessions--on-shown (selected-window))
      (should (timerp claude-code-ide-sessions--timer)))))

(ert-deftest claude-code-ide-sessions-test-refresh-keeps-other-window-row ()
  (claude-code-ide-sessions-test--with-sessions
    (claude-code-ide-sessions-dashboard)
    (let* ((buffer (get-buffer "*Claude Sessions*"))
           (other (split-window)))
      (unwind-protect
          (progn
            (set-window-buffer other buffer)
            (switch-to-buffer (get-buffer-create "*scratch*"))
            (should-not (eq (selected-window) other))
            (let ((id (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 1)
                        (set-window-point other (point))
                        (tabulated-list-get-id))))
              (should id)
              (with-current-buffer buffer
                (claude-code-ide-sessions--refresh)
                (should (eq (tabulated-list-get-id (window-point other)) id)))))
        (delete-window other)))))

(ert-deftest claude-code-ide-sessions-test-kill-confirms ()
  (claude-code-ide-sessions-test--with-sessions
    (claude-code-ide-sessions-dashboard)
    (with-current-buffer "*Claude Sessions*"
      (goto-char (point-min))
      (let ((target (tabulated-list-get-id))
            (kill-buffer-query-functions nil))
        (cl-letf (((symbol-function 'yes-or-no-p) #'ignore))
          (claude-code-ide-sessions-kill))
        (should (buffer-live-p (claude-code-ide-mcp-session-buffer target)))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_p) t)))
          (claude-code-ide-sessions-kill))
        (should-not (buffer-live-p (claude-code-ide-mcp-session-buffer target)))))))

(provide 'claude-code-ide-sessions-test)
;;; claude-code-ide-sessions-test.el ends here
