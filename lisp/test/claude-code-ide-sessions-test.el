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

(provide 'claude-code-ide-sessions-test)
;;; claude-code-ide-sessions-test.el ends here
