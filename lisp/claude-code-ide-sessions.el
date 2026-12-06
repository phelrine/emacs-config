;;; claude-code-ide-sessions.el --- Dashboard of Claude Code sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: Shogo Nagasaka
;; Keywords: tools

;;; Commentary:

;; Keeps track of what each Claude Code session is working on, so many
;; sessions stay tellable apart:
;; - Session context: the repository, branch, and whether the session
;;   runs in a git worktree, looked up asynchronously and cached.  Other
;;   modules add their own keys through
;;   `claude-code-ide-sessions-context-functions'.

;;; Code:

(require 'cl-lib)
(require 'claude-code-ide)
(require 'claude-code-ide-mcp)

;;; Session Context

(defcustom claude-code-ide-sessions-cache-ttl 10
  "Seconds a session's git information is trusted before it is looked up again."
  :type 'number
  :group 'claude-code-ide)

(defvar claude-code-ide-sessions-context-functions nil
  "Functions adding to a session's context.
Each is called with the session and returns a plist merged over the
git information in `claude-code-ide-sessions-context'.")

(defvar claude-code-ide-sessions-context-updated-hook nil
  "Hook run after a session's git information has been looked up.")

(defvar claude-code-ide-sessions--git-cache (make-hash-table :test #'equal)
  "Map a directory to (TIME . GIT-INFO); GIT-INFO is nil outside git.")

(defvar claude-code-ide-sessions--git-pending (make-hash-table :test #'equal)
  "Directories whose git information is being looked up.")

(defun claude-code-ide-sessions--parse-git-info (toplevel common-dir git-dir branch short-sha)
  "Return the git information plist from `git rev-parse' output.
TOPLEVEL, COMMON-DIR and GIT-DIR are absolute paths; BRANCH is empty on
a detached HEAD, in which case SHORT-SHA names the checkout.  A worktree
is told apart by its git dir differing from the common one, and its
:repo is the main repository holding that common dir."
  (let ((worktree (not (equal (directory-file-name (expand-file-name git-dir))
                              (directory-file-name (expand-file-name common-dir))))))
    (list :repo (if worktree
                    (directory-file-name
                     (file-name-directory
                      (directory-file-name (expand-file-name common-dir))))
                  toplevel)
          :branch (if (string-empty-p branch) short-sha branch)
          :worktree worktree)))

(defun claude-code-ide-sessions--git-info-async (dir callback)
  "Look up the git information of DIR and pass it to CALLBACK.
CALLBACK receives the plist of `claude-code-ide-sessions--parse-git-info',
or nil when DIR is not inside a git repository."
  (let ((buffer (generate-new-buffer " *claude-code-ide-sessions git*"))
        (default-directory (file-name-as-directory (expand-file-name dir))))
    (make-process
     :name "claude-code-ide-sessions-git"
     :buffer buffer
     :stderr (get-buffer-create " *claude-code-ide-sessions git stderr*")
     :noquery t
     :connection-type 'pipe
     :command (list "git" "rev-parse" "--path-format=absolute"
                    "--show-toplevel" "--git-common-dir" "--absolute-git-dir"
                    "--abbrev-ref" "HEAD" "--short" "HEAD")
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (let ((lines (with-current-buffer buffer
                        (split-string (buffer-string) "\n" t))))
           (kill-buffer buffer)
           (funcall callback
                    (when (and (eql 0 (process-exit-status process))
                               (= (length lines) 5))
                      (pcase-let ((`(,toplevel ,common ,git-dir ,branch ,sha) lines))
                        (claude-code-ide-sessions--parse-git-info
                         toplevel common git-dir
                         (if (equal branch "HEAD") "" branch)
                         sha))))))))))

(defun claude-code-ide-sessions--refresh-git-info (dir)
  "Start looking up DIR's git information unless a lookup is running."
  (unless (gethash dir claude-code-ide-sessions--git-pending)
    (puthash dir t claude-code-ide-sessions--git-pending)
    (claude-code-ide-sessions--git-info-async
     dir
     (lambda (info)
       (remhash dir claude-code-ide-sessions--git-pending)
       (puthash dir (cons (float-time) info) claude-code-ide-sessions--git-cache)
       (run-hooks 'claude-code-ide-sessions-context-updated-hook)))))

(defun claude-code-ide-sessions-context (session)
  "Return what SESSION is working on as a plist.
Holds :repo, :branch and :worktree from the cached git information,
plus whatever `claude-code-ide-sessions-context-functions' add.  A
missing or stale cache entry starts a lookup; the hook
`claude-code-ide-sessions-context-updated-hook' runs when it lands."
  (let* ((dir (expand-file-name (claude-code-ide-mcp-session-project-dir session)))
         (cached (gethash dir claude-code-ide-sessions--git-cache)))
    (when (or (null cached)
              (> (- (float-time) (car cached)) claude-code-ide-sessions-cache-ttl))
      (claude-code-ide-sessions--refresh-git-info dir))
    (let ((context (copy-sequence (cdr cached))))
      (dolist (fn claude-code-ide-sessions-context-functions)
        (cl-loop for (key value) on (funcall fn session) by #'cddr
                 do (setq context (plist-put context key value))))
      context)))

(provide 'claude-code-ide-sessions)
;;; claude-code-ide-sessions.el ends here
