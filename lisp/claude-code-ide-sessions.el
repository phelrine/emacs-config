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
;; - Dashboard: `claude-code-ide-sessions-dashboard' lists every session
;;   with its state, project, branch and the CLI's latest recap, redrawn
;;   while visible.  Other modules add columns to
;;   `claude-code-ide-sessions-columns' and keys to
;;   `claude-code-ide-sessions-mode-map'.

;;; Code:

(require 'cl-lib)
(require 'claude-code-ide)
(require 'claude-code-ide-mcp)
(require 'tabulated-list)
;; Terminal titles and CLI recaps for the dashboard's state and recap columns.
(require 'claude-code-ide-config)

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
or nil when DIR is not inside a git repository, no longer exists, or git
cannot be run.  CALLBACK is always called later, never from within this
call."
  (let ((dir (file-name-as-directory (expand-file-name dir))))
    (if (not (file-directory-p dir))
        (run-at-time 0 nil callback nil)
      (let* ((default-directory dir)
             (buffer (generate-new-buffer " *claude-code-ide-sessions git*"))
             ;; git's complaints outside a repository are expected; drop them.
             (stderr (make-pipe-process :name "claude-code-ide-sessions-git-stderr"
                                        :noquery t :filter #'ignore :sentinel #'ignore)))
        (condition-case nil
            (make-process
             :name "claude-code-ide-sessions-git"
             :buffer buffer
             :stderr stderr
             :noquery t
             :connection-type 'pipe
             ;; The full HEAD comes before --abbrev-ref, which sticks to
             ;; every later argument.
             :command (list "git" "rev-parse" "--path-format=absolute"
                            "--show-toplevel" "--git-common-dir" "--absolute-git-dir"
                            "HEAD" "--abbrev-ref" "HEAD")
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (let ((lines (with-current-buffer buffer
                                (split-string (buffer-string) "\n" t))))
                   (kill-buffer buffer)
                   (delete-process stderr)
                   (funcall callback
                            (when (and (eql 0 (process-exit-status process))
                                       (= (length lines) 5))
                              (pcase-let ((`(,toplevel ,common ,git-dir ,sha ,branch) lines))
                                (claude-code-ide-sessions--parse-git-info
                                 toplevel common git-dir
                                 (if (equal branch "HEAD") "" branch)
                                 (substring sha 0 (min 7 (length sha)))))))))))
          (error
           (kill-buffer buffer)
           (delete-process stderr)
           (run-at-time 0 nil callback nil)))))))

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

;;; Dashboard

(defcustom claude-code-ide-sessions-refresh-interval 3
  "Seconds between redraws of a visible session dashboard."
  :type 'number
  :group 'claude-code-ide)

(defconst claude-code-ide-sessions--buffer-name "*Claude Sessions*"
  "Name of the session dashboard buffer.")

(defun claude-code-ide-sessions--state (session)
  "Return SESSION's state for the dashboard.
\"idle\" or \"busy\" when the terminal title tells, otherwise
\"connected\" or \"waiting\" by whether the CLI has joined over MCP."
  (symbol-name
   (or (car (claude-code-ide-config--session-title session))
       (if (claude-code-ide-mcp-session-client session) 'connected 'waiting))))

(defun claude-code-ide-sessions--branch-cell (_session context)
  "Return the branch cell for CONTEXT, marked when in a worktree."
  (if-let* ((branch (plist-get context :branch)))
      (concat (if (plist-get context :worktree) "⎇ " "") branch)
    ""))

(defvar claude-code-ide-sessions-columns
  `(("Session" 20 ,(lambda (s _c) (claude-code-ide--session-display-name s)))
    ("State" 9 ,(lambda (s _c) (claude-code-ide-sessions--state s)))
    ("Project" 24 ,(lambda (s _c)
                     (abbreviate-file-name
                      (directory-file-name
                       (claude-code-ide-mcp-session-project-dir s)))))
    ("Branch" 24 claude-code-ide-sessions--branch-cell)
    ("Title" 30 ,(lambda (s _c) (cdr (claude-code-ide-config--session-title s))))
    ("Recap" 0 ,(lambda (s _c) (or (claude-code-ide-config--session-recap s) ""))))
  "Dashboard columns as (NAME WIDTH FN).
FN is called with the session and its context and returns the cell
string.  The last column takes the remaining width; add columns before
it.")

(defun claude-code-ide-sessions--entries ()
  "Return the dashboard rows, most recently used session first.
Sessions whose terminal buffer is gone are left out."
  (claude-code-ide--cleanup-dead-sessions)
  (let ((sessions (seq-filter
                   (lambda (s) (buffer-live-p (claude-code-ide-mcp-session-buffer s)))
                   (claude-code-ide-mcp--active-sessions))))
    (mapcar
     (lambda (session)
       (let ((context (claude-code-ide-sessions-context session)))
         (list session
               (apply #'vector
                      (mapcar (lambda (column)
                                (or (funcall (nth 2 column) session context) ""))
                              claude-code-ide-sessions-columns)))))
     (sort sessions
           (lambda (a b)
             (> (or (claude-code-ide-mcp-session-last-used a) 0)
                (or (claude-code-ide-mcp-session-last-used b) 0)))))))

(defvar-local claude-code-ide-sessions--timer nil
  "Timer redrawing this dashboard while it is visible.")

(defun claude-code-ide-sessions--update ()
  "Recompute the current dashboard's columns and rows without drawing."
  (setq tabulated-list-format
        (apply #'vector (mapcar (lambda (column)
                                  (list (nth 0 column) (nth 1 column) nil))
                                claude-code-ide-sessions-columns)))
  (setq tabulated-list-entries (claude-code-ide-sessions--entries))
  (tabulated-list-init-header))

(defun claude-code-ide-sessions--refresh ()
  "Redraw the current dashboard, keeping every window on its session.
Redrawing erases the buffer, which would send the point of each window
other than the selected one back to the top."
  (let ((rows (mapcar (lambda (window)
                        (cons window (tabulated-list-get-id (window-point window))))
                      (get-buffer-window-list (current-buffer) nil t))))
    (claude-code-ide-sessions--update)
    (tabulated-list-print t)
    (pcase-dolist (`(,window . ,id) rows)
      (unless (eq window (selected-window))
        (when-let* ((pos (and id (claude-code-ide-sessions--row-position id))))
          (set-window-point window pos))))))

(defun claude-code-ide-sessions--row-position (id)
  "Return the start of the current dashboard's row for session ID, or nil."
  (save-excursion
    (goto-char (point-min))
    (catch 'found
      (while (not (eobp))
        (when (eq (tabulated-list-get-id) id)
          (throw 'found (point)))
        (forward-line 1)))))

(defun claude-code-ide-sessions--stop-timer ()
  "Cancel the current dashboard's redraw timer."
  (when (timerp claude-code-ide-sessions--timer)
    (cancel-timer claude-code-ide-sessions--timer))
  (setq claude-code-ide-sessions--timer nil))

(defun claude-code-ide-sessions--tick (buffer)
  "Redraw dashboard BUFFER, or stop its timer once it is gone or hidden."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if (get-buffer-window buffer t)
          (claude-code-ide-sessions--refresh)
        (claude-code-ide-sessions--stop-timer)))))

(defun claude-code-ide-sessions--ensure-timer ()
  "Start the current dashboard's redraw timer unless it is running."
  (unless (timerp claude-code-ide-sessions--timer)
    (setq claude-code-ide-sessions--timer
          (run-with-timer claude-code-ide-sessions-refresh-interval
                          claude-code-ide-sessions-refresh-interval
                          #'claude-code-ide-sessions--tick (current-buffer)))))

(defun claude-code-ide-sessions--on-shown (window)
  "Resume redrawing once the dashboard is shown again in WINDOW.
The timer stops while the dashboard is hidden; coming back by any
buffer switch, not only the command, picks it up again."
  (with-current-buffer (window-buffer window)
    (when (derived-mode-p 'claude-code-ide-sessions-mode)
      (unless (timerp claude-code-ide-sessions--timer)
        (claude-code-ide-sessions--refresh))
      (claude-code-ide-sessions--ensure-timer))))

(defun claude-code-ide-sessions--on-context-updated ()
  "Redraw the dashboard when it is visible, as a lookup has landed."
  (when-let* ((buffer (get-buffer claude-code-ide-sessions--buffer-name))
              ((get-buffer-window buffer t)))
    (with-current-buffer buffer
      (claude-code-ide-sessions--refresh))))

(add-hook 'claude-code-ide-sessions-context-updated-hook
          #'claude-code-ide-sessions--on-context-updated)

(defun claude-code-ide-sessions-switch ()
  "Show the session at point in its side window and select it."
  (interactive)
  (let* ((session (or (tabulated-list-get-id) (user-error "No session on this line")))
         (buffer (claude-code-ide-mcp-session-buffer session)))
    (unless (buffer-live-p buffer)
      (user-error "Buffer for this session no longer exists"))
    (when-let* ((window (claude-code-ide--display-buffer-in-side-window buffer)))
      (select-window window))))

(defun claude-code-ide-sessions-kill ()
  "Stop the session at point after confirmation."
  (interactive)
  (let ((session (or (tabulated-list-get-id) (user-error "No session on this line"))))
    (when (yes-or-no-p (format "Stop Claude Code %s? "
                               (claude-code-ide--session-display-name session)))
      (let ((buffer (claude-code-ide-mcp-session-buffer session)))
        (if (buffer-live-p buffer)
            (kill-buffer buffer)
          (claude-code-ide--cleanup-session session)))
      (claude-code-ide-sessions--refresh))))

(defvar claude-code-ide-sessions-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'claude-code-ide-sessions-switch)
    (define-key map (kbd "k") #'claude-code-ide-sessions-kill)
    map)
  "Keymap for `claude-code-ide-sessions-mode'.
`g' redraws through `revert-buffer'.  Other modules add their own keys.")

(define-derived-mode claude-code-ide-sessions-mode tabulated-list-mode "Claude-Sessions"
  "Dashboard of Claude Code sessions."
  (setq tabulated-list-padding 1)
  (add-hook 'tabulated-list-revert-hook #'claude-code-ide-sessions--update nil t)
  (add-hook 'kill-buffer-hook #'claude-code-ide-sessions--stop-timer nil t)
  (add-hook 'window-buffer-change-functions #'claude-code-ide-sessions--on-shown nil t))

(defun claude-code-ide-sessions--show (buffer)
  "Show BUFFER in the selected window, or a non-side one when it is a side window."
  (when (window-parameter (selected-window) 'window-side)
    (when-let* ((window (seq-find (lambda (w) (not (window-parameter w 'window-side)))
                                  (window-list nil 'no-minibuf))))
      (select-window window)))
  (switch-to-buffer buffer))

;;;###autoload
(defun claude-code-ide-sessions-dashboard ()
  "Show every Claude Code session with what it is working on."
  (interactive)
  (let ((buffer (get-buffer-create claude-code-ide-sessions--buffer-name)))
    (with-current-buffer buffer
      (unless (derived-mode-p 'claude-code-ide-sessions-mode)
        (claude-code-ide-sessions-mode))
      (claude-code-ide-sessions--refresh)
      (claude-code-ide-sessions--ensure-timer))
    (claude-code-ide-sessions--show buffer)))

(provide 'claude-code-ide-sessions)
;;; claude-code-ide-sessions.el ends here
