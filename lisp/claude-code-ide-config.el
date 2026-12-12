;;; claude-code-ide-config.el --- Configuration for claude-code-ide -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Shogo Nagasaka
;; Keywords: tools

;;; Commentary:

;; Custom configuration for claude-code-ide including:
;; - C-o keybinding to other-window (consistent with global binding)
;; - C-c o keybinding to send C-o to terminal (for verbose toggle)
;; - Prompt input through the CLI's own external-editor key, composed in
;;   Emacs and handed straight back
;; - Per-repository environment (Claude account, tool versions) via mise
;; - Session list labelled with each instance's state and CLI-set title,
;;   annotated with the CLI's latest recap and its branch
;; - Session buffer's `default-directory' following the CLI into worktrees
;; - Session dashboard (`claude-code-ide-sessions') on the menu's "L"

;;; Code:

(require 'claude-code-ide)
(require 'claude-code-ide-mcp)
(require 'claude-code-ide-transient)
(require 'posframe)
(require 'mise-env)
(require 'claude-code-ide-ghostel)
;; Loaded from `claude-code-ide-config-setup': it requires this file back.
(declare-function claude-code-ide-sessions-context "claude-code-ide-sessions")
;; For `server-edit' and `server-switch-buffer': the CLI's external-editor
;; key reaches Emacs through the server, and we take over how it displays.
(require 'server)

;;; CLI Contract

;; Everything below that depends on how the Claude Code CLI behaves, as
;; opposed to how Emacs or the terminal backend does.  When a CLI update
;; breaks something here, start with these.

(defconst claude-code-ide-config--cli-external-editor-key "g"
  "Control key bound to the CLI's `chat:externalEditor' action.
Pressing it makes the CLI write its input line to a temp file, run
$EDITOR on it, and read the file back once $EDITOR exits.")

(defconst claude-code-ide-config--cli-verbose-key "o"
  "Control key the CLI uses to toggle its verbose transcript view.")

(defconst claude-code-ide-config--external-prompt-file-regexp
  "/claude-prompt-[^/]*\\.md\\'"
  "Match the temp file the CLI hands to $EDITOR for its input line.")

(defconst claude-code-ide-config--cli-idle-title-glyph "✳"
  "Glyph the CLI prefixes to its terminal title while idle.
Any other leading glyph is a spinner frame, meaning it is working.")

(defconst claude-code-ide-config--cli-session-state-file "sessions/%d.json"
  "Per-process state file, relative to a Claude config dir, keyed by pid.")

(defconst claude-code-ide-config--cli-session-id-key "sessionId"
  "Key holding the session id in the per-process state file.")

(defconst claude-code-ide-config--cli-transcript-glob "../projects/*/%s.jsonl"
  "Transcript path for a session id, relative to the state file's directory.")

(defconst claude-code-ide-config--cli-recap-subtype "away_summary"
  "Transcript `system' entry subtype holding the CLI's session recap.")

(defconst claude-code-ide-config--cli-recap-hint-regexp
  " *([^()]*recaps in /config)\\'"
  "Match the settings hint the CLI appends to each recap.")

(defconst claude-code-ide-config--cli-directory-hooks
  '((SessionStart)
    (PostToolUse . "EnterWorktree|ExitWorktree")
    (CwdChanged)
    (Stop))
  "Hook events, as (EVENT . MATCHER), that report the CLI's directory.
Each one's payload carries it as `cwd'.  `CwdChanged' covers only shell
`cd', not entering or leaving a worktree, hence the tool matcher.
`Stop' repeats the directory every turn, making up for a lost report.")

;;; C-o Terminal Keybinding

(defun claude-code-ide-config--send-ctrl (letter)
  "Send LETTER with the control modifier to the current terminal buffer.
LETTER is a one-character lowercase string such as \"o\".  Emacs binds
most control keys itself, so reaching the CLI's own bindings means
handing the key to the backend rather than letting the command loop
see it."
  (cond
   ((eq claude-code-ide-terminal-backend 'vterm)
    (when (fboundp 'vterm-send-string)
      (vterm-send-string (string (- (aref letter 0) ?a -1)))))
   ((eq claude-code-ide-terminal-backend 'eat)
    (when (and (boundp 'eat-terminal)
               eat-terminal
               (fboundp 'eat-term-send-string))
      (eat-term-send-string eat-terminal (string (- (aref letter 0) ?a -1)))))
   ((eq claude-code-ide-terminal-backend 'ghostel)
    (claude-code-ide-ghostel-send-ctrl letter))))

(defun claude-code-ide-send-c-o ()
  "Send C-o directly to the terminal in Claude Code IDE buffer."
  (interactive)
  (claude-code-ide-config--send-ctrl claude-code-ide-config--cli-verbose-key))

;;; Prompt Input

;; Define a minor mode to ensure our keybindings take precedence
(defvar claude-code-ide-prompt-input-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-x j") #'claude-code-ide-send-prompt)
    map)
  "Keymap for `claude-code-ide-prompt-input-mode'.")

(define-minor-mode claude-code-ide-prompt-input-mode
  "Minor mode binding the prompt input command in a Claude session buffer.
This mode's keymap takes precedence over the terminal's local bindings."
  :lighter nil
  :keymap claude-code-ide-prompt-input-mode-map)

;;; External Editor Input

;; The CLI's `chat:externalEditor' key (C-g) writes its input line to a
;; temp file, runs $EDITOR on it, and reads the file back afterwards.
;; `claude-code-ide-config--export-editor' points $EDITOR at this Emacs,
;; so pressing it hands composing over here -- exactly, including
;; whatever was already typed on the CLI side, with no screen scraping.

(defcustom claude-code-ide-config-external-prompt-send-delay 0.4
  "Seconds to wait before pressing RET for `\\[claude-code-ide-external-prompt-finish-and-send]'.
The CLI reads the temp file back only after `emacsclient' exits, so
submitting immediately would send an input line the CLI has not
refreshed yet."
  :type 'number
  :group 'claude-code-ide)

(defcustom claude-code-ide-config-external-prompt-display 'posframe
  "How the prompt file the CLI hands to Emacs is presented.

`posframe' floats it in a child frame over whatever you were looking at,
keeping the session's own window visible underneath.  `window' opens it
along the bottom of the current frame instead.

Nothing blocks in `recursive-edit' either way: the child frame shows an
ordinary file buffer, so an async MCP handler stealing focus mid-edit
costs nothing."
  :type '(choice (const :tag "Floating posframe" posframe)
                 (const :tag "Ordinary window" window))
  :group 'claude-code-ide)

(defcustom claude-code-ide-config-external-prompt-size '(80 . 12)
  "Width and height in characters of the posframe prompt."
  :type '(cons integer integer)
  :group 'claude-code-ide)

(defvar claude-code-ide-external-prompt--pending-session nil
  "Session whose external edit we are waiting for Emacs to be handed.
Set when C-g is pressed and consumed by the temp file's buffer, which
has no other way to know which terminal it came from.")

(defvar-local claude-code-ide-external-prompt--session nil
  "Session this temp file's contents belong to.")

(defvar claude-code-ide-external-prompt-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'claude-code-ide-external-prompt-finish-and-send)
    (define-key map (kbd "C-c C-t") #'claude-code-ide-external-prompt-finish)
    (define-key map (kbd "C-c C-k") #'claude-code-ide-external-prompt-abort)
    map)
  "Keymap for `claude-code-ide-external-prompt-mode'.")

(define-derived-mode claude-code-ide-external-prompt-mode text-mode "Claude-Ext"
  "Major mode for the prompt file the Claude CLI hands to Emacs."
  (when (fboundp 'skk-mode)
    (skk-mode 1))
  (setq claude-code-ide-external-prompt--session
        (prog1 claude-code-ide-external-prompt--pending-session
          (setq claude-code-ide-external-prompt--pending-session nil)))
  ;; Typing usually continues the draft; the window shows buffer point.
  (goto-char (point-max))
  (setq header-line-format
        (substitute-command-keys
         (concat "\\<claude-code-ide-external-prompt-mode-map>"
                 "\\[claude-code-ide-external-prompt-finish-and-send]: send    "
                 "\\[claude-code-ide-external-prompt-finish]: back to CLI unsent    "
                 "\\[claude-code-ide-external-prompt-abort]: discard"))))

(defun claude-code-ide-external-prompt--session-buffer (buffer)
  "Return the session buffer the prompt in BUFFER belongs to."
  (when-let* ((session (buffer-local-value
                        'claude-code-ide-external-prompt--session buffer)))
    (claude-code-ide-mcp-session-buffer session)))

(defun claude-code-ide-external-prompt--session-window (buffer)
  "Return the window showing the session BUFFER's prompt belongs to."
  (when-let* ((session-buffer (claude-code-ide-external-prompt--session-buffer buffer)))
    (or (get-buffer-window session-buffer t)
        (claude-code-ide-ghostel-snapshot-window session-buffer))))

(defun claude-code-ide-external-prompt--show-window (buffer)
  "Show BUFFER split below its session's window and select it.
Falls back to the bottom of the frame when the session is not visible."
  (let* ((session-win (claude-code-ide-external-prompt--session-window buffer))
         (side (and session-win (window-parameter session-win 'window-side)))
         (action
          (cond
           ;; Side windows cannot be split; stack another slot under it.
           (side `((display-buffer-in-side-window)
                   (side . ,side)
                   (slot . ,(1+ (or (window-parameter session-win 'window-slot) 0)))
                   (window-height . 12)
                   (inhibit-same-window . t)))
           (session-win `((display-buffer-in-direction)
                          (window . ,session-win)
                          (direction . below)
                          (window-height . 12)))
           (t '((display-buffer-in-side-window)
                (side . bottom)
                (slot . 1)
                (window-height . 12))))))
    (when-let* ((win (display-buffer buffer action)))
      (claude-code-ide-ghostel-align-snapshot session-win)
      (select-window win))))

(defun claude-code-ide-external-prompt--show-posframe (buffer)
  "Float BUFFER in a focused child frame, caret after the existing draft."
  (let ((end (with-current-buffer buffer (point-max))))
    (posframe-show buffer
                   :poshandler #'posframe-poshandler-frame-center
                   :width (car claude-code-ide-config-external-prompt-size)
                   :height (cdr claude-code-ide-config-external-prompt-size)
                   :border-width 2
                   :border-color "#4CAF50"
                   :left-fringe 8
                   :right-fringe 8
                   :background-color (face-background 'default nil t)
                   :foreground-color (face-foreground 'default nil t)
                   :accept-focus t
                   ;; Posframe drops both by default.  They are the child
                   ;; frame's only status readouts: the key help lives in
                   ;; the header line, SKK's input mode in the mode line.
                   :respect-header-line t
                   :respect-mode-line t
                   ;; Posframe hides the cursor and pins the window to
                   ;; position 0 unless asked otherwise, which would leave
                   ;; you typing with nothing to aim at, behind the draft.
                   :cursor 'box
                   :window-point end)
    (when-let* ((frame (posframe--find-existing-posframe buffer)))
      (select-frame-set-input-focus frame)
      (select-window (frame-first-window frame))
      (with-current-buffer buffer (goto-char end)))))

(defun claude-code-ide-external-prompt--display (buffer)
  "Display BUFFER as `claude-code-ide-config-external-prompt-display' asks."
  (if (eq claude-code-ide-config-external-prompt-display 'posframe)
      (claude-code-ide-external-prompt--show-posframe buffer)
    (claude-code-ide-external-prompt--show-window buffer))
  ;; SKK's cursor colour goes through ccc, which repaints only from
  ;; `post-command-hook'; the server shows this buffer outside any
  ;; command, so the colour would lag until the first keystroke.
  (when (fboundp 'ccc-update-buffer-local-frame-params)
    (ccc-update-buffer-local-frame-params)))

(defun claude-code-ide-external-prompt--switch-buffer (orig-fun &optional next-buffer &rest args)
  "Around `server-switch-buffer': show the CLI's prompt file our own way.
Every other buffer -- and the no-buffer call `server-edit' makes when
the last client leaves -- goes to ORIG-FUN with NEXT-BUFFER and ARGS
untouched.

Decided per buffer rather than by installing ourselves as
`server-window': that global stayed overridden whenever the mode ran
without a handoff to undo it -- a stale prompt file picked from
`recentf', or a request arriving while the minibuffer was active, which
`server-execute' answers without ever switching buffers -- and from then
on every file any `emacsclient' opened landed in the posframe."
  (if (and (buffer-live-p next-buffer)
           (with-current-buffer next-buffer
             (derived-mode-p 'claude-code-ide-external-prompt-mode)))
      (claude-code-ide-external-prompt--display next-buffer)
    (apply orig-fun next-buffer args)))

(defun claude-code-ide-external-prompt--hide (buffer)
  "Take BUFFER's child frame or window down and hand focus back."
  (if (eq claude-code-ide-config-external-prompt-display 'posframe)
      (when (fboundp 'posframe-delete)
        (posframe-delete buffer)
        (when-let* ((main (seq-find (lambda (frame)
                                     (not (frame-parameter frame 'parent-frame)))
                                   (frame-list))))
          (select-frame-set-input-focus main)))
    (let ((session-win (claude-code-ide-external-prompt--session-window buffer)))
      (dolist (win (get-buffer-window-list buffer nil t))
        (unless (eq win (frame-root-window (window-frame win)))
          (delete-window win)))
      (claude-code-ide-ghostel-thaw
       (claude-code-ide-external-prompt--session-buffer buffer))
      (when (window-live-p session-win)
        (select-window session-win)))))

(defun claude-code-ide-external-prompt--ensure-editable ()
  "Exempt the CLI's prompt file from the global read-only-by-default rule.
`init.el' puts freshly visited files into `read-only-mode' (and hence
`view-mode') unless their major mode is on its exempt list, where
`git-commit-mode' already sits for exactly this reason: a file another
program handed us to type into.  Runs appended to `find-file-hook' so
it lands after the rule it overrides."
  (when (derived-mode-p 'claude-code-ide-external-prompt-mode)
    (read-only-mode -1)))

(defun claude-code-ide-external-prompt-finish ()
  "Hand this file back to the CLI, leaving it unsubmitted in the input line."
  (interactive)
  ;; The CLI re-reads the file from disk once `emacsclient' exits, and
  ;; `server-edit' only auto-saves buffers matching
  ;; `server-temp-file-regexp' -- which this path does not.  Without
  ;; this the CLI would read back the text the user just replaced.
  (when (and buffer-file-name (buffer-modified-p))
    (save-buffer))
  ;; Down before the handover: the CLI redraws as soon as the client is
  ;; released, and would do it underneath a stale child frame.  Hiding
  ;; moves the selection, so `server-edit' needs this buffer made current.
  (let ((buffer (current-buffer)))
    (claude-code-ide-external-prompt--hide buffer)
    (with-current-buffer buffer
      (server-edit))))

(defun claude-code-ide-external-prompt-abort ()
  "Hand the file back untouched, discarding whatever was typed here.
Reverting rather than simply not saving: the CLI re-reads the file, so
the draft has to be the one it wrote for the input line to come back
unchanged.

Bound to \`C-c C-k' rather than \`C-g', which SKK needs for cancelling
a conversion."
  (interactive)
  (when buffer-file-name
    (revert-buffer t t t))
  (let ((buffer (current-buffer)))
    (claude-code-ide-external-prompt--hide buffer)
    (with-current-buffer buffer
      (server-edit))))

(defun claude-code-ide-external-prompt-finish-and-send ()
  "Hand this file back to the CLI and submit it."
  (interactive)
  (let ((buffer (when-let* ((session claude-code-ide-external-prompt--session))
                  (claude-code-ide-mcp-session-buffer session))))
    (claude-code-ide-external-prompt-finish)
    (when (buffer-live-p buffer)
      (run-at-time claude-code-ide-config-external-prompt-send-delay nil
                   (lambda ()
                     (when (buffer-live-p buffer)
                       (with-current-buffer buffer
                         (claude-code-ide--terminal-send-return))))))))

(defun claude-code-ide-send-prompt-externally (orig-fun &optional prompt session)
  "Compose an interactive prompt through the CLI's own external-editor key.
PROMPT non-nil means a programmatic call, which goes to ORIG-FUN
unchanged.  SESSION defaults to the one owning the current buffer."
  (if prompt
      (funcall orig-fun prompt session)
    (if-let* ((target (or session
                          (claude-code-ide--buffer-session (current-buffer))))
              (buffer (claude-code-ide-mcp-session-buffer target)))
        (progn
          (setq claude-code-ide-external-prompt--pending-session target)
          (when (and (eq claude-code-ide-config-external-prompt-display 'window)
                     (eq claude-code-ide-terminal-backend 'ghostel))
            (claude-code-ide-ghostel-freeze buffer))
          (with-current-buffer buffer
            (claude-code-ide-config--send-ctrl
             claude-code-ide-config--cli-external-editor-key)))
      (user-error "No Claude Code session for this buffer"))))

(defun claude-code-ide-config--setup-session-buffer (buffer-and-process)
  "Set up keybindings in the freshly created Claude session buffer.
BUFFER-AND-PROCESS is `claude-code-ide--create-terminal-session's
return value, passed through unchanged.  Terminal mode hooks are too
early for this: `claude-code-ide--session-buffer-p' relies on the
session backpointer, which is only set after the terminal buffer is
created."
  (when-let* ((buf (car-safe buffer-and-process)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (local-set-key (kbd "C-o") #'other-window)
        (local-set-key (kbd "C-c o") #'claude-code-ide-send-c-o)
        (claude-code-ide-prompt-input-mode 1))))
  buffer-and-process)

;;; Per-Repository Environment

(defun claude-code-ide-config--project-env (dir)
  "Return (PROCESS-ENVIRONMENT . EXEC-PATH) for DIR as mise reports it.
Returns nil when the lookup fails, so callers keep the ambient
environment rather than starting Claude with a half-built one."
  (condition-case err
      (with-temp-buffer
        (setq default-directory dir)
        (mise-env-update)
        (cons process-environment exec-path))
    (error
     (claude-code-ide-debug "mise environment lookup failed for %s: %s"
                            dir (error-message-string err))
     nil)))

(defun claude-code-ide-config--editor-command ()
  "Return a command that opens a file in this Emacs, or nil if none can be.
The CLI runs `$EDITOR' on its input line for \\`C-g' (its
`chat:externalEditor' action) and reads the file back afterwards, so the
command must block until the user is done -- hence plain `emacsclient'
with no `-n'.  The CLI inherits Emacs' `TMPDIR', so it finds the server
socket without further help.

Resolved from `invocation-directory' before `exec-path': a session
started early in Emacs' startup runs before `exec-path-from-shell', when
a PATH lookup finds nothing and the override would be skipped without a
word.  The client shipped alongside this Emacs also matches its version."
  (seq-find (lambda (file)
              (and (file-executable-p file)
                   (not (file-directory-p file))))
            (delq nil
                  (list (expand-file-name "bin/emacsclient" invocation-directory)
                        (expand-file-name "emacsclient" invocation-directory)
                        (executable-find "emacsclient")))))

(defun claude-code-ide-config--export-editor ()
  "Point EDITOR at this Emacs for everything Emacs spawns.
Emacs inherits no EDITOR of its own on macOS, so nothing is overridden.

Written to the global value rather than with `setenv\='.  `mise-env\='
gives every prog-mode buffer a buffer-local `process-environment\=', and
the terminal is spawned from a different buffer again, so a `setenv\='
here would be discarded before the CLI ever started."
  (when-let* ((editor (claude-code-ide-config--editor-command)))
    (setq-default process-environment
                  (append (list (concat "EDITOR=" editor)
                                (concat "VISUAL=" editor))
                          (seq-remove
                           (lambda (entry)
                             (or (string-prefix-p "EDITOR=" entry)
                                 (string-prefix-p "VISUAL=" entry)))
                           (default-value 'process-environment))))))

(defun claude-code-ide-config--with-project-env (orig-fun buffer-name working-dir &rest args)
  "Advice around `claude-code-ide--create-terminal-session\='.
Start the session under WORKING-DIR's mise environment so a repository's
`mise.toml' [env] entries reach the Claude process.  The one that matters
most is CLAUDE_CONFIG_DIR: it points Claude at a different config
directory, which carries its own credentials, so a repository can run
under a different account.  Without this advice the session would
inherit whatever environment Emacs itself was started with.

The global value is overridden for the duration of the call, not just
let-bound.  `mise-env-update\=' on `prog-mode-hook\=' gives every source
buffer under a mise root a buffer-local `process-environment\=', and a
let-binding made in such a buffer is buffer-local too -- it would vanish
the moment `claude-code-ide--create-terminal-session\=' switches into the
freshly created terminal buffer to spawn the CLI.  Starting a session
from a source file would then hand Claude the ambient environment and
the wrong account.  The let-binding stays as well, for the part of the
callee that still runs in the caller's buffer (resolving the CLI against
`exec-path\=', say).

EDITOR is deliberately not set here.  `claude-code-ide-config--export-editor\='
exports it globally once instead, which leaves a project\='s own EDITOR
free to win."
  (let ((env (claude-code-ide-config--project-env working-dir)))
    (if (not env)
        (apply orig-fun buffer-name working-dir args)
      (let ((saved-env (default-value 'process-environment))
            (saved-path (default-value 'exec-path))
            (process-environment (car env))
            (exec-path (cdr env)))
        (unwind-protect
            (progn
              (setq-default process-environment (car env))
              (setq-default exec-path (cdr env))
              (apply orig-fun buffer-name working-dir args))
          (setq-default process-environment saved-env)
          (setq-default exec-path saved-path))))))

;;; Session Titles

;; The CLI keeps the terminal title (OSC 0/2) set to a summary of the
;; conversation, prefixed with ✳ while idle and a spinner glyph while
;; working, so the session list can show what each instance is doing.

(defun claude-code-ide-config--session-title (session)
  "Return SESSION's terminal title as (STATE . TEXT), or nil.
STATE is `idle', `busy', or nil when the title carries no glyph."
  (when-let* ((buffer (claude-code-ide-mcp-session-buffer session))
              (title (claude-code-ide-ghostel-title buffer)))
    (if (string-match "\\`\\([^[:alnum:][:space:]]\\) +" title)
        (cons (if (equal (match-string 1 title)
                         claude-code-ide-config--cli-idle-title-glyph)
                  'idle 'busy)
              (substring title (match-end 0)))
      (cons nil title))))

(defun claude-code-ide-config--session-label (session)
  "Return the session list label for SESSION.
Shows the working state and title when the terminal reported one, the
connection state otherwise, and the branch once its lookup has landed."
  (let* ((title (claude-code-ide-config--session-title session))
         (state (or (car title)
                    (if (claude-code-ide-mcp-session-client session)
                        'connected 'waiting)))
         (branch (when (fboundp 'claude-code-ide-sessions-context)
                   (plist-get (claude-code-ide-sessions-context session) :branch))))
    (format "%s [%s]%s — %s%s"
            (claude-code-ide--session-display-name session)
            state
            (if (cdr title) (concat " " (cdr title)) "")
            (abbreviate-file-name
             (claude-code-ide-mcp-session-project-dir session))
            (if branch (format " (%s)" branch) ""))))

;;; Session Recaps

;; After the user has been away, the CLI writes a one-line recap of the
;; session (what was done, what is next) into its transcript as a
;; `system'/`away_summary' entry.  The CLI also records its session id
;; in <config-dir>/sessions/<pid>.json, so the terminal process's pid
;; leads to the transcript and its latest recap.

(defun claude-code-ide-config--claude-config-dirs ()
  "Return the Claude config directories that may hold running sessions.
Covers $CLAUDE_CONFIG_DIR and every ~/.claude* directory, since a
repository's mise environment can point a session at its own profile."
  (delete-dups
   (seq-filter #'file-directory-p
               (append (when-let* ((dir (getenv "CLAUDE_CONFIG_DIR")))
                         (list (expand-file-name dir)))
                       (directory-files "~" t "\\`\\.claude\\(?:-.+\\)?\\'")))))

(defun claude-code-ide-config--terminal-pid (buffer)
  "Return the pid of the CLI process running in terminal BUFFER, or nil."
  (or (when-let* ((process (get-buffer-process buffer)))
        (process-id process))
      (claude-code-ide-ghostel-pid buffer)))

(defun claude-code-ide-config--session-transcript (session)
  "Return the transcript file of the CLI running in SESSION, or nil."
  (when-let* ((buffer (claude-code-ide-mcp-session-buffer session))
              ((buffer-live-p buffer))
              (pid (claude-code-ide-config--terminal-pid buffer))
              (state-file
               (seq-find #'file-readable-p
                         (mapcar (lambda (dir)
                                   (expand-file-name
                                    (format claude-code-ide-config--cli-session-state-file pid)
                                    dir))
                                 (claude-code-ide-config--claude-config-dirs))))
              (session-id (ignore-errors
                            (gethash claude-code-ide-config--cli-session-id-key
                                     (with-temp-buffer
                                       (insert-file-contents state-file)
                                       (json-parse-buffer))))))
    (car (file-expand-wildcards
          (expand-file-name (format claude-code-ide-config--cli-transcript-glob session-id)
                            (file-name-directory state-file))))))

(defvar claude-code-ide-config--recap-cache (make-hash-table :test #'equal)
  "Map transcript file to (MTIME . RECAP), so unchanged files are not rescanned.")

(defun claude-code-ide-config--transcript-recap (file)
  "Return the latest recap recorded in transcript FILE, or nil."
  (let ((mtime (file-attribute-modification-time (file-attributes file)))
        (cached (gethash file claude-code-ide-config--recap-cache)))
    (if (and cached (equal (car cached) mtime))
        (cdr cached)
      (let ((recap
             (with-temp-buffer
               ;; Transcripts grow to megabytes; let grep pick the lines.
               (when (eql 0 (call-process "grep" nil t nil "-F"
                                          (format "\"subtype\":\"%s\""
                                                  claude-code-ide-config--cli-recap-subtype)
                                          file))
                 (goto-char (point-max))
                 (forward-line -1)
                 (when-let* ((entry (ignore-errors (json-parse-buffer)))
                             (content (gethash "content" entry)))
                   (string-trim
                    (replace-regexp-in-string
                     claude-code-ide-config--cli-recap-hint-regexp "" content)))))))
        (puthash file (cons mtime recap) claude-code-ide-config--recap-cache)
        recap))))

(defun claude-code-ide-config--session-recap (session)
  "Return the CLI's latest recap for SESSION, or nil."
  (when-let* ((file (claude-code-ide-config--session-transcript session)))
    (claude-code-ide-config--transcript-recap file)))

(defun claude-code-ide-config-list-sessions ()
  "List all active Claude Code instances with their titles and switch.
Replaces `claude-code-ide-list-sessions' to label each instance with
what it is working on, annotated with the CLI's latest recap."
  (interactive)
  (claude-code-ide--cleanup-dead-sessions)
  (let* ((sessions (sort (claude-code-ide-mcp--active-sessions)
                         (lambda (a b)
                           (> (or (claude-code-ide-mcp-session-last-used a) 0)
                              (or (claude-code-ide-mcp-session-last-used b) 0)))))
         (candidates (mapcar (lambda (session)
                               (cons (claude-code-ide-config--session-label session)
                                     session))
                             sessions))
         (recaps (mapcar (lambda (candidate)
                           (cons (car candidate)
                                 (claude-code-ide-config--session-recap (cdr candidate))))
                         candidates))
         (annotate (lambda (label)
                     (when-let* ((recap (cdr (assoc label recaps))))
                       (concat "  " (propertize recap 'face 'completions-annotations))))))
    (unless candidates
      (user-error "No active Claude Code sessions"))
    (let* ((choice (completing-read "Switch to Claude Code session: "
                                    (lambda (string pred action)
                                      (if (eq action 'metadata)
                                          ;; Keep the most-recently-used order.
                                          `(metadata (display-sort-function . identity)
                                                     (annotation-function . ,annotate))
                                        (complete-with-action action candidates string pred)))
                                    nil t))
           (buffer (claude-code-ide-mcp-session-buffer
                    (cdr (assoc choice candidates)))))
      (unless (buffer-live-p buffer)
        (user-error "Buffer for session %s no longer exists" choice))
      (when-let* ((window (claude-code-ide--display-buffer-in-side-window buffer)))
        (select-window window)))))

;;; Session Tiling

(defvar claude-code-ide-config--saved-window-configuration nil
  "Saved window configuration before tiling.")

(defvar claude-code-ide-config--tiled-p nil
  "Non-nil when sessions are currently tiled.")

(defun claude-code-ide-config--live-sessions ()
  "Return list of sessions with live terminal buffers."
  (let (result)
    (maphash
     (lambda (_id session)
       (when-let* ((buf (claude-code-ide-mcp-session-buffer session)))
         (when (buffer-live-p buf)
           (push session result))))
     claude-code-ide-mcp--sessions)
    (nreverse result)))

(defun claude-code-ide-tile-sessions ()
  "Tile Claude Code session buffers in a grid layout."
  (interactive)
  (let* ((sessions (claude-code-ide-config--live-sessions))
         (n (length sessions)))
    (cond
     ((= n 0)
      (message "No matching Claude Code sessions found."))
     (t
      (setq claude-code-ide-config--saved-window-configuration
            (current-window-configuration))
      (setq claude-code-ide-config--tiled-p t)
      ;; Delete claude-code-ide side windows first, since they have
      ;; no-delete-other-windows parameter and survive delete-other-windows
      (dolist (win (window-list))
        (when (and (window-parameter win 'window-side)
                   (claude-code-ide--session-buffer-p (window-buffer win)))
          (delete-window win)))
      (delete-other-windows)
      (let* ((cols (ceiling (sqrt n)))
             (rows (ceiling (/ (float n) cols)))
             (windows '()))
        ;; Split into rows
        (dotimes (r (1- rows))
          (let ((size (/ (window-total-height) (- rows r))))
            (split-window-below size)))
        ;; Split each row into columns
        (let ((row-windows '()))
          ;; Collect the first window of each row
          (let ((w (frame-first-window)))
            (dotimes (_ rows)
              (push w row-windows)
              (setq w (ignore-errors (window-in-direction 'below w))))
            (setq row-windows (nreverse row-windows)))
          ;; Split each row window into columns
          (let ((session-idx 0))
            (dotimes (r rows)
              (let* ((row-win (nth r row-windows))
                     (cols-in-row (min cols (- n session-idx))))
                (select-window row-win)
                (dotimes (c (1- cols-in-row))
                  (let ((size (/ (window-total-width row-win) (- cols-in-row c))))
                    (split-window-right size)))
                ;; Assign buffers to windows in this row
                (let ((w row-win))
                  (dotimes (_ cols-in-row)
                    (push w windows)
                    (setq w (ignore-errors (window-in-direction 'right w)))))
                (cl-incf session-idx cols-in-row)))))
        ;; Assign session buffers to windows
        (setq windows (nreverse windows))
        (cl-loop for session in sessions
                 for win in windows
                 do (set-window-buffer win (claude-code-ide-mcp-session-buffer session))))
      (message "Tiled %d Claude Code session(s)." n)))))

(defun claude-code-ide-untile-sessions ()
  "Restore window configuration from before tiling."
  (interactive)
  (if (not claude-code-ide-config--tiled-p)
      (message "Sessions are not currently tiled.")
    (set-window-configuration claude-code-ide-config--saved-window-configuration)
    (setq claude-code-ide-config--saved-window-configuration nil)
    (setq claude-code-ide-config--tiled-p nil)
    (message "Restored previous window layout.")))

(transient-define-prefix claude-code-ide-tile-menu ()
  "Tile Claude Code session buffers."
  ["Tile Sessions"
   ("t" "Tile all sessions" claude-code-ide-tile-sessions)
   ("u" "Untile (restore)" claude-code-ide-untile-sessions)])

;;; Side Window Fix

(defun claude-code-ide-config--delete-other-windows-advice (orig-fun &optional window interactive)
  "Handle `delete-other-windows' when the target is a side window.
When called from a side window, toggle side windows off, display the
buffer in the main area, then delete other windows normally."
  (let ((win (or window (selected-window))))
    (if (not (window-parameter win 'window-side))
        (funcall orig-fun window interactive)
      (let ((buf (window-buffer win)))
        (window-toggle-side-windows)
        (set-window-buffer (selected-window) buf)
        (funcall orig-fun nil interactive)))))

;;; Following the CLI's Directory

;; The CLI can move to another worktree mid-session.  Hooks passed on its
;; command line report where it is, and the session buffer's
;; `default-directory' follows, so magit and `find-file' open the tree
;; Claude is working in.  The session itself stays with the project it was
;; started for.

(defun claude-code-ide-config--git-toplevel (dir)
  "Return (TOPLEVEL . COMMON-DIR) of the git tree holding DIR, or nil.
Every worktree of a repository shares its COMMON-DIR."
  (with-temp-buffer
    ;; DIR may be gone already; let git find that out, not `call-process'.
    (setq default-directory temporary-file-directory)
    (when (eq 0 (call-process "git" nil '(t nil) nil
                              "-C" (expand-file-name dir)
                              "rev-parse" "--path-format=absolute"
                              "--show-toplevel" "--git-common-dir"))
      (pcase (split-string (decode-coding-string (buffer-string) 'utf-8) "\n" t)
        (`(,toplevel ,common-dir)
         (cons (file-name-as-directory toplevel) common-dir))))))

(defun claude-code-ide-config--follow-directory (session cwd)
  "Point SESSION's buffer at the worktree holding CWD.
Only worktrees of the session's own repository count, so a passing `cd'
into a subdirectory or another repository changes nothing."
  (when-let* ((buffer (claude-code-ide-mcp-session-buffer session))
              ((buffer-live-p buffer))
              (project-dir (claude-code-ide-mcp-session-project-dir session))
              (home (claude-code-ide-config--git-toplevel project-dir))
              (current (claude-code-ide-config--git-toplevel cwd))
              ((equal (cdr home) (cdr current))))
    (with-current-buffer buffer
      (setq default-directory
            (if (equal (car home) (car current))
                (file-name-as-directory project-dir)
              (car current))))))

(defun claude-code-ide-config-hook-report (session-id payload)
  "Handle a directory report from a CLI hook, sent through emacsclient.
SESSION-ID and the hook's JSON PAYLOAD are both base64-encoded, so that
neither can be read as Lisp or shell syntax on the way here."
  (condition-case err
      (when-let* ((session (claude-code-ide-mcp--get-session-by-id
                            (decode-coding-string
                             (base64-decode-string session-id) 'utf-8)))
                  (data (json-parse-string
                         (decode-coding-string
                          (base64-decode-string payload) 'utf-8)))
                  ;; A subagent's worktree is not the session's.
                  ((not (gethash "agent_id" data)))
                  (cwd (gethash "cwd" data)))
        (claude-code-ide-config--follow-directory session cwd))
    (error
     (claude-code-ide-debug "Directory report failed: %s"
                            (error-message-string err))))
  nil)

(defun claude-code-ide-config--hook-settings (client session-id)
  "Return settings JSON whose hooks report SESSION-ID's directory via CLIENT.
The hooks stay silent, since the CLI feeds some hook output to Claude,
and `-a false' keeps a missing server from starting another editor."
  (let* ((command
          (format "%s -a false -e \"(claude-code-ide-config-hook-report \\\"%s\\\" \\\"$(base64 | tr -d '\\n')\\\")\" >/dev/null 2>&1 || true"
                  (shell-quote-argument client)
                  (base64-encode-string
                   (encode-coding-string session-id 'utf-8) t)))
         (hooks (vector `((type . "command") (command . ,command) (timeout . 5)))))
    ;; `split-string-shell-command', which the ghostel and eat backends go
    ;; through, splits at shell operators even when they are quoted.  They
    ;; only occur inside JSON strings here, so spell them as JSON escapes.
    (replace-regexp-in-string
     "[|&;<>()$`]"
     (lambda (operator) (format "\\u%04x" (string-to-char operator)))
     (json-encode
      `((hooks . ,(mapcar
                   (pcase-lambda (`(,event . ,matcher))
                     (cons event
                           (vector `(,@(when matcher `((matcher . ,matcher)))
                                     (hooks . ,hooks)))))
                   claude-code-ide-config--cli-directory-hooks))))
     t t)))

(defun claude-code-ide-config--add-hook-settings (orig-fun &optional continue resume session-id)
  "Advice around `claude-code-ide--build-claude-command' adding our hooks.
ORIG-FUN receives CONTINUE, RESUME and SESSION-ID unchanged.  Passing the
hooks on the command line covers every Claude profile without touching
its settings file."
  (let ((command (funcall orig-fun continue resume session-id))
        (client (claude-code-ide-config--editor-command)))
    (if (and client session-id)
        (concat command " --settings "
                (shell-quote-argument
                 (claude-code-ide-config--hook-settings client session-id)))
      command)))

(defun claude-code-ide-config--working-directory (orig-fun)
  "Advice around `claude-code-ide--get-working-directory'.
In a session buffer, answer with the session's project: ORIG-FUN goes by
`default-directory', which may have followed the CLI into a worktree that
no session is registered under."
  (if claude-code-ide--session
      (expand-file-name
       (claude-code-ide-mcp-session-project-dir claude-code-ide--session))
    (funcall orig-fun)))

;;; Setup

(defun claude-code-ide-config-setup ()
  "Setup claude-code-ide custom configuration."
  ;; Keybindings and posframe input for new session buffers.  Advice on
  ;; session creation rather than terminal mode hooks so every backend
  ;; (vterm/eat/ghostel) is covered without per-mode registration.
  (advice-add 'claude-code-ide--create-terminal-session :filter-return
              #'claude-code-ide-config--setup-session-buffer)

  ;; Hand the CLI's external-editor key back to this Emacs.
  (claude-code-ide-config--export-editor)

  ;; Per-repository environment, including which Claude account to use.
  (advice-add 'claude-code-ide--create-terminal-session :around
              #'claude-code-ide-config--with-project-env)

  ;; C-x j presses the CLI's own external-editor key for us
  (advice-add 'claude-code-ide-send-prompt :around
              #'claude-code-ide-send-prompt-externally)

  ;; Claim the temp file the CLI hands to $EDITOR.  Needed even without
  ;; the advice: C-g works from the terminal on its own.
  (add-to-list 'auto-mode-alist
               (cons claude-code-ide-config--external-prompt-file-regexp
                     #'claude-code-ide-external-prompt-mode))
  (add-hook 'find-file-hook #'claude-code-ide-external-prompt--ensure-editable t)
  (advice-add 'server-switch-buffer :around
              #'claude-code-ide-external-prompt--switch-buffer)

  ;; Fix "Cannot make side window the only window" error
  (advice-add 'delete-other-windows :around
              #'claude-code-ide-config--delete-other-windows-advice)

  ;; Label the session list with what each instance is working on
  (advice-add 'claude-code-ide-list-sessions :override
              #'claude-code-ide-config-list-sessions)

  ;; Follow the CLI into worktrees, while session commands keep to the
  ;; project the session was started for
  (advice-add 'claude-code-ide--build-claude-command :around
              #'claude-code-ide-config--add-hook-settings)
  (advice-add 'claude-code-ide--get-working-directory :around
              #'claude-code-ide-config--working-directory)

  ;; Dashboard of every session, opened from the menu next to the list
  (require 'claude-code-ide-sessions)
  (transient-append-suffix 'claude-code-ide-menu "l"
    '("L" "Session dashboard" claude-code-ide-sessions-dashboard))

  ;; Add tile menu to Navigation group in transient menu
  (transient-append-suffix 'claude-code-ide-menu '(1 1 -1)
    '("T" "Tile sessions" claude-code-ide-tile-menu)))

(provide 'claude-code-ide-config)
;;; claude-code-ide-config.el ends here
