;;; claude-code-ide-config-test.el --- Tests for claude-code-ide-config -*- lexical-binding: t; -*-

;;; Commentary:

;; Run with:
;;   emacs --batch -L lisp $(for d in straight/build/*/; do printf -- "-L %s " "$d"; done) \
;;     -l ert -l claude-code-ide-config \
;;     -l lisp/test/claude-code-ide-config-test.el \
;;     -f ert-run-tests-batch-and-exit
;;
;; Sections follow `claude-code-ide-config.el': terminal keys, the
;; external-editor prompt handoff, the per-repository environment,
;; session titles, then following the CLI's directory.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'claude-code-ide-config)

;;; Helpers

(defmacro claude-code-ide-config-test--with-session (&rest body)
  "Run BODY with a stub session's terminal buffer current.
Everything the terminal would receive is captured instead of sent.
Bound for BODY:
  `session'     a `claude-code-ide-mcp-session'
  `term-buffer' its terminal buffer
  `sent'        what reached the terminal, newest first, `return' marking a RET
  `keys'        (KEY MODS) pairs handed to the backend, newest first"
  (declare (indent 0))
  `(let* ((term-buffer (generate-new-buffer "*claude-code[test]*"))
          (session (make-claude-code-ide-mcp-session :buffer term-buffer))
          (claude-code-ide-terminal-backend 'ghostel)
          (sent nil)
          (keys nil))
     (cl-letf (((symbol-function 'claude-code-ide--terminal-send-string)
                (lambda (string) (push string sent)))
               ((symbol-function 'claude-code-ide--terminal-send-return)
                (lambda () (push 'return sent)))
               ((symbol-function 'ghostel-send-key)
                (lambda (key &optional mods) (push (list key mods) keys))))
       (unwind-protect
           (progn
             ;; Anaphoric: not every test reads every binding.
             (ignore session term-buffer sent keys)
             (with-current-buffer term-buffer ,@body))
         (when (buffer-live-p term-buffer) (kill-buffer term-buffer))))))

(defmacro claude-code-ide-config-test--with-server-handshake (&rest body)
  "Run BODY with the `server-edit' handshake stubbed.
Binds `released' non-nil once the client has been handed back, and runs
scheduled timers inline so the delayed RET needs no waiting."
  (declare (indent 0))
  `(let (released)
     (cl-letf (((symbol-function 'server-edit) (lambda (&rest _) (setq released t)))
               ((symbol-function 'run-at-time)
                (lambda (_time _repeat fn &rest args) (apply fn args))))
       (ignore released)
       ,@body)))

(defmacro claude-code-ide-config-test--with-stub-mise (&rest body)
  "Run BODY with `mise-env-update' stubbed to add marker entries.
Binds `mise-dir' to the `default-directory' the stub observed."
  (declare (indent 0))
  `(let ((mise-dir nil))
     (cl-letf (((symbol-function 'mise-env-update)
                (lambda ()
                  (setq mise-dir default-directory)
                  (setq-local process-environment
                              (cons "CLAUDE_CONFIG_DIR=/stub/config" process-environment))
                  (setq-local exec-path (cons "/stub/bin" exec-path)))))
       (ignore mise-dir)
       ,@body)))

(defmacro claude-code-ide-config-test--with-only-executable (path-form &rest body)
  "Run BODY with PATH-FORM's value, bound to `only', as the sole executable.
`executable-find' keeps answering, so BODY can tell resolution order
from mere availability."
  (declare (indent 1))
  `(let ((only ,path-form))
     (cl-letf (((symbol-function 'file-executable-p) (lambda (f) (equal f only)))
               ((symbol-function 'file-directory-p) (lambda (_) nil))
               ((symbol-function 'executable-find)
                (lambda (&rest _) "/opt/homebrew/bin/emacsclient")))
       ,@body)))

;;; Terminal Keys

(ert-deftest claude-code-ide-config-test-send-ctrl-reaches-backend ()
  "Control keys reach the terminal through the active backend."
  (claude-code-ide-config-test--with-session
    (claude-code-ide-config--send-ctrl "g")
    (should (equal (reverse keys) '(("g" "ctrl"))))))

(ert-deftest claude-code-ide-config-test-send-c-o-sends-control-o ()
  "The verbose-toggle binding keeps sending C-o after the refactor."
  (claude-code-ide-config-test--with-session
    (claude-code-ide-send-c-o)
    (should (equal (reverse keys) '(("o" "ctrl"))))))

;;; External Editor Input

;; The CLI's C-g writes its input line to a temp file, runs $EDITOR on
;; it, and reads the file back once the editor exits.

(ert-deftest claude-code-ide-config-test-external-presses-ctrl-g ()
  "The external style hands composing to the CLI rather than opening a buffer."
  (claude-code-ide-config-test--with-session
    (claude-code-ide-send-prompt-externally #'ignore nil session)
    (should (equal (reverse keys) '(("g" "ctrl"))))
    (should (eq claude-code-ide-external-prompt--pending-session session))))

(ert-deftest claude-code-ide-config-test-external-delegates-programmatic ()
  "A programmatic prompt never goes through the CLI's editor key."
  (claude-code-ide-config-test--with-session
    (let (received)
      (claude-code-ide-send-prompt-externally
       (lambda (&rest args) (setq received args)) "hello" session)
      (should (equal received (list "hello" session)))
      (should-not keys))))

(ert-deftest claude-code-ide-config-test-external-mode-claims-session ()
  "The temp file Emacs is handed adopts the session that asked for it,
so finishing knows which terminal to press RET in."
  (let ((claude-code-ide-external-prompt--pending-session 'the-session))
    (with-temp-buffer
      (claude-code-ide-external-prompt-mode)
      (should (eq claude-code-ide-external-prompt--session 'the-session))
      ;; Cleared, so the next unrelated file does not inherit it.
      (should-not claude-code-ide-external-prompt--pending-session))))

(ert-deftest claude-code-ide-config-test-external-mode-turns-skk-on ()
  "The handed-over buffer is ready for Japanese input too."
  (let (skk-arg)
    (cl-letf (((symbol-function 'skk-mode) (lambda (&optional arg) (setq skk-arg arg))))
      (with-temp-buffer
        (claude-code-ide-external-prompt-mode)
        (should (equal skk-arg 1))))))

(ert-deftest claude-code-ide-config-test-external-file-is-editable ()
  "The prompt file escapes the global read-only-by-default rule.
It exists to be typed into, like a commit message buffer."
  (with-temp-buffer
    (claude-code-ide-external-prompt-mode)
    (read-only-mode 1)
    (claude-code-ide-external-prompt--ensure-editable)
    (should-not buffer-read-only)))

(ert-deftest claude-code-ide-config-test-external-leaves-other-files-alone ()
  "Ordinary files keep whatever the global rule decided for them."
  (with-temp-buffer
    (text-mode)
    (read-only-mode 1)
    (claude-code-ide-external-prompt--ensure-editable)
    (should buffer-read-only)))

(ert-deftest claude-code-ide-config-test-external-mode-shows-key-help ()
  "The buffer says how to get out of it: there is no other affordance
telling you that C-c C-c is what sends."
  (with-temp-buffer
    (claude-code-ide-external-prompt-mode)
    (should (string-match-p "C-c C-c" header-line-format))
    (should (string-match-p "C-c C-t" header-line-format))
    (should (string-match-p "C-c C-k" header-line-format))))

(ert-deftest claude-code-ide-config-test-external-posframe-keeps-header-line ()
  "Ask posframe to keep the header and mode lines.
It drops both by default, which would hide the key help and SKK's input
mode -- the only two status readouts the child frame has."
  (let (args)
    (cl-letf (((symbol-function 'posframe-show)
               (lambda (_buffer &rest rest) (setq args rest) nil))
              ((symbol-function 'posframe--find-existing-posframe) #'ignore))
      (with-temp-buffer
        (claude-code-ide-external-prompt--show-posframe (current-buffer))))
    (should (plist-get args :respect-header-line))
    (should (plist-get args :respect-mode-line))))

(ert-deftest claude-code-ide-config-test-external-posframe-shows-cursor ()
  "Ask posframe for a cursor, and put it after the draft.
It hides the cursor and pins the window to position 0 by default, which
leaves you typing Japanese with nothing to aim at and the caret behind
whatever the CLI already had."
  (let (args)
    (cl-letf (((symbol-function 'posframe-show)
               (lambda (_buffer &rest rest) (setq args rest) nil))
              ((symbol-function 'posframe--find-existing-posframe) #'ignore))
      (with-temp-buffer
        (insert "CLI側にあった下書き")
        (claude-code-ide-external-prompt--show-posframe (current-buffer))
        (should (plist-get args :cursor))
        (should (equal (plist-get args :window-point) (point-max)))))))

(ert-deftest claude-code-ide-config-test-external-abort-discards-edits ()
  "Aborting hands the file back untouched, so the CLI's input line is
exactly what it was before the handoff."
  (let (order)
    (cl-letf (((symbol-function 'revert-buffer) (lambda (&rest _) (push 'revert order)))
              ((symbol-function 'save-buffer) (lambda (&rest _) (push 'save order)))
              ((symbol-function 'claude-code-ide-external-prompt--hide)
               (lambda (&rest _) (push 'hide order)))
              ((symbol-function 'server-edit) (lambda (&rest _) (push 'release order))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/claude-501/claude-prompt-x.md")
        (insert "捨てる編集")
        (set-buffer-modified-p t)
        (claude-code-ide-external-prompt-abort)
        (set-buffer-modified-p nil)))
    (should (equal (reverse order) '(revert hide release)))))

(ert-deftest claude-code-ide-config-test-external-mode-leaves-server-window-alone ()
  "Entering the mode must not touch global server state.
A prompt file visited outside a handoff -- from `recentf', say -- would
otherwise leave every later `emacsclient' file displaying our way."
  (let ((server-window 'previous-value))
    (with-temp-buffer
      (setq buffer-file-name "/tmp/claude-501/claude-prompt-x.md")
      (claude-code-ide-external-prompt-mode)
      (should (eq server-window 'previous-value)))))

(ert-deftest claude-code-ide-config-test-external-switch-buffer-takes-prompt-buffers ()
  "The `server-switch-buffer' advice displays prompt files itself."
  (let (shown orig-called)
    (cl-letf (((symbol-function 'claude-code-ide-external-prompt--display)
               (lambda (buffer) (setq shown buffer))))
      (with-temp-buffer
        (claude-code-ide-external-prompt-mode)
        (claude-code-ide-external-prompt--switch-buffer
         (lambda (&rest _) (setq orig-called t))
         (current-buffer) nil '(3 . 4) nil)
        (should (eq shown (current-buffer)))
        (should-not orig-called)))))

(ert-deftest claude-code-ide-config-test-external-switch-buffer-leaves-others-alone ()
  "Any other buffer, or none, goes to the stock implementation unchanged."
  (let (shown seen)
    (cl-letf (((symbol-function 'claude-code-ide-external-prompt--display)
               (lambda (buffer) (setq shown buffer))))
      (with-temp-buffer
        (text-mode)
        (claude-code-ide-external-prompt--switch-buffer
         (lambda (&rest args) (setq seen args))
         (current-buffer) nil '(3 . 4) nil)
        (should (equal seen (list (current-buffer) nil '(3 . 4) nil)))
        (should-not shown))
      (claude-code-ide-external-prompt--switch-buffer
       (lambda (&rest args) (setq seen (or args 'called))))
      (should (null (car-safe seen)))
      (should-not shown))))

(ert-deftest claude-code-ide-config-test-external-display-honours-style ()
  "`claude-code-ide-config-external-prompt-display' picks the presentation."
  (let (shown)
    (cl-letf (((symbol-function 'claude-code-ide-external-prompt--show-posframe)
               (lambda (&rest _) (setq shown 'posframe)))
              ((symbol-function 'claude-code-ide-external-prompt--show-window)
               (lambda (&rest _) (setq shown 'window))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/claude-501/claude-prompt-x.md")
        (claude-code-ide-external-prompt-mode)
        (let ((claude-code-ide-config-external-prompt-display 'posframe)
              (server-window nil))
          (claude-code-ide-external-prompt--display (current-buffer))
          (should (eq shown 'posframe)))
        (let ((claude-code-ide-config-external-prompt-display 'window)
              (server-window nil))
          (claude-code-ide-external-prompt--display (current-buffer))
          (should (eq shown 'window)))
        (set-buffer-modified-p nil)))))

(ert-deftest claude-code-ide-config-test-external-finish-hides-before-releasing ()
  "Take the posframe down before handing back, so the CLI is never left
redrawing underneath a stale child frame."
  (let (order)
    (cl-letf (((symbol-function 'claude-code-ide-external-prompt--hide)
               (lambda (&rest _) (push 'hide order)))
              ((symbol-function 'server-edit) (lambda (&rest _) (push 'release order))))
      (with-temp-buffer
        (claude-code-ide-external-prompt-finish)))
    (should (equal (reverse order) '(hide release)))))

(ert-deftest claude-code-ide-config-test-external-finish-saves-before-releasing ()
  "The CLI re-reads the file from disk once emacsclient exits, so an
unsaved buffer would hand back the text the user just replaced."
  (let (order)
    (cl-letf (((symbol-function 'save-buffer) (lambda (&rest _) (push 'save order)))
              ((symbol-function 'server-edit) (lambda (&rest _) (push 'release order))))
      (with-temp-buffer
        (setq buffer-file-name "/tmp/claude-501/claude-prompt-x.md")
        (insert "edited")
        (set-buffer-modified-p t)
        (claude-code-ide-external-prompt-finish)
        (set-buffer-modified-p nil)))
    (should (equal (reverse order) '(save release)))))

(ert-deftest claude-code-ide-config-test-external-finish-sends-no-return ()
  "Plain finish leaves the text in the CLI's input line, unsubmitted."
  (claude-code-ide-config-test--with-session
    (claude-code-ide-config-test--with-server-handshake
      (with-temp-buffer
        (setq claude-code-ide-external-prompt--session session)
        (claude-code-ide-external-prompt-finish))
      (should released))
    (should-not sent)))

(ert-deftest claude-code-ide-config-test-external-finish-and-send-presses-return ()
  "Finish-and-send submits by pressing RET in the session's terminal."
  (claude-code-ide-config-test--with-session
    (claude-code-ide-config-test--with-server-handshake
      (with-temp-buffer
        (setq claude-code-ide-external-prompt--session session)
        (claude-code-ide-external-prompt-finish-and-send)))
    (should (equal sent '(return)))))

(ert-deftest claude-code-ide-config-test-external-finish-survives-dead-session ()
  "Finishing still works when the session died while the file was open."
  (claude-code-ide-config-test--with-session
    (claude-code-ide-config-test--with-server-handshake
      (kill-buffer term-buffer)
      (with-temp-buffer
        (setq claude-code-ide-external-prompt--session session)
        (claude-code-ide-external-prompt-finish-and-send))
      (should released))
    (should-not sent)))

;;; Editor Resolution

(ert-deftest claude-code-ide-config-test-editor-prefers-bundled-client ()
  "Resolve `emacsclient' without consulting `exec-path'.
A session started early in Emacs' startup runs before
`exec-path-from-shell', when a PATH lookup finds nothing and the
override would be skipped without a word."
  (claude-code-ide-config-test--with-only-executable
      (expand-file-name "bin/emacsclient" invocation-directory)
    (should (equal (claude-code-ide-config--editor-command) only))))

(ert-deftest claude-code-ide-config-test-editor-accepts-sibling-client ()
  "A client sitting beside the Emacs binary counts too."
  (claude-code-ide-config-test--with-only-executable
      (expand-file-name "emacsclient" invocation-directory)
    (should (equal (claude-code-ide-config--editor-command) only))))

(ert-deftest claude-code-ide-config-test-editor-falls-back-to-path ()
  "With nothing shipped alongside, a PATH lookup still counts."
  (claude-code-ide-config-test--with-only-executable "/opt/homebrew/bin/emacsclient"
    (should (equal (claude-code-ide-config--editor-command) only))))

(ert-deftest claude-code-ide-config-test-editor-nil-when-absent ()
  "No client anywhere means no EDITOR override."
  (cl-letf (((symbol-function 'file-executable-p) (lambda (_) nil))
            ((symbol-function 'executable-find) (lambda (&rest _) nil)))
    (should-not (claude-code-ide-config--editor-command))))

(defmacro claude-code-ide-config-test--with-saved-global-env (&rest body)
  "Run BODY, restoring the global `process-environment' afterwards."
  (declare (indent 0))
  `(let ((saved (default-value 'process-environment)))
     (unwind-protect (progn ,@body)
       (setq-default process-environment saved))))

(ert-deftest claude-code-ide-config-test-export-editor-sets-global-environment ()
  "Point EDITOR at this Emacs for everything Emacs spawns."
  (claude-code-ide-config-test--with-saved-global-env
    (cl-letf (((symbol-function 'claude-code-ide-config--editor-command)
               (lambda () "/usr/local/bin/emacsclient")))
      (claude-code-ide-config--export-editor)
      (should (equal (getenv-internal "EDITOR" (default-value 'process-environment))
                     "/usr/local/bin/emacsclient"))
      (should (equal (getenv-internal "VISUAL" (default-value 'process-environment))
                     "/usr/local/bin/emacsclient")))))

(ert-deftest claude-code-ide-config-test-export-editor-ignores-buffer-local-env ()
  "Write the global value even when the current buffer has its own.
`mise-env' gives every prog-mode buffer a buffer-local
`process-environment', and the terminal spawns from a different buffer
again -- a plain `setenv' here would be discarded before the CLI ever
started."
  (claude-code-ide-config-test--with-saved-global-env
    (cl-letf (((symbol-function 'claude-code-ide-config--editor-command)
               (lambda () "/usr/local/bin/emacsclient")))
      (with-temp-buffer
        (setq-local process-environment (cons "MARKER=local" process-environment))
        (claude-code-ide-config--export-editor))
      (should (equal (getenv-internal "EDITOR" (default-value 'process-environment))
                     "/usr/local/bin/emacsclient")))))

(ert-deftest claude-code-ide-config-test-export-editor-replaces-stale-value ()
  "Exporting twice leaves one EDITOR entry, not a growing stack."
  (claude-code-ide-config-test--with-saved-global-env
    (cl-letf (((symbol-function 'claude-code-ide-config--editor-command)
               (lambda () "/usr/local/bin/emacsclient")))
      (claude-code-ide-config--export-editor)
      (claude-code-ide-config--export-editor)
      (should (= 1 (seq-count (lambda (e) (string-prefix-p "EDITOR=" e))
                              (default-value 'process-environment)))))))

(ert-deftest claude-code-ide-config-test-export-editor-noop-without-client ()
  "With no client to point at, leave the inherited EDITOR alone."
  (claude-code-ide-config-test--with-saved-global-env
    (setq-default process-environment
                  (cons "EDITOR=nano" (default-value 'process-environment)))
    (cl-letf (((symbol-function 'claude-code-ide-config--editor-command) #'ignore))
      (claude-code-ide-config--export-editor)
      (should (equal (getenv-internal "EDITOR" (default-value 'process-environment))
                     "nano")))))

;;; Per-Repository Environment

(ert-deftest claude-code-ide-config-test-project-env-runs-mise-in-dir ()
  "`--project-env' runs mise with `default-directory' set to DIR."
  (claude-code-ide-config-test--with-stub-mise
    (claude-code-ide-config--project-env "/tmp/some-project/")
    (should (equal mise-dir "/tmp/some-project/"))))

(ert-deftest claude-code-ide-config-test-project-env-returns-env-and-path ()
  "`--project-env' returns the environment mise produced."
  (claude-code-ide-config-test--with-stub-mise
    (let ((env (claude-code-ide-config--project-env "/tmp/some-project/")))
      (should (member "CLAUDE_CONFIG_DIR=/stub/config" (car env)))
      (should (member "/stub/bin" (cdr env))))))

(ert-deftest claude-code-ide-config-test-with-project-env-applies-env ()
  "The wrapped function sees the project's environment."
  (claude-code-ide-config-test--with-stub-mise
    (let (observed-env observed-path)
      (claude-code-ide-config--with-project-env
       (lambda (&rest _)
         (setq observed-env process-environment
               observed-path exec-path))
       "*buf*" "/tmp/some-project/" 1234 nil nil "sid")
      (should (member "CLAUDE_CONFIG_DIR=/stub/config" observed-env))
      (should (member "/stub/bin" observed-path)))))

(ert-deftest claude-code-ide-config-test-with-project-env-passes-args-through ()
  "All arguments reach the wrapped function unchanged."
  (claude-code-ide-config-test--with-stub-mise
    (let (received)
      (claude-code-ide-config--with-project-env
       (lambda (&rest args) (setq received args) 'return-value)
       "*buf*" "/tmp/some-project/" 1234 t nil "sid")
      (should (equal received '("*buf*" "/tmp/some-project/" 1234 t nil "sid"))))))

(ert-deftest claude-code-ide-config-test-with-project-env-returns-orig-value ()
  "The wrapper is transparent to the wrapped function's return value."
  (claude-code-ide-config-test--with-stub-mise
    (should (eq (claude-code-ide-config--with-project-env
                 (lambda (&rest _) 'return-value)
                 "*buf*" "/tmp/some-project/" 1234 nil nil "sid")
                'return-value))))

(ert-deftest claude-code-ide-config-test-with-project-env-does-not-leak ()
  "The project environment does not outlive the call."
  (claude-code-ide-config-test--with-stub-mise
    (let ((env-before process-environment)
          (path-before exec-path))
      (claude-code-ide-config--with-project-env
       #'ignore "*buf*" "/tmp/some-project/" 1234 nil nil "sid")
      (should (equal process-environment env-before))
      (should (equal exec-path path-before)))))

(ert-deftest claude-code-ide-config-test-with-project-env-survives-mise-failure ()
  "A failing mise lookup falls back to the ambient environment."
  (cl-letf (((symbol-function 'mise-env-update)
             (lambda () (error "mise exploded")))
            )
    (let (observed)
      (claude-code-ide-config--with-project-env
       (lambda (&rest _) (setq observed process-environment))
       "*buf*" "/tmp/some-project/" 1234 nil nil "sid")
      (should (equal observed process-environment)))))

(ert-deftest claude-code-ide-config-test-with-project-env-survives-buffer-switch ()
  "The project environment reaches code running in another buffer.
`claude-code-ide--create-terminal-session' switches into the terminal
buffer before spawning, and `mise-env-update' on `prog-mode-hook' gives
every source buffer under a mise root a buffer-local
`process-environment', which would confine a plain let-binding to the
caller and leave the CLI without CLAUDE_CONFIG_DIR."
  (claude-code-ide-config-test--with-stub-mise
    (with-temp-buffer
      (setq-local process-environment (cons "CALLER=local" process-environment))
      (setq-local exec-path (cons "/caller/bin" exec-path))
      (let (observed-env observed-path)
        (claude-code-ide-config--with-project-env
         (lambda (&rest _)
           (with-temp-buffer
             (setq observed-env process-environment
                   observed-path exec-path)))
         "*buf*" "/tmp/some-project/" 1234 nil nil "sid")
        (should (member "CLAUDE_CONFIG_DIR=/stub/config" observed-env))
        (should (member "/stub/bin" observed-path))))))

(ert-deftest claude-code-ide-config-test-with-project-env-does-not-leak-globally ()
  "The project environment does not outlive the call in the global value."
  (claude-code-ide-config-test--with-stub-mise
    (let ((env-before (default-value 'process-environment))
          (path-before (default-value 'exec-path)))
      (with-temp-buffer
        (setq-local process-environment (cons "CALLER=local" process-environment))
        (claude-code-ide-config--with-project-env
         #'ignore "*buf*" "/tmp/some-project/" 1234 nil nil "sid"))
      (should (equal (default-value 'process-environment) env-before))
      (should (equal (default-value 'exec-path) path-before)))))

;;; Session Titles

(defmacro claude-code-ide-config-test--with-titled-session (title &rest body)
  "Run BODY with `session' whose terminal last reported TITLE (OSC 0/2).
The session belongs to ~/w/proj/ and has a connected client."
  (declare (indent 1))
  `(let* ((term-buffer (generate-new-buffer "*claude-code[proj]*"))
          (session (make-claude-code-ide-mcp-session
                    :buffer term-buffer
                    :project-dir (expand-file-name "~/w/proj/")
                    :client 'stub-client)))
     (unwind-protect
         (progn
           (with-current-buffer term-buffer
             (setq-local ghostel-title ,title))
           ,@body)
       (kill-buffer term-buffer))))

(ert-deftest claude-code-ide-config-test-session-title-busy ()
  "A spinner glyph marks the session busy and is stripped from the title."
  (claude-code-ide-config-test--with-titled-session "◑ Fix login bug"
    (should (equal (claude-code-ide-config--session-title session)
                   '(busy . "Fix login bug")))))

(ert-deftest claude-code-ide-config-test-session-title-idle ()
  "The ✳ glyph marks the session idle."
  (claude-code-ide-config-test--with-titled-session "✳ Fix login bug"
    (should (equal (claude-code-ide-config--session-title session)
                   '(idle . "Fix login bug")))))

(ert-deftest claude-code-ide-config-test-session-title-without-glyph ()
  "A title without a leading glyph is kept whole, with no state."
  (claude-code-ide-config-test--with-titled-session "Claude Code"
    (should (equal (claude-code-ide-config--session-title session)
                   '(nil . "Claude Code")))))

(ert-deftest claude-code-ide-config-test-session-title-none ()
  "No reported title yields nil."
  (claude-code-ide-config-test--with-titled-session nil
    (should-not (claude-code-ide-config--session-title session))))

(ert-deftest claude-code-ide-config-test-session-label-shows-state-and-title ()
  "The list label carries the name, state, title and directory."
  (claude-code-ide-config-test--with-titled-session "◑ Fix login bug"
    (should (equal (claude-code-ide-config--session-label session)
                   "proj [busy] Fix login bug — ~/w/proj/"))))

(ert-deftest claude-code-ide-config-test-session-label-without-title ()
  "Without a title the label falls back to the connection state."
  (claude-code-ide-config-test--with-titled-session nil
    (should (equal (claude-code-ide-config--session-label session)
                   "proj [connected] — ~/w/proj/"))
    (setf (claude-code-ide-mcp-session-client session) nil)
    (should (equal (claude-code-ide-config--session-label session)
                   "proj [waiting] — ~/w/proj/"))))

(ert-deftest claude-code-ide-config-test-session-label-shows-branch ()
  "The session's branch follows the directory when its context knows it."
  (claude-code-ide-config-test--with-titled-session "◑ Fix login bug"
    (cl-letf (((symbol-function 'claude-code-ide-sessions-context)
               (lambda (_session) '(:branch "feat"))))
      (should (equal (claude-code-ide-config--session-label session)
                     "proj [busy] Fix login bug — ~/w/proj/ (feat)")))))

(ert-deftest claude-code-ide-config-test-session-label-without-branch ()
  "Without a known branch the label keeps its plain form."
  (claude-code-ide-config-test--with-titled-session "◑ Fix login bug"
    (cl-letf (((symbol-function 'claude-code-ide-sessions-context) #'ignore))
      (should (equal (claude-code-ide-config--session-label session)
                     "proj [busy] Fix login bug — ~/w/proj/")))))

;;; Session Recaps

(defmacro claude-code-ide-config-test--with-transcript (lines &rest body)
  "Run BODY with `file' bound to a transcript holding LINES (JSON strings)."
  (declare (indent 1))
  `(let ((file (make-temp-file "transcript" nil ".jsonl"
                               (mapconcat #'identity ,lines "\n"))))
     (unwind-protect (progn ,@body)
       (remhash file claude-code-ide-config--recap-cache)
       (delete-file file))))

(ert-deftest claude-code-ide-config-test-transcript-recap-takes-latest ()
  "The newest away_summary wins, without the CLI's /config hint."
  (claude-code-ide-config-test--with-transcript
      '("{\"type\":\"system\",\"subtype\":\"away_summary\",\"content\":\"Old recap. (disable recaps in /config)\"}"
        "{\"type\":\"user\",\"message\":\"hi\"}"
        "{\"type\":\"system\",\"subtype\":\"away_summary\",\"content\":\"PR を作成済み。次はマージ。 (turn off recaps in /config)\"}"
        "{\"type\":\"assistant\",\"message\":\"ok\"}")
    (should (equal (claude-code-ide-config--transcript-recap file)
                   "PR を作成済み。次はマージ。"))))

(ert-deftest claude-code-ide-config-test-transcript-recap-none ()
  "A transcript without recaps yields nil."
  (claude-code-ide-config-test--with-transcript
      '("{\"type\":\"user\",\"message\":\"hi\"}")
    (should-not (claude-code-ide-config--transcript-recap file))))

(ert-deftest claude-code-ide-config-test-session-transcript-follows-pid ()
  "The terminal pid leads through sessions/<pid>.json to the transcript."
  (let* ((config (make-temp-file "claude-config" t))
         (transcript (expand-file-name "projects/-w-proj/abc-123.jsonl" config))
         (term-buffer (generate-new-buffer "*claude-code[proj]*"))
         (session (make-claude-code-ide-mcp-session :buffer term-buffer))
         ;; A real process: stubbing the `process-id' primitive needs a
         ;; native-compiled trampoline.
         (process (make-process :name "claude-stub" :buffer term-buffer
                                :command '("sleep" "30") :noquery t)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory transcript) t)
          (write-region "" nil transcript)
          (make-directory (expand-file-name "sessions" config))
          (write-region "{\"sessionId\":\"abc-123\"}" nil
                        (expand-file-name (format "sessions/%d.json" (process-id process))
                                          config))
          (cl-letf (((symbol-function 'claude-code-ide-config--claude-config-dirs)
                     (lambda () (list config))))
            (should (equal (claude-code-ide-config--session-transcript session)
                           transcript))))
      (delete-process process)
      (kill-buffer term-buffer)
      (delete-directory config t))))

(ert-deftest claude-code-ide-config-test-terminal-pid-from-ghostel ()
  "Without an OS process, the pid comes from ghostel's `ghostel--pid'."
  (let ((term-buffer (generate-new-buffer "*claude-code[proj]*")))
    (unwind-protect
        (progn
          (with-current-buffer term-buffer
            (setq-local ghostel--pid 4242))
          (should (eql (claude-code-ide-config--terminal-pid term-buffer) 4242)))
      (kill-buffer term-buffer))))

;;; Following the CLI's Directory

(defmacro claude-code-ide-config-test--with-worktree (&rest body)
  "Run BODY in a stub session's buffer, started in a repository.
Bound for BODY: `repo' and its linked worktree `tree', `other' an
unrelated repository, and `session', registered under the id \"s \\='1\"."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory
                 (file-truename (make-temp-file "cc-worktree" t))))
          (repo (concat root "repo/"))
          (tree (concat root "日本 tree/"))
          (other (concat root "other/"))
          (claude-code-ide-mcp--sessions (make-hash-table :test #'equal))
          (buffer (generate-new-buffer "*claude-code[test]*"))
          (session (make-claude-code-ide-mcp-session
                    :buffer buffer :project-dir repo)))
     (ignore other)
     (puthash "s '1" session claude-code-ide-mcp--sessions)
     (unwind-protect
         (cl-flet ((git (&rest args)
                     (unless (zerop (apply #'call-process "git" nil nil nil args))
                       (error "git %S failed" args))))
           (git "init" "-q" repo)
           (git "init" "-q" other)
           (git "-C" repo "-c" "user.name=t" "-c" "user.email=t@example.invalid"
                "commit" "-q" "--allow-empty" "-m" "init")
           (git "-C" repo "worktree" "add" "-q" "--detach" tree)
           (make-directory (concat tree "sub"))
           (make-directory (concat repo "sub"))
           (with-current-buffer buffer
             (setq default-directory repo)
             (setq-local claude-code-ide--session session)
             ,@body))
       (kill-buffer buffer)
       (delete-directory root t))))

(defun claude-code-ide-config-test--report (cwd &rest extra)
  "Deliver a hook payload reporting CWD, with EXTRA keys, for the stub session."
  (claude-code-ide-config-hook-report
   (base64-encode-string "s '1" t)
   (base64-encode-string
    (encode-coding-string (json-encode `(:cwd ,cwd ,@extra)) 'utf-8) t)))

(ert-deftest claude-code-ide-config-test-directory-follows-worktree ()
  "Entering a worktree moves the buffer to its root; leaving moves it back."
  (claude-code-ide-config-test--with-worktree
    (claude-code-ide-config-test--report (concat tree "sub"))
    (should (equal default-directory tree))
    (claude-code-ide-config-test--report (concat repo "sub"))
    (should (equal default-directory repo))))

(ert-deftest claude-code-ide-config-test-directory-ignores-elsewhere ()
  "Other repositories, missing directories and subagents do not move it."
  (claude-code-ide-config-test--with-worktree
    (claude-code-ide-config-test--report tree)
    (dolist (dir (list other root (concat root "gone")))
      (claude-code-ide-config-test--report dir)
      (should (equal default-directory tree)))
    (claude-code-ide-config-test--report repo :agent_id "a1")
    (should (equal default-directory tree))))

(ert-deftest claude-code-ide-config-test-directory-keeps-subdirectory-project ()
  "A project below the repository root returns to itself, not to the root."
  (claude-code-ide-config-test--with-worktree
    (let ((project (concat repo "sub/")))
      (setf (claude-code-ide-mcp-session-project-dir session) project)
      (claude-code-ide-config-test--report tree)
      (should (equal default-directory tree))
      (claude-code-ide-config-test--report repo)
      (should (equal default-directory project)))))

(ert-deftest claude-code-ide-config-test-directory-tolerates-bad-reports ()
  "Unknown sessions and unreadable payloads are ignored without an error."
  (claude-code-ide-config-test--with-worktree
    (claude-code-ide-config-hook-report (base64-encode-string "nope") "")
    (claude-code-ide-config-hook-report (base64-encode-string "s '1") "e30=")
    (claude-code-ide-config-hook-report (base64-encode-string "s '1") "!")
    (should (equal default-directory repo))))

(ert-deftest claude-code-ide-config-test-working-directory-stays-on-project ()
  "Session commands still find the project from a buffer in a worktree."
  (claude-code-ide-config-test--with-worktree
    (setq default-directory tree)
    (should (equal (claude-code-ide-config--working-directory (lambda () 'orig))
                   repo))
    (with-temp-buffer
      (should (eq (claude-code-ide-config--working-directory (lambda () 'orig))
                  'orig)))))

(ert-deftest claude-code-ide-config-test-hook-command-delivers-payload ()
  "The settings survive command parsing, and the hook runs the client right."
  (let* ((dir (file-name-as-directory (make-temp-file "cc client" t)))
         (client (concat dir "emacsclient"))
         (out (concat dir "out")))
    (unwind-protect
        (cl-letf (((symbol-function 'claude-code-ide-config--editor-command)
                   (lambda () client)))
          (with-temp-file client
            (insert "#!/bin/sh\nfor a; do last=$a; done\nprintf %s \"$last\" > "
                    (shell-quote-argument out) "\necho noise\n"))
          (set-file-modes client #o755)
          (let* ((args (claude-code-ide--parse-command-string
                        (claude-code-ide-config--add-hook-settings
                         (lambda (&rest _) "claude --allowedTools a b")
                         nil nil "s '1")))
                 (settings (json-parse-string (cadr (member "--settings" args))))
                 (hooks (gethash "hooks" settings))
                 (command (gethash "command"
                                   (aref (gethash "hooks" (aref (gethash "Stop" hooks) 0)) 0)))
                 (payload "{\"cwd\":\"/tmp/a \\\"$(x)\"}"))
            (should (equal (sort (hash-table-keys hooks) #'string<)
                           '("CwdChanged" "PostToolUse" "SessionStart" "Stop")))
            (should (equal (gethash "matcher" (aref (gethash "PostToolUse" hooks) 0))
                           "EnterWorktree|ExitWorktree"))
            (with-temp-buffer
              (insert payload)
              (should (eq 0 (call-process-region nil nil "sh" t t nil "-c" command)))
              (should (string-empty-p (buffer-string))))
            (should (equal (read (with-temp-buffer (insert-file-contents out)
                                                   (buffer-string)))
                           (list 'claude-code-ide-config-hook-report
                                 (base64-encode-string "s '1" t)
                                 (base64-encode-string payload t))))))
      (delete-directory dir t))))

(ert-deftest claude-code-ide-config-test-hook-settings-need-client ()
  "Without an emacsclient the command is left as it was."
  (cl-letf (((symbol-function 'claude-code-ide-config--editor-command) #'ignore))
    (should (equal (claude-code-ide-config--add-hook-settings
                    (lambda (&rest _) "claude") nil nil "id")
                   "claude"))))

(provide 'claude-code-ide-config-test)
;;; claude-code-ide-config-test.el ends here
