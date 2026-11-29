;;; claude-code-ide-ghostel.el --- ghostel-specific parts of the claude-code-ide setup -*- lexical-binding: t; -*-

;; Author: Shogo Nagasaka
;; Keywords: tools

;;; Commentary:

;; Everything in the claude-code-ide setup that relies on how ghostel
;; works -- its variables, its key sending, and the shape of its buffer
;; -- as opposed to the CLI or claude-code-ide itself.  When a ghostel
;; update breaks something, start here.
;;
;; Nothing here loads ghostel: buffer-local variables are read only when
;; bound, so the functions are no-ops in buffers of other backends.

;;; Code:

(defvar ghostel-title)
(defvar ghostel--pid)
(declare-function ghostel-send-key "ghostel")

(defun claude-code-ide-ghostel-send-ctrl (letter)
  "Send LETTER with the control modifier to the current ghostel buffer."
  (when (fboundp 'ghostel-send-key)
    (ghostel-send-key letter "ctrl")))

(defun claude-code-ide-ghostel-title (buffer)
  "Return the terminal title ghostel recorded for BUFFER, or nil.
claude-code-ide stops ghostel from renaming the buffer after the title,
but ghostel still keeps it in `ghostel-title'."
  (when (and (buffer-live-p buffer)
             (buffer-local-boundp 'ghostel-title buffer))
    (buffer-local-value 'ghostel-title buffer)))

(defun claude-code-ide-ghostel-pid (buffer)
  "Return the pid of the process running in ghostel BUFFER, or nil.
ghostel's native process object has no `process-id', so its buffer
records the pid in `ghostel--pid' instead."
  (when (buffer-local-boundp 'ghostel--pid buffer)
    (buffer-local-value 'ghostel--pid buffer)))

;;; Snapshot

;; While `emacsclient' holds the terminal the CLI draws only "Waiting for
;; Emacs...".  ghostel renders the terminal screen straight into its
;; buffer, so a copy of that buffer keeps the conversation readable in
;; the session's window meanwhile.

(defvar-local claude-code-ide-ghostel--snapshot nil
  "Frozen copy of this ghostel buffer, while one is shown.")

(defvar-local claude-code-ide-ghostel--snapshot-of nil
  "In a frozen copy, the ghostel buffer it was taken from.")

(defconst claude-code-ide-ghostel--snapshot-locals
  '(truncate-lines face-remapping-alist line-spacing
    cursor-type left-margin-width right-margin-width
    left-fringe-width right-fringe-width
    show-trailing-whitespace auto-hscroll-mode)
  "Buffer-local settings that make up a ghostel buffer's look.
The text alone renders wrapped, in the wrong face, with trailing
whitespace flagged.")

(defun claude-code-ide-ghostel-freeze (buffer)
  "Show a frozen copy of ghostel BUFFER in its window.
The copy stops at the line holding the terminal cursor: ghostel keeps
`window-point' on the cursor, which the CLI leaves on its input line,
with only the input box and status lines below it -- the part being
edited elsewhere.  With the CLI's `\"tui\": \"fullscreen\"' the buffer
holds just the visible screen, so the copy has no scrollback either."
  (when-let* ((win (get-buffer-window buffer t)))
    (let ((snap (get-buffer-create
                 (format " *%s snapshot*" (buffer-name buffer))))
          (start (window-start win))
          (pt (window-point win))
          (dedicated (window-dedicated-p win)))
      (with-current-buffer snap
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert-buffer-substring buffer)
          (goto-char pt)
          (delete-region (line-beginning-position) (point-max)))
        (setq header-line-format
              (propertize (format-time-string
                           " Snapshot taken %H:%M:%S -- the live session returns when the prompt is finished ")
                          'face '(:inherit warning :inverse-video t)))
        (dolist (var claude-code-ide-ghostel--snapshot-locals)
          (set (make-local-variable var) (buffer-local-value var buffer)))
        (setq-local global-hl-line-mode nil)
        (setq-local cursor-in-non-selected-windows nil)
        (setq claude-code-ide-ghostel--snapshot-of buffer)
        (setq buffer-read-only t))
      (set-window-dedicated-p win nil)
      (set-window-buffer win snap)
      (set-window-start win start t)
      ;; Line start, not the cut point: the end of a full-width line
      ;; would make the window scroll sideways.
      (set-window-point win (with-current-buffer snap
                              (goto-char (point-max))
                              (line-beginning-position)))
      (set-window-hscroll win 0)
      (set-window-dedicated-p win dedicated)
      (with-current-buffer buffer
        (setq claude-code-ide-ghostel--snapshot snap)))))

(defun claude-code-ide-ghostel-thaw (buffer)
  "Put ghostel BUFFER back where its frozen copy was shown."
  (when-let* ((snap (and (buffer-live-p buffer)
                         (buffer-local-value 'claude-code-ide-ghostel--snapshot
                                             buffer))))
    (dolist (win (get-buffer-window-list snap nil t))
      (let ((dedicated (window-dedicated-p win)))
        (set-window-dedicated-p win nil)
        (set-window-buffer win buffer)
        (set-window-dedicated-p win dedicated)))
    (kill-buffer snap)
    (with-current-buffer buffer
      (setq claude-code-ide-ghostel--snapshot nil))))

(defun claude-code-ide-ghostel-snapshot-window (buffer)
  "Return the window showing BUFFER's frozen copy, or nil."
  (when-let* ((snap (buffer-local-value 'claude-code-ide-ghostel--snapshot
                                        buffer)))
    (get-buffer-window snap t)))

(defun claude-code-ide-ghostel-align-snapshot (window)
  "Keep the last line of the frozen copy in WINDOW at its bottom.
Splitting a window under the copy shrinks it; a terminal would drop
lines off the top, whereas Emacs recentres on point."
  (when (and (window-live-p window)
             (buffer-local-value 'claude-code-ide-ghostel--snapshot-of
                                 (window-buffer window)))
    (with-selected-window window
      (goto-char (point-max))
      (skip-chars-backward " \t\n")
      (beginning-of-line)
      (set-window-hscroll window 0)
      (recenter -1 t))))

(provide 'claude-code-ide-ghostel)
;;; claude-code-ide-ghostel.el ends here
