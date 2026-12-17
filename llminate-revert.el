;;; llminate-revert.el --- Keep buffers in step with agent edits -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; The backends edit files on disk.  Claude Code's Edit and Write tools,
;; Codex's patches, and anything a Bash tool call does all land in the
;; filesystem without going through Emacs.  Emacs does not notice: a
;; buffer visiting such a file keeps showing the old text, and the next
;; `save-buffer' writes it back over the agent's work with no warning and
;; no conflict.  With a dozen project files open, that is a matter of
;; when, not whether.
;;
;; Two mechanisms, because one is precise and the other is complete:
;;
;;   - Tool-driven.  Every Edit/Write tool call names its file, so the
;;     buffer visiting that file is refreshed the moment the call is
;;     announced.
;;
;;   - Sweep.  A Bash call can touch anything (`sed -i', `git checkout',
;;     a formatter, a build).  At the end of each turn every file-visiting
;;     buffer under the project is checked with
;;     `verify-visited-file-modtime' -- one stat each, microseconds for a
;;     normal number of buffers -- and the stale ones are refreshed.
;;
;; A buffer with unsaved changes is never reverted.  It is reported
;; instead: that is a real conflict between your edits and the agent's,
;; and silently resolving it either way loses someone's work.

;;; Code:

(require 'cl-lib)
(require 'seq)

(declare-function llminate-layout-log-activity "llminate-layout" (category text))

(defvar llminate-bridge-tool-use-hook)
(defvar llminate-bridge--project-dir)
(defvar llminate-chat-turn-end-hook)

(defgroup llminate-revert nil
  "Keeping Emacs buffers in step with files the agent edits."
  :group 'llminate)

(defcustom llminate-revert-enabled t
  "Whether to refresh buffers whose files the agent has edited."
  :type 'boolean
  :group 'llminate-revert)

(defcustom llminate-revert-sweep-on-turn-end t
  "Whether to check every project buffer for staleness after each turn.
Catches files changed by a shell command rather than by an edit tool,
which name no path for `llminate-revert--on-tool-use' to act on."
  :type 'boolean
  :group 'llminate-revert)

(defcustom llminate-revert-report 'conflicts
  "What to report when buffers are refreshed.

  nil         -- say nothing
  `conflicts' -- only report buffers that could NOT be refreshed because
                 they have unsaved changes
  t           -- also report each buffer that was refreshed"
  :type '(choice (const :tag "Nothing" nil)
                 (const :tag "Conflicts only" conflicts)
                 (const :tag "Everything" t))
  :group 'llminate-revert)

(defvar llminate-revert--conflicts nil
  "Buffers found modified while their file changed underneath them.")

;;;; Core

(defun llminate-revert--stale-p (buffer)
  "Return non-nil if BUFFER visits a file that changed on disk."
  (let ((file (buffer-file-name buffer)))
    (and file
         (file-exists-p file)
         (not (with-current-buffer buffer
                (verify-visited-file-modtime buffer))))))

(defun llminate-revert-buffer (buffer)
  "Refresh BUFFER from disk if it is stale and safe to refresh.

Returns `reverted', `conflict' when the buffer has unsaved changes, or
nil when there was nothing to do.

PRESERVE-MODES keeps the major mode and its local state rather than
re-running it.  Point and scroll position are restored by LINE, not by
the character offset `revert-buffer' itself preserves: the file just
changed underneath, so an offset points somewhere arbitrary -- insert
fifty lines at the top and the offset lands mid-file while the line you
were reading is still the line you want."
  (when (and (buffer-live-p buffer) (llminate-revert--stale-p buffer))
    (if (buffer-modified-p buffer)
        (progn
          (cl-pushnew buffer llminate-revert--conflicts)
          'conflict)
      (with-current-buffer buffer
        (let ((line (line-number-at-pos (point) t))
              (col (current-column))
              (window-lines
               (mapcar (lambda (w)
                         (cons w (line-number-at-pos (window-start w) t)))
                       (get-buffer-window-list buffer nil t)))
              (inhibit-message t))
          (revert-buffer :ignore-auto :noconfirm :preserve-modes)
          (goto-char (point-min))
          (forward-line (1- line))
          (move-to-column col)
          (dolist (entry window-lines)
            (let ((w (car entry)))
              (when (window-live-p w)
                (set-window-point w (point))
                (set-window-start
                 w (save-excursion
                     (goto-char (point-min))
                     (forward-line (1- (cdr entry)))
                     (point))
                 t)))))
        'reverted))))

(defun llminate-revert--report (reverted conflicts)
  "Report REVERTED and CONFLICTS according to `llminate-revert-report'."
  (when (and conflicts llminate-revert-report)
    ;; Never quiet about these: the file changed under a buffer you have
    ;; unsaved edits in, so saving it would overwrite the agent and
    ;; reverting it would overwrite you.  Only you can say which.
    (message "[llminate] Changed on disk but NOT reverted (unsaved changes): %s"
             (mapconcat (lambda (b) (buffer-name b)) conflicts ", ")))
  (when (and reverted (eq llminate-revert-report t))
    (message "[llminate] Reverted: %s"
             (mapconcat (lambda (b) (buffer-name b)) reverted ", ")))
  (when (and (fboundp 'llminate-layout-log-activity) (or reverted conflicts))
    (llminate-layout-log-activity
     "Files"
     (concat (when reverted
               (format "reverted %d buffer%s" (length reverted)
                       (if (= 1 (length reverted)) "" "s")))
             (when (and reverted conflicts) "; ")
             (when conflicts
               (format "CONFLICT in %s"
                       (mapconcat #'buffer-name conflicts ", ")))))))

;;;; Tool-driven refresh

(defconst llminate-revert--path-keys
  '(:file_path :path :filePath :notebook_path :file)
  "Input keys a backend may use to name the file a tool call edits.")

(defun llminate-revert--tool-file (input)
  "Return the file path named by tool INPUT, or nil."
  (when (listp input)
    (seq-some (lambda (key)
                (let ((v (plist-get input key)))
                  (and (stringp v) (not (string-empty-p v)) v)))
              llminate-revert--path-keys)))

(defun llminate-revert--on-tool-use (name input)
  "Refresh the buffer visiting the file edited by tool NAME with INPUT."
  (when llminate-revert-enabled
    (let ((file (llminate-revert--tool-file input)))
      (when (and file
                 (stringp name)
                 ;; Read-only tools name files too; refreshing on those
                 ;; would be harmless but pointless.
                 (string-match-p "edit\\|write\\|patch\\|create\\|apply"
                                 (downcase name)))
        (let* ((buffer (find-buffer-visiting (expand-file-name file)))
               (result (and buffer (llminate-revert-buffer buffer))))
          (pcase result
            ('reverted (llminate-revert--report (list buffer) nil))
            ('conflict (llminate-revert--report nil (list buffer)))
            (_ nil)))))))

;;;; End-of-turn sweep

(defun llminate-revert--project-buffers ()
  "Return file-visiting buffers under the current project directory."
  (let ((root (and (boundp 'llminate-bridge--project-dir)
                   llminate-bridge--project-dir
                   (file-name-as-directory
                    (expand-file-name llminate-bridge--project-dir)))))
    (seq-filter
     (lambda (b)
       (let ((f (buffer-file-name b)))
         (and f (or (null root) (string-prefix-p root (expand-file-name f))))))
     (buffer-list))))

;;;###autoload
(defun llminate-revert-sweep ()
  "Refresh every stale project buffer; report any that conflict.
Run after each turn, and available interactively."
  (interactive)
  (when llminate-revert-enabled
    (setq llminate-revert--conflicts nil)
    (let (reverted)
      (dolist (b (llminate-revert--project-buffers))
        (when (eq (llminate-revert-buffer b) 'reverted)
          (push b reverted)))
      (llminate-revert--report (nreverse reverted) llminate-revert--conflicts)
      (setq llminate-revert--conflicts nil))))

(defun llminate-revert--on-turn-end ()
  "Sweep for stale buffers at the end of a turn."
  (when llminate-revert-sweep-on-turn-end
    (llminate-revert-sweep)))

;;;; Wiring

(add-hook 'llminate-bridge-tool-use-hook #'llminate-revert--on-tool-use)

(with-eval-after-load 'llminate-chat
  (add-hook 'llminate-chat-turn-end-hook #'llminate-revert--on-turn-end))

(provide 'llminate-revert)

;;; llminate-revert.el ends here
