;;; llminate-diff.el --- See what the agent changed on disk -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; llminate could already show two kinds of diff: the one the Edit tool
;; proposed, inline in the chat, and an ediff at approval time if you
;; pressed `d'.  Neither shows what actually landed.  A pre-approved tool
;; never prompts, the chat diff is what was asked for rather than what
;; was written, and a Bash call that rewrites a file produces no diff at
;; all.  Buffers were refreshed silently: the text under your cursor
;; changed and nothing said so.
;;
;; This records the file before the agent touches it and compares against
;; disk afterwards, giving:
;;
;;   *llminate Changes*   a panel of this turn's diffs, in `diff-mode',
;;                        so n and p walk hunks; r rejects the one at
;;                        point -- undoing it in the file and saving, so
;;                        the rejection sticks
;;   e                    ediff the file at point: Emacs\\='s side-by-side
;;                        view, with your window configuration restored
;;                        when you quit
;;   changed-line marks   the touched lines highlighted in the file
;;                        buffer itself, so a refresh is visible rather
;;                        than silent
;;
;; The record is per turn: each turn starts a new set, so the panel
;; always answers "what did it just do", not "what has it ever done".

;;; Code:

(require 'subr-x)
(require 'seq)
(require 'diff-mode)
(require 'ediff)
(require 'cl-lib)

(declare-function llminate-display-panel "llminate-layout" (buffer alist))
(declare-function llminate-chat--unified-diff "llminate-chat" (old new))
(declare-function llminate-layout-log-activity "llminate-layout" (category text))
(declare-function llminate-magit-available-p "llminate-magit" ())
(declare-function llminate-magit-refresh "llminate-magit" ())
(declare-function llminate-magit-diff-agent-changes "llminate-magit" ())
(declare-function llminate-magit-ediff-file "llminate-magit" (file))

(defvar llminate-bridge-tool-use-hook)
(defvar llminate-bridge-tool-result-hook)
(defvar llminate-chat-turn-end-hook)

(defgroup llminate-diff nil
  "Seeing what the agent changed on disk."
  :group 'llminate)

(defcustom llminate-diff-auto-show t
  "Whether to open the changes panel when the agent edits a file."
  :type 'boolean
  :group 'llminate-diff)

(defcustom llminate-diff-highlight-changes t
  "Whether to highlight changed lines in the file buffer itself.
The marks clear on the next change to that file, or with
`llminate-diff-clear-highlights'."
  :type 'boolean
  :group 'llminate-diff)

(defcustom llminate-diff-side 'right
  "Which side the changes panel occupies."
  :type '(choice (const right) (const bottom))
  :group 'llminate-diff)

(defcustom llminate-diff-width 0.45
  "Width of the changes panel when it is on the right, as a frame fraction."
  :type 'number
  :group 'llminate-diff)

(defcustom llminate-diff-max-snapshot-bytes 2000000
  "Largest file to snapshot for diffing.
Something has gone wrong if the agent is rewriting a 2 MB file, and
holding two copies of it to diff helps nobody."
  :type 'integer
  :group 'llminate-diff)

(defconst llminate-diff--edit-tool-regexp
  "edit\\|write\\|patch\\|create\\|apply\\|notebook"
  "Tool names, lowercased, that are expected to change a file.")

;;;; State

(defvar llminate-diff--pending nil
  "Files snapshotted this turn: alist of (PATH . CONTENT-BEFORE).")

(defvar llminate-diff--changes nil
  "Changes confirmed this turn: list of (PATH BEFORE AFTER).")

(defvar llminate-diff--highlights nil
  "Overlays marking changed lines, keyed by buffer.")

;;;; Snapshots

(defun llminate-diff--readable-p (path)
  "Return non-nil if PATH is a regular file small enough to snapshot."
  (and (stringp path)
       (file-regular-p path)
       (< (or (file-attribute-size (file-attributes path)) 0)
          llminate-diff-max-snapshot-bytes)))

(defun llminate-diff--contents (path)
  "Return the contents of PATH, or \"\" when it does not exist yet."
  (if (llminate-diff--readable-p path)
      (with-temp-buffer
        (insert-file-contents path)
        (buffer-string))
    ""))

(defun llminate-diff--tool-file (input)
  "Return the file path named by tool INPUT, or nil."
  (when (listp input)
    (seq-some (lambda (key)
                (let ((v (plist-get input key)))
                  (and (stringp v) (not (string-empty-p v))
                       (expand-file-name v))))
              '(:file_path :path :filePath :notebook_path :file))))

(defun llminate-diff--snapshot (path)
  "Record PATH's current contents, unless it is already recorded.

Taken when the tool call is ANNOUNCED, which is before the CLI executes
it -- the only moment the previous contents still exist.  Re-snapshotting
a file the agent edits twice in one turn would throw away the state it
started from, so the first snapshot wins."
  (when (and path (not (assoc path llminate-diff--pending)))
    (push (cons path (llminate-diff--contents path)) llminate-diff--pending)))

(defun llminate-diff--on-tool-use (name input)
  "Snapshot the file that tool NAME with INPUT is about to change."
  (when (and (stringp name)
             (string-match-p llminate-diff--edit-tool-regexp (downcase name)))
    (llminate-diff--snapshot (llminate-diff--tool-file input)))
  ;; A shell call can change anything, so snapshot every file currently
  ;; visited: that is the set whose change we could otherwise only report
  ;; as a silent buffer refresh.
  (when (and (stringp name) (string-match-p "bash\\|shell\\|run" (downcase name)))
    (dolist (buf (buffer-list))
      (when-let* ((f (buffer-file-name buf)))
        (when (llminate-diff--readable-p f)
          (llminate-diff--snapshot f))))))

;;;; Collecting changes

(defun llminate-diff--collect ()
  "Compare snapshots against disk; record what actually changed."
  (let (new-changes)
    (dolist (entry llminate-diff--pending)
      (let* ((path (car entry))
             (before (cdr entry))
             (after (llminate-diff--contents path)))
        (unless (string= before after)
          (push (list path before after) new-changes)
          ;; Replace any earlier entry for this file so the panel shows
          ;; one cumulative diff per file, not one per edit.
          (setq llminate-diff--changes
                (cons (list path
                            (or (nth 1 (assoc path llminate-diff--changes)) before)
                            after)
                      (seq-remove (lambda (c) (equal (car c) path))
                                  llminate-diff--changes))))))
    (setq llminate-diff--pending nil)
    (when new-changes
      (dolist (change new-changes)
        (llminate-diff--highlight-file (nth 0 change) (nth 1 change) (nth 2 change)))
      (llminate-diff--render)
      ;; Unstaged changes should appear in magit without a manual g.
      (when (fboundp 'llminate-magit-refresh) (llminate-magit-refresh))
      (when llminate-diff-auto-show (llminate-diff-show))
      (when (fboundp 'llminate-layout-log-activity)
        (llminate-layout-log-activity
         "Diff" (format "%d file(s) changed: %s" (length new-changes)
                        (mapconcat (lambda (c) (file-name-nondirectory (car c)))
                                   new-changes ", ")))))
    new-changes))

(defun llminate-diff--on-turn-end ()
  "Collect at turn end, catching anything a shell call changed."
  (llminate-diff--collect))

(defun llminate-diff--on-tool-result (&rest _)
  "Collect as soon as a tool reports back, so the panel keeps up."
  (llminate-diff--collect))

(defun llminate-diff-new-turn ()
  "Start a new set of changes.  Called when a prompt is sent."
  (setq llminate-diff--pending nil
        llminate-diff--changes nil))

;;;; Changed-line highlighting in the file buffer

(defface llminate-diff-added-line
  '((((background dark))  :background "#1d3326" :extend t)
    (((background light)) :background "#e6ffed" :extend t))
  "Face for lines the agent added or changed."
  :group 'llminate-diff)

(defun llminate-diff-clear-highlights (&optional buffer)
  "Remove changed-line marks from BUFFER, or from every buffer."
  (interactive)
  (dolist (entry llminate-diff--highlights)
    (when (or (null buffer) (eq (car entry) buffer))
      (mapc #'delete-overlay (cdr entry))))
  (setq llminate-diff--highlights
        (if buffer
            (seq-remove (lambda (e) (eq (car e) buffer)) llminate-diff--highlights)
          nil)))

(defun llminate-diff--changed-lines (before after)
  "Return the 1-based line numbers in AFTER that differ from BEFORE."
  (let* ((old (split-string before "\n"))
         (new (split-string after "\n"))
         (lines nil)
         (n 0))
    ;; A line-by-line comparison rather than a real LCS: the point is to
    ;; draw the eye to the region that moved, and an insertion shifting
    ;; the tail is exactly the case where you want to look at the tail.
    (while new
      (setq n (1+ n))
      (unless (equal (car new) (car old))
        (push n lines))
      (setq new (cdr new) old (cdr old)))
    (nreverse lines)))

(defun llminate-diff--highlight-file (path before after)
  "Mark the lines of PATH that changed from BEFORE to AFTER."
  (when llminate-diff-highlight-changes
    (when-let* ((buffer (find-buffer-visiting path)))
      (llminate-diff-clear-highlights buffer)
      (with-current-buffer buffer
        (let ((overlays nil))
          (save-excursion
            (dolist (line (llminate-diff--changed-lines before after))
              (goto-char (point-min))
              (forward-line (1- line))
              (let ((ov (make-overlay (line-beginning-position)
                                      (min (point-max) (1+ (line-end-position))))))
                (overlay-put ov 'face 'llminate-diff-added-line)
                (overlay-put ov 'llminate-diff t)
                (overlay-put ov 'evaporate t)
                (push ov overlays))))
          (when overlays
            (push (cons buffer overlays) llminate-diff--highlights)))))))

;;;; The panel

(defun llminate-diff-reject-hunk ()
  "Undo the hunk at point in the file, and save it.

`diff-apply-hunk' with a prefix undoes a hunk in the BUFFER and leaves it
unsaved, which is right for a patch you are reviewing but wrong for
rejecting an edit the agent already made: the change is still on disk,
and the unsaved buffer then looks like a conflict to
`llminate-revert-buffer'.  This writes the rejection through and redraws
the panel so the hunk disappears."
  (interactive)
  (let ((file (llminate-diff--file-at-point)))
    (diff-apply-hunk t)
    (when-let* ((buf (and file (find-buffer-visiting file))))
      (with-current-buffer buf
        (when (buffer-modified-p)
          (save-buffer))))
    (llminate-diff-refresh)
    (message "[llminate] Hunk rejected and saved to %s"
             (if file (file-name-nondirectory file) "the file"))))

(defvar llminate-diff-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map diff-mode-map)
    (define-key map (kbd "r") #'llminate-diff-reject-hunk)
    (define-key map (kbd "e") #'llminate-diff-ediff-at-point)
    (define-key map (kbd "g") #'llminate-diff-refresh)
    (define-key map (kbd "k") #'llminate-diff-clear)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for the llminate changes panel.")

(define-derived-mode llminate-diff-mode diff-mode "llminate Diff"
  "Diffs of what the agent changed on disk this turn.

Derives from `diff-mode', so its hunk navigation and
\\[diff-apply-hunk] are available.  `r' rejects the hunk at point: undo
it in the file and save, so the rejection sticks rather than sitting in
an unsaved buffer.

\\{llminate-diff-mode-map}"
  (setq-local diff-update-on-the-fly nil))

(defun llminate-diff--buffer ()
  "Return the changes panel buffer, creating it if needed."
  (let ((buf (get-buffer-create "*llminate Changes*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'llminate-diff-mode)
        (llminate-diff-mode)))
    buf))

(defun llminate-diff--render ()
  "Fill the changes panel with this turn's diffs."
  (let ((buf (llminate-diff--buffer)))
    (with-current-buffer buf
      (let ((inhibit-read-only t)
            (pos (point)))
        (erase-buffer)
        (if (null llminate-diff--changes)
            (insert "No file changes recorded this turn.\n")
          (dolist (change (reverse llminate-diff--changes))
            (let* ((path (nth 0 change))
                   (before (nth 1 change))
                   (after (nth 2 change))
                   (body (and (fboundp 'llminate-chat--unified-diff)
                              (llminate-chat--unified-diff before after))))
              ;; Real ---/+++ headers, so `diff-mode' knows which file a
              ;; hunk belongs to and can apply or revert it.
              (insert (format "--- %s\n+++ %s\n" path path))
              (insert (or body "(file changed but no textual diff)\n"))
              (unless (bolp) (insert "\n")))))
        (goto-char (min pos (point-max)))))
    buf))

;;;###autoload
(defun llminate-diff-show ()
  "Show what the agent changed this turn.

Through magit when it is installed and `llminate-magit-enabled' -- a
magit diff of the changed files, where k discards a hunk and e opens
ediff.  Otherwise the snapshot-based panel below, in `diff-mode'."
  (interactive)
  (if (and (fboundp 'llminate-magit-available-p) (llminate-magit-available-p))
      (llminate-magit-diff-agent-changes)
    (llminate-diff-show-panel)))

(defun llminate-diff-show-panel ()
  "Show the snapshot-based changes panel, regardless of magit."
  (interactive)
  (let ((buf (llminate-diff--render)))
    (if (fboundp 'llminate-display-panel)
        (llminate-display-panel
         buf
         (if (eq llminate-diff-side 'right)
             `((side . right) (slot . 1)
               (window-width . ,llminate-diff-width)
               (dedicated . side))
           `((side . bottom) (slot . 3)
             (window-height . 0.35)
             (dedicated . side))))
      (display-buffer buf))
    buf))

;;;###autoload
(defun llminate-diff-refresh ()
  "Re-read the changed files from disk and redraw the panel."
  (interactive)
  (setq llminate-diff--changes
        (mapcar (lambda (c)
                  (list (nth 0 c) (nth 1 c) (llminate-diff--contents (nth 0 c))))
                llminate-diff--changes))
  (llminate-diff--render)
  (message "[llminate] %d changed file(s)" (length llminate-diff--changes)))

;;;###autoload
(defun llminate-diff-clear ()
  "Forget this turn's changes and clear the highlights."
  (interactive)
  (setq llminate-diff--changes nil
        llminate-diff--pending nil)
  (llminate-diff-clear-highlights)
  (llminate-diff--render)
  (message "[llminate] Changes cleared"))

;;;; Side-by-side

(defvar llminate-diff--ediff-window-config nil
  "Window configuration to restore when an llminate ediff session quits.")

(defun llminate-diff--file-at-point ()
  "Return the path of the diff the cursor is in, or nil."
  (save-excursion
    (when (re-search-backward "^\\+\\+\\+ \\(.*\\)$" nil t)
      (string-trim (match-string-no-properties 1)))))

;;;###autoload
(cl-defun llminate-diff-ediff-at-point ()
  "Open Emacs\\='s side-by-side view of the file whose diff point is in.

Through magit\\='s ediff (index against working tree) when magit is in
use.  Otherwise compares the contents recorded before the agent touched
the file against what is on disk now; `ediff' takes over the frame, so
the window configuration is restored when the session quits."
  (interactive)
  (let* ((path (or (llminate-diff--file-at-point)
                   (car (car llminate-diff--changes))
                   (user-error "No change at point")))
         (change (assoc path llminate-diff--changes)))
    (when (and (fboundp 'llminate-magit-available-p) (llminate-magit-available-p))
      (llminate-magit-ediff-file path)
      (cl-return-from llminate-diff-ediff-at-point))
    (unless change (user-error "No recorded change for %s" path))
    (let* ((before (nth 1 change))
           (before-buf (get-buffer-create
                        (format "*llminate before: %s*"
                                (file-name-nondirectory path))))
           (after-buf (find-file-noselect path)))
      (with-current-buffer before-buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert before)
          ;; Same major mode as the real file, so both sides are
          ;; fontified the same way and the comparison reads cleanly.
          (let ((buffer-file-name path)) (ignore-errors (set-auto-mode)))
          (set-buffer-modified-p nil)))
      (setq llminate-diff--ediff-window-config (current-window-configuration))
      (add-hook 'ediff-quit-hook #'llminate-diff--ediff-restore)
      (ediff-buffers before-buf after-buf))))

(defun llminate-diff--ediff-restore ()
  "Restore the window configuration ediff replaced."
  (remove-hook 'ediff-quit-hook #'llminate-diff--ediff-restore)
  (when llminate-diff--ediff-window-config
    (set-window-configuration llminate-diff--ediff-window-config)
    (setq llminate-diff--ediff-window-config nil)))

;;;; Wiring

(add-hook 'llminate-bridge-tool-use-hook #'llminate-diff--on-tool-use)
(add-hook 'llminate-bridge-tool-result-hook #'llminate-diff--on-tool-result)

(with-eval-after-load 'llminate-chat
  (add-hook 'llminate-chat-turn-end-hook #'llminate-diff--on-turn-end))

(provide 'llminate-diff)

;;; llminate-diff.el ends here
