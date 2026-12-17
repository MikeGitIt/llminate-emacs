;;; llminate-magit.el --- Route git work through magit -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1") (magit "4.0"))

;;; Commentary:

;; magit is the git interface in Emacs, and llminate should behave as if
;; it knows that, rather than leaving it to the agent to decide.
;;
;; Loaded at bootstrap.  When magit is installed:
;;
;;   - Diff viewing goes through magit.  `llminate-diff-show' opens a
;;     magit diff of the files the agent changed; `e' opens magit's
;;     ediff of a file; rejecting a hunk is magit's own `k'.
;;   - Git activity by the agent is noticed.  A shell call that runs
;;     git refreshes magit when it finishes, and a state-changing one
;;     (commit, merge, rebase, checkout, stash, reset, push, pull)
;;     brings up the status buffer so you see the result where you
;;     would normally look for it.
;;   - Agent edits refresh magit, so unstaged changes appear without a
;;     manual g.
;;   - `llminate-magit-commit-agent-changes' stages exactly the files
;;     the agent changed this turn and opens magit's commit popup for
;;     the message.
;;   - The agent is told, in every backend's system prompt, to use the
;;     magit commands rather than raw git -- and told the opposite when
;;     magit is unavailable, so it does not call commands that fail.
;;
;; When magit is not installed, or `llminate-magit-enabled' is nil,
;; every one of these falls back: diff-mode and ediff for viewing, and
;; no git routing.  Nothing here makes llminate depend on magit being
;; present; it only makes llminate use it when it is.

;;; Code:

(require 'subr-x)
(require 'seq)

(declare-function magit-toplevel "magit-git" (&optional directory))
(declare-function magit-refresh "magit-mode" ())
(declare-function magit-refresh-all "magit-mode" ())
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))
(declare-function magit-get-mode-buffer "magit-mode" (mode &optional value frame))
(declare-function magit-diff-unstaged "magit-diff" (&optional args files))
(declare-function magit-diff-working-tree "magit-diff" (&optional rev args files))
(declare-function magit-ediff-show-unstaged "magit-ediff" (file))
(declare-function magit-stage-files "magit-apply" (files &optional force))
(declare-function magit-commit-create "magit-commit" (&optional args))
(declare-function magit-git-lines "magit-git" (&rest args))
(declare-function git-commit-buffer-message "git-commit" ())
(defvar with-editor-post-finish-hook)
(defvar with-editor-post-cancel-hook)
(defvar git-commit-setup-hook)
(declare-function llminate-layout-log-activity "llminate-layout" (category text))

(defvar llminate-bridge-tool-use-hook)
(defvar llminate-bridge-tool-result-hook)
(defvar llminate-bridge--project-dir)
(defvar llminate-diff--changes)
(defvar magit-status-mode)

(defgroup llminate-magit nil
  "Routing llminate's git work through magit."
  :group 'llminate)

(defcustom llminate-magit-enabled t
  "Use magit for diff viewing and git routing when it is installed.

Set to nil to keep magit out of it: diffs then use `diff-mode' and
`ediff', and the agent is told to run git itself.  When magit is simply
not installed this is moot -- see `llminate-magit-available-p'."
  :type 'boolean
  :group 'llminate-magit)

(defcustom llminate-magit-show-status-after-git t
  "Bring up `magit-status' after the agent runs a state-changing git command.
Commit, merge, rebase, checkout, switch, stash, reset, revert, cherry-pick,
push and pull.  Read-only commands (status, log, diff, show) only refresh."
  :type 'boolean
  :group 'llminate-magit)

;;;; Availability

(defvar llminate-magit--load-attempted nil)

(defun llminate-magit-load ()
  "Load magit if it is installed.  Returns non-nil when it is.

Called at bootstrap.  Warns once when magit is missing: that is a real
degradation -- git work stops being visible in the editor -- and it
should not be discovered weeks later."
  (unless llminate-magit--load-attempted
    (setq llminate-magit--load-attempted t)
    (unless (require 'magit nil t)
      (display-warning
       'llminate
       "magit is not installed.  llminate falls back to diff-mode and ediff \
for viewing changes, and the agent will run git directly rather than \
through magit.  Install magit to get the integrated behaviour."
       :warning)))
  (featurep 'magit))

(defun llminate-magit-available-p ()
  "Return non-nil when magit should be used: enabled, installed, loaded."
  (and llminate-magit-enabled
       (llminate-magit-load)))

;;;###autoload
(defun llminate-magit-toggle ()
  "Toggle routing git work through magit."
  (interactive)
  (setq llminate-magit-enabled (not llminate-magit-enabled))
  (message "[llminate] magit integration %s%s"
           (if llminate-magit-enabled "on" "off")
           (if (and llminate-magit-enabled (not (llminate-magit-load)))
               " (but magit is not installed, so diff-mode/ediff are in use)"
             "")))

;;;; Repository helpers

(defun llminate-magit--root (&optional file)
  "Return the git top-level for FILE or the project, or nil outside git."
  (when (llminate-magit-available-p)
    (let ((default-directory
           (or (and file (file-name-directory (expand-file-name file)))
               (bound-and-true-p llminate-bridge--project-dir)
               default-directory)))
      (ignore-errors (magit-toplevel)))))

(defun llminate-magit--relative (file root)
  "Return FILE relative to ROOT, as magit expects."
  (file-relative-name (expand-file-name file) root))

(defun llminate-magit-refresh ()
  "Refresh magit buffers so they reflect what the agent just did."
  (when (llminate-magit-available-p)
    (ignore-errors (magit-refresh-all))))

;;;; Noticing the agent's git work

(defconst llminate-magit--state-changing-regexp
  (rx bos (* space) (? (seq (+ (not space)) (* space) "&&" (* space)))
      "git" (+ space)
      (* (seq "-" (+ (not space)) (+ space)))
      (or "commit" "merge" "rebase" "checkout" "switch" "stash" "reset"
          "revert" "cherry-pick" "push" "pull" "am" "apply" "tag" "branch")
      (or space eos))
  "A git command whose effect you would look for in `magit-status'.")

(defvar llminate-magit--pending-git nil
  "Non-nil while a git command run by the agent is in flight.
Holds `state' for a state-changing command, `read' otherwise.")

(defun llminate-magit--command-of (name input)
  "Return the shell command for tool NAME with INPUT, or nil."
  (when (and (stringp name) (listp input)
             (string-match-p "bash\\|shell\\|run\\|exec" (downcase name)))
    (let ((cmd (plist-get input :command)))
      (and (stringp cmd) cmd))))

(defun llminate-magit--on-tool-use (name input)
  "Note when the agent runs git, so the result can be shown through magit."
  (when-let* ((cmd (llminate-magit--command-of name input)))
    (when (string-match-p "\\bgit\\b" cmd)
      (setq llminate-magit--pending-git
            (if (string-match-p llminate-magit--state-changing-regexp cmd)
                'state
              'read)))))

(defun llminate-magit--on-tool-result (&rest _)
  "After an agent git command finishes, show its effect in magit."
  (when llminate-magit--pending-git
    (let ((kind llminate-magit--pending-git))
      (setq llminate-magit--pending-git nil)
      (when (llminate-magit-available-p)
        (llminate-magit-refresh)
        (when (and (eq kind 'state) llminate-magit-show-status-after-git)
          (when-let* ((root (llminate-magit--root)))
            (magit-status-setup-buffer root)
            (when (fboundp 'llminate-layout-log-activity)
              (llminate-layout-log-activity
               "Git" "agent ran a state-changing git command; magit-status shown"))))))))

;;;; Commands

;;;###autoload
(defun llminate-magit-status ()
  "Open `magit-status' for the agent's project."
  (interactive)
  (unless (llminate-magit-available-p)
    (user-error "magit is %s" (if llminate-magit-enabled "not installed" "disabled")))
  (let ((root (or (llminate-magit--root) (user-error "Not in a git repository"))))
    (magit-status-setup-buffer root)))

(defun llminate-magit--agent-files ()
  "Return the files the agent changed this turn, per the diff module."
  (when (boundp 'llminate-diff--changes)
    (mapcar #'car llminate-diff--changes)))

;;;###autoload
(defun llminate-magit-diff-agent-changes ()
  "Show a magit diff of the files the agent changed this turn.

What is on disk against the index, restricted to those files.  This is
git\\='s view of the change, which is the one that matters once you are
deciding what to commit; the snapshot-based panel in llminate-diff.el
is the fallback when magit is not in use."
  (interactive)
  (unless (llminate-magit-available-p)
    (user-error "magit is not in use; see `llminate-diff-show'"))
  (let* ((files (llminate-magit--agent-files))
         (root (or (llminate-magit--root (car files))
                   (user-error "Not in a git repository"))))
    (if (null files)
        (progn (message "[llminate] No agent changes this turn; showing all unstaged")
               (let ((default-directory root)) (magit-diff-unstaged)))
      (let ((default-directory root))
        (magit-diff-unstaged nil (mapcar (lambda (f) (llminate-magit--relative f root))
                                         files))))))

;;;###autoload
(defun llminate-magit-ediff-file (file)
  "Open magit\\='s ediff of FILE: index against working tree."
  (interactive
   (list (completing-read "ediff agent change: "
                          (or (llminate-magit--agent-files)
                              (user-error "No agent changes this turn"))
                          nil t)))
  (unless (llminate-magit-available-p)
    (user-error "magit is not in use"))
  (require 'magit-ediff)
  (let ((root (or (llminate-magit--root file) (user-error "Not in a git repository"))))
    (let ((default-directory root))
      (magit-ediff-show-unstaged (llminate-magit--relative file root)))))

;;;###autoload
(defun llminate-magit-commit-agent-changes ()
  "Stage the files the agent changed this turn and open the commit popup.

Stages those files and nothing else, so your own unrelated edits do not
ride along.  The message is yours to write; nothing is committed until
you finish it in magit."
  (interactive)
  (unless (llminate-magit-available-p)
    (user-error "magit is not in use"))
  (let* ((files (or (llminate-magit--agent-files)
                    (user-error "No agent changes this turn")))
         (root (or (llminate-magit--root (car files))
                   (user-error "Not in a git repository")))
         (default-directory root))
    (require 'magit-apply)
    (magit-stage-files (mapcar (lambda (f) (llminate-magit--relative f root)) files))
    (message "[llminate] Staged %d file(s) the agent changed" (length files))
    (magit-commit-create)))

;;;; Committing on the agent's behalf, with a human on the message

(defcustom llminate-magit-commit-timeout 600
  "Seconds to wait for you to finish or abort a commit the agent proposed.
The agent is blocked for this long at most; after it, it is told the
commit timed out and nothing was committed."
  :type 'integer
  :group 'llminate-magit)

(defvar llminate-magit--commit-message nil
  "Message to pre-fill in the next commit buffer, or nil.")

(defvar llminate-magit--commit-outcome nil
  "Result of the commit in progress: nil, `finished', `cancelled' or `timeout'.")

(defun llminate-magit--prefill-commit-buffer ()
  "Insert the agent\='s proposed message into an empty commit buffer.
On `git-commit-setup-hook'; one-shot."
  (when llminate-magit--commit-message
    (let ((msg llminate-magit--commit-message))
      (setq llminate-magit--commit-message nil)
      (when (string-empty-p (string-trim
                             (if (fboundp 'git-commit-buffer-message)
                                 (or (git-commit-buffer-message) "")
                               "")))
        (save-excursion
          (goto-char (point-min))
          (insert msg)
          (unless (string-suffix-p "\n" msg) (insert "\n"))))
      (setq-local header-line-format
                  (propertize
                   " Proposed by the agent — edit freely, then C-c C-c to commit or C-c C-k to abort"
                   'face 'warning))
      (goto-char (point-min)))))

(defun llminate-magit--commit-finished ()
  "Note that the user completed the commit."
  (setq llminate-magit--commit-outcome 'finished)
  (llminate-magit--commit-done))

(defun llminate-magit--commit-cancelled ()
  "Note that the user aborted the commit."
  (setq llminate-magit--commit-outcome 'cancelled)
  (llminate-magit--commit-done))

(defun llminate-magit--commit-done ()
  "Leave the wait, whichever way the commit ended."
  (remove-hook 'with-editor-post-finish-hook #'llminate-magit--commit-finished)
  (remove-hook 'with-editor-post-cancel-hook #'llminate-magit--commit-cancelled)
  (when (> (recursion-depth) 0)
    (exit-recursive-edit)))

(defun llminate-magit--wait-for-commit ()
  "Block until the commit buffer is finished, cancelled, or times out.

A `recursive-edit', the same device the approval prompt uses: you get a
fully working Emacs to edit the message in, while the agent\='s call stays
open until you decide.  Overridden in tests, which have no user."
  (let ((timer (run-at-time llminate-magit-commit-timeout nil
                            (lambda ()
                              (unless llminate-magit--commit-outcome
                                (setq llminate-magit--commit-outcome 'timeout)
                                (llminate-magit--commit-done))))))
    (unwind-protect
        (recursive-edit)
      (cancel-timer timer))))

;;;###autoload
(defun llminate-magit-commit-with-message (message &optional files)
  "Commit with MESSAGE proposed by the agent, after you approve it in Emacs.

Meant to be called by the agent through EmacsCommand.  FILES, if given,
are staged first; otherwise whatever is already staged is committed.
The message opens in a normal commit buffer with MESSAGE pre-filled, so
you can edit it or throw it out, and C-c C-c or C-c C-k decides.  The
agent\='s call blocks until then and is told what happened.

This is what `with-editor' is for.  An agent running `git commit -m' in
its shell writes history with nobody reading the message; an agent
calling `magit-commit' opens an editor it cannot type into and hangs."
  (unless (llminate-magit-available-p)
    (user-error "magit is not available; run git commit in the shell instead"))
  (unless (and (stringp message) (not (string-empty-p (string-trim message))))
    (user-error "A commit message is required"))
  (when (> (recursion-depth) 0)
    (user-error "Emacs is already waiting on the user (approval or another commit); retry later"))
  (require 'magit-apply)
  (require 'git-commit)
  (let* ((root (or (llminate-magit--root (car-safe files))
                   (user-error "Not in a git repository")))
         (default-directory root))
    (when files
      (magit-stage-files (mapcar (lambda (f) (llminate-magit--relative f root))
                                 (if (listp files) files (list files)))))
    (unless (magit-git-lines "diff" "--cached" "--name-only")
      (user-error "Nothing is staged; pass the files to commit, or stage them first"))
    (setq llminate-magit--commit-message message
          llminate-magit--commit-outcome nil)
    (add-hook 'git-commit-setup-hook #'llminate-magit--prefill-commit-buffer)
    (add-hook 'with-editor-post-finish-hook #'llminate-magit--commit-finished)
    (add-hook 'with-editor-post-cancel-hook #'llminate-magit--commit-cancelled)
    (unwind-protect
        (progn
          (magit-commit-create)
          (llminate-magit--wait-for-commit))
      (remove-hook 'git-commit-setup-hook #'llminate-magit--prefill-commit-buffer)
      (setq llminate-magit--commit-message nil))
    (pcase llminate-magit--commit-outcome
      ('finished
       (llminate-magit-refresh)
       (format "committed %s: %s"
               (car (magit-git-lines "rev-parse" "--short" "HEAD"))
               (car (magit-git-lines "log" "-1" "--pretty=%s"))))
      ('cancelled "commit aborted by the user; nothing was committed")
      ('timeout (format "no decision from the user within %ds; nothing was committed"
                        llminate-magit-commit-timeout))
      (_ "commit ended without a result; check magit-status"))))

;;;; What the agent is told

(defun llminate-magit-prompt-guidance ()
  "Return the git guidance to put in the agent\\='s system prompt.

Says one thing or the other, never both: an agent told to prefer magit
in an Emacs without magit calls commands that fail and then retries
with git anyway, which wastes a round trip on every git operation."
  (if (llminate-magit-available-p)
      "- **Git operations**: magit is loaded in this Emacs.  ALWAYS use the \
magit EmacsCommands (magit-status, magit-stage-files, magit-diff-unstaged, \
magit-log-current, ...) rather than running git in the shell, so the \
result appears in the user's magit interface.  Run raw git only when no \
magit command covers the operation.
- **Committing**: NEVER run `git commit` yourself and never call \
`magit-commit`.  Call the EmacsCommand `llminate-magit-commit-with-message` \
with your proposed message as the first argument (and optionally a list \
of files to stage as the second).  The user reviews and edits the message \
in Emacs and completes or aborts the commit; the call returns what \
happened.  Wait for it."
    "- **Git operations**: magit is NOT available in this Emacs.  Run git \
in the shell; do not call magit-* commands, they will fail."))

;;;; Wiring

(add-hook 'llminate-bridge-tool-use-hook #'llminate-magit--on-tool-use)
(add-hook 'llminate-bridge-tool-result-hook #'llminate-magit--on-tool-result)

(provide 'llminate-magit)

;;; llminate-magit.el ends here
