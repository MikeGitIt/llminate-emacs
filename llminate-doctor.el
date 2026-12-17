;;; llminate-doctor.el --- Check that llminate can actually work -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Most of what goes wrong with llminate goes wrong quietly: a CLI that is
;; not on PATH, an Emacs server that never started so the agent cannot
;; call back, a permission script without its executable bit, a stale
;; .elc shadowing the source you just edited.  Each of those produces a
;; confusing symptom a long way from its cause.
;;
;; `llminate-doctor' runs the checks and shows what it found.  Every line
;; it prints comes from a probe that actually ran in this Emacs, on this
;; machine, just now -- there is no line that reports "ok" because
;; nothing contradicted it.

;;; Code:

(require 'subr-x)
(require 'seq)

(declare-function llminate-bridge--get-backend "llminate-bridge" ())
(declare-function llminate-bridge-state "llminate-bridge" ())
(declare-function llminate-bridge-session-id "llminate-bridge" (&optional backend))
(declare-function llminate-session--read-sessions "llminate-session" ())
(declare-function llminate-session--conversations-dir "llminate-session" ())
(declare-function llminate-terminal-available-backends "llminate-terminal" ())
(declare-function llminate-terminal--vterm-module-p "llminate-terminal" ())

(defvar llminate-bridge-backend)
(defvar llminate-bridge--backend-registry)
(defvar llminate-bridge--project-dir)
(defvar llminate-bridge-permission-mode)
(defvar llminate-bridge-claude-executable)
(defvar llminate-bridge-claude-permission-mcp)
(defvar llminate-bridge-claude-stream-partial)
(defvar llminate-session-pandoc-executable)
(defvar llminate-session-export-async)
(defvar llminate-revert-enabled)
(defvar llminate-chat-render-backend)
(defvar llminate-magit-enabled)

(defgroup llminate-doctor nil
  "Environment checks for llminate."
  :group 'llminate)

(defvar llminate-doctor--results nil
  "Accumulated results of the current run: list of (STATUS LABEL DETAIL).")

(defun llminate-doctor--record (status label detail)
  "Record a check: STATUS is `ok', `warn' or `fail'.  LABEL, DETAIL strings."
  (push (list status label detail) llminate-doctor--results))

(defmacro llminate-doctor--check (label &rest body)
  "Run BODY as a check named LABEL.

BODY returns (STATUS . DETAIL).  A check that signals is reported as a
failure carrying the error, rather than taking the whole report down --
a broken probe is itself a finding."
  (declare (indent 1))
  `(condition-case err
       (let ((result (progn ,@body)))
         (llminate-doctor--record (car result) ,label (cdr result)))
     (error
      (llminate-doctor--record 'fail ,label
                               (format "check itself failed: %s"
                                       (error-message-string err))))))

(defun llminate-doctor--program-version (program &rest args)
  "Return the first line PROGRAM prints for ARGS, or nil if it cannot run."
  (let ((path (executable-find program)))
    (when path
      (with-temp-buffer
        (when (eq 0 (apply #'call-process path nil t nil args))
          (car (split-string (string-trim (buffer-string)) "\n")))))))

;;;; The checks

(defun llminate-doctor--run-checks ()
  "Run every check, filling `llminate-doctor--results'."
  (setq llminate-doctor--results nil)

  (llminate-doctor--check "Emacs version"
    (if (version<= "29.1" emacs-version)
        (cons 'ok emacs-version)
      (cons 'fail (format "%s — llminate requires 29.1 or newer" emacs-version))))

  (llminate-doctor--check "Backend selected"
    (let ((entry (assq llminate-bridge-backend llminate-bridge--backend-registry)))
      (if entry
          (cons 'ok (format "%s (%s)" llminate-bridge-backend
                            (plist-get (cdr entry) :label)))
        (cons 'fail (format "%s is not registered; available: %s"
                            llminate-bridge-backend
                            (mapconcat (lambda (e) (symbol-name (car e)))
                                       llminate-bridge--backend-registry ", "))))))

  (llminate-doctor--check "Backend CLI"
    (let* ((exe (pcase llminate-bridge-backend
                  ('claude-code (or (bound-and-true-p llminate-bridge-claude-executable) "claude"))
                  ('codex-cli "codex")
                  ('gemini-cli "gemini")
                  ('aider "aider")
                  (_ (bound-and-true-p llminate-bridge-executable))))
           (path (and exe (executable-find exe)))
           (version (and path (llminate-doctor--program-version exe "--version"))))
      (cond
       ((null exe) (cons 'warn "no executable configured for this backend"))
       ((null path) (cons 'fail (format "`%s' is not on PATH — the backend cannot start" exe)))
       (t (cons 'ok (format "%s — %s" path (or version "version unknown")))))))

  (llminate-doctor--check "Bridge state"
    (let ((state (ignore-errors (llminate-bridge-state)))
          (session (ignore-errors (llminate-bridge-session-id))))
      (cons (if (memq state '(idle streaming tool-executing stopped)) 'ok 'warn)
            (format "%s%s" state (if session (format ", session %s" session) ", no session")))))

  (llminate-doctor--check "Emacs server"
    ;; The agent calls back into Emacs through emacsclient, and the
    ;; permission prompt depends on the same path.  Without a server both
    ;; fail with nothing shown here.
    (if (and (boundp 'server-process) (processp (symbol-value 'server-process)))
        (cons 'ok (format "running, socket %s"
                          (expand-file-name (or (bound-and-true-p server-name) "server")
                                            (or (bound-and-true-p server-socket-dir)
                                                (locate-user-emacs-file "server/")))))
      (cons 'fail "not running — M-x server-start; the agent cannot call back without it")))

  (llminate-doctor--check "Permission prompts"
    (let* ((script (bound-and-true-p llminate-bridge-claude-permission-mcp))
           (mode (bound-and-true-p llminate-bridge-permission-mode)))
      (cond
       ((not (eq llminate-bridge-backend 'claude-code))
        (cons 'ok (format "mode %s (backend handles its own prompts)" mode)))
       ((equal mode "allow")
        (cons 'warn "mode `allow' maps to bypassPermissions — every tool runs unasked"))
       ((null script) (cons 'warn "no permission script configured"))
       ((not (file-exists-p script)) (cons 'fail (format "missing: %s" script)))
       ((not (file-executable-p script))
        (cons 'fail (format "not executable: %s (chmod +x)" script)))
       (t (cons 'ok (format "mode %s via %s" mode (file-name-nondirectory script)))))))

  (llminate-doctor--check "Project directory"
    (let ((dir (bound-and-true-p llminate-bridge--project-dir)))
      (cond
       ((null dir) (cons 'warn "not set until the backend starts"))
       ((not (file-directory-p dir)) (cons 'fail (format "not a directory: %s" dir)))
       ((not (file-writable-p dir)) (cons 'fail (format "not writable: %s" dir)))
       (t (cons 'ok dir)))))

  (llminate-doctor--check "Transcript directory"
    (let ((dir (ignore-errors (llminate-session--conversations-dir))))
      (cond
       ((null dir) (cons 'warn "cannot resolve until a project is set"))
       ((not (file-writable-p dir)) (cons 'fail (format "not writable: %s" dir)))
       (t (cons 'ok (format "%s (%d transcript file(s))" dir
                            (length (directory-files dir nil "\\.\\(md\\|json\\)\\'"))))))))

  (llminate-doctor--check "Sessions file"
    (let* ((file (bound-and-true-p llminate-session-file))
           (sessions (ignore-errors (llminate-session--read-sessions))))
      (cond
       ((null file) (cons 'warn "no sessions file configured"))
       ((not (file-exists-p file)) (cons 'warn (format "not written yet: %s" file)))
       ((null sessions) (cons 'warn (format "%s holds no readable sessions" file)))
       (t (cons 'ok (format "%d session(s) in %s" (length sessions) file))))))

  (llminate-doctor--check "Markdown rendering"
    (cond
     ((not (eq llminate-chat-render-backend 'markdown))
      (cons 'ok (format "backend `%s'" llminate-chat-render-backend)))
     ((fboundp 'gfm-view-mode) (cons 'ok "markdown-mode available"))
     (t (cons 'warn "markdown-mode not installed — replies render as plain text"))))

  (llminate-doctor--check "Transcript export (pandoc)"
    (let* ((exe (or (bound-and-true-p llminate-session-pandoc-executable) "pandoc"))
           (version (llminate-doctor--program-version exe "--version")))
      (cond
       ((null (executable-find exe))
        (cons 'warn (format "`%s' not on PATH — .md and .json still written, .html and .org are not" exe)))
       (t (cons 'ok (format "%s%s" (or version exe)
                            (if (bound-and-true-p llminate-session-export-async)
                                ", asynchronous" ", SYNCHRONOUS (blocks Emacs each turn)")))))))

  (llminate-doctor--check "Streaming"
    (if (eq llminate-bridge-backend 'claude-code)
        (if (bound-and-true-p llminate-bridge-claude-stream-partial)
            (cons 'ok "token-level streaming enabled")
          (cons 'warn "disabled — replies appear only when complete"))
      (cons 'ok "backend-specific")))

  (llminate-doctor--check "Buffer refresh"
    (if (bound-and-true-p llminate-revert-enabled)
        (cons 'ok "buffers refresh when the agent edits their files")
      (cons 'warn "disabled — buffers go stale when the agent edits files, and saving one overwrites its work")))

  (llminate-doctor--check "magit"
    (cond
     ((not (bound-and-true-p llminate-magit-enabled))
      (cons 'ok "disabled by llminate-magit-enabled; diff-mode and ediff in use"))
     ((featurep 'magit)
      (cons 'ok (format "%s — diffs, ediff and git routing go through it"
                        (ignore-errors (funcall (intern "magit-version"))))))
     (t (cons 'warn "not installed — falling back to diff-mode, ediff and raw git"))))

  (llminate-doctor--check "Terminal"
    (let ((backends (ignore-errors (llminate-terminal-available-backends))))
      (cond
       ((null backends) (cons 'warn "no terminal backend found"))
       ((and (locate-library "vterm")
             (fboundp 'llminate-terminal--vterm-module-p)
             (not (llminate-terminal--vterm-module-p)))
        (cons 'warn (format "vterm.el is installed but vterm-module.so was never compiled, so it cannot load; using %s. Build it (M-x vterm-module-compile, needs cmake and libvterm) or install vterm from nixpkgs (emacsPackages.vterm ships the module)"
                            (car backends))))
       (t (cons 'ok (format "%s (using %s)" (mapconcat #'symbol-name backends ", ")
                            (if (eq (bound-and-true-p llminate-terminal-backend) 'auto)
                                (car backends)
                              (bound-and-true-p llminate-terminal-backend))))))))

  (llminate-doctor--check "Stale byte-compiled files"
    ;; A .elc newer than nothing but older than its .el is loaded in
    ;; preference to the source by `require', so edits appear to do
    ;; nothing.  Worth catching, because the symptom is baffling.
    (let* ((dir (file-name-directory
                 (or (locate-library "llminate") (locate-library "llminate.el") "")))
           (stale (when (and dir (file-directory-p dir))
                    (seq-filter
                     (lambda (elc)
                       (let ((el (concat (file-name-sans-extension elc) ".el")))
                         (and (file-exists-p el)
                              (file-newer-than-file-p el elc))))
                     (directory-files dir t "\\.elc\\'")))))
      (cond
       ((null dir) (cons 'warn "cannot locate the package directory"))
       (stale (cons 'fail (format "%d stale .elc shadowing newer source: %s"
                                  (length stale)
                                  (mapconcat #'file-name-nondirectory stale ", "))))
       (t (cons 'ok (format "none in %s" dir)))))))

;;;; Report

(defvar llminate-doctor-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'llminate-doctor)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `llminate-doctor-mode'.")

(define-derived-mode llminate-doctor-mode special-mode "llminate Doctor"
  "Major mode for the llminate environment report.
\\{llminate-doctor-mode-map}"
  (setq-local truncate-lines nil))

;;;###autoload
(defun llminate-doctor ()
  "Check that llminate can work here, and report what it found."
  (interactive)
  (llminate-doctor--run-checks)
  (let* ((results (reverse llminate-doctor--results))
         (counts (list (seq-count (lambda (r) (eq (car r) 'ok)) results)
                       (seq-count (lambda (r) (eq (car r) 'warn)) results)
                       (seq-count (lambda (r) (eq (car r) 'fail)) results)))
         (buf (get-buffer-create "*llminate Doctor*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (llminate-doctor-mode)
        (insert (propertize "llminate doctor\n" 'face 'bold)
                (format-time-string "%F %T") "   "
                (format "%d ok, %d warning(s), %d failure(s)\n\n" (nth 0 counts)
                        (nth 1 counts) (nth 2 counts)))
        (dolist (r results)
          (let* ((status (nth 0 r))
                 (mark (pcase status ('ok "ok  ") ('warn "WARN") ('fail "FAIL")))
                 (face (pcase status ('ok 'success) ('warn 'warning) ('fail 'error))))
            (insert (propertize mark 'face face)
                    "  " (propertize (format "%-28s" (nth 1 r)) 'face 'bold)
                    (nth 2 r) "\n")))
        (insert "\ng to re-run, q to bury.\n")
        (goto-char (point-min))))
    (pop-to-buffer buf)
    (message "[llminate] %d ok, %d warning(s), %d failure(s)"
             (nth 0 counts) (nth 1 counts) (nth 2 counts))
    counts))

(provide 'llminate-doctor)

;;; llminate-doctor.el ends here
