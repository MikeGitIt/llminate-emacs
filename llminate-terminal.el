;;; llminate-terminal.el --- A project terminal beside the agent -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; The agent runs shell commands inside its own CLI process.  You see the
;; output as text in the chat and that is all: you cannot answer a prompt
;; it hit, re-run a command with one flag changed, or poke at the state it
;; left behind.  Everything interactive has to happen in a terminal of
;; your own, and until now that terminal had nothing to do with llminate.
;;
;; This connects the two:
;;
;;   M-x llminate-terminal                 a terminal in the project root,
;;                                         in a panel beside the chat
;;   M-x llminate-terminal-run-last-command
;;                                         re-run the agent's most recent
;;                                         shell command, interactively,
;;                                         where you can watch and answer it
;;   M-x llminate-terminal-send-region     send a region or command to it
;;   M-x llminate-terminal-to-prompt       put the terminal's recent output
;;                                         in the prompt buffer, to ask
;;                                         about what just happened
;;
;; The terminal itself is whichever one you already use.  vterm if you
;; have it (fastest, handles full-screen programs), then eat, term,
;; eshell, and finally shell -- rather than insisting on one and making
;; you install it.

;;; Code:

(require 'subr-x)
(require 'seq)
(require 'comint)

(declare-function llminate-display-panel "llminate-layout" (buffer alist))
(declare-function llminate-chat--prompt-buffer "llminate-chat" ())
(declare-function llminate-chat-message-log "llminate-chat" ())
(declare-function vterm-send-string "vterm" (string &optional paste-p))
(declare-function vterm-send-return "vterm" ())
(declare-function vterm "vterm" (&optional buffer-name))
(declare-function eat "eat" (&optional program arg))
(declare-function eat-term-send-string "eat" (terminal string))
(declare-function term-send-raw-string "term" (string))
(declare-function ansi-term "term" (program &optional new-buffer-name))
(declare-function eshell-send-input "esh-mode" (&optional use-region queue-p no-newline))
(declare-function eshell "eshell" (&optional arg))

(declare-function project-root "project" (project))
(declare-function project-current "project" (&optional maybe-prompt directory))
(declare-function comint-send-input "comint" (&optional no-newline artificial))

;; These must be declared special before they are let-bound: a `let' over
;; an undeclared symbol binds it lexically, which vterm and eshell never
;; see, so the terminal would quietly land in a default-named buffer.
(defvar vterm-buffer-name)
(defvar eshell-buffer-name)
(defvar explicit-shell-file-name)
(defvar eat-terminal)
(defvar llminate-bridge--project-dir)

(defgroup llminate-terminal nil
  "A project terminal alongside the llminate panels."
  :group 'llminate)

(defcustom llminate-terminal-backend 'auto
  "Which terminal to use for `llminate-terminal'.

`auto' picks the best one installed, in this order: vterm, eat, term,
eshell, shell.  vterm and eat are real terminal emulators and run
full-screen programs correctly; `term' is slower but built in; eshell and
shell are not terminals at all and will not run anything that needs a
TTY, which is why they come last."
  :type '(choice (const :tag "Best available" auto)
                 (const vterm) (const eat) (const term)
                 (const eshell) (const shell))
  :group 'llminate-terminal)

(defcustom llminate-terminal-height 0.3
  "Height of the terminal panel, as a fraction of the frame."
  :type 'number
  :group 'llminate-terminal)

(defcustom llminate-terminal-capture-lines 60
  "How many trailing lines `llminate-terminal-to-prompt' captures."
  :type 'integer
  :group 'llminate-terminal)

(defcustom llminate-terminal-confirm-run t
  "Whether to confirm before running the agent's last command yourself.
It is a command the agent chose, about to run under your shell, your
environment and your credentials.  Seeing it first is cheap."
  :type 'boolean
  :group 'llminate-terminal)

;;;; Backend detection

(defun llminate-terminal--vterm-module-p ()
  "Return non-nil if vterm's native module has actually been built.

vterm is two parts: vterm.el and a C module, vterm-module.so, compiled
against libvterm.  A package manager that fetched the sources without
compiling the module -- straight on a machine without a working build
toolchain, say -- leaves vterm.el on the load path with its autoloads
in place.  `locate-library' and `fboundp' then both say vterm is there,
and the first call to it dies with \"Cannot open load file:
vterm-module\".  So check for the module itself."
  (when-let* ((el (locate-library "vterm")))
    (let ((dir (file-name-directory el)))
      (or (file-exists-p (expand-file-name "vterm-module.so" dir))
          (file-exists-p (expand-file-name "vterm-module.dylib" dir))
          (file-exists-p (expand-file-name "vterm-module.dll" dir))
          (locate-library "vterm-module")))))

(defun llminate-terminal-available-backends ()
  "Return the terminal backends available in this Emacs, best first."
  (seq-filter (lambda (b)
                (pcase b
                  ('vterm  (and (fboundp 'vterm) (llminate-terminal--vterm-module-p)))
                  ('eat    (and (locate-library "eat") (fboundp 'eat)))
                  ('term   (locate-library "term"))
                  ('eshell (locate-library "eshell"))
                  ('shell  t)
                  (_ nil)))
              '(vterm eat term eshell shell)))

(defun llminate-terminal--backend ()
  "Return the backend to use, resolving `auto'."
  (if (eq llminate-terminal-backend 'auto)
      (or (car (llminate-terminal-available-backends))
          (user-error "No terminal backend available"))
    (unless (memq llminate-terminal-backend (llminate-terminal-available-backends))
      (user-error "Terminal backend `%s' is not available; have: %s"
                  llminate-terminal-backend
                  (mapconcat #'symbol-name (llminate-terminal-available-backends) ", ")))
    llminate-terminal-backend))

;;;; The terminal buffer

(defun llminate-terminal--project-root ()
  "Return the project directory the agent is working in."
  (file-name-as-directory
   (expand-file-name
    (or (and (boundp 'llminate-bridge--project-dir) llminate-bridge--project-dir)
        (and (fboundp 'project-current)
             (when-let* ((p (project-current)))
               (project-root p)))
        default-directory))))

(defun llminate-terminal-buffer-name (&optional root)
  "Return the terminal buffer name for ROOT, or the current project."
  (format "*llminate Terminal: %s*"
          (file-name-nondirectory
           (directory-file-name (or root (llminate-terminal--project-root))))))

(defun llminate-terminal--live-p (buffer)
  "Return non-nil if BUFFER holds a live terminal."
  (and (buffer-live-p buffer)
       (or (get-buffer-process buffer)
           ;; eshell has no process between commands but is still usable.
           (with-current-buffer buffer (derived-mode-p 'eshell-mode)))))

(defun llminate-terminal--create (name root backend)
  "Create terminal buffer NAME rooted at ROOT using BACKEND.

Each backend insists on displaying itself in the selected window, so the
creation happens inside `save-window-excursion' and the buffer is placed
afterwards.  Otherwise opening a terminal would blow away whatever window
arrangement you had."
  (let ((default-directory root))
    (save-window-excursion
      (pcase backend
        ('vterm (let ((vterm-buffer-name name)) (vterm name)))
        ('eat   (let ((buf (eat nil))) (when buf (with-current-buffer buf (rename-buffer name t)))))
        ('term  (ansi-term (or explicit-shell-file-name shell-file-name
                               (getenv "SHELL") "/bin/sh")
                           (string-remove-suffix "*" (string-remove-prefix "*" name))))
        ('eshell (let ((eshell-buffer-name name)) (eshell)))
        ('shell  (shell name))
        (_ (user-error "Unknown terminal backend: %s" backend))))
    ;; `ansi-term' and `eshell' rename around the name they are given, so
    ;; find the buffer by process rather than by assuming the name stuck.
    (or (get-buffer name)
        (seq-find (lambda (b)
                    (string-match-p (regexp-quote
                                     (string-remove-suffix "*" (string-remove-prefix "*" name)))
                                    (buffer-name b)))
                  (buffer-list)))))

;;;###autoload
(defun llminate-terminal (&optional arg)
  "Show a terminal rooted in the agent's project directory.

Reuses the project's terminal if it is still alive.  With prefix ARG,
start a fresh one."
  (interactive "P")
  (let* ((root (llminate-terminal--project-root))
         (name (llminate-terminal-buffer-name root))
         (existing (get-buffer name))
         (buffer (if (and (not arg) (llminate-terminal--live-p existing))
                     existing
                   (when (buffer-live-p existing) (kill-buffer existing))
                   (llminate-terminal--create name root (llminate-terminal--backend)))))
    (unless (buffer-live-p buffer)
      (user-error "Could not start a terminal with backend `%s'" (llminate-terminal--backend)))
    (if (fboundp 'llminate-display-panel)
        (llminate-display-panel buffer
                                `((side . bottom)
                                  (slot . 2)
                                  (window-height . ,llminate-terminal-height)
                                  (dedicated . side)
                                  (window-parameters . ((no-delete-other-windows . t)))))
      (display-buffer buffer))
    (when-let* ((win (get-buffer-window buffer)))
      (select-window win))
    buffer))

;;;; Sending to the terminal

(defun llminate-terminal--send (buffer string &optional execute)
  "Send STRING to the terminal in BUFFER, pressing return when EXECUTE."
  (with-current-buffer buffer
    (cond
     ((derived-mode-p 'vterm-mode)
      (vterm-send-string string)
      (when execute (vterm-send-return)))
     ((derived-mode-p 'eat-mode)
      (eat-term-send-string eat-terminal (concat string (when execute "\n"))))
     ((derived-mode-p 'term-mode)
      (term-send-raw-string (concat string (when execute "\n"))))
     ((derived-mode-p 'eshell-mode)
      (goto-char (point-max))
      (insert string)
      (when execute (eshell-send-input)))
     ((derived-mode-p 'comint-mode)
      (goto-char (point-max))
      (insert string)
      (when execute (comint-send-input)))
     (t (user-error "Buffer %s is not a terminal" (buffer-name buffer))))))

;;;###autoload
(defun llminate-terminal-send (string &optional execute)
  "Send STRING to the project terminal, opening one if needed.
EXECUTE non-nil (interactively, the default) presses return after it."
  (interactive (list (read-string "Send to terminal: ") t))
  (let ((buffer (llminate-terminal)))
    (llminate-terminal--send buffer string execute)
    buffer))

;;;###autoload
(defun llminate-terminal-send-region (beg end &optional execute)
  "Send the region between BEG and END to the project terminal.
With a prefix argument, EXECUTE it rather than only inserting it."
  (interactive "r\nP")
  (llminate-terminal-send (buffer-substring-no-properties beg end) execute))

;;;; Re-running what the agent ran

(defun llminate-terminal-last-agent-command ()
  "Return the most recent shell command the agent ran, or nil.

Read from the chat message log rather than from the buffer text: the log
is what the transcript is built from, so this agrees with the saved
record even after the display has been re-rendered."
  (when (fboundp 'llminate-chat-message-log)
    (let ((entries (reverse (llminate-chat-message-log))))
      (seq-some (lambda (m)
                  (and (equal (plist-get m :role) "tool_use")
                       (let ((content (or (plist-get m :content) "")))
                         (when (string-prefix-p "Bash: " content)
                           (string-remove-prefix "Bash: " content)))))
                entries))))

;;;###autoload
(defun llminate-terminal-run-last-command (&optional no-confirm)
  "Run the agent's most recent shell command in your own terminal.

For when a command failed and you want to watch it fail, answer a prompt
it hit, or try it with one flag changed.  Asks first unless NO-CONFIRM,
because it runs under your shell and your credentials, not the agent's
sandbox -- see `llminate-terminal-confirm-run'."
  (interactive "P")
  (let ((command (llminate-terminal-last-agent-command)))
    (cond
     ((null command)
      (user-error "No shell command from the agent in this conversation"))
     ((and llminate-terminal-confirm-run (not no-confirm)
           (not (yes-or-no-p (format "Run in your terminal: %s ? " command))))
      (message "[llminate] Not run"))
     (t
      (llminate-terminal-send command t)
      (message "[llminate] Running: %s" command)))))

;;;; Bringing terminal output back to the agent

;;;###autoload
(defun llminate-terminal-to-prompt (&optional lines)
  "Put the terminal's recent output into the llminate prompt buffer.

LINES defaults to `llminate-terminal-capture-lines'.  This is the other
half of the loop: run something yourself, then hand the agent exactly
what you saw instead of describing it."
  (interactive "P")
  (let* ((lines (cond ((numberp lines) lines)
                      ((consp lines) (read-number "Lines: " llminate-terminal-capture-lines))
                      (t llminate-terminal-capture-lines)))
         (name (llminate-terminal-buffer-name))
         (buffer (get-buffer name)))
    (unless (llminate-terminal--live-p buffer)
      (user-error "No live terminal for this project; M-x llminate-terminal first"))
    (let ((text (with-current-buffer buffer
                  (save-excursion
                    (goto-char (point-max))
                    (forward-line (- lines))
                    (string-trim
                     (buffer-substring-no-properties (point) (point-max)))))))
      (when (string-empty-p text)
        (user-error "Terminal has no output to capture"))
      (let ((prompt (llminate-chat--prompt-buffer)))
        (with-current-buffer prompt
          (goto-char (point-max))
          (unless (bobp) (insert "\n"))
          (insert "Terminal output:\n```\n" text "\n```\n"))
        (if-let* ((win (get-buffer-window prompt)))
            (select-window win)
          (pop-to-buffer prompt))
        (goto-char (point-max))
        (message "[llminate] Captured %d line(s) into the prompt"
                 (length (split-string text "\n")))))))

;;;; Status

;;;###autoload
(defun llminate-terminal-status ()
  "Report which terminal backend is in use and what is available."
  (interactive)
  (let* ((available (llminate-terminal-available-backends))
         (chosen (if (eq llminate-terminal-backend 'auto)
                     (car available)
                   llminate-terminal-backend))
         (buffer (get-buffer (llminate-terminal-buffer-name))))
    (message "[llminate] Terminal: %s (available: %s%s) — %s"
             chosen
             (mapconcat #'symbol-name available ", ")
             (if (and (locate-library "vterm") (not (llminate-terminal--vterm-module-p)))
                 "; vterm installed but its native module is not compiled"
               "")
             (if (llminate-terminal--live-p buffer)
                 (format "running in %s" (buffer-name buffer))
               "not started"))))

(provide 'llminate-terminal)

;;; llminate-terminal.el ends here
