;;; llminate-mode.el --- Unified minor mode for llminate -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; A single global minor mode that ties together the llminate bridge,
;; chat UI, layout, session management, completion, and editor context.
;; All keybindings live under the C-c q prefix.

;;; Code:

(require 'cl-lib)
(require 'llminate-bridge)
(require 'llminate-chat)
(require 'llminate-layout)
(require 'llminate-session)
(require 'llminate-emacs-commands)

;; Optional — loaded only if available

;; Declare flymake functions used in --collect-diagnostics.
;; The actual calls are guarded by (fboundp 'flymake-diagnostics).
(declare-function flymake-diagnostics "flymake" (&optional beg end))
(declare-function flymake-diagnostic-beg "flymake" (diagnostic))
(declare-function flymake-diagnostic-type "flymake" (diagnostic))
(declare-function flymake-diagnostic-text "flymake" (diagnostic))

;; Declare treesit functions used in smart selection.
;; Guarded at runtime by (treesit-available-p) / (treesit-parser-list).
(declare-function treesit-available-p "treesit" ())
(declare-function treesit-parser-list "treesit" (&optional buffer))
(declare-function treesit-node-at "treesit" (pos &optional parser-or-lang named))
(declare-function treesit-node-parent "treesit" (node))
(declare-function treesit-node-start "treesit" (node))
(declare-function treesit-node-end "treesit" (node))
(declare-function treesit-node-type "treesit" (node))

(require 'llminate-completion nil t)

;;;; Customization

(defgroup llminate nil
  "llminate AI coding assistant for Emacs."
  :group 'tools
  :prefix "llminate-")

;;;; Modeline

(defvar llminate-mode--modeline-string " llm[off]"
  "Current modeline indicator string.")

(defun llminate-mode--backend-prefix ()
  "Return the modeline prefix for the active backend from the registry."
  (let ((entry (assq (bound-and-true-p llminate-bridge-backend)
                     (bound-and-true-p llminate-bridge--backend-registry))))
    (if entry
        (plist-get (cdr entry) :prefix)
      "llm")))

(defcustom llminate-mode-rate-limit-warn 0.8
  "Utilization fraction above which the usage indicator is highlighted."
  :type 'number
  :group 'llminate)

(defcustom llminate-mode-show-rate-limit t
  "Whether to append backend usage to the modeline indicator."
  :type 'boolean
  :group 'llminate)

(defun llminate-mode--short-window-name (name)
  "Abbreviate a rate-limit window NAME such as \"five_hour\" to \"5h\"."
  (pcase name
    ("five_hour" "5h")
    ("seven_day" "7d")
    ("one_hour"  "1h")
    (_ (replace-regexp-in-string "_" "" name))))

(defun llminate-mode--rate-limit-segment ()
  "Return a modeline segment describing backend usage, or an empty string.

Shows the window closest to its limit, as a percentage, so the indicator
carries an actual number rather than the bare word \"rate_limit\".  The
full breakdown -- every window, its utilization and when it resets --
is on the tooltip."
  (let ((info (and llminate-mode-show-rate-limit
                   (fboundp 'llminate-bridge-rate-limit)
                   (llminate-bridge-rate-limit))))
    (if (null info)
        ""
      (let* ((windows (plist-get info :windows))
             (worst nil))
        (dolist (w windows)
          (let ((u (plist-get (cdr w) :utilization)))
            (when (and (numberp u)
                       (or (null worst)
                           (> u (plist-get (cdr worst) :utilization))))
              (setq worst w))))
        (if (null worst)
            ""
          (let* ((u (plist-get (cdr worst) :utilization))
                 (pct (round (* 100 u)))
                 (hot (>= u llminate-mode-rate-limit-warn))
                 (text (format " %s:%d%%%s"
                               (llminate-mode--short-window-name (car worst))
                               pct
                               (if (plist-get info :overage) "+" "")))
                 (tip (concat
                       (format "Backend usage (status: %s)\n"
                               (or (plist-get info :status) "unknown"))
                       (mapconcat
                        (lambda (w)
                          (let ((uu (plist-get (cdr w) :utilization))
                                (rr (plist-get (cdr w) :resets-at)))
                            (format "  %-10s %3d%%%s"
                                    (car w)
                                    (round (* 100 (or uu 0)))
                                    (if rr
                                        (format "  resets %s"
                                                (format-time-string "%a %H:%M" rr))
                                      ""))))
                        windows "\n")
                       (when (plist-get info :overage)
                         "\n  (using overage)"))))
            (propertize text
                        'face (if hot 'warning 'shadow)
                        'help-echo tip)))))))

(defun llminate-mode--compose (base)
  "Return BASE with the usage segment appended."
  (concat base (llminate-mode--rate-limit-segment)))

(defun llminate-mode--update-modeline ()
  "Update the modeline string based on bridge state and active backend."
  (let ((state (llminate-bridge-state))
        (prefix (llminate-mode--backend-prefix)))
    (setq llminate-mode--modeline-string
          (llminate-mode--compose
           (cond
            ((eq state 'stopped)           (format " %s[off]" prefix))
            ((eq state 'starting)          (format " %s[start]" prefix))
            ((eq state 'idle)              (format " %s[idle]" prefix))
            ((eq state 'streaming)         (format " %s[streaming]" prefix))
            ((eq state 'tool-executing)    (format " %s[tool]" prefix))
            ((eq state 'awaiting-approval) (format " %s[awaiting]" prefix))
            ((eq state 'emacs-eval)        (format " %s[emacs]" prefix))
            (t                             (format " %s[?]" prefix)))))
    (force-mode-line-update t)))

(defun llminate-mode--on-rate-limit (_info)
  "Refresh the modeline when the backend reports new usage."
  (llminate-mode--update-modeline))

;; Hook into bridge events to keep the modeline current
(defun llminate-mode--on-start ()
  "Modeline update for Start."
  (llminate-mode--update-modeline))

(defun llminate-mode--on-ready ()
  "Modeline update for Ready."
  (llminate-mode--update-modeline))

(defun llminate-mode--on-message (_role _content)
  "Modeline update for Message."
  (llminate-mode--update-modeline))

(defun llminate-mode--on-tool-use (name _input)
  "Modeline update for ToolUse — show tool name."
  (let ((prefix (llminate-mode--backend-prefix)))
    (setq llminate-mode--modeline-string
          (llminate-mode--compose
           (format " %s[tool:%s]" prefix
                   (if (> (length name) 12)
                       (substring name 0 12)
                     name))))
    (force-mode-line-update t)))

(defun llminate-mode--on-emacs-eval (command _args _rid)
  "Modeline update for EmacsEval — show command name."
  (let ((prefix (llminate-mode--backend-prefix)))
    (setq llminate-mode--modeline-string
          (llminate-mode--compose
           (format " %s[emacs:%s]" prefix
                   (if (> (length command) 12)
                       (substring command 0 12)
                     command))))
    (force-mode-line-update t)))

(defun llminate-mode--on-end (_reason)
  "Modeline update for End."
  (llminate-mode--update-modeline))

(defun llminate-mode--on-error (_msg)
  "Modeline update for Error."
  (llminate-mode--update-modeline))

(defun llminate-mode--on-approval (_event)
  "Modeline update for ToolApproval."
  (llminate-mode--update-modeline))

(defun llminate-mode--register-modeline-hooks ()
  "Register hooks that keep the modeline indicator up to date."
  (add-hook 'llminate-bridge-start-hook         #'llminate-mode--on-start)
  (add-hook 'llminate-bridge-ready-hook         #'llminate-mode--on-ready)
  (add-hook 'llminate-bridge-message-hook       #'llminate-mode--on-message)
  (add-hook 'llminate-bridge-tool-use-hook      #'llminate-mode--on-tool-use)
  (add-hook 'llminate-bridge-emacs-eval-hook    #'llminate-mode--on-emacs-eval)
  (add-hook 'llminate-bridge-end-hook           #'llminate-mode--on-end)
  (add-hook 'llminate-bridge-error-hook         #'llminate-mode--on-error)
  (add-hook 'llminate-bridge-tool-approval-hook #'llminate-mode--on-approval)
  (when (boundp 'llminate-bridge-rate-limit-hook)
    (add-hook 'llminate-bridge-rate-limit-hook #'llminate-mode--on-rate-limit)))

(defun llminate-mode--unregister-modeline-hooks ()
  "Remove modeline hooks."
  (remove-hook 'llminate-bridge-start-hook         #'llminate-mode--on-start)
  (remove-hook 'llminate-bridge-ready-hook         #'llminate-mode--on-ready)
  (remove-hook 'llminate-bridge-message-hook       #'llminate-mode--on-message)
  (remove-hook 'llminate-bridge-tool-use-hook      #'llminate-mode--on-tool-use)
  (remove-hook 'llminate-bridge-emacs-eval-hook    #'llminate-mode--on-emacs-eval)
  (remove-hook 'llminate-bridge-end-hook           #'llminate-mode--on-end)
  (remove-hook 'llminate-bridge-error-hook         #'llminate-mode--on-error)
  (remove-hook 'llminate-bridge-tool-approval-hook #'llminate-mode--on-approval))

;;;; Interactive commands wired to keybindings

(defun llminate-explain-region (beg end)
  "Send the region between BEG and END to llminate for explanation.

Delegates to `llminate-send-region', which attaches the file and line
numbers.  Sending the text alone let the agent describe the code but
never edit it, having no idea where it came from."
  (interactive "r")
  (llminate-send-region beg end "Explain this code"))

(defun llminate-fix-region (beg end)
  "Send the region between BEG and END to llminate for fixing.

Carries the file and line numbers, so the agent can edit those lines
rather than hand back code for you to paste.  `llminate-apply-last-code-block'
puts the answer back over the region if it replies with a block instead."
  (interactive "r")
  (llminate-send-region beg end "Fix or improve this code"))

(defun llminate-send-diagnostics ()
  "Send this buffer\='s diagnostics to llminate.

Reads flymake and flycheck, whichever is running.  When neither reports
anything the message says which checkers were consulted, rather than
\"no diagnostics\" -- those mean different things when the checker
simply is not on."
  (interactive)
  (let* ((flymake (llminate-mode--collect-diagnostics))
         (flycheck (when (fboundp 'llminate-context--flycheck-diagnostics)
                     (llminate-context--flycheck-diagnostics)))
         (diags (append flymake flycheck))
         (running (append (when (bound-and-true-p flymake-mode) '("flymake"))
                          (when (bound-and-true-p flycheck-mode) '("flycheck")))))
    (cond
     ((null running)
      (message "[llminate] Neither flymake nor flycheck is on in this buffer"))
     ((null diags)
      (message "[llminate] No diagnostics from %s" (string-join running " or ")))
     (t
      (llminate-bridge-ensure-running)
      (llminate-context--to-prompt
       (format "Diagnostics for %s, from %s:\n\n%s\n\nPlease fix these."
               (llminate-context--where)
               (string-join running " and ")
               (mapconcat #'identity diags "\n"))
       t)))))

;;;; Smart selection — structural code unit at point

(defun llminate--treesit-available-p ()
  "Return non-nil if the current buffer has an active tree-sitter parser."
  (and (fboundp 'treesit-available-p)
       (treesit-available-p)
       (fboundp 'treesit-parser-list)
       (treesit-parser-list)))

(defun llminate--smart-select-region ()
  "Return (BEG . END) for the enclosing code unit at point.
Uses tree-sitter when available to find a structurally meaningful
node (function, class, block, statement).  Falls back to
`beginning-of-defun' / `end-of-defun'.
If a region is already active, returns the current region bounds."
  (cond
   ;; User already selected something — respect it
   ((use-region-p)
    (cons (region-beginning) (region-end)))
   ;; Tree-sitter path
   ((llminate--treesit-available-p)
    (llminate--treesit-enclosing-unit))
   ;; Fallback — select enclosing defun
   (t
    (save-excursion
      (let ((end (progn (end-of-defun) (point)))
            (beg (progn (beginning-of-defun) (point))))
        (cons beg end))))))

(defun llminate--treesit-enclosing-unit ()
  "Walk up the tree-sitter AST from point to find an enclosing code unit.
Returns (BEG . END).  Selects the smallest named node that spans
at least 2 lines, skipping trivial single-token nodes."
  (let* ((node (treesit-node-at (point)))
         (candidate nil))
    ;; Walk up parents until we find a multi-line node
    (while (and node (not candidate))
      (let ((beg (treesit-node-start node))
            (end (treesit-node-end node)))
        (when (and beg end
                   (> (count-lines beg end) 1)
                   ;; Skip the root node (entire buffer)
                   (treesit-node-parent node))
          (setq candidate (cons beg end))))
      (setq node (treesit-node-parent node)))
    ;; If nothing multi-line found, fall back to defun
    (or candidate
        (save-excursion
          (let ((end (progn (end-of-defun) (point)))
                (beg (progn (beginning-of-defun) (point))))
            (cons beg end))))))

(defun llminate-smart-explain ()
  "Select the enclosing code unit at point and explain it.
Uses tree-sitter for structural selection when available,
otherwise falls back to the enclosing defun.
If a region is already active, explains the selected region."
  (interactive)
  (let ((bounds (llminate--smart-select-region)))
    (when bounds
      ;; Briefly highlight the selection so the user sees what was picked
      (pulse-momentary-highlight-region (car bounds) (cdr bounds))
      (llminate-explain-region (car bounds) (cdr bounds)))))

(defun llminate-smart-fix ()
  "Select the enclosing code unit at point and send it for fixing.
Uses tree-sitter for structural selection when available,
otherwise falls back to the enclosing defun.
If a region is already active, fixes the selected region."
  (interactive)
  (let ((bounds (llminate--smart-select-region)))
    (when bounds
      (pulse-momentary-highlight-region (car bounds) (cdr bounds))
      (llminate-fix-region (car bounds) (cdr bounds)))))

(defun llminate-mode--collect-diagnostics ()
  "Collect flymake diagnostics for the current buffer as a list of strings."
  (when (and (fboundp 'flymake-diagnostics)
             (bound-and-true-p flymake-mode))
    (let ((diags (flymake-diagnostics)))
      (mapcar (lambda (d)
                (format "  Line %d: [%s] %s"
                        (line-number-at-pos (flymake-diagnostic-beg d))
                        (flymake-diagnostic-type d)
                        (flymake-diagnostic-text d)))
              diags))))

(defun llminate-command-palette ()
  "Pick any llminate command by name, with its first doc line.

Built by scanning for llminate commands rather than from a hand-written
list.  The hand-written one had already drifted: it offered commands that
no longer existed and omitted every command added since, which is the
normal fate of a second copy of a list."
  (interactive)
  (let (candidates)
    (mapatoms
     (lambda (sym)
       (when (and (commandp sym)
                  (string-prefix-p "llminate-" (symbol-name sym))
                  ;; Internal helpers use a double dash.
                  (not (string-match-p "--" (symbol-name sym))))
         (let* ((doc (ignore-errors (documentation sym)))
                (first-line (and doc (car (split-string doc "\n"))))
                (label (if first-line
                           (format "%-38s %s" (symbol-name sym) first-line)
                         (symbol-name sym))))
           (push (cons label sym) candidates)))))
    (setq candidates (sort candidates (lambda (a b) (string< (car a) (car b)))))
    (let ((choice (completing-read (format "llminate (%d commands): " (length candidates))
                                   (mapcar #'car candidates) nil t)))
      (when-let* ((cmd (cdr (assoc choice candidates))))
        (call-interactively cmd)))))

;;;; Keymap

(declare-function llminate-revert-sweep "llminate-revert" ())
(declare-function llminate-terminal "llminate-terminal" (&optional arg))
(declare-function llminate-doctor "llminate-doctor" ())
(declare-function llminate-send-region "llminate-context" (beg end &optional question))
(declare-function llminate-ask-about-region "llminate-context" (beg end question))
(declare-function llminate-send-buffer "llminate-context" (&optional question))
(declare-function llminate-attach-buffer "llminate-context" (buffer))
(declare-function llminate-context-show "llminate-context" ())
(declare-function llminate-apply-last-code-block "llminate-context" ())
(declare-function llminate-send-compilation-errors "llminate-context" ())
(declare-function llminate-diff-show "llminate-diff" ())
(declare-function llminate-diff-ediff-at-point "llminate-diff" ())
(declare-function llminate-diff-clear "llminate-diff" ())
(declare-function llminate-magit-status "llminate-magit" ())
(declare-function llminate-magit-commit-agent-changes "llminate-magit" ())
(declare-function llminate-magit-toggle "llminate-magit" ())
(declare-function llminate-context--to-prompt "llminate-context" (text &optional send))
(declare-function llminate-context--where "llminate-context" (&optional buffer beg end))
(declare-function llminate-context--flycheck-diagnostics "llminate-context" ())
(declare-function llminate-terminal-run-last-command "llminate-terminal" (&optional no-confirm))
(declare-function llminate-terminal-to-prompt "llminate-terminal" (&optional lines))

(require 'transient)

(transient-define-prefix llminate-menu ()
  "Everything llminate can do, in one place.

A prefix map is only discoverable if you already know it exists.  This is
the entry point to hand someone: C-c q q, or M-x llminate-menu."
  [["Conversation"
    ("s" "Send prompt"            llminate-chat-send)
    ("c" "Command palette"        llminate-command-palette)
    ("q" "Toggle chat panels"     llminate-chat-toggle)
    ("l" "Toggle IDE layout"      llminate-layout-toggle)]
   ["Code"
    ("e" "Explain region"         llminate-explain-region)
    ("E" "Smart explain"          llminate-smart-explain)
    ("f" "Fix region"             llminate-fix-region)
    ("F" "Smart fix"              llminate-smart-fix)
    ("d" "Send diagnostics"       llminate-send-diagnostics)]]
  [["Context"
    ("a" "Ask about region/defun"  llminate-ask-about-region)
    ("R" "Send region"             llminate-send-region)
    ("B" "Send buffer"             llminate-send-buffer)
    ("x" "Compilation errors"      llminate-send-compilation-errors)
    ("A" "Attach buffer"           llminate-attach-buffer)
    ("k" "Attachments"             llminate-context-show)
    ("P" "Apply reply's code"      llminate-apply-last-code-block)]
   ["Changes"
    ("D" "What changed on disk"    llminate-diff-show)
    ("e" "Side-by-side (ediff)"    llminate-diff-ediff-at-point)
    ("K" "Clear change marks"      llminate-diff-clear)]
   ["Git (magit)"
    ("g" "Status"                  llminate-magit-status)
    ("C" "Commit agent's changes"  llminate-magit-commit-agent-changes)
    ("M" "Toggle magit routing"    llminate-magit-toggle)]
   ["Terminal"
    ("t" "Open project terminal"  llminate-terminal)
    ("T" "Re-run agent command"   llminate-terminal-run-last-command)
    ("y" "Output into prompt"     llminate-terminal-to-prompt)]
   ["Files"
    ("v" "Refresh stale buffers"  llminate-revert-sweep)
    ("w" "Emacs commands"         llminate-emacs-commands-list)]
   ["Session"
    ("r" "Resume session"         llminate-session-resume)
    ("b" "Switch backend"         llminate-bridge-switch-backend)
    ("m" "Render backend"         llminate-chat-set-render-backend)]
   ["Diagnose"
    ("p" "Process log"            llminate-show-process-log)
    ("?" "Doctor"                 llminate-doctor)]])

(defvar llminate-mode-map
  (let ((map (make-sparse-keymap))
        (prefix (make-sparse-keymap)))
    (define-key prefix (kbd "C-q") #'llminate-chat-toggle)
    (define-key prefix (kbd "s") #'llminate-chat-send)
    (define-key prefix (kbd "l") #'llminate-layout-toggle)
    (define-key prefix (kbd "r") #'llminate-session-resume)
    (define-key prefix (kbd "c") #'llminate-command-palette)
    (define-key prefix (kbd "e") #'llminate-explain-region)
    (define-key prefix (kbd "E") #'llminate-smart-explain)
    (define-key prefix (kbd "f") #'llminate-fix-region)
    (define-key prefix (kbd "F") #'llminate-smart-fix)
    (define-key prefix (kbd "d") #'llminate-send-diagnostics)
    (define-key prefix (kbd ".") #'completion-at-point)
    (define-key prefix (kbd "w") #'llminate-emacs-commands-list)
    (define-key prefix (kbd "m") #'llminate-chat-set-render-backend)
    (define-key prefix (kbd "b") #'llminate-bridge-switch-backend)
    (define-key prefix (kbd "v") #'llminate-revert-sweep)
    (define-key prefix (kbd "p") #'llminate-show-process-log)
    (define-key prefix (kbd "t") #'llminate-terminal)
    (define-key prefix (kbd "T") #'llminate-terminal-run-last-command)
    (define-key prefix (kbd "y") #'llminate-terminal-to-prompt)
    (define-key prefix (kbd "?") #'llminate-doctor)
    (define-key prefix (kbd "q") #'llminate-menu)
    (define-key prefix (kbd "a") #'llminate-ask-about-region)
    (define-key prefix (kbd "B") #'llminate-send-buffer)
    (define-key prefix (kbd "A") #'llminate-attach-buffer)
    (define-key prefix (kbd "k") #'llminate-context-show)
    (define-key prefix (kbd "P") #'llminate-apply-last-code-block)
    (define-key prefix (kbd "x") #'llminate-send-compilation-errors)
    (define-key prefix (kbd "D") #'llminate-diff-show)
    (define-key prefix (kbd "g") #'llminate-magit-status)
    (define-key prefix (kbd "C") #'llminate-magit-commit-agent-changes)
    (define-key map (kbd "C-c q") prefix)
    map)
  "Keymap for `llminate-mode'.  All bindings under C-c q.")

;;;; Minor mode definition

;;;###autoload
(define-minor-mode llminate-mode
  "Global minor mode for the llminate AI coding assistant.

Keybindings (C-c q prefix):
  C-c q q  Toggle chat panel
  C-c q s  Send prompt
  C-c q l  Toggle IDE layout
  C-c q r  Resume session
  C-c q c  Command palette
  C-c q e  Explain region
  C-c q E  Smart explain (auto-select enclosing code unit)
  C-c q f  Fix / improve region
  C-c q F  Smart fix (auto-select enclosing code unit)
  C-c q d  Send diagnostics to llminate
  C-c q .  Trigger completion-at-point
  C-c q w  List allowed Emacs commands
  C-c q m  Switch markdown render backend
  C-c q b  Switch AI backend

Modeline indicator shows backend prefix and bridge state:
  llm[idle]  cc[streaming]  gm[tool:Bash]  cx[idle]  ai[streaming]
The prefix is determined by the active backend's :prefix key."
  :global t
  :lighter llminate-mode--modeline-string
  :keymap llminate-mode-map
  :group 'llminate
  (if llminate-mode
      (progn
        (llminate-mode--register-modeline-hooks)
        (llminate-mode--update-modeline)
        ;; Add CAPF in prog-mode buffers if llminate-completion is loaded
        (when (fboundp 'llminate-completion--setup)
          (add-hook 'prog-mode-hook #'llminate-completion--setup))
        ;; Call setup-fn for current backend if available
        (let ((entry (assq (bound-and-true-p llminate-bridge-backend)
                           (bound-and-true-p llminate-bridge--backend-registry))))
          (when entry
            (let ((setup-fn (plist-get (cdr entry) :setup-fn)))
              (when setup-fn (funcall setup-fn)))))
        (message "[llminate] Mode enabled — C-c q c for command palette"))
    (llminate-mode--unregister-modeline-hooks)
    (when (fboundp 'llminate-completion--setup)
      (remove-hook 'prog-mode-hook #'llminate-completion--setup))
    (when (llminate-bridge-running-p)
      (llminate-bridge-stop))
    (when (llminate-layout-active-p)
      (llminate-layout-toggle))
    (setq llminate-mode--modeline-string
          (format " %s[off]" (llminate-mode--backend-prefix)))
    (force-mode-line-update t)
    (message "[llminate] Mode disabled")))

(provide 'llminate-mode)

;;; llminate-mode.el ends here
