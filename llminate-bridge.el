;;; llminate-bridge.el --- Bidirectional process bridge for llminate -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Manages llminate as a long-lived subprocess communicating over
;; JSON-lines (stdin/stdout).  The bridge is bidirectional:
;;
;;   Emacs  -> llminate : user prompts, ToolApprovalResponse, EmacsEvalResult
;;   llminate -> Emacs  : Start, Ready, Message, ToolUse, ToolResult,
;;                        ToolApproval, EmacsEval, Error, End
;;
;; The process runs with:
;;   llminate -p --output-format stream-json --input-format stream-json
;;            --keep-alive --permission-mode ask

;;; Code:

(require 'json)
(require 'cl-lib)
(require 'llminate-emacs-commands)

;; Declare flymake functions used in --collect-diagnostics.
;; The actual calls are guarded by (fboundp 'flymake-diagnostics).
(declare-function flymake-diagnostics "flymake" (&optional beg end))
(declare-function flymake-diagnostic-beg "flymake" (diagnostic))
(declare-function flymake-diagnostic-type "flymake" (diagnostic))
(declare-function flymake-diagnostic-text "flymake" (diagnostic))

;;;; Customization

(defgroup llminate-bridge nil
  "Process bridge for the llminate agentic coding assistant."
  :group 'llminate
  :prefix "llminate-bridge-")

(defcustom llminate-bridge-backend 'llminate
  "Which AI backend to use.
Available choices are determined by registered backends.
Use `llminate-bridge-switch-backend' to change interactively."
  :type 'symbol
  :group 'llminate-bridge)

(defcustom llminate-bridge-executable "llminate"
  "Path to the llminate executable."
  :type 'string
  :group 'llminate-bridge)

(defcustom llminate-bridge-claude-executable "claude"
  "Path to the Claude Code CLI executable."
  :type 'string
  :group 'llminate-bridge)

(defcustom llminate-bridge-model nil
  "Model to pass via --model flag.  nil means use llminate default."
  :type '(choice (const :tag "Default" nil)
                 string)
  :group 'llminate-bridge)

(defcustom llminate-bridge-permission-mode "ask"
  "Permission mode for tool execution.
One of \"ask\", \"allow\", \"deny\"."
  :type '(choice (const "ask")
                 (const "allow")
                 (const "deny"))
  :group 'llminate-bridge)

(defcustom llminate-bridge-extra-args nil
  "Extra command-line arguments passed to llminate."
  :type '(repeat string)
  :group 'llminate-bridge)

(defcustom llminate-bridge-restart-on-crash t
  "Whether to automatically restart llminate if it crashes."
  :type 'boolean
  :group 'llminate-bridge)

(defcustom llminate-bridge-debug-process-output nil
  "When non-nil, write raw subprocess output to the *llminate-process* buffer.
Disabled by default for performance — every process filter call would
do a buffer-switch + insert.  Enable temporarily for debugging."
  :type 'boolean
  :group 'llminate-bridge)

;;;; Hooks

(defvar llminate-bridge-start-hook nil
  "Hook run after the llminate process starts (after Start event).")

(defvar llminate-bridge-ready-hook nil
  "Hook run when llminate emits a Ready event (idle between turns).")

(defvar llminate-bridge-message-hook nil
  "Hook run on each Message event.  Called with (ROLE CONTENT).")

(defvar llminate-bridge-tool-use-hook nil
  "Hook run on ToolUse events.  Called with (NAME INPUT).")

(defvar llminate-bridge-tool-result-hook nil
  "Hook run on ToolResult events.  Called with (OUTPUT).")

(defvar llminate-bridge-tool-approval-hook nil
  "Hook run on ToolApproval events.  Called with the full event plist.")

(defvar llminate-bridge-emacs-eval-hook nil
  "Hook run on EmacsEval events.  Called with (COMMAND ARGS REQUEST-ID).")

(defvar llminate-bridge-error-hook nil
  "Hook run on Error events.  Called with (MESSAGE).")

(defvar llminate-bridge-end-hook nil
  "Hook run on End events.  Called with (REASON).")

(defvar llminate-bridge-session-resume-hook nil
  "Hook run on SessionResume events.  Called with (MESSAGES).
MESSAGES is a list of plists, each with :role, :content, :timestamp.")

;;;; Internal state

(defvar llminate-bridge--process nil
  "The llminate subprocess.")

(defvar llminate-bridge--line-buffer ""
  "Partial line accumulator for the process filter.")

(defvar llminate-bridge--rate-limit nil
  "Most recent rate-limit report from the backend, or nil.

A plist with these keys, all optional because backends differ:
  :status        -- e.g. \"allowed\"
  :type          -- the limiting window, e.g. \"five_hour\"
  :resets-at     -- Lisp timestamp when that window resets
  :overage       -- non-nil when the account is on overage
  :windows       -- alist of (NAME . (:utilization FLOAT :resets-at TIME))

Read it with `llminate-bridge-rate-limit'.")

(defvar llminate-bridge-rate-limit-hook nil
  "Hook run with the plist described by `llminate-bridge--rate-limit'.
Run whenever the backend reports updated usage.")

(defun llminate-bridge-rate-limit ()
  "Return the latest rate-limit plist reported by the backend, or nil."
  llminate-bridge--rate-limit)

(defun llminate-bridge-set-rate-limit (info)
  "Record INFO as the current rate-limit state and notify listeners."
  (setq llminate-bridge--rate-limit info)
  (run-hook-with-args 'llminate-bridge-rate-limit-hook info)
  info)

(defvar llminate-bridge--session-ids nil
  "Alist of (BACKEND . SESSION-ID) for each backend used this Emacs session.

Session ids are backend-specific: a Claude Code session id is meaningless
to Codex and vice versa.  A single shared variable let a backend switch
overwrite the previous backend's id, after which resuming that backend
either failed or picked up a foreign id.  Use
`llminate-bridge-session-id' and `llminate-bridge-set-session-id' rather
than touching this directly.")

(defvar llminate-bridge--session-id nil
  "Session ID for the currently active backend.
Maintained for backward compatibility with code that reads it directly.
Prefer the backend-aware `llminate-bridge-session-id' accessor, since
this variable only tracks whichever backend is active right now.")

(defun llminate-bridge-set-session-id (session-id &optional backend)
  "Record SESSION-ID for BACKEND, defaulting to the active backend.
Returns SESSION-ID.  Adapters should pass their own backend symbol
explicitly so the value lands in the right slot regardless of which
backend happens to be active when the event arrives."
  (let ((b (or backend llminate-bridge-backend)))
    (setf (alist-get b llminate-bridge--session-ids) session-id)
    (when (eq b llminate-bridge-backend)
      (setq llminate-bridge--session-id session-id)))
  session-id)

(defvar llminate-bridge--model-name nil
  "Current model name reported by llminate.")

(defvar llminate-bridge--state 'stopped
  "Current bridge state.
One of: `stopped', `starting', `idle', `streaming',
`tool-executing', `awaiting-approval', `emacs-eval'.")

(defvar llminate-bridge--response-callback nil
  "Callback for the current response.
Called with (TYPE DATA) where TYPE is `message', `end', or `error'.")

(defvar llminate-bridge--accumulated-text ""
  "Text accumulated during the current streaming response.")

(defvar llminate-bridge--prompt-queue nil
  "Queue of prompts waiting to be sent (list of (PROMPT . CALLBACK) conses).")

(defvar llminate-bridge--project-dir nil
  "The project directory for the current llminate session.")

(defcustom llminate-bridge-process-log-max 200000
  "Characters of backend process output to keep in the log buffer.
Trimmed from the front when exceeded.  nil keeps everything."
  :type '(choice integer (const :tag "Unlimited" nil))
  :group 'llminate-bridge)

(define-derived-mode llminate-process-log-mode special-mode "llminate Log"
  "Read-only log of raw traffic with the backend process.

Deliberately NOT a comint buffer.  The process\'s stdin is the protocol
channel -- prompts for Claude Code, JSON-RPC for the Codex app-server --
so a buffer you could type into would corrupt the conversation rather
than drive it.  This is for seeing what the backend actually sent and
what it printed to stderr."
  (setq-local truncate-lines t)
  (setq-local buffer-read-only t))

(defun llminate-bridge-process-buffer (&optional backend)
  "Return the log buffer for BACKEND, defaulting to the active one.

Visible on purpose.  These buffers used to be named with a leading space
\(` *claude-code-process*\'), which hides them from `C-x b', ibuffer and
`list-buffers' -- so when a backend misbehaved there was nothing to look
at."
  (let* ((name (format "*llminate Process: %s*"
                       (or backend llminate-bridge-backend)))
         (buf (get-buffer name)))
    (or buf
        (with-current-buffer (get-buffer-create name)
          (llminate-process-log-mode)
          (current-buffer)))))

(defun llminate-bridge-process-stderr-buffer (&optional backend)
  "Return the stderr buffer for BACKEND, defaulting to the active one."
  (let* ((name (format "*llminate Stderr: %s*"
                       (or backend llminate-bridge-backend)))
         (buf (get-buffer name)))
    (or buf
        (with-current-buffer (get-buffer-create name)
          (llminate-process-log-mode)
          (current-buffer)))))

(defun llminate-bridge-log-process-output (text &optional backend)
  "Append TEXT to BACKEND\='s process log, trimming to the size cap."
  (when (and text (not (string-empty-p text)))
    (with-current-buffer (llminate-bridge-process-buffer backend)
      (let ((inhibit-read-only t)
            (at-end (= (point) (point-max))))
        (save-excursion
          (goto-char (point-max))
          (insert text))
        (when (and llminate-bridge-process-log-max
                   (> (buffer-size) llminate-bridge-process-log-max))
          (save-excursion
            (goto-char (- (point-max) llminate-bridge-process-log-max))
            (forward-line 1)
            (delete-region (point-min) (point))))
        (when at-end (goto-char (point-max)))))))

;;;###autoload
(defun llminate-show-process-log (&optional backend)
  "Show the raw process log for BACKEND, defaulting to the active one."
  (interactive)
  (pop-to-buffer (llminate-bridge-process-buffer backend)))

;;;###autoload
(defun llminate-show-process-stderr (&optional backend)
  "Show BACKEND\='s stderr buffer, defaulting to the active one."
  (interactive)
  (pop-to-buffer (llminate-bridge-process-stderr-buffer backend)))

;;;; Backend registry

(defvar llminate-bridge--backend-registry nil
  "Alist of registered backends.
Each entry is (NAME . PLIST) where PLIST has keys:
  :name           - Symbol, unique key
  :label          - String, for UI display
  :prefix         - String, 2-3 char modeline indicator
  :start-fn       - Function (DIR), start the backend
  :stop-fn        - Function (), stop the backend
  :running-p-fn   - Function () -> bool, check if running
  :send-prompt-fn - Function (PROMPT CALLBACK), send a prompt
  :enrich-fn      - Function () -> string (optional), context enrichment
  :setup-fn       - Function () (optional), called on backend switch
  :teardown-fn    - Function () (optional), called before switching away")

(defun llminate-bridge-register-backend (plist)
  "Register a backend described by PLIST.
Required keys: :name, :label, :prefix, :start-fn, :stop-fn,
:running-p-fn, :send-prompt-fn.
Optional keys: :enrich-fn, :setup-fn, :teardown-fn, :resume-fn."
  (let ((name (plist-get plist :name)))
    (unless name (error "Backend registration requires :name"))
    (unless (plist-get plist :label) (error "Backend '%s' requires :label" name))
    (unless (plist-get plist :prefix) (error "Backend '%s' requires :prefix" name))
    (unless (plist-get plist :start-fn) (error "Backend '%s' requires :start-fn" name))
    (unless (plist-get plist :stop-fn) (error "Backend '%s' requires :stop-fn" name))
    (unless (plist-get plist :running-p-fn) (error "Backend '%s' requires :running-p-fn" name))
    (unless (plist-get plist :send-prompt-fn) (error "Backend '%s' requires :send-prompt-fn" name))
    ;; Remove existing entry if any
    (setq llminate-bridge--backend-registry
          (assq-delete-all name llminate-bridge--backend-registry))
    ;; Add new entry
    (push (cons name plist) llminate-bridge--backend-registry)
    ;; Update defcustom choices
    (llminate-bridge--update-backend-choices)
    name))

(defun llminate-bridge-unregister-backend (name)
  "Remove the backend named NAME from the registry."
  (setq llminate-bridge--backend-registry
        (assq-delete-all name llminate-bridge--backend-registry))
  (llminate-bridge--update-backend-choices))

(defun llminate-bridge--get-backend (&optional name)
  "Return the backend plist for NAME (default: current backend).
Signals an error if the backend is not registered."
  (let* ((key (or name llminate-bridge-backend))
         (entry (assq key llminate-bridge--backend-registry)))
    (unless entry (error "Backend '%s' not registered" key))
    (cdr entry)))

(defun llminate-bridge--update-backend-choices ()
  "Update the `custom-type' of `llminate-bridge-backend' to reflect registered backends."
  (when llminate-bridge--backend-registry
    (put 'llminate-bridge-backend 'custom-type
         `(choice ,@(mapcar (lambda (e)
                              `(const :tag ,(plist-get (cdr e) :label)
                                      ,(car e)))
                            llminate-bridge--backend-registry)))))

;;;; Process management

(defun llminate-bridge--build-args ()
  "Build the argument list for the llminate subprocess."
  (let ((args (list "-p"
                    "--output-format" "stream-json"
                    "--input-format" "stream-json"
                    "--keep-alive"
                    "--permission-mode" llminate-bridge-permission-mode)))
    (when llminate-bridge-model
      (setq args (append args (list "--model" llminate-bridge-model))))
    (when llminate-bridge-extra-args
      (setq args (append args llminate-bridge-extra-args)))
    args))

(declare-function project-root "project" (project))
(declare-function llminate-session-resume-candidate "llminate-session" (project-dir))
(declare-function llminate-session-replay-transcript "llminate-session" (session-id))

(defun llminate-bridge--context-project-dir ()
  "Return the project root of the most recently used source buffer, or nil.

The llminate prompt and chat buffers are often the selected window, and
their `default-directory' can be whatever directory Emacs happened to be
started in (for example C:/msys64/ucrt64/bin).  Prefer the visible file
buffers, then Emacs's most-recently-used buffer order, so the backend gets
the root of the project the user was actually editing."
  (let ((buffers (append (mapcar #'window-buffer (window-list nil 'never))
                         (buffer-list))))
    (cl-block llminate-bridge--context-project-dir
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (and buffer-file-name
                       (not (file-remote-p buffer-file-name)))
              (let ((root (or (ignore-errors (project-root (project-current)))
                              (locate-dominating-file buffer-file-name ".git")
                              (locate-dominating-file buffer-file-name "Cargo.toml"))))
                (when root
                  (cl-return-from llminate-bridge--context-project-dir
                    (file-name-as-directory (expand-file-name root)))))))))
      nil)))

(defun llminate-bridge-start (&optional project-dir)
  "Start the AI backend subprocess.
Dispatches to the registered backend based on `llminate-bridge-backend'.
Optional PROJECT-DIR sets the working directory.

When `llminate-session-auto-resume' (see llminate-session.el) selects a
recent session for this project and the backend registers a `:resume-fn',
that session is resumed instead of a fresh one being started, and its
conversation is replayed into the chat log.  A prefix argument always
forces a fresh session.  Session policy lives in llminate-session.el;
this function only dispatches on it, hence the `fboundp' guards -- the
bridge works with llminate-session.el absent."
  (interactive
   (list (read-directory-name "Project directory: " default-directory)))
  (let* ((dir (or project-dir
                  (llminate-bridge--context-project-dir)
                  llminate-bridge--project-dir
                  (when (fboundp 'project-root)
                    (when-let* ((proj (project-current)))
                      (project-root proj)))
                  default-directory))
         (desc (llminate-bridge--get-backend)))
    (when (llminate-bridge-running-p)
      (user-error "%s is already running; use `llminate-bridge-stop' first"
                  (plist-get desc :label)))
    (let ((resume-id (and (not current-prefix-arg)
                          (fboundp 'llminate-session-resume-candidate)
                          (llminate-session-resume-candidate dir)))
          (resume-fn (plist-get desc :resume-fn)))
      (if (and resume-id resume-fn)
          (progn
            (message "[llminate] Resuming session %s (C-u to start fresh)"
                     resume-id)
            (funcall resume-fn resume-id dir)
            (llminate-bridge-set-session-id resume-id)
            (when (fboundp 'llminate-session-replay-transcript)
              (llminate-session-replay-transcript resume-id)))
        (funcall (plist-get desc :start-fn) dir)))))

(defun llminate-bridge--start-llminate (dir)
  "Start the llminate Rust binary as a long-lived subprocess in DIR."
  (when (and llminate-bridge--process
             (process-live-p llminate-bridge--process))
    (user-error "llminate is already running; use `llminate-bridge-stop' first"))
  (let* ((default-directory (expand-file-name dir))
         (args (llminate-bridge--build-args)))
    (setq llminate-bridge--project-dir default-directory)
    (setq llminate-bridge--line-buffer "")
    (setq llminate-bridge--accumulated-text "")
    (setq llminate-bridge--state 'starting)
    (setq llminate-bridge--prompt-queue nil)
    ;; If the spawn fails -- most commonly because `llminate-bridge-executable'
    ;; is not on PATH -- the state must go back to `stopped'.  Leaving it at
    ;; `starting' wedges the whole bridge: `llminate-bridge-running-p' reports
    ;; "running" for any backend whose running-p is "state is not stopped",
    ;; so `llminate-bridge-start' then refuses with "already running" and the
    ;; backend can never be started again in this Emacs session.
    (condition-case err
        (setq llminate-bridge--process
              (make-process
               :name "llminate"
               :buffer (llminate-bridge-process-buffer 'llminate)
               :command (cons llminate-bridge-executable args)
               :connection-type 'pipe
               :coding 'utf-8
               :noquery t
               :filter #'llminate-bridge--process-filter
               :sentinel #'llminate-bridge--process-sentinel
               :stderr (llminate-bridge-process-stderr-buffer 'llminate)))
      (error
       (setq llminate-bridge--process nil)
       (setq llminate-bridge--state 'stopped)
       (signal (car err) (cdr err))))
    (message "[llminate] Started (dir: %s)" default-directory)))

(defun llminate-bridge-stop ()
  "Stop the AI backend."
  (interactive)
  (let ((desc (llminate-bridge--get-backend)))
    (funcall (plist-get desc :stop-fn))))

(defun llminate-bridge--stop-llminate ()
  "Stop the llminate Rust binary subprocess."
  ;; Set state BEFORE killing — the sentinel fires synchronously on delete-process
  ;; and must see 'stopped to avoid auto-restart.
  (setq llminate-bridge--state 'stopped)
  (when (and llminate-bridge--process
             (process-live-p llminate-bridge--process))
    (delete-process llminate-bridge--process))
  (setq llminate-bridge--process nil)
  ;; Clear only this backend's session id; other backends keep theirs so
  ;; they can still be resumed after a switch.
  (llminate-bridge-set-session-id nil)
  (setq llminate-bridge--line-buffer "")
  (message "[llminate] Stopped"))

(defun llminate-bridge-restart ()
  "Restart the llminate subprocess."
  (interactive)
  (llminate-bridge-stop)
  (sit-for 0.3)
  (llminate-bridge-start))

(defun llminate-bridge-ensure-running ()
  "Start the backend if it is not already running."
  (unless (llminate-bridge-running-p)
    (llminate-bridge-start)))

(defun llminate-bridge--llminate-running-p ()
  "Return non-nil if the llminate Rust binary subprocess is alive."
  (and llminate-bridge--process
       (process-live-p llminate-bridge--process)))

(defun llminate-bridge-running-p ()
  "Return non-nil if the AI backend is active."
  (let ((entry (assq llminate-bridge-backend llminate-bridge--backend-registry)))
    (when entry
      (funcall (plist-get (cdr entry) :running-p-fn)))))

;;;; Process sentinel (crash handling)

(defun llminate-bridge--process-sentinel (proc event)
  "Handle process state changes for PROC.
EVENT is a string describing the change."
  (let ((status (process-status proc)))
    (unless (eq status 'run)
      (setq llminate-bridge--state 'stopped)
      (setq llminate-bridge--process nil)
      (cond
       ((string-match-p "finished" event)
        (message "[llminate] Process exited normally"))
       ((string-match-p "\\(killed\\|interrupt\\)" event)
        (message "[llminate] Process was killed"))
       (t
        (message "[llminate] Process crashed: %s" (string-trim event))
        ;; Only auto-restart if not intentionally stopped
        (when (and llminate-bridge-restart-on-crash
                   (not (eq llminate-bridge--state 'stopped)))
          (run-with-timer 1.0 nil #'llminate-bridge-start
                          llminate-bridge--project-dir)))))))

;;;; Process filter (JSON-lines parsing & dispatch)

(defun llminate-bridge--process-filter (_proc output)
  "Accumulate OUTPUT from PROC and dispatch complete JSON-lines.
Optimized: single-pass newline scan via `string-search', optional
debug buffer (controlled by `llminate-bridge-debug-process-output')."
  ;; Debug: optionally write raw output to the process buffer
;; Always keep the raw traffic, capped by `llminate-bridge-process-log-max'.
  ;; The process buffer is the read-only log buffer, so a bare `insert'
  ;; here signalled "Buffer is read-only" from inside the filter.
  (llminate-bridge-log-process-output output 'llminate)
  ;; Accumulate into line buffer
  (setq llminate-bridge--line-buffer
        (concat llminate-bridge--line-buffer output))
  ;; Single-pass scan for newlines — avoids split-string, butlast, (car (last ...))
  (let ((buf llminate-bridge--line-buffer)
        (start 0)
        nl)
    (while (setq nl (string-search "\n" buf start))
      (when (> nl start)                ; skip empty lines
        (llminate-bridge--handle-line (substring buf start nl)))
      (setq start (1+ nl)))
    ;; Keep only the incomplete tail (no allocation if no newline was found)
    (setq llminate-bridge--line-buffer
          (if (= start 0) buf (substring buf start)))))

(defun llminate-bridge--handle-line (line)
  "Parse a single JSON LINE and dispatch to the appropriate handler.
Uses native `json-parse-string' (C implementation, ~5-10x faster
than the elisp `json-read-from-string')."
  (condition-case err
      (let* ((event (json-parse-string line
                                        :object-type 'plist
                                        :array-type 'list
                                        :null-object nil
                                        :false-object nil))
             (event-type (plist-get event :type)))
        (cond
         ((string= event-type "Start")
          (llminate-bridge--handle-start event))
         ((string= event-type "Ready")
          (llminate-bridge--handle-ready event))
         ((string= event-type "Message")
          (llminate-bridge--handle-message event))
         ((string= event-type "ToolUse")
          (llminate-bridge--handle-tool-use event))
         ((string= event-type "ToolResult")
          (llminate-bridge--handle-tool-result event))
         ((string= event-type "ToolApproval")
          (llminate-bridge--handle-tool-approval event))
         ((string= event-type "EmacsEval")
          (llminate-bridge--handle-emacs-eval event))
         ((string= event-type "Error")
          (llminate-bridge--handle-error event))
         ((string= event-type "End")
          (llminate-bridge--handle-end event))
         ((string= event-type "SessionResume")
          (llminate-bridge--handle-session-resume event))
         (t
          (message "[llminate] Unknown event type: %s" event-type))))
    ((json-parse-error error)
     (message "[llminate] JSON parse error: %s (line: %.80s)"
              (error-message-string err) line))))

;;;; Event handlers

(defun llminate-bridge--handle-start (event)
  "Handle a Start EVENT from llminate."
  (llminate-bridge-set-session-id (plist-get event :session_id))
  (setq llminate-bridge--model-name (plist-get event :model))
  (setq llminate-bridge--state 'idle)
  (run-hooks 'llminate-bridge-start-hook)
  (message "[llminate] Session started (model: %s)"
           (or llminate-bridge--model-name "unknown"))
  ;; Drain queued prompts — a prompt may have been queued while state was 'starting
  (when llminate-bridge--prompt-queue
    (let ((next (pop llminate-bridge--prompt-queue)))
      (llminate-bridge--send-prompt-internal (car next) (cdr next)))))

(defun llminate-bridge--handle-ready (_event)
  "Handle a Ready EVENT -- llminate is idle between turns."
  (setq llminate-bridge--state 'idle)
  (run-hooks 'llminate-bridge-ready-hook)
  ;; Send queued prompts if any
  (when llminate-bridge--prompt-queue
    (let ((next (pop llminate-bridge--prompt-queue)))
      (llminate-bridge--send-prompt-internal (car next) (cdr next)))))

(defun llminate-bridge--handle-message (event)
  "Handle a Message EVENT (streaming text chunk).
Only assistant messages are forwarded to the response callback for
streaming display; user message echoes from the protocol are ignored
since the chat UI already displays them when the prompt is sent."
  (let ((role (plist-get event :role))
        (content (plist-get event :content)))
    (run-hook-with-args 'llminate-bridge-message-hook role content)
    ;; Only process assistant messages for streaming display
    (when (string= role "assistant")
      (setq llminate-bridge--state 'streaming)
      (when content
        (setq llminate-bridge--accumulated-text
              (concat llminate-bridge--accumulated-text content)))
      (when llminate-bridge--response-callback
        (funcall llminate-bridge--response-callback 'message content)))))

(defun llminate-bridge--handle-tool-use (event)
  "Handle a ToolUse EVENT."
  (let ((name (plist-get event :name))
        (input (plist-get event :input)))
    (setq llminate-bridge--state 'tool-executing)
    (run-hook-with-args 'llminate-bridge-tool-use-hook name input)
    (when llminate-bridge--response-callback
      (funcall llminate-bridge--response-callback 'tool-use
               (list :name name :input input)))))

(defun llminate-bridge--handle-tool-result (event)
  "Handle a ToolResult EVENT."
  (let ((output (plist-get event :output)))
    (setq llminate-bridge--state 'streaming)
    (run-hook-with-args 'llminate-bridge-tool-result-hook output)
    (when llminate-bridge--response-callback
      (funcall llminate-bridge--response-callback 'tool-result output))))

(defun llminate-bridge--handle-tool-approval (event)
  "Handle a ToolApproval EVENT -- llminate wants permission."
  (setq llminate-bridge--state 'awaiting-approval)
  (run-hook-with-args 'llminate-bridge-tool-approval-hook event)
  (when llminate-bridge--response-callback
    (funcall llminate-bridge--response-callback 'tool-approval event)))

(defun llminate-bridge--handle-emacs-eval (event)
  "Handle an EmacsEval EVENT -- llminate requests Emacs function execution.
Looks up the command in the whitelist, executes if allowed, and
sends the result back via EmacsEvalResult."
  (let ((command (plist-get event :command))
        (args (plist-get event :args))
        (request-id (plist-get event :request_id)))
    (setq llminate-bridge--state 'emacs-eval)
    (run-hook-with-args 'llminate-bridge-emacs-eval-hook command args request-id)
    ;; Delegate to the command security layer
    (llminate-emacs-commands-execute
     command
     (if (and args (listp args)) args nil)
     request-id
     #'llminate-bridge--send-eval-result)))

(defun llminate-bridge--handle-error (event)
  "Handle an Error EVENT."
  (let ((msg (plist-get event :message)))
    (run-hook-with-args 'llminate-bridge-error-hook msg)
    (when llminate-bridge--response-callback
      (funcall llminate-bridge--response-callback 'error msg))
    (message "[llminate] Error: %s" msg)))

(defun llminate-bridge--handle-end (event)
  "Handle an End EVENT -- response is complete."
  (let ((reason (plist-get event :reason))
        (text llminate-bridge--accumulated-text))
    (setq llminate-bridge--state 'idle)
    (run-hook-with-args 'llminate-bridge-end-hook reason)
    (when llminate-bridge--response-callback
      (funcall llminate-bridge--response-callback 'end text))
    (setq llminate-bridge--response-callback nil)
    (setq llminate-bridge--accumulated-text "")))

(defun llminate-bridge--handle-session-resume (event)
  "Handle a SessionResume EVENT -- restore previous conversation.
Populates the chat log with the previous conversation messages
so the user can see the history when resuming a session."
  (let ((messages (plist-get event :messages)))
    (run-hook-with-args 'llminate-bridge-session-resume-hook messages)
    (message "[llminate] Resumed session with %d messages"
             (length messages))))

;;;; Sending data to llminate (stdin)

(defun llminate-bridge--send (plist)
  "Encode PLIST as JSON and write to llminate's stdin with trailing newline."
  (unless (llminate-bridge-running-p)
    (error "[llminate] Process is not running"))
  (let* ((json-encoding-pretty-print nil)
         (json-false :json-false)
         (json-null :null)
         (json-str (json-encode plist)))
    (process-send-string llminate-bridge--process
                         (concat json-str "\n"))))

(defun llminate-bridge--send-eval-result (request-id success result)
  "Send an EmacsEvalResult back to llminate.
REQUEST-ID correlates with the original EmacsEval.
SUCCESS is t or nil.  RESULT is the serialized value or error message."
  (llminate-bridge--send
   (list :type "EmacsEvalResult"
         :request_id request-id
         :success (if success t :json-false)
         :result (or result :null))))

(defun llminate-bridge-send-approval-response (request-id approved)
  "Send a ToolApprovalResponse to llminate.
REQUEST-ID correlates with the ToolApproval event.
APPROVED is t or nil."
  (llminate-bridge--send
   (list :type "ToolApprovalResponse"
         :request_id request-id
         :approved (if approved t :json-false))))

(defun llminate-bridge-send-prompt (prompt &optional callback)
  "Send PROMPT to the AI backend as a user message.
Optional CALLBACK is called with (TYPE DATA) for each event in
the response: `message', `tool-use', `tool-result', `end', `error'.

If the backend is not idle, the prompt is queued."
  (llminate-bridge-ensure-running)
  (if (eq llminate-bridge--state 'idle)
      (llminate-bridge--send-prompt-internal prompt callback)
    ;; Queue the prompt
    (push (cons prompt callback) llminate-bridge--prompt-queue)))

(defun llminate-bridge--send-prompt-internal (prompt callback)
  "Internal: dispatch PROMPT + CALLBACK to the active backend."
  (let ((desc (llminate-bridge--get-backend)))
    (funcall (plist-get desc :send-prompt-fn) prompt callback)))

(defun llminate-bridge--send-prompt-llminate (prompt callback)
  "Send PROMPT to the llminate Rust binary via stdin.  Register CALLBACK."
  (setq llminate-bridge--response-callback callback)
  (setq llminate-bridge--accumulated-text "")
  (setq llminate-bridge--state 'streaming)
  (llminate-bridge--send
   (list :type "Message"
         :role "user"
         :content prompt)))

;;;; Utility accessors

(defun llminate-bridge-state ()
  "Return the current bridge state as a symbol."
  llminate-bridge--state)

(defun llminate-bridge-session-id (&optional backend)
  "Return the session ID for BACKEND, defaulting to the active backend.
Returns nil when that backend has no session yet."
  (alist-get (or backend llminate-bridge-backend)
             llminate-bridge--session-ids))

(defun llminate-bridge-model ()
  "Return the model name reported by llminate, or nil."
  llminate-bridge--model-name)

;;;; Backend switching

(defun llminate-bridge-switch-backend (backend)
  "Switch the AI backend to BACKEND.
Stops the current backend if running, switches, and restarts.
BACKEND is a symbol matching a registered backend name."
  (interactive
   (let* ((candidates (mapcar (lambda (e)
                                (cons (plist-get (cdr e) :label) (car e)))
                              llminate-bridge--backend-registry))
          (current-label (let ((entry (assq llminate-bridge-backend
                                            llminate-bridge--backend-registry)))
                           (if entry (plist-get (cdr entry) :label)
                             (symbol-name llminate-bridge-backend))))
          (choice (completing-read
                   (format "Switch backend (current: %s): " current-label)
                   (mapcar #'car candidates) nil t)))
     (list (cdr (assoc choice candidates)))))
  (cl-block llminate-bridge-switch-backend
    (when (eq backend llminate-bridge-backend)
      (message "[llminate] Already using %s backend" backend)
      (cl-return-from llminate-bridge-switch-backend))
    (let ((was-running (llminate-bridge-running-p))
          (dir (or (llminate-bridge--context-project-dir)
                   llminate-bridge--project-dir))
          ;; Call teardown on old backend if present
          (old-desc (ignore-errors (llminate-bridge--get-backend))))
      (when (and old-desc (plist-get old-desc :teardown-fn))
        (funcall (plist-get old-desc :teardown-fn)))
      (when was-running
        (llminate-bridge-stop)
        (sit-for 0.3))
      ;; `llminate-bridge--state' is global but each backend reads it with its
      ;; own meaning: the Claude adapter treats "not stopped" as running, since
      ;; it has no long-lived process.  Carrying a stale `starting'/`idle' from
      ;; the previous backend across the switch makes the new backend look
      ;; already-running, and `llminate-bridge-start' refuses it.  A backend we
      ;; are switching away from is not running by definition.
      (setq llminate-bridge--state 'stopped)
      (setq llminate-bridge-backend backend)
      ;; Call setup on new backend if present
      (let ((new-desc (llminate-bridge--get-backend)))
        (when (plist-get new-desc :setup-fn)
          (funcall (plist-get new-desc :setup-fn))))
      (when was-running
        (llminate-bridge-start dir))
      (message "[llminate] Switched to %s backend" backend))))

;;;; Phase 5: Deep Editor Context Integration

(defun llminate-bridge--collect-editor-context ()
  "Collect rich context from the current Emacs state.
Returns a JSON-compatible alist with keys:
  current_file, cursor_line, cursor_column, visible_range,
  selection, language, diagnostics, git_status, git_branch,
  project_root, open_files, available_emacs_commands,
  active_modes, eglot_active."
  (let* ((file (buffer-file-name))
         (line (line-number-at-pos (point) t))
         (col (current-column))
         ;; Visible range
         (win (selected-window))
         ;; `line-number-at-pos' measures in the CURRENT buffer, while
         ;; `window-start'/`window-end' are positions in the WINDOW's
         ;; buffer.  When those differ -- the chat panel selected while
         ;; this runs for the prompt buffer, say -- the position is past
         ;; the end of this buffer and the whole function signals
         ;; "Args out of range", taking the prompt send down with it.
         (win (and win (eq (window-buffer win) (current-buffer)) win))
         (vis-start (when win (line-number-at-pos (window-start win) t)))
         (vis-end (when win (line-number-at-pos (window-end win t) t)))
         ;; Selection
         (selection (when (use-region-p)
                      (buffer-substring-no-properties
                       (region-beginning) (region-end))))
         ;; Language
         (language (symbol-name major-mode))
         ;; Diagnostics (flymake/eglot)
         (diagnostics (llminate-bridge--collect-diagnostics))
         ;; Git status (magit)
         (git-status (llminate-bridge--git-status))
         (git-branch (llminate-bridge--git-branch))
         ;; Project
         (proj-root (when (fboundp 'project-root)
                      (when-let* ((proj (project-current)))
                        (project-root proj))))
         ;; Open files
         (open-files (cl-remove-if
                      #'null
                      (mapcar #'buffer-file-name (buffer-list))))
         ;; Available Emacs commands
         (emacs-cmds (when (boundp 'llminate-emacs-commands--registry)
                       (mapcar #'car llminate-emacs-commands--registry)))
         ;; Active minor modes
         (active-modes (cl-remove-if-not
                        (lambda (m)
                          (and (boundp m) (symbol-value m)))
                        minor-mode-list))
         (active-mode-names (mapcar #'symbol-name
                                    (cl-subseq active-modes
                                               0 (min 30 (length active-modes)))))
         ;; Eglot active
         (eglot-active (and (fboundp 'eglot-managed-p) (eglot-managed-p))))
    `((current_file . ,(or file ""))
      (cursor_line . ,line)
      (cursor_column . ,col)
      (visible_range . ((start . ,(or vis-start 1))
                        (end . ,(or vis-end 1))))
      ,@(when selection `((selection . ,selection)))
      (language . ,language)
      (diagnostics . ,(or diagnostics []))
      (git_status . ,(or git-status ""))
      (git_branch . ,(or git-branch ""))
      (project_root . ,(or proj-root ""))
      (open_files . ,(vconcat (cl-subseq open-files
                                         0 (min 20 (length open-files)))))
      (available_emacs_commands . ,(vconcat emacs-cmds))
      (active_modes . ,(vconcat active-mode-names))
      (eglot_active . ,(if eglot-active t :json-false)))))

(defun llminate-bridge--collect-diagnostics ()
  "Collect flymake/eglot diagnostics as a vector of alists."
  (when (and (fboundp 'flymake-diagnostics)
             (bound-and-true-p flymake-mode))
    (let ((diags (flymake-diagnostics)))
      (vconcat
       (mapcar (lambda (d)
                 `((line . ,(line-number-at-pos (flymake-diagnostic-beg d)))
                   (type . ,(symbol-name (flymake-diagnostic-type d)))
                   (message . ,(flymake-diagnostic-text d))))
               (cl-subseq diags 0 (min 20 (length diags))))))))

(defun llminate-bridge--git-status ()
  "Return short git status via magit if available, else shell."
  (cond
   ((fboundp 'magit-git-lines)
    ;; `magit-git-string' returns the FIRST line only, so with magit
    ;; loaded the agent was told about one changed file no matter how
    ;; many there were.
    (condition-case nil
        (string-join (seq-take (magit-git-lines "status" "--porcelain" "--short") 20)
                     "\n")
      (error nil)))
   (t
    (condition-case nil
        (string-trim
         (shell-command-to-string "git status --porcelain --short 2>/dev/null | head -20"))
      (error nil)))))

(defun llminate-bridge--git-branch ()
  "Return the current git branch."
  (cond
   ((fboundp 'magit-get-current-branch)
    (condition-case nil
        (magit-get-current-branch)
      (error nil)))
   (t
    (condition-case nil
        (string-trim
         (shell-command-to-string "git rev-parse --abbrev-ref HEAD 2>/dev/null"))
      (error nil)))))

(defun llminate-bridge--context-system-prompt ()
  "Generate a system prompt addendum describing the Emacs environment.
Tells the AI about EmacsCommand availability and current editor state."
  (let* ((ctx (llminate-bridge--collect-editor-context))
         (json-encoding-pretty-print nil)
         (ctx-json (json-encode ctx))
         (cmds (alist-get 'available_emacs_commands ctx)))
    (format "You are running inside Emacs. You have access to the EmacsCommand tool \
which lets you call Emacs functions directly. Available commands: %s.
Current editor state: %s
Use EmacsCommand for %s, LSP operations (via eglot), \
buffer navigation, and window management instead of shelling out when possible."
            (mapconcat #'identity (append cmds nil) ", ")
            ctx-json
            (if (and (fboundp 'llminate-magit-available-p)
                     (funcall (intern "llminate-magit-available-p")))
                "git operations (via magit, which is loaded)"
              "non-git editor operations (magit is NOT available; run git in the shell)"))))

(declare-function llminate-magit-prompt-guidance "llminate-magit" ())

(defun llminate-bridge--emacsclient-instructions ()
  "Return the emacsclient instructions, with git guidance that matches reality.
Wraps `llminate-bridge--emacsclient-instructions-1', substituting the
git paragraph at call time: whether to use magit depends on whether magit
is loaded and enabled right now, not on what was true when this file was
written."
  (replace-regexp-in-string
   "@@LLMINATE-GIT-GUIDANCE@@"
   (if (fboundp 'llminate-magit-prompt-guidance)
       (llminate-magit-prompt-guidance)
     "- **Git operations**: run git in the shell.")
   (llminate-bridge--emacsclient-instructions-1)
   t t))

(defun llminate-bridge--emacsclient-instructions-1 ()
  "Build instructions telling the AI how to use emacsclient for Emacs commands.
Used when the Claude Code backend is active, since it cannot use EmacsCommand
directly.  The AI calls Emacs via its Bash tool + emacsclient -e.
Resolves the full emacsclient path and server socket at build time
so the subprocess does not depend on PATH or socket discovery."
  (let* ((cmds (when (boundp 'llminate-emacs-commands--registry)
                 (mapcar #'car llminate-emacs-commands--registry)))
         ;; Resolve full emacsclient path
         (ec-path (or (executable-find "emacsclient") "emacsclient"))
         ;; Resolve server name for -s flag
         (sock-name (or (bound-and-true-p server-name) "server"))
         ;; Build the base command with resolved paths.
         ;;
         ;; A bare socket NAME is not enough: emacsclient resolves it against
         ;; its OWN `server-socket-dir' default ($TMPDIR/emacs$UID/), and the
         ;; subprocess's $TMPDIR differs from this Emacs process's.  Pass the
         ;; absolute socket path so the far side needs no discovery.  A TCP
         ;; server has no filesystem socket at all and needs -f <auth-file>.
         (ec-cmd
          (if (bound-and-true-p server-use-tcp)
              (format "%s -f %s -e" ec-path
                      (expand-file-name sock-name
                                        (or (bound-and-true-p server-auth-dir)
                                            (locate-user-emacs-file "server/"))))
            (format "%s -s %s -e" ec-path
                    (if (bound-and-true-p server-socket-dir)
                        (expand-file-name sock-name server-socket-dir)
                      sock-name)))))
    (format "\
# IMPORTANT: Emacs IDE Integration

You are operating as an assistant inside the user's Emacs IDE.  The user \
sees your actions reflected in their editor.  You MUST prefer using Emacs \
commands via emacsclient for any operation that has an Emacs equivalent, \
so the user sees the result in their editor.

## How to call Emacs commands

Use your Bash tool with the EXACT command prefix below (path and socket \
are pre-resolved):

  %s '(llminate-emacs-commands-cli-dispatch \"COMMAND\" ARGS...)'

Return value is JSON:
  {\"success\": true, \"result\": ...}   on success
  {\"success\": false, \"error\": \"...\"}  on denial or failure

If a command is denied or fails, fall back to your standard tools \
(Bash, Read, Write, etc.).  Do NOT skip emacsclient preemptively.

## When to use emacsclient (PREFERRED)

ALWAYS prefer emacsclient for these — your standard tools are the FALLBACK:

- **Opening/navigating files**: Use `find-file` so the file opens in the \
user's editor, not just read silently.  Fall back to Read only for \
programmatic inspection where the user doesn't need to see the buffer.
@@LLMINATE-GIT-GUIDANCE@@
- **Code navigation**: Use xref-find-definitions, xref-find-references, \
eglot-find-declaration, eglot-find-implementation to jump the user's \
cursor to the right location.
- **Diagnostics**: Use flymake-diagnostics to get errors from the user's \
live session (includes unsaved changes and LSP analysis).
- **Compilation**: Use compile or recompile to trigger builds in the \
user's compilation buffer.  Fall back to Bash only if denied.
- **Queries about editor state**: Use point, line-number-at-pos, \
buffer-modified-p, default-directory, buffer-file-name, buffer-list, \
project-root to understand what the user is looking at right now.
- **Window management**: Use split-window-right, split-window-below, \
delete-other-windows, balance-windows when arranging the user's layout.

## When to use your standard tools directly

- **Read/Write/Edit**: For programmatic file modifications (the user \
asked you to edit code, not just view it)
- **Grep/Glob**: For searching across many files
- **Bash**: For shell commands with no Emacs equivalent, or as fallback \
when an emacsclient command is denied

## Whitelisted commands

File/buffer: find-file, find-file-other-window, switch-to-buffer, \
save-buffer, revert-buffer, buffer-string, buffer-file-name, \
buffer-list, goto-line, goto-char

Git (magit): magit-status, magit-stage-file, magit-unstage-file, \
magit-commit*, magit-push*, magit-pull, magit-log-current, \
magit-diff-buffer-file (diff for current file), \
magit-diff-unstaged (all unstaged changes), \
magit-diff-staged (all staged changes), \
magit-get-current-branch, magit-git-string, magit-stash*

LSP (eglot): eglot-rename*, eglot-code-actions, eglot-find-declaration, \
eglot-find-implementation, xref-find-definitions, xref-find-references, \
flymake-diagnostics, eglot-format-buffer*

Compilation: compile*, recompile, next-error, previous-error

Project: project-root, project-files, project-find-file

Window: split-window-right, split-window-below, delete-window, \
delete-other-windows, balance-windows

Queries: point, line-number-at-pos, current-column, buffer-modified-p, \
default-directory, mark, region-beginning, region-end

(* = requires user approval before executing)

## Examples

  %s '(llminate-emacs-commands-cli-dispatch \"find-file\" \"/path/to/file.rs\")'
  %s '(llminate-emacs-commands-cli-dispatch \"magit-status\")'
  %s '(llminate-emacs-commands-cli-dispatch \"goto-line\" 42)'
  %s '(llminate-emacs-commands-cli-dispatch \"magit-get-current-branch\")'
  %s '(llminate-emacs-commands-cli-dispatch \"xref-find-definitions\" \"my_function\")'
  %s '(llminate-emacs-commands-cli-dispatch \"recompile\")'
  %s '(llminate-emacs-commands-cli-dispatch \"flymake-diagnostics\")'
  %s '(llminate-emacs-commands-cli-dispatch \"project-root\")'

Full command list: %s"
            ec-cmd
            ec-cmd ec-cmd ec-cmd ec-cmd ec-cmd ec-cmd ec-cmd ec-cmd
            (mapconcat #'identity cmds ", "))))

(defun llminate-bridge-send-prompt-with-context (prompt &optional callback)
  "Send PROMPT to the backend with editor context prepended.
Uses the backend's `:enrich-fn' if provided for additional context
\(e.g., emacsclient instructions for Claude Code).
Optional CALLBACK is forwarded to `llminate-bridge-send-prompt'."
  (let* ((ctx (condition-case err
                  (llminate-bridge--collect-editor-context)
                (error
                 ;; Context is an enrichment.  Failing to gather it must
                 ;; never mean the prompt goes unsent.
                 (message "[llminate] Editor context unavailable: %s"
                          (error-message-string err))
                 nil)))
         (json-encoding-pretty-print nil)
         (ctx-str (json-encode ctx))
         (desc (llminate-bridge--get-backend))
         (enrich-fn (plist-get desc :enrich-fn))
         (extra-section (when enrich-fn (funcall enrich-fn)))
         (enriched (if extra-section
                       (format "%s\n\n[Editor Context]\n%s\n\n[User Prompt]\n%s"
                               extra-section ctx-str prompt)
                     (format "[Editor Context]\n%s\n\n[User Prompt]\n%s"
                             ctx-str prompt))))
    (llminate-bridge-send-prompt enriched callback)))

;;;; Self-registration: llminate backend

(llminate-bridge-register-backend
 '(:name           llminate
   :label          "llminate (Rust binary)"
   :prefix         "llm"
   :start-fn       llminate-bridge--start-llminate
   :stop-fn        llminate-bridge--stop-llminate
   :running-p-fn   llminate-bridge--llminate-running-p
   :send-prompt-fn llminate-bridge--send-prompt-llminate))

(provide 'llminate-bridge)

;;; llminate-bridge.el ends here
