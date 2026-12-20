;;; llminate-bridge-codex.el --- Codex CLI (OpenAI) backend adapter -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Protocol adapter for using OpenAI's Codex CLI (`codex exec --json`)
;; as the backend instead of the llminate Rust binary.
;;
;; Key differences from the Claude Code adapter:
;;   - One process per turn (not a long-lived subprocess)
;;   - Multi-turn via `codex exec resume SESSION_ID`
;;   - Prompt delivered via stdin (pipe and EOF)
;;   - NDJSON stream via `codex exec --json`
;;   - Text arrives all at once in `item.completed` (no streaming deltas)
;;   - Tool use uses `item.started`/`item.completed` lifecycle
;;   - Session ID (from thread.started event) for resume
;;   - Tool approval not available (tools execute autonomously)
;;   - EmacsEval not supported
;;
;; NDJSON event types (from codex-rs/exec/src/exec_events.rs):
;;   thread.started     -> Store thread_id, fire start-hook
;;   turn.started       -> Set state to streaming
;;   item.completed     -> agent_message: message-hook (full text)
;;                      -> command_execution: tool-result-hook
;;                      -> file_change: synthetic tool-use + tool-result
;;   item.started       -> command_execution: tool-use-hook
;;   turn.completed     -> end-hook, ready-hook, drain queue
;;   turn.failed        -> error-hook
;;   error              -> error-hook
;;
;; This module translates Codex CLI's NDJSON stream into the same
;; hooks used by `llminate-bridge.el' so all downstream modules
;; (chat, layout, approval, session) work unchanged.

;;; Code:

(declare-function llminate-bridge-process-buffer "llminate-bridge" (&optional backend))
(declare-function llminate-bridge-log-process-output "llminate-bridge" (text &optional backend))

(require 'json)
(require 'cl-lib)

;; Forward declarations -- these are defined in llminate-bridge.el and
;; accessed at runtime after it loads us.
(defvar llminate-bridge-model)
(defvar llminate-bridge-extra-args)
(defvar llminate-bridge--state)
(defvar llminate-bridge--session-id)
(declare-function llminate-bridge-set-session-id "llminate-bridge")
(defvar llminate-bridge--model-name)
(defvar llminate-bridge--accumulated-text)
(defvar llminate-bridge--response-callback)
(defvar llminate-bridge--prompt-queue)
(defvar llminate-bridge--project-dir)
(defvar llminate-bridge-debug-process-output)

(declare-function llminate-bridge-register-backend "llminate-bridge")
(declare-function llminate-bridge--emacsclient-instructions "llminate-bridge")

;; Approval UI -- used by the app-server transport to present
;; server-initiated approval requests.  Declared rather than required to
;; keep the load order free of cycles (llminate-approval requires
;; llminate-bridge, which loads the backend adapters).
(defvar llminate-approval--current)
(declare-function llminate-approval--show-request "llminate-approval")

;;;; Customization

(defcustom llminate-bridge-codex-executable "codex"
  "Path to the Codex CLI executable."
  :type 'string
  :group 'llminate-bridge)

(defcustom llminate-bridge-codex-sandbox "read-only"
  "Sandbox policy for Codex CLI shell command execution.
Set to \"danger-full-access\" if you need emacsclient to reach
the Emacs server socket (outside the workspace).

Possible values:
  \"read-only\"           - Default.  No writes allowed.
  \"workspace-write\"     - Writes inside the project only.
  \"danger-full-access\"  - No restrictions.  Required for emacsclient."
  :type '(choice (const :tag "Read-only (default)" "read-only")
                 (const :tag "Workspace write" "workspace-write")
                 (const :tag "Full access (needed for emacsclient)" "danger-full-access"))
  :group 'llminate-bridge)

;;;; Internal state

(defvar llminate-bridge-codex--process nil
  "The current per-turn Codex CLI subprocess.")

(defvar llminate-bridge-codex--session-id nil
  "Session ID persisted across turns for `codex exec resume SESSION_ID'.
Extracted from the `thread_id' field in the `thread.started' event.")

(defvar llminate-bridge-codex--line-buffer ""
  "Partial NDJSON line accumulator for the process filter.")

;;;; Process argument construction

(defun llminate-bridge-codex--build-args ()
  "Build the argument list for a Codex CLI subprocess.
The prompt is not included -- it is piped via stdin.
Resume uses `codex exec --json resume SESSION_ID' subcommand."
  (let ((args (list "exec" "--json"
                     "--sandbox" llminate-bridge-codex-sandbox)))
    ;; Model (must come before the resume subcommand)
    (when llminate-bridge-model
      (setq args (append args (list "--model" llminate-bridge-model))))
    ;; Extra args
    (when llminate-bridge-extra-args
      (setq args (append args llminate-bridge-extra-args)))
    ;; Resume previous session if we have one
    (when llminate-bridge-codex--session-id
      (setq args (append args (list "resume" llminate-bridge-codex--session-id))))
    args))

;;;; Process lifecycle

(defun llminate-bridge-codex--start (dir)
  "Initialize the Codex CLI backend for project DIR.
Does not spawn a process -- processes are per-turn."
  (setq llminate-bridge--project-dir (expand-file-name dir))
  (setq llminate-bridge-codex--line-buffer "")
  (setq llminate-bridge--accumulated-text "")
  (setq llminate-bridge--state 'idle)
  (setq llminate-bridge--prompt-queue nil)
  ;; Fire start and ready hooks immediately -- no process to wait for
  (run-hooks 'llminate-bridge-start-hook)
  (run-hooks 'llminate-bridge-ready-hook)
  (message "[codex] Backend ready (dir: %s)" dir)
  ;; Drain any queued prompts
  (when llminate-bridge--prompt-queue
    (let ((next (pop llminate-bridge--prompt-queue)))
      (llminate-bridge-codex--send-prompt (car next) (cdr next)))))

(defun llminate-bridge-codex--stop ()
  "Stop the Codex CLI backend.  Kill any running process."
  (setq llminate-bridge--state 'stopped)
  (when (and llminate-bridge-codex--process
             (process-live-p llminate-bridge-codex--process))
    (delete-process llminate-bridge-codex--process))
  (setq llminate-bridge-codex--process nil)
  ;; Preserve thread-id so it can be used on next start
  (setq llminate-bridge-codex--line-buffer "")
  (message "[codex] Stopped"))

(defun llminate-bridge-codex--running-p ()
  "Return non-nil if the Codex CLI backend is active.
The backend is \"running\" when state is not `stopped', even if
no per-turn process is currently alive."
  (not (eq llminate-bridge--state 'stopped)))

;;;; Sending prompts (spawns a per-turn process)

(defun llminate-bridge-codex--send-prompt (prompt callback)
  "Spawn a Codex CLI process for PROMPT.  Register CALLBACK.
If a process is still running, queue the prompt.
The prompt is piped via stdin then EOF is sent."
  (cl-block llminate-bridge-codex--send-prompt
    ;; If a turn is still in progress, queue and bail
    (when (and llminate-bridge-codex--process
               (process-live-p llminate-bridge-codex--process))
      (push (cons prompt callback) llminate-bridge--prompt-queue)
      (cl-return-from llminate-bridge-codex--send-prompt))
    ;; Set up state
    (setq llminate-bridge--response-callback callback)
    (setq llminate-bridge--accumulated-text "")
    (setq llminate-bridge--state 'streaming)
    (setq llminate-bridge-codex--line-buffer "")
    ;; Build process
    (let* ((default-directory (or llminate-bridge--project-dir default-directory))
           (args (llminate-bridge-codex--build-args)))
      (setq llminate-bridge-codex--process
            (make-process
             :name "codex-cli"
             :buffer (llminate-bridge-process-buffer 'codex-cli)
             :command (cons llminate-bridge-codex-executable args)
             :connection-type 'pipe
             :coding 'utf-8
             :noquery t
             :filter #'llminate-bridge-codex--process-filter
             :sentinel #'llminate-bridge-codex--process-sentinel))
      ;; Pipe the prompt to stdin then close it
      (process-send-string llminate-bridge-codex--process prompt)
      (process-send-string llminate-bridge-codex--process "\n")
      (process-send-eof llminate-bridge-codex--process))))

;;;; Process filter (NDJSON parsing)

(defun llminate-bridge-codex--process-filter (_proc output)
  "Accumulate OUTPUT from PROC and dispatch complete NDJSON lines."
  ;; Debug: optionally write raw output
;; Always keep the raw traffic, capped by `llminate-bridge-process-log-max'.
  ;; The process buffer is the read-only log buffer, so a bare `insert'
  ;; here signalled "Buffer is read-only" from inside the filter.
  (llminate-bridge-log-process-output output 'codex-cli)
  ;; Accumulate
  (setq llminate-bridge-codex--line-buffer
        (concat llminate-bridge-codex--line-buffer output))
  ;; Scan for complete lines
  (let ((buf llminate-bridge-codex--line-buffer)
        (start 0)
        nl)
    (while (setq nl (string-search "\n" buf start))
      (when (> nl start)
        (llminate-bridge-codex--handle-line (substring buf start nl)))
      (setq start (1+ nl)))
    (setq llminate-bridge-codex--line-buffer
          (if (= start 0) buf (substring buf start)))))

(defun llminate-bridge-codex--handle-line (line)
  "Parse a single NDJSON LINE and dispatch to the appropriate handler.
Non-JSON lines (e.g. Rust tracing output) are silently skipped."
  ;; Skip blank lines and lines that don't start with '{' -- these are
  ;; Rust tracing/debug log lines, not NDJSON events.
  (let ((trimmed (string-trim-left line)))
    (unless (or (string-empty-p trimmed)
                (not (eq (aref trimmed 0) ?{)))
      (condition-case err
          (let* ((event (json-parse-string trimmed
                                           :object-type 'plist
                                           :array-type 'list
                                           :null-object nil
                                           :false-object nil))
                 (event-type (plist-get event :type)))
            (cond
             ((string= event-type "thread.started")
              (llminate-bridge-codex--handle-thread-started event))
             ((string= event-type "turn.started")
              (llminate-bridge-codex--handle-turn-started event))
             ((string= event-type "item.started")
              (llminate-bridge-codex--handle-item-started event))
             ((string= event-type "item.completed")
              (llminate-bridge-codex--handle-item-completed event))
             ((string= event-type "turn.completed")
              (llminate-bridge-codex--handle-turn-completed event))
             ((string= event-type "turn.failed")
              (llminate-bridge-codex--handle-turn-failed event))
             ((string= event-type "error")
              (llminate-bridge-codex--handle-error event))
             ;; Log unhandled types for debugging
             (t
              (when llminate-bridge-debug-process-output
                (message "[codex] Unhandled event type: %s" event-type)))))
        ((json-parse-error error)
         (when llminate-bridge-debug-process-output
           (message "[codex] JSON parse error: %s (line: %.80s)"
                    (error-message-string err) trimmed)))))))

;;;; Event handlers

(defun llminate-bridge-codex--handle-thread-started (event)
  "Handle a `thread.started' EVENT from Codex CLI.
Extracts thread_id and stores it for multi-turn continuation.
Fires `llminate-bridge-start-hook'."
  (let ((thread-id (plist-get event :thread_id)))
    (when thread-id
      (setq llminate-bridge-codex--session-id thread-id)
      ;; Map thread-id to session-id for bridge compatibility
      (llminate-bridge-set-session-id thread-id 'codex-cli))
    (run-hooks 'llminate-bridge-start-hook)
    (message "[codex] Thread started: %s" (or thread-id "?"))))

(defun llminate-bridge-codex--handle-turn-started (_event)
  "Handle a `turn.started' EVENT from Codex CLI.
Sets state to streaming to indicate the model is generating a response."
  (setq llminate-bridge--state 'streaming))

(defun llminate-bridge-codex--handle-item-started (event)
  "Handle an `item.started' EVENT from Codex CLI.
For command_execution items, fires `llminate-bridge-tool-use-hook'
with the command information."
  (let* ((item (plist-get event :item))
         (item-type (when item (plist-get item :type))))
    (when (and item-type (string= item-type "command_execution"))
      (setq llminate-bridge--state 'tool-executing)
      ;; Extract command info for the tool-use hook
      ;; Codex provides the command in item.call_id or item.command
      (let ((call-id (plist-get item :call_id))
            (command (plist-get item :command)))
        ;; Fire tool-use hook with available command info
        ;; Use command if available, otherwise call_id as the tool name
        (let ((tool-name (or command call-id "command_execution"))
              (tool-input (when command (list :command command))))
          (run-hook-with-args 'llminate-bridge-tool-use-hook
                              tool-name tool-input)
          (when llminate-bridge--response-callback
            (funcall llminate-bridge--response-callback
                     'tool-use (list :name tool-name :input tool-input))))))))

(defun llminate-bridge-codex--handle-item-completed (event)
  "Handle an `item.completed' EVENT from Codex CLI.
Dispatches based on the nested item type:
  - agent_message: fire message-hook with full text
  - command_execution: fire tool-result-hook with output
  - file_change: fire synthetic tool-use + tool-result with file paths"
  (let* ((item (plist-get event :item))
         (item-type (when item (plist-get item :type))))
    (cond
     ;; Agent message -- text arrives all at once (not streamed)
     ((and item-type (string= item-type "agent_message"))
      (llminate-bridge-codex--handle-agent-message item))
     ;; Command execution completed -- has aggregated output
     ((and item-type (string= item-type "command_execution"))
      (llminate-bridge-codex--handle-command-execution-completed item))
     ;; File change -- synthetic tool-use + tool-result
     ((and item-type (string= item-type "file_change"))
      (llminate-bridge-codex--handle-file-change item))
     ;; Unknown item type
     (t
      (when llminate-bridge-debug-process-output
        (message "[codex] Unhandled item.completed type: %s" item-type))))))

(defun llminate-bridge-codex--handle-agent-message (item)
  "Handle an agent_message ITEM from Codex CLI.
The text is in item.text (a plain string).
Text arrives all at once, not streamed."
  (let ((text (plist-get item :text)))
    (when (and text (stringp text) (not (string-empty-p text)))
      ;; Accumulate
      (setq llminate-bridge--accumulated-text
            (concat llminate-bridge--accumulated-text text))
      (setq llminate-bridge--state 'streaming)
      ;; Fire message hook
      (run-hook-with-args 'llminate-bridge-message-hook "assistant" text)
      ;; Fire callback
      (when llminate-bridge--response-callback
        (funcall llminate-bridge--response-callback 'message text)))))

(defun llminate-bridge-codex--handle-command-execution-completed (item)
  "Handle a completed command_execution ITEM from Codex CLI.
Fires `llminate-bridge-tool-result-hook' with the aggregated output."
  (let ((output (plist-get item :aggregated_output))
        (call-id (plist-get item :call_id))
        (command (plist-get item :command))
        (exit-code (plist-get item :exit_code)))
    ;; Build the result text from available fields
    (let ((result-text (cond
                         ;; Use aggregated_output if available
                         ((and output (stringp output) (not (string-empty-p output)))
                          output)
                         ;; Synthesize from exit code and command
                         ((and exit-code command)
                          (format "(command %s exited with code %s)"
                                  command exit-code))
                         ((and exit-code call-id)
                          (format "(command %s exited with code %s)"
                                  call-id exit-code))
                         (t "(tool executed by Codex CLI)"))))
      (setq llminate-bridge--state 'streaming)
      (run-hook-with-args 'llminate-bridge-tool-result-hook result-text)
      (when llminate-bridge--response-callback
        (funcall llminate-bridge--response-callback 'tool-result result-text)))))

(defun llminate-bridge-codex--handle-file-change (item)
  "Handle a file_change ITEM from Codex CLI.
Fires a synthetic `llminate-bridge-tool-use-hook' followed by
`llminate-bridge-tool-result-hook' with the changed file paths."
  (let ((file-path (plist-get item :file_path))
        (change-type (plist-get item :change_type))
        (additions (plist-get item :additions))
        (deletions (plist-get item :deletions)))
    ;; Fire synthetic tool-use hook for the file change
    (let ((tool-name "file_change")
          (tool-input (list :file_path (or file-path "unknown")
                            :change_type (or change-type "modified"))))
      (setq llminate-bridge--state 'tool-executing)
      (run-hook-with-args 'llminate-bridge-tool-use-hook tool-name tool-input)
      (when llminate-bridge--response-callback
        (funcall llminate-bridge--response-callback
                 'tool-use (list :name tool-name :input tool-input))))
    ;; Fire synthetic tool-result with the change summary
    (let ((result-text (format "%s: %s%s"
                               (or change-type "modified")
                               (or file-path "unknown file")
                               (if (or additions deletions)
                                   (format " (+%s/-%s)"
                                           (or additions 0)
                                           (or deletions 0))
                                 ""))))
      (setq llminate-bridge--state 'streaming)
      (run-hook-with-args 'llminate-bridge-tool-result-hook result-text)
      (when llminate-bridge--response-callback
        (funcall llminate-bridge--response-callback 'tool-result result-text)))))

(defun llminate-bridge-codex--handle-turn-completed (_event)
  "Handle a `turn.completed' EVENT from Codex CLI.
Fires end-hook, transitions to idle, fires ready-hook, and drains
the prompt queue."
  (let ((text llminate-bridge--accumulated-text))
    ;; End hook
    (run-hook-with-args 'llminate-bridge-end-hook "complete")
    (when llminate-bridge--response-callback
      (funcall llminate-bridge--response-callback 'end text))
    (setq llminate-bridge--response-callback nil)
    (setq llminate-bridge--accumulated-text "")
    (setq llminate-bridge--state 'idle)
    ;; Ready hook -- idle between turns
    (run-hooks 'llminate-bridge-ready-hook)
    ;; Drain queued prompts
    (when llminate-bridge--prompt-queue
      (let ((next (pop llminate-bridge--prompt-queue)))
        (llminate-bridge-codex--send-prompt (car next) (cdr next))))))

(defun llminate-bridge-codex--handle-turn-failed (event)
  "Handle a `turn.failed' EVENT from Codex CLI.
Fires error-hook with the error message, then transitions to idle."
  (let ((error-msg (or (plist-get event :message)
                       (plist-get event :error)
                       "Turn failed (unknown reason)")))
    ;; Extract message from plist if error is an object
    (when (and (listp error-msg) (plist-get error-msg :message))
      (setq error-msg (plist-get error-msg :message)))
    (let ((msg (if (stringp error-msg) error-msg
                 (format "%s" error-msg))))
      (run-hook-with-args 'llminate-bridge-error-hook msg)
      (when llminate-bridge--response-callback
        (funcall llminate-bridge--response-callback 'error msg))
      (setq llminate-bridge--response-callback nil)
      (setq llminate-bridge--accumulated-text "")
      (setq llminate-bridge--state 'idle)
      (run-hooks 'llminate-bridge-ready-hook)
      ;; Drain queue
      (when llminate-bridge--prompt-queue
        (let ((next (pop llminate-bridge--prompt-queue)))
          (llminate-bridge-codex--send-prompt (car next) (cdr next)))))))

(defun llminate-bridge-codex--handle-error (event)
  "Handle a top-level `error' EVENT from Codex CLI.
Fires error-hook with the error message."
  (let ((msg (or (plist-get event :message)
                 (plist-get event :error)
                 "Unknown error")))
    ;; Extract message from plist if error is an object
    (when (and (listp msg) (plist-get msg :message))
      (setq msg (plist-get msg :message)))
    (let ((error-text (if (stringp msg) msg (format "%s" msg))))
      (run-hook-with-args 'llminate-bridge-error-hook error-text)
      (when llminate-bridge--response-callback
        (funcall llminate-bridge--response-callback 'error error-text))
      (message "[codex] Error: %s" error-text))))

;;;; Process sentinel

(defun llminate-bridge-codex--process-sentinel (proc event)
  "Handle process state changes for PROC (Codex CLI per-turn process).
EVENT describes the change.

Same three duties as the Claude adapter's sentinel, for the same
reasons: flush the line buffer, because the filter dispatches only
newline-terminated lines and a final `turn.completed' without its newline
would otherwise be lost with the end of the turn; close a turn still in
flight, or the bridge stays `streaming' and refuses to start again; and
call a clean exit a clean exit -- a per-turn process reaching exit 0 is
how every normal turn ends."
  (let ((status (process-status proc))
        (code (process-exit-status proc)))
    (unless (eq status 'run)
      (let ((tail (string-trim (or llminate-bridge-codex--line-buffer ""))))
        (setq llminate-bridge-codex--line-buffer "")
        (unless (string-empty-p tail)
          (llminate-bridge-codex--handle-line tail)))
      (setq llminate-bridge-codex--process nil)
      (when (memq llminate-bridge--state '(streaming tool-executing))
        (let* ((clean (and (eq status 'exit) (eq code 0)))
               (msg (unless clean
                      (format "Codex CLI process exited unexpectedly: %s"
                              (string-trim event))))
               (callback llminate-bridge--response-callback)
               (text llminate-bridge--accumulated-text))
          (setq llminate-bridge--response-callback nil)
          (setq llminate-bridge--state 'idle)
          (if msg
              (progn
                (run-hook-with-args 'llminate-bridge-error-hook msg)
                (when callback (funcall callback 'error msg)))
            (run-hook-with-args 'llminate-bridge-end-hook "complete")
            (when callback (funcall callback 'end text)))
          (setq llminate-bridge--accumulated-text "")
          (run-hooks 'llminate-bridge-ready-hook)
          (when llminate-bridge--prompt-queue
            (let ((next (pop llminate-bridge--prompt-queue)))
              (llminate-bridge-codex--send-prompt
               (car next) (cdr next)))))))))

;;;; Setup (runs when backend is activated)

(defun llminate-bridge-codex--setup ()
  "Prompt the user to choose a sandbox level for Codex CLI.
Only `danger-full-access' allows emacsclient to reach the Emacs
server socket (which lives outside the workspace)."
  (let ((choice (completing-read
                 "Codex sandbox policy (full-access needed for Emacs commands): "
                 '("read-only" "workspace-write" "danger-full-access")
                 nil t nil nil llminate-bridge-codex-sandbox)))
    (setq llminate-bridge-codex-sandbox choice)
    (message "[codex] Sandbox policy: %s" choice)
    ;; Start Emacs server if full-access chosen (emacsclient needs it)
    (when (string= choice "danger-full-access")
      (unless (and (fboundp 'server-running-p) (server-running-p))
        (server-start)
        (message "[codex] Emacs server started for emacsclient access")))))

;;;; Resume

(defun llminate-bridge-codex--resume (session-id dir)
  "Resume a Codex session identified by SESSION-ID in DIR.
Sets the session ID so that `build-args' emits `resume SESSION-ID',
then starts the backend."
  (setq llminate-bridge-codex--session-id session-id)
  (llminate-bridge-codex--start dir))

;;;; ====================================================================
;;;; App-server transport (JSON-RPC 2.0 over stdio)
;;;; ====================================================================
;;
;; `codex exec --json' is a one-way stream: --json is documented as "Print
;; events to stdout as JSONL", stdin carries only the prompt, and `codex
;; exec' has no --ask-for-approval flag at all.  So the exec transport
;; cannot ask the user anything; it can only run under whatever --sandbox
;; policy it was given.  That is why tool approvals never reached Emacs.
;;
;; `codex app-server' is the protocol surface OpenAI's own editor
;; integrations use.  It speaks JSON-RPC 2.0 over stdio and issues
;; SERVER-INITIATED requests for approvals, which the host answers:
;;
;;   item/commandExecution/requestApproval
;;   item/fileChange/requestApproval
;;   item/permissions/requestApproval
;;   item/tool/requestUserInput
;;   mcpServer/elicitation/request
;;   execCommandApproval, applyPatchApproval        (legacy v1 names)
;;
;; `ApprovalsReviewer' defaults to `user', so with an approvalPolicy that
;; asks, these arrive here and we route them to `llminate-approval'.
;; Responses are plain JSON-RPC replies, so nothing blocks: this reuses the
;; same asynchronous :send-fn pattern as the `emacs-command' approval type.
;;
;; This transport also gives real streaming (`item/agentMessage/delta'),
;; which the exec transport could not do.

(defcustom llminate-bridge-codex-transport 'app-server
  "Transport used to drive the Codex CLI.

`app-server' speaks JSON-RPC over stdio to `codex app-server'.  It is the
only transport that can route tool approvals to the Emacs approval UI, and
it streams assistant text incrementally.  Note that `codex app-server' is
marked experimental by upstream.

`exec' runs `codex exec --json' once per turn.  It is simpler and
long-standing, but it CANNOT prompt for approvals -- commands either run
under the configured sandbox or fail -- and assistant text arrives in one
block rather than streaming."
  :type '(choice (const :tag "app-server (JSON-RPC; supports approvals)" app-server)
                 (const :tag "exec (one-way; no approvals)" exec))
  :group 'llminate-bridge)

(defcustom llminate-bridge-codex-approval-policy "on-request"
  "Approval policy requested when starting an app-server thread.

Only meaningful with `app-server' transport.  `never' suppresses approval
requests entirely, so the approval UI will never appear."
  :type '(choice (const :tag "On request (model decides when to ask)" "on-request")
                 (const :tag "Untrusted (ask for anything untrusted)" "untrusted")
                 (const :tag "Never ask" "never"))
  :group 'llminate-bridge)

;;;; App-server internal state

(defvar llminate-bridge-codex--as-process nil
  "Long-lived `codex app-server' process, or nil.")

(defvar llminate-bridge-codex--as-line-buffer ""
  "Partial JSON-RPC line accumulator.")

(defvar llminate-bridge-codex--as-next-id 0
  "Counter for client-initiated JSON-RPC request ids.")

(defvar llminate-bridge-codex--as-pending nil
  "Hash table mapping outbound request id -> response callback.")

(defvar llminate-bridge-codex--as-thread-id nil
  "Current app-server thread id, used for `turn/start'.")

(defvar llminate-bridge-codex--as-turn-id nil
  "Current app-server turn id, used for `turn/interrupt'.")

(defvar llminate-bridge-codex--as-resume-id nil
  "Thread id to resume on next start, or nil to start fresh.")

(defconst llminate-bridge-codex--as-client-version "0.1.0"
  "Version reported to the app server in the `initialize' handshake.
`InitializeParams' requires `clientInfo' with both `name' and `version'.")

;;;; JSON-RPC framing

(defun llminate-bridge-codex--as-write (obj)
  "Serialize OBJ as a single JSON line and send it to the app server."
  (when (and llminate-bridge-codex--as-process
             (process-live-p llminate-bridge-codex--as-process))
    (let ((line (concat (json-encode obj) "\n")))
      (when llminate-bridge-debug-process-output
        (message "[codex] -> %.200s" line))
      (process-send-string llminate-bridge-codex--as-process line))))

(defun llminate-bridge-codex--as-request (method params &optional callback)
  "Send a JSON-RPC request for METHOD with PARAMS.
CALLBACK, if given, is called with the `result' plist on success or nil on
error."
  (let ((id (setq llminate-bridge-codex--as-next-id
                  (1+ llminate-bridge-codex--as-next-id))))
    (when callback
      (puthash id callback llminate-bridge-codex--as-pending))
    (llminate-bridge-codex--as-write
     (list :jsonrpc "2.0" :id id :method method :params (or params #s(hash-table))))
    id))

(defun llminate-bridge-codex--as-reply (id result)
  "Reply to server-initiated request ID with RESULT."
  (llminate-bridge-codex--as-write
   (list :jsonrpc "2.0" :id id :result result)))

(defun llminate-bridge-codex--as-reply-error (id message)
  "Reply to server-initiated request ID with an error MESSAGE."
  (llminate-bridge-codex--as-write
   (list :jsonrpc "2.0" :id id
         :error (list :code -32603 :message message))))

;;;; Reader

(defun llminate-bridge-codex--as-filter (_proc output)
  "Accumulate OUTPUT from PROC and dispatch complete JSON-RPC lines."
;; Always keep the raw traffic, capped by `llminate-bridge-process-log-max'.
  ;; The process buffer is the read-only log buffer, so a bare `insert'
  ;; here signalled "Buffer is read-only" from inside the filter.
  (llminate-bridge-log-process-output output 'codex-cli)
  (setq llminate-bridge-codex--as-line-buffer
        (concat llminate-bridge-codex--as-line-buffer output))
  (let ((buf llminate-bridge-codex--as-line-buffer)
        (start 0)
        nl)
    (while (setq nl (string-search "\n" buf start))
      (when (> nl start)
        (llminate-bridge-codex--as-handle-line (substring buf start nl)))
      (setq start (1+ nl)))
    (setq llminate-bridge-codex--as-line-buffer
          (if (= start 0) buf (substring buf start)))))

(defun llminate-bridge-codex--as-handle-line (line)
  "Parse one JSON-RPC LINE and dispatch it.
Non-JSON lines (tracing output) are skipped."
  (let ((trimmed (string-trim-left line)))
    (unless (or (string-empty-p trimmed)
                (not (eq (aref trimmed 0) ?{)))
      (condition-case err
          (llminate-bridge-codex--as-dispatch
           (json-parse-string trimmed
                              :object-type 'plist
                              :array-type 'list
                              :null-object nil
                              :false-object nil))
        ((json-parse-error error)
         (when llminate-bridge-debug-process-output
           (message "[codex] JSON-RPC parse error: %s (%.80s)"
                    (error-message-string err) trimmed)))))))

(defun llminate-bridge-codex--as-dispatch (msg)
  "Route a decoded JSON-RPC MSG.
A message with `method' and `id' is a server request we must answer; with
`method' alone it is a notification; otherwise it is a reply to one of our
requests."
  (let ((id     (plist-get msg :id))
        (method (plist-get msg :method)))
    (cond
     ((and method id) (llminate-bridge-codex--as-server-request id method
                                                                (plist-get msg :params)))
     (method          (llminate-bridge-codex--as-notification method
                                                              (plist-get msg :params)))
     (id
      (let ((cb (gethash id llminate-bridge-codex--as-pending)))
        (remhash id llminate-bridge-codex--as-pending)
        (cond
         ((plist-get msg :error)
          (let ((emsg (or (plist-get (plist-get msg :error) :message)
                          "unknown error")))
            (if cb
                ;; The caller decides whether this is fatal.  Some errors
                ;; are expected and recoverable (a stale thread/resume),
                ;; so do not report them to the user from here.
                (progn
                  (when llminate-bridge-debug-process-output
                    (message "[codex] request %s failed: %s" id emsg))
                  (funcall cb nil))
              ;; Requests without a specific callback (notably turn/start)
              ;; previously only logged here.  That left the chat waiting in
              ;; `streaming' forever after any RPC error such as a malformed
              ;; request or a rejected model/turn: the user saw no reply.
              ;; Route the failure through the normal error hook and wake
              ;; the response callback so the UI shows it and returns idle.
              (run-hook-with-args 'llminate-bridge-error-hook emsg)
              (when llminate-bridge--response-callback
                (funcall llminate-bridge--response-callback 'error emsg)
                (setq llminate-bridge--response-callback nil)
                (setq llminate-bridge--accumulated-text "")
                (setq llminate-bridge--state 'idle)
                (run-hooks 'llminate-bridge-ready-hook)))))
         (cb (funcall cb (plist-get msg :result)))))))))

;;;; Notifications -> llminate hooks

(defconst llminate-bridge-codex--as-non-tool-item-types
  '("userMessage" "agentMessage" "reasoning")
  "App-server item types that are prose, not tool activity.")

(defun llminate-bridge-codex--as-notification (method params)
  "Translate app-server notification METHOD/PARAMS into llminate hooks."
  (pcase method
    ("thread/started"
     ;; codex 0.174 nests the id: params.thread.id.  Earlier builds sent a
     ;; flat params.threadId.  Reading only the flat form meant the id was
     ;; never captured from this notification -- it only ever arrived via
     ;; the thread/start reply, and a lost or late reply left no id at all.
     (let ((tid (or (plist-get (plist-get params :thread) :id)
                    (plist-get params :threadId))))
       (when tid
         (setq llminate-bridge-codex--as-thread-id tid)
         (llminate-bridge-set-session-id tid 'codex-cli))
       (run-hooks 'llminate-bridge-start-hook)))
    ("turn/started"
     ;; Same nesting: params.turn.id, with params.turnId as the old form.
     (setq llminate-bridge-codex--as-turn-id
           (or (plist-get (plist-get params :turn) :id)
               (plist-get params :turnId)))
     (setq llminate-bridge--state 'streaming))
    ;; Real incremental text -- the exec transport could not do this.
    ("item/agentMessage/delta"
     (let ((delta (plist-get params :delta)))
       (when (and delta (stringp delta) (not (string-empty-p delta)))
         (setq llminate-bridge--accumulated-text
               (concat llminate-bridge--accumulated-text delta))
         (setq llminate-bridge--state 'streaming)
         (run-hook-with-args 'llminate-bridge-message-hook "assistant" delta)
         (when llminate-bridge--response-callback
           (funcall llminate-bridge--response-callback 'message delta)))))
    ("item/started"
     (let* ((item (plist-get params :item))
            (type (and item (plist-get item :type))))
       ;; Codex emits `item/started' for the echoed user prompt and for the
       ;; assistant message too.  Those are not tool calls; forwarding them
       ;; as tool-use events painted "[Tool] userMessage" entries into the
       ;; chat before every reply.
       (unless (member type llminate-bridge-codex--as-non-tool-item-types)
         (setq llminate-bridge--state 'tool-executing)
         (run-hook-with-args 'llminate-bridge-tool-use-hook
                             (or type "tool") item)
         (when llminate-bridge--response-callback
           (funcall llminate-bridge--response-callback
                    'tool-use (list :name (or type "tool") :input item))))))
    ("item/completed"
     (llminate-bridge-codex--as-item-completed (plist-get params :item)))
    ((or "item/commandExecution/outputDelta" "item/fileChange/outputDelta")
     (let ((chunk (plist-get params :delta)))
       (when (and chunk (stringp chunk))
         (run-hook-with-args 'llminate-bridge-tool-result-hook chunk))))
    ("turn/completed"
     (llminate-bridge-codex--as-turn-completed))
    ("error"
     (let ((m (or (plist-get params :message) "Unknown error")))
       (run-hook-with-args 'llminate-bridge-error-hook m)
       (when llminate-bridge--response-callback
         (funcall llminate-bridge--response-callback 'error m))))
    (_
     (when llminate-bridge-debug-process-output
       (message "[codex] unhandled notification: %s" method)))))

(defun llminate-bridge-codex--as-item-completed (item)
  "Handle a completed ITEM notification."
  (let ((type (and item (plist-get item :type))))
    (pcase type
      ;; Text already arrived via deltas; do not duplicate it.
      ((or "userMessage" "agentMessage" "reasoning") nil)
      (_
       (setq llminate-bridge--state 'streaming)
       (let ((text (or (plist-get item :aggregatedOutput)
                       (plist-get item :output)
                       (format "(%s completed)" (or type "tool")))))
         (run-hook-with-args 'llminate-bridge-tool-result-hook
                             (if (stringp text) text (format "%S" text)))
         (when llminate-bridge--response-callback
           (funcall llminate-bridge--response-callback 'tool-result text)))))))

(defun llminate-bridge-codex--as-turn-completed ()
  "Finish a turn: fire end/ready hooks and drain the prompt queue."
  (let ((text llminate-bridge--accumulated-text))
    (run-hook-with-args 'llminate-bridge-end-hook "complete")
    (when llminate-bridge--response-callback
      (funcall llminate-bridge--response-callback 'end text)))
  (setq llminate-bridge--response-callback nil)
  (setq llminate-bridge--accumulated-text "")
  (setq llminate-bridge-codex--as-turn-id nil)
  (setq llminate-bridge--state 'idle)
  (run-hooks 'llminate-bridge-ready-hook)
  (when llminate-bridge--prompt-queue
    (let ((next (pop llminate-bridge--prompt-queue)))
      (llminate-bridge-codex--as-send-prompt (car next) (cdr next)))))

;;;; Server-initiated requests (approvals)

(defconst llminate-bridge-codex--as-approval-methods
  '("item/commandExecution/requestApproval"
    "item/fileChange/requestApproval"
    "item/permissions/requestApproval"
    "item/tool/requestUserInput"
    "mcpServer/elicitation/request"
    ;; Legacy v1 method names, still present in the protocol schema.
    "execCommandApproval"
    "applyPatchApproval")
  "App-server methods that ask the host for an approval decision.")

(defun llminate-bridge-codex--as-server-request (id method params)
  "Answer a server-initiated request ID for METHOD with PARAMS."
  (if (member method llminate-bridge-codex--as-approval-methods)
      (llminate-bridge-codex--as-approval id method params)
    ;; Anything else: decline explicitly rather than hang the server.
    (llminate-bridge-codex--as-reply-error
     id (format "llminate does not implement '%s'" method))))

(defun llminate-bridge-codex--as-approval (id method params)
  "Route approval request ID (METHOD/PARAMS) to the Emacs approval UI.
Presents the request through `llminate-approval', which replies
asynchronously via the `:send-fn' stored in the request context."
  (let* ((cmd  (plist-get params :command))
         (tool (pcase method
                 ("item/commandExecution/requestApproval" "Bash")
                 ("execCommandApproval"                   "Bash")
                 ("item/fileChange/requestApproval"       "Edit")
                 ("applyPatchApproval"                    "Edit")
                 (_                                        method)))
         (input (list :command (if (listp cmd)
                                   (mapconcat #'identity cmd " ")
                                 cmd)
                      :cwd       (plist-get params :cwd)
                      :file_path (plist-get params :path)
                      :changes   (plist-get params :changes)
                      :reason    (plist-get params :reason)))
         (desc (or (plist-get params :reason)
                   (format "Codex requests approval (%s)" method))))
    (setq llminate-approval--current
          (list :type      'codex
                :tool-name tool
                :description desc
                :input     input
                :request-id id
                :send-fn   #'llminate-bridge-codex--as-approval-reply))
    (llminate-approval--show-request tool input desc)))

(defun llminate-bridge-codex--as-approval-reply (id decision)
  "Reply to approval request ID with DECISION.
DECISION is one of the symbols `approved', `approved-for-session',
`denied', or `abort', mapped onto the protocol's ReviewDecision."
  (llminate-bridge-codex--as-reply
   id
   (list :decision
         (pcase decision
           ('approved             "approved")
           ('approved-for-session "approved_for_session")
           ('abort                "abort")
           ;; `denied' is an object carrying the rejection text.
           (_ (list :denied (list :rejection "Denied in Emacs")))))))

;;;; App-server lifecycle

(defun llminate-bridge-codex--as-start (dir)
  "Start `codex app-server' for project DIR and open a thread."
  (setq llminate-bridge--project-dir (expand-file-name dir))
  (setq llminate-bridge-codex--as-line-buffer "")
  (setq llminate-bridge-codex--as-next-id 0)
  (setq llminate-bridge-codex--as-pending (make-hash-table :test 'eql))
  (setq llminate-bridge--accumulated-text "")
  (setq llminate-bridge--prompt-queue nil)
  (setq llminate-bridge--state 'starting)
  (let ((default-directory llminate-bridge--project-dir))
    (setq llminate-bridge-codex--as-process
          (make-process
           :name "codex-app-server"
           :buffer (llminate-bridge-process-buffer 'codex-cli)
           :command (list llminate-bridge-codex-executable "app-server" "--stdio")
           :connection-type 'pipe
           :coding 'utf-8
           :noquery t
           :filter #'llminate-bridge-codex--as-filter
           :sentinel #'llminate-bridge-codex--as-sentinel)))
  ;; The app server requires an `initialize' handshake before any thread
  ;; request.  Sending `thread/start' first is rejected, so the thread is
  ;; opened from the initialize reply.
  (llminate-bridge-codex--as-request
   "initialize"
   (list :clientInfo (list :name "llminate-emacs"
                           :title "llminate (Emacs)"
                           :version llminate-bridge-codex--as-client-version))
   #'llminate-bridge-codex--as-initialized)
  (message "[codex] app-server starting (dir: %s)" dir))

(defun llminate-bridge-codex--as-initialized (result)
  "Open a thread once the `initialize' handshake replies with RESULT."
  (if (null result)
      (progn
        (setq llminate-bridge--state 'stopped)
        (run-hook-with-args 'llminate-bridge-error-hook
                            "codex app-server rejected initialize"))
    (let ((params (list :cwd llminate-bridge--project-dir
                        :approvalPolicy llminate-bridge-codex-approval-policy
                        :sandbox llminate-bridge-codex-sandbox)))
      (when llminate-bridge-model
        (setq params (plist-put params :model llminate-bridge-model)))
      (if llminate-bridge-codex--as-resume-id
          ;; A resume can legitimately fail -- the rollout for a thread id
          ;; we remembered may be gone ("no rollout found for thread id
          ;; ..."), e.g. after an ephemeral session or a thread created by
          ;; the exec transport.  Fall back to a fresh thread instead of
          ;; leaving the backend dead, which looks to the user like the
          ;; backend silently did nothing.
          (llminate-bridge-codex--as-request
           "thread/resume"
           (plist-put (copy-sequence params)
                      :threadId llminate-bridge-codex--as-resume-id)
           (lambda (result)
             (if result
                 (llminate-bridge-codex--as-thread-ready result)
               (message "[codex] resume of %s failed; starting a new thread"
                        llminate-bridge-codex--as-resume-id)
               (setq llminate-bridge-codex--as-resume-id nil)
               (setq llminate-bridge-codex--as-thread-id nil)
               (llminate-bridge-codex--as-request
                "thread/start" params
                #'llminate-bridge-codex--as-thread-ready))))
        (llminate-bridge-codex--as-request
         "thread/start" params #'llminate-bridge-codex--as-thread-ready)))))

(defun llminate-bridge-codex--as-thread-ready (result)
  "Handle the reply to `thread/start' or `thread/resume'.
RESULT carries the thread object, whose `id' is the thread id."
  (if (null result)
      (progn
        (setq llminate-bridge--state 'stopped)
        (run-hook-with-args 'llminate-bridge-error-hook
                            "codex app-server failed to open a thread"))
    ;; ThreadStartResponse requires `thread'; `threadId' is the older
    ;; v1-style shape, kept as a fallback.
    (let ((tid (or (plist-get (plist-get result :thread) :id)
                   (plist-get result :threadId))))
      (setq llminate-bridge-codex--as-thread-id tid)
      (llminate-bridge-set-session-id tid 'codex-cli)
      (setq llminate-bridge-codex--as-resume-id nil)
      (setq llminate-bridge--state 'idle)
      (run-hooks 'llminate-bridge-ready-hook)
      (message "[codex] thread ready: %s" (or tid "?"))
      (when llminate-bridge--prompt-queue
        (let ((next (pop llminate-bridge--prompt-queue)))
          (llminate-bridge-codex--as-send-prompt (car next) (cdr next)))))))

(defun llminate-bridge-codex--as-send-prompt (prompt callback)
  "Start a turn with PROMPT, registering CALLBACK for the response."
  (cond
   ;; Thread not open yet, or a turn is in flight: queue.
   ((or (null llminate-bridge-codex--as-thread-id)
        (memq llminate-bridge--state '(starting streaming tool-executing)))
    (push (cons prompt callback) llminate-bridge--prompt-queue))
   (t
    (setq llminate-bridge--response-callback callback)
    (setq llminate-bridge--accumulated-text "")
    (setq llminate-bridge--state 'streaming)
    (llminate-bridge-codex--as-request
     "turn/start"
     (list :threadId llminate-bridge-codex--as-thread-id
           ;; JSON-RPC expects `input' to be an ARRAY of UserInput objects.
           ;; A list here is ambiguous to json-encode (it looks like an
           ;; alist), producing an object and a -32600 Invalid request.
           :input (vector (list :type "text" :text prompt)))))))

(defun llminate-bridge-codex--as-stop ()
  "Stop the app-server process, interrupting any turn in flight."
  (when (and llminate-bridge-codex--as-thread-id
             llminate-bridge-codex--as-turn-id
             llminate-bridge-codex--as-process
             (process-live-p llminate-bridge-codex--as-process))
    (llminate-bridge-codex--as-request
     "turn/interrupt"
     (list :threadId llminate-bridge-codex--as-thread-id
           :turnId   llminate-bridge-codex--as-turn-id)))
  (setq llminate-bridge--state 'stopped)
  (when (and llminate-bridge-codex--as-process
             (process-live-p llminate-bridge-codex--as-process))
    (delete-process llminate-bridge-codex--as-process))
  (setq llminate-bridge-codex--as-process nil)
  (setq llminate-bridge-codex--as-line-buffer "")
  ;; Keep the thread id so it can be resumed.
  (setq llminate-bridge-codex--as-resume-id llminate-bridge-codex--as-thread-id)
  (setq llminate-bridge-codex--as-turn-id nil)
  (message "[codex] app-server stopped"))

(defun llminate-bridge-codex--as-running-p ()
  "Return non-nil when the app-server process is alive."
  (and llminate-bridge-codex--as-process
       (process-live-p llminate-bridge-codex--as-process)))

(defun llminate-bridge-codex--as-sentinel (proc event)
  "Report unexpected exits of the app-server PROC.  EVENT describes it."
  (unless (eq (process-status proc) 'run)
    (setq llminate-bridge-codex--as-process nil)
    (unless (eq llminate-bridge--state 'stopped)
      (let ((msg (format "codex app-server exited: %s" (string-trim event))))
        (run-hook-with-args 'llminate-bridge-error-hook msg)
        (when llminate-bridge--response-callback
          (funcall llminate-bridge--response-callback 'error msg))
        (setq llminate-bridge--response-callback nil)
        (setq llminate-bridge--state 'stopped)))))

(defun llminate-bridge-codex--as-resume (session-id dir)
  "Resume thread SESSION-ID in DIR via the app-server transport."
  (setq llminate-bridge-codex--as-resume-id session-id)
  (llminate-bridge-codex--as-start dir))

;;;; Transport dispatch
;;
;; The backend descriptor points here; each function forwards to the
;; transport selected by `llminate-bridge-codex-transport'.

(defun llminate-bridge-codex--dispatch-start (dir)
  "Start the Codex backend for DIR using the configured transport."
  (if (eq llminate-bridge-codex-transport 'app-server)
      (llminate-bridge-codex--as-start dir)
    (llminate-bridge-codex--start dir)))

(defun llminate-bridge-codex--dispatch-stop ()
  "Stop the Codex backend using the configured transport."
  (if (eq llminate-bridge-codex-transport 'app-server)
      (llminate-bridge-codex--as-stop)
    (llminate-bridge-codex--stop)))

(defun llminate-bridge-codex--dispatch-running-p ()
  "Return non-nil when the configured Codex transport is active."
  (if (eq llminate-bridge-codex-transport 'app-server)
      (llminate-bridge-codex--as-running-p)
    (llminate-bridge-codex--running-p)))

(defun llminate-bridge-codex--dispatch-send-prompt (prompt callback)
  "Send PROMPT with CALLBACK using the configured transport."
  (if (eq llminate-bridge-codex-transport 'app-server)
      (llminate-bridge-codex--as-send-prompt prompt callback)
    (llminate-bridge-codex--send-prompt prompt callback)))

(defun llminate-bridge-codex--dispatch-resume (session-id dir)
  "Resume SESSION-ID in DIR using the configured transport."
  (if (eq llminate-bridge-codex-transport 'app-server)
      (llminate-bridge-codex--as-resume session-id dir)
    (llminate-bridge-codex--resume session-id dir)))

;;;; Self-registration

(llminate-bridge-register-backend
 '(:name           codex-cli
   :label          "Codex CLI (OpenAI)"
   :prefix         "cx"
   :start-fn       llminate-bridge-codex--dispatch-start
   :stop-fn        llminate-bridge-codex--dispatch-stop
   :running-p-fn   llminate-bridge-codex--dispatch-running-p
   :send-prompt-fn llminate-bridge-codex--dispatch-send-prompt
   :enrich-fn      llminate-bridge--emacsclient-instructions
   :setup-fn       llminate-bridge-codex--setup
   :resume-fn      llminate-bridge-codex--dispatch-resume))

(provide 'llminate-bridge-codex)

;;; llminate-bridge-codex.el ends here
