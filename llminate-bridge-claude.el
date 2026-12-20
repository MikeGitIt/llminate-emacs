;;; llminate-bridge-claude.el --- Claude Code CLI backend adapter -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Protocol adapter for using Claude Code CLI (`claude -p`) as the
;; backend instead of the llminate Rust binary.
;;
;; Key differences from the llminate backend:
;;   - One process per turn (not a long-lived subprocess)
;;   - Multi-turn via `--resume SESSION_ID`
;;   - Nested stream_event envelope around Anthropic API events
;;   - Tool approval not available (tools execute autonomously)
;;   - EmacsEval not supported
;;
;; This module translates Claude Code's NDJSON stream into the same
;; hooks used by `llminate-bridge.el' so all downstream modules
;; (chat, layout, approval, session) work unchanged.

;;; Code:

(declare-function llminate-bridge-process-buffer "llminate-bridge" (&optional backend))
(declare-function llminate-bridge-log-process-output "llminate-bridge" (text &optional backend))

(require 'json)
(require 'cl-lib)

;; Forward declarations — these are defined in llminate-bridge.el and
;; accessed at runtime after it loads us.
(defvar llminate-bridge-claude-executable)  ; defcustom in llminate-bridge.el
(defvar llminate-bridge-model)
(defvar llminate-bridge-permission-mode)
(defvar llminate-bridge-extra-args)
(defvar llminate-bridge--state)
(defvar llminate-bridge--session-id)
(declare-function llminate-bridge-set-session-id "llminate-bridge")
(declare-function llminate-bridge-set-rate-limit "llminate-bridge")
(defvar llminate-bridge--model-name)
(defvar llminate-bridge--accumulated-text)
(defvar llminate-bridge--response-callback)
(defvar llminate-bridge--prompt-queue)
(defvar llminate-bridge--project-dir)
(defvar llminate-bridge-debug-process-output)

(declare-function llminate-bridge-state "llminate-bridge")

;;;; Internal state

(defvar llminate-bridge-claude--process nil
  "The current per-turn Claude Code subprocess.")

(defvar llminate-bridge-claude--session-id nil
  "Session ID persisted across turns for `--resume'.")

(defvar llminate-bridge-claude--line-buffer ""
  "Partial NDJSON line accumulator for the process filter.")

(defvar llminate-bridge-claude--content-blocks (make-vector 0 nil)
  "Vector tracking content block state during a response.
Each entry is a plist with :type (\"text\" or \"tool_use\"),
:text or :input-json (accumulated strings), and tool metadata
\(:name, :id) for tool_use blocks.")

;;;; Permission mode mapping

(defun llminate-bridge-claude--map-permission-mode (mode)
  "Map llminate permission MODE to Claude Code equivalent.
\"ask\" -> \"default\", \"allow\" -> \"bypassPermissions\",
\"deny\" -> \"plan\"."
  (pcase mode
    ("ask"   "default")
    ("allow" "bypassPermissions")
    ("deny"  "plan")
    (_       mode)))

;;;; Process argument construction

;;;; Permission prompt routing

(defcustom llminate-bridge-claude-permission-mcp
  (expand-file-name
   "llminate-permission-mcp.py"
   ;; `file-truename' matters: a package installed by symlinking the .el
   ;; files into ~/.emacs.d/lisp (or any other load-path farm) leaves
   ;; `load-file-name' pointing at the SYMLINK, whose directory holds no
   ;; script.  Without resolving it the default path names a file that does
   ;; not exist, the prompt tool is never registered, and approval routing
   ;; is off with nothing said about it.
   (file-name-directory (file-truename (or load-file-name
                                           (buffer-file-name)
                                           default-directory))))
  "Path to the llminate permission-prompt MCP server script.
Set to nil to disable permission-prompt routing, in which case any tool
call needing approval is denied silently by `claude -p'."
  :type '(choice file (const nil))
  :group 'llminate)

(defcustom llminate-bridge-claude-python (or (executable-find "python3")
                                             "python3")
  "Interpreter used to run `llminate-bridge-claude-permission-mcp'.
The server is dependency-free and runs under any Python 3."
  :type 'string
  :group 'llminate)

(defvar llminate-bridge-claude-permission-hook nil
  "Obsolete.  Path to a Claude Code `PermissionRequest' hook script.

No longer used, and deliberately so: a PermissionRequest hook cannot
approve a tool call under `claude -p'.  Verified against Claude Code
2.1.260, it fails twice over.  The hook does not run at all unless
`--permission-prompts' is `none' (the default `host' routes the prompt
past it), and when it does run its approval is discarded -- tested with
`decision'/`reason' (the documented spelling),
`permissionDecision'/`permissionDecisionReason', `behavior', and a
top-level `decision'; every one was denied.

Approval now goes through `llminate-bridge-claude-permission-mcp', which
the CLI consults as its `--permission-prompt-tool'.")

(make-obsolete-variable 'llminate-bridge-claude-permission-hook
                        'llminate-bridge-claude-permission-mcp
                        "llminate 0.2")

(defun llminate-bridge-claude--emacs-socket ()
  "Return the absolute path to this Emacs's server socket.
emacsclient resolves a bare socket name against its OWN $TMPDIR, which is
not this process's, so the full path has to be handed over explicitly."
  (let ((name (or (bound-and-true-p server-name) "server")))
    (if (bound-and-true-p server-socket-dir)
        (expand-file-name name server-socket-dir)
      name)))

(defun llminate-bridge-claude--permission-prompt-args ()
  "Return CLI args routing permission prompts to the Emacs approval UI.
Returns nil when the MCP server script is unset or missing.

`claude -p' has no interactive permission prompt, so without this every
tool call needing approval is denied with nothing shown to the user.
`llminate-approval.el' cannot see those requests on its own: it listens on
`llminate-bridge-tool-approval-hook', which the stream-json output never
emits.  The MCP server shells back into this Emacs and renders that same
UI, blocking until the user answers.

A `PermissionRequest' hook is the wrong tool for this and is not used --
see `llminate-bridge-claude-permission-hook' for what was measured."
  (let ((script llminate-bridge-claude-permission-mcp))
    (when (and script (not (file-readable-p script)))
      ;; Say so.  Silently skipping this leaves the user with no approval
      ;; prompts and no way to tell that apart from "nothing needed
      ;; approval": `claude -p' denies unapproved calls without surfacing
      ;; anything at all.
      (display-warning
       'llminate
       (format "Permission prompt server not found: %s
Tool calls outside `--allowedTools' and your Claude Code settings will be
denied with no prompt shown in Emacs."
               script)
       :warning))
    (when (and script (file-readable-p script))
      (list "--mcp-config"
            (json-encode
             `((mcpServers
                . ((llminate
                    . ((type . "stdio")
                       (command . ,llminate-bridge-claude-python)
                       (args . [,script])
                       (env . ((LLMINATE_EMACSCLIENT
                                . ,(or (executable-find "emacsclient")
                                       "emacsclient"))
                               (LLMINATE_EMACS_SOCKET
                                . ,(llminate-bridge-claude--emacs-socket))))))))))
            ;; mcp__<server>__<tool>, matching the names the server reports.
            "--permission-prompt-tool" "mcp__llminate__approve"))))

(defcustom llminate-bridge-claude-stream-partial t
  "Whether to ask Claude Code for token-level streaming.

With this off, `claude -p --output-format stream-json' emits one
`assistant' event per message, complete, when the model has finished
writing it: nothing appears in the chat until the whole reply is done.
`--include-partial-messages' adds `content_block_delta' events, which
the adapter already knows how to render, so text appears as it is
generated.

Measured on a 20-line reply: first text on screen at 1.99s without it,
1.25s with it, and on a long answer the difference is the entire
generation time rather than a fixed offset."
  :type 'boolean
  :group 'llminate)

(defvar llminate-bridge-claude--streamed-message nil
  "Non-nil once content_block_* events have delivered the current message.

With `--include-partial-messages' Claude Code sends BOTH the deltas and,
at the end, the complete `assistant' message.  Rendering both would
print every reply twice, so the terminal event is skipped when the
streaming path already emitted the blocks.")

(defun llminate-bridge-claude--build-args ()
  "Build the argument list for a Claude Code subprocess.
The prompt is not included — it is piped via stdin."
  (let ((args (list "-p"
                    "--output-format" "stream-json"
                    "--verbose")))
    ;; Pre-approve emacsclient so Claude Code's permission system
    ;; doesn't block Emacs IDE integration commands
    (setq args (append args (list "--allowedTools" "Bash(*emacsclient*)")))
    ;; Token-level streaming.  Without this the reply lands in one piece
    ;; when it is finished, which is the latency you see in the chat.
    (when llminate-bridge-claude-stream-partial
      (setq args (append args (list "--include-partial-messages"))))
    ;; Route permission prompts to the Emacs approval UI.  Without this,
    ;; anything outside --allowedTools is denied with no prompt shown.
    (when-let* ((prompt-args (llminate-bridge-claude--permission-prompt-args)))
      (setq args (append args prompt-args)))
    ;; Resume previous session if we have one
    (when llminate-bridge-claude--session-id
      (setq args (append args (list "--resume" llminate-bridge-claude--session-id))))
    ;; Model
    (when llminate-bridge-model
      (setq args (append args (list "--model" llminate-bridge-model))))
    ;; Permission mode (mapped)
    (when llminate-bridge-permission-mode
      (let ((mapped (llminate-bridge-claude--map-permission-mode
                     llminate-bridge-permission-mode)))
        (setq args (append args (list "--permission-mode" mapped)))))
    ;; Extra args
    (when llminate-bridge-extra-args
      (setq args (append args llminate-bridge-extra-args)))
    args))

;;;; Process lifecycle

(defun llminate-bridge-claude--start (dir)
  "Initialize the Claude Code backend for project DIR.
Does not spawn a process — processes are per-turn."
  (setq llminate-bridge--project-dir (expand-file-name dir))
  (setq llminate-bridge-claude--line-buffer "")
  (setq llminate-bridge-claude--content-blocks (make-vector 0 nil))
  (setq llminate-bridge-claude--streamed-message nil)
  (setq llminate-bridge--accumulated-text "")
  (setq llminate-bridge--state 'idle)
  (setq llminate-bridge--prompt-queue nil)
  ;; Fire start and ready hooks immediately — no process to wait for
  (run-hooks 'llminate-bridge-start-hook)
  (run-hooks 'llminate-bridge-ready-hook)
  (message "[claude-code] Backend ready (dir: %s)" dir)
  ;; Drain any queued prompts
  (when llminate-bridge--prompt-queue
    (let ((next (pop llminate-bridge--prompt-queue)))
      (llminate-bridge-claude--send-prompt (car next) (cdr next)))))

(defun llminate-bridge-claude--stop ()
  "Stop the Claude Code backend.  Kill any running process."
  (setq llminate-bridge--state 'stopped)
  (when (and llminate-bridge-claude--process
             (process-live-p llminate-bridge-claude--process))
    (delete-process llminate-bridge-claude--process))
  (setq llminate-bridge-claude--process nil)
  ;; Preserve session-id so it can be used on next start
  (setq llminate-bridge-claude--line-buffer "")
  (setq llminate-bridge-claude--content-blocks (make-vector 0 nil))
  (message "[claude-code] Stopped"))

(defun llminate-bridge-claude--running-p ()
  "Return non-nil if the Claude Code backend is active.
The backend is \"running\" when state is not `stopped', even if
no per-turn process is currently alive."
  (not (eq llminate-bridge--state 'stopped)))

;;;; Sending prompts (spawns a per-turn process)

(defun llminate-bridge-claude--send-prompt (prompt callback)
  "Spawn a Claude Code process for PROMPT.  Register CALLBACK.
If a process is still running, queue the prompt."
  (cl-block llminate-bridge-claude--send-prompt
    ;; If a turn is still in progress, queue and bail
    (when (and llminate-bridge-claude--process
               (process-live-p llminate-bridge-claude--process))
      (push (cons prompt callback) llminate-bridge--prompt-queue)
      (cl-return-from llminate-bridge-claude--send-prompt))
    ;; Set up state
    (setq llminate-bridge--response-callback callback)
    (setq llminate-bridge--accumulated-text "")
    (setq llminate-bridge--state 'streaming)
    (setq llminate-bridge-claude--line-buffer "")
    (setq llminate-bridge-claude--content-blocks (make-vector 0 nil))
    ;; Build process environment — strip CLAUDE_CODE vars to avoid
    ;; nested-instance detection
    (let* ((default-directory (or llminate-bridge--project-dir default-directory))
           (process-environment
            (cl-remove-if (lambda (e)
                            (string-prefix-p "CLAUDECODE" e))
                          process-environment))
           (args (llminate-bridge-claude--build-args)))
      (setq llminate-bridge-claude--process
            (make-process
             :name "claude-code"
             :buffer (llminate-bridge-process-buffer 'claude-code)
             :command (cons llminate-bridge-claude-executable args)
             :connection-type 'pipe
             :coding 'utf-8
             :noquery t
             :filter #'llminate-bridge-claude--process-filter
             :sentinel #'llminate-bridge-claude--process-sentinel))
      ;; Pipe the prompt to stdin then close it
      (process-send-string llminate-bridge-claude--process prompt)
      (process-send-string llminate-bridge-claude--process "\n")
      (process-send-eof llminate-bridge-claude--process))))

;;;; Process filter (NDJSON parsing)

(defun llminate-bridge-claude--process-filter (_proc output)
  "Accumulate OUTPUT from PROC and dispatch complete NDJSON lines."
  ;; Always keep the raw traffic, capped by
  ;; `llminate-bridge-process-log-max'.  Gating this on a debug flag
  ;; meant that by the time something looked wrong the evidence had
  ;; never been recorded -- you had to turn the flag on and hope it
  ;; happened again.
  (llminate-bridge-log-process-output output 'claude-code)
  ;; Accumulate
  (setq llminate-bridge-claude--line-buffer
        (concat llminate-bridge-claude--line-buffer output))
  ;; Scan for complete lines
  (let ((buf llminate-bridge-claude--line-buffer)
        (start 0)
        nl)
    (while (setq nl (string-search "\n" buf start))
      (when (> nl start)
        (llminate-bridge-claude--handle-line (substring buf start nl)))
      (setq start (1+ nl)))
    (setq llminate-bridge-claude--line-buffer
          (if (= start 0) buf (substring buf start)))))

(defun llminate-bridge-claude--handle-line (line)
  "Parse a single NDJSON LINE and dispatch to the appropriate handler."
  (condition-case err
      (let* ((event (json-parse-string line
                                        :object-type 'plist
                                        :array-type 'list
                                        :null-object nil
                                        :false-object nil))
             (event-type (plist-get event :type)))
        (cond
         ((string= event-type "system")
          (llminate-bridge-claude--handle-system event))
         ((string= event-type "assistant")
          (llminate-bridge-claude--handle-assistant event))
         ;; Claude Code delivers tool RESULTS as `user' events carrying
         ;; tool_result blocks.  Without this case they were dropped and
         ;; the UI only ever showed a placeholder.
         ((string= event-type "user")
          (llminate-bridge-claude--handle-user event))
         ;; Usage reporting.  Claude Code emits `rate_limit_event'; the
         ;; shorter name is accepted too in case the stream uses it.
         ((or (string= event-type "rate_limit_event")
              (string= event-type "rate_limit"))
          (llminate-bridge-claude--handle-rate-limit event))
         ((string= event-type "content_block_start")
          (llminate-bridge-claude--handle-content-block-start event))
         ((string= event-type "content_block_delta")
          (llminate-bridge-claude--handle-content-block-delta event))
         ((string= event-type "content_block_stop")
          (llminate-bridge-claude--handle-content-block-stop event))
         ((string= event-type "result")
          (llminate-bridge-claude--handle-result event))
         ;; Claude Code may wrap streaming events in a stream_event envelope
         ((string= event-type "stream_event")
          (llminate-bridge-claude--unwrap-stream-event event))
         ;; Log unhandled types for debugging
         (t
          (when llminate-bridge-debug-process-output
            (message "[claude-code] Unhandled event type: %s" event-type)))))
    ((json-parse-error error)
     (message "[claude-code] JSON parse error: %s (line: %.80s)"
              (error-message-string err) line))))

;;;; Stream event unwrapping

(defun llminate-bridge-claude--unwrap-stream-event (event)
  "Unwrap a `stream_event' EVENT envelope and dispatch the inner event.
Claude Code may wrap content_block_* events inside:
  {\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",...}}"
  (let* ((inner (plist-get event :event))
         (inner-type (when inner (plist-get inner :type))))
    (when inner-type
      (cond
       ((string= inner-type "content_block_start")
        (llminate-bridge-claude--handle-content-block-start inner))
       ((string= inner-type "content_block_delta")
        (llminate-bridge-claude--handle-content-block-delta inner))
       ((string= inner-type "content_block_stop")
        (llminate-bridge-claude--handle-content-block-stop inner))
       ((string= inner-type "message_start")
        (setq llminate-bridge-claude--streamed-message nil))
       ((string= inner-type "message_delta") nil)
       ((string= inner-type "message_stop") nil)
       (t
        (when llminate-bridge-debug-process-output
          (message "[claude-code] Unhandled stream_event inner type: %s"
                   inner-type)))))))

;;;; Event handlers

(defun llminate-bridge-claude--handle-system (event)
  "Handle a `system' EVENT from Claude Code.
Extracts session-id and model from init subtype."
  (let ((subtype (plist-get event :subtype)))
    (when (string= subtype "init")
      (let ((session-id (plist-get event :session_id))
            (model (plist-get event :model)))
        (when session-id
          (setq llminate-bridge-claude--session-id session-id)
          (llminate-bridge-set-session-id session-id 'claude-code))
        (when model
          (setq llminate-bridge--model-name model))
        (message "[claude-code] Session: %s (model: %s)"
                 (or session-id "?") (or model "?"))))))

(defun llminate-bridge-claude--handle-assistant (event)
  "Handle an `assistant' EVENT.
In print mode (`-p'), Claude Code returns the full response here
rather than streaming via content_block_* events.  Extract
message.content blocks and fire the appropriate hooks."
  (let* ((message (plist-get event :message))
         (content (when message (plist-get message :content))))
    ;; Already rendered token by token -- emitting it again would double
    ;; every reply.  Consume the flag: the next message starts clean even
    ;; if no message_start arrives for it.
    (when llminate-bridge-claude--streamed-message
      (setq llminate-bridge-claude--streamed-message nil)
      (setq content nil))
    (when (listp content)
      (dolist (block content)
        (let ((block-type (plist-get block :type)))
          (cond
           ((string= block-type "text")
            (let ((text (plist-get block :text)))
              (when (and text (not (string-empty-p text)))
                ;; Accumulate
                (setq llminate-bridge--accumulated-text
                      (concat llminate-bridge--accumulated-text text))
                (setq llminate-bridge--state 'streaming)
                ;; Fire message hook and callback
                (run-hook-with-args 'llminate-bridge-message-hook
                                    "assistant" text)
                (when llminate-bridge--response-callback
                  (funcall llminate-bridge--response-callback
                           'message text)))))
           ((string= block-type "tool_use")
            (let ((name (plist-get block :name))
                  (id (plist-get block :id))
                  (input (plist-get block :input)))
              (setq llminate-bridge--state 'tool-executing)
              ;; Fire tool-use hook
              (run-hook-with-args 'llminate-bridge-tool-use-hook name input)
              (when llminate-bridge--response-callback
                (funcall llminate-bridge--response-callback
                         'tool-use (list :name name :id id :input input)))
              ;; No synthetic result here: the real output arrives in the
              ;; following `user' event as a tool_result block and is
              ;; emitted by `llminate-bridge-claude--handle-user'.
              ))
           (t nil)))))))

(defun llminate-bridge-claude--handle-rate-limit (event)
  "Handle a `rate_limit_event' EVENT and record the usage it reports.

The payload looks like:

  {\"type\":\"rate_limit_event\",
   \"rate_limit_info\":{\"status\":\"allowed\",
                      \"rateLimitType\":\"five_hour\",
                      \"resetsAt\":1797168000,
                      \"isUsingOverage\":false,
                      \"unifiedWindows\":{
                        \"five_hour\":{\"utilization\":0.14,\"resetsAt\":…},
                        \"seven_day\":{\"utilization\":0.01,\"resetsAt\":…}}}}

Utilizations are fractions of 1.0.  Epoch seconds are converted to Lisp
timestamps so callers need not know the wire format."
  (let* ((info (plist-get event :rate_limit_info))
         (windows (plist-get info :unifiedWindows))
         (parsed
          (when info
            (list :status    (plist-get info :status)
                  :type      (plist-get info :rateLimitType)
                  :resets-at (llminate-bridge-claude--epoch
                              (plist-get info :resetsAt))
                  :overage   (plist-get info :isUsingOverage)
                  :windows
                  ;; `windows' is a plist of (:five_hour PLIST ...).
                  (let (acc (rest windows))
                    (while (and rest (cdr rest))
                      (let ((name (substring (symbol-name (car rest)) 1))
                            (w (cadr rest)))
                        (push (cons name
                                    (list :utilization (plist-get w :utilization)
                                          :resets-at (llminate-bridge-claude--epoch
                                                      (plist-get w :resetsAt))))
                              acc))
                      (setq rest (cddr rest)))
                    (nreverse acc))))))
    (when parsed
      (llminate-bridge-set-rate-limit parsed))))

(defun llminate-bridge-claude--epoch (secs)
  "Convert SECS, epoch seconds, to a Lisp timestamp.  nil passes through."
  (when (numberp secs) (seconds-to-time secs)))

(defun llminate-bridge-claude--tool-result-text (raw)
  "Normalize a tool_result RAW content value into a string.
RAW is either a plain string or an array of content blocks, each
typically (:type \"text\" :text \"...\")."
  (cond
   ((null raw) "")
   ((stringp raw) raw)
   ((listp raw)
    (mapconcat (lambda (block)
                 (cond ((stringp block) block)
                       ((and (listp block) (plist-get block :text))
                        (plist-get block :text))
                       (t "")))
               raw ""))
   (t (format "%s" raw))))

(defun llminate-bridge-claude--handle-user (event)
  "Handle a `user' EVENT from the Claude Code stream.
Claude Code reports the OUTPUT of a tool call here, as `tool_result'
blocks inside `message.content'.  The assistant event announces the
tool call; this event carries what the tool actually produced, so
without handling it the UI can only show a placeholder."
  (let* ((msg (plist-get event :message))
         (content (and msg (plist-get msg :content))))
    (when (listp content)
      (dolist (block content)
        (when (and (listp block)
                   (equal (plist-get block :type) "tool_result"))
          (let* ((text (llminate-bridge-claude--tool-result-text
                        (plist-get block :content)))
                 (out (if (plist-get block :is_error)
                          (concat "[error] " text)
                        text)))
            (setq llminate-bridge--state 'streaming)
            (run-hook-with-args 'llminate-bridge-tool-result-hook out)
            (when llminate-bridge--response-callback
              (funcall llminate-bridge--response-callback
                       'tool-result out))))))))

(defun llminate-bridge-claude--handle-content-block-start (event)
  "Handle a `content_block_start' EVENT.
Initialize tracking for a new content block (text or tool_use)."
  (setq llminate-bridge-claude--streamed-message t)
  (let* ((index (plist-get event :index))
         (block (plist-get event :content_block))
         (block-type (plist-get block :type))
         ;; Grow the content-blocks vector if needed
         (needed (1+ (or index 0)))
         (current-len (length llminate-bridge-claude--content-blocks)))
    (when (> needed current-len)
      (setq llminate-bridge-claude--content-blocks
            (vconcat llminate-bridge-claude--content-blocks
                     (make-vector (- needed current-len) nil))))
    (cond
     ((string= block-type "text")
      (aset llminate-bridge-claude--content-blocks index
            (list :type "text" :text "")))
     ((string= block-type "tool_use")
      (let ((tool-name (plist-get block :name))
            (tool-id (plist-get block :id)))
        (setq llminate-bridge--state 'tool-executing)
        (aset llminate-bridge-claude--content-blocks index
              (list :type "tool_use"
                    :name tool-name
                    :id tool-id
                    :input-json "")))))))

(defun llminate-bridge-claude--handle-content-block-delta (event)
  "Handle a `content_block_delta' EVENT.
Accumulate text or tool input JSON."
  (setq llminate-bridge-claude--streamed-message t)
  (let* ((index (plist-get event :index))
         (delta (plist-get event :delta))
         (delta-type (plist-get delta :type))
         (block (when (and index
                           (< index (length llminate-bridge-claude--content-blocks)))
                  (aref llminate-bridge-claude--content-blocks index))))
    (when block
      (cond
       ((string= delta-type "text_delta")
        (let ((text (plist-get delta :text)))
          (when text
            ;; Accumulate into the block
            (plist-put block :text (concat (plist-get block :text) text))
            ;; Accumulate into the bridge accumulated text
            (setq llminate-bridge--accumulated-text
                  (concat llminate-bridge--accumulated-text text))
            ;; Fire message hook
            (setq llminate-bridge--state 'streaming)
            (run-hook-with-args 'llminate-bridge-message-hook "assistant" text)
            ;; Fire callback
            (when llminate-bridge--response-callback
              (funcall llminate-bridge--response-callback 'message text)))))
       ((string= delta-type "input_json_delta")
        (let ((partial-json (plist-get delta :partial_json)))
          (when partial-json
            (plist-put block :input-json
                       (concat (plist-get block :input-json) partial-json)))))))))

(defun llminate-bridge-claude--handle-content-block-stop (event)
  "Handle a `content_block_stop' EVENT.
For tool_use blocks: parse the accumulated JSON, fire tool hooks."
  (let* ((index (plist-get event :index))
         (block (when (and index
                           (< index (length llminate-bridge-claude--content-blocks)))
                  (aref llminate-bridge-claude--content-blocks index))))
    (when (and block (string= (plist-get block :type) "tool_use"))
      (let* ((name (plist-get block :name))
             (id (plist-get block :id))
             (json-str (plist-get block :input-json))
             (input (condition-case nil
                        (when (and json-str (not (string-empty-p json-str)))
                          (json-parse-string json-str
                                             :object-type 'plist
                                             :array-type 'list
                                             :null-object nil
                                             :false-object nil))
                      (json-parse-error nil))))
        ;; Fire tool-use hook
        (run-hook-with-args 'llminate-bridge-tool-use-hook name input)
        (when llminate-bridge--response-callback
          (funcall llminate-bridge--response-callback
                   'tool-use (list :name name :id id :input input)))
        ;; No synthetic result here either: the real tool output arrives
        ;; in the following `user' event.  See
        ;; `llminate-bridge-claude--handle-user'.
        ;; Return to streaming state for any subsequent text blocks
        (setq llminate-bridge--state 'streaming)))))

(defun llminate-bridge-claude--handle-result (event)
  "Handle a `result' EVENT — turn is complete."
  (let ((subtype (plist-get event :subtype))
        (session-id (plist-get event :session_id))
        (text llminate-bridge--accumulated-text))
    ;; Capture session-id if provided in the result
    (when session-id
      (setq llminate-bridge-claude--session-id session-id)
      (llminate-bridge-set-session-id session-id 'claude-code))
    (cond
     ((string= subtype "success")
      ;; Settle the state machine BEFORE running the end hooks.  Those
      ;; hooks re-render the whole reply, which takes long enough that the
      ;; per-turn `claude' process -- already finished, it just emitted
      ;; this event -- exits while they run.  Its sentinel then sees state
      ;; `streaming', concludes the process died mid-answer, and reports
      ;; "Claude Code process exited unexpectedly: finished" over a turn
      ;; that completed perfectly normally.
      (let ((callback llminate-bridge--response-callback))
        (setq llminate-bridge--response-callback nil)
        (setq llminate-bridge--state 'idle)
        (run-hook-with-args 'llminate-bridge-end-hook "complete")
        (when callback (funcall callback 'end text))
        ;; Cleared AFTER the hooks: the chat's end-of-turn handler reads
        ;; the accumulated text to log the reply.  Clearing it first --
        ;; as the state-ordering fix briefly did -- logged every reply as
        ;; empty, and the transcripts lost the assistant's side.
        (setq llminate-bridge--accumulated-text ""))
      ;; Ready hook — idle between turns
      (run-hooks 'llminate-bridge-ready-hook)
      ;; Drain queued prompts
      (when llminate-bridge--prompt-queue
        (let ((next (pop llminate-bridge--prompt-queue)))
          (llminate-bridge-claude--send-prompt (car next) (cdr next)))))
     ((string= subtype "error")
      (let ((error-msg (or (plist-get event :error)
                           (plist-get event :message)
                           "Unknown error")))
        ;; When error is a plist (object), extract the message
        (when (and (listp error-msg) (plist-get error-msg :message))
          (setq error-msg (plist-get error-msg :message)))
        (run-hook-with-args 'llminate-bridge-error-hook
                            (if (stringp error-msg) error-msg
                              (format "%s" error-msg)))
        (when llminate-bridge--response-callback
          (funcall llminate-bridge--response-callback 'error
                   (if (stringp error-msg) error-msg
                     (format "%s" error-msg))))
        (setq llminate-bridge--response-callback nil)
        (setq llminate-bridge--accumulated-text "")
        (setq llminate-bridge--state 'idle)
        (run-hooks 'llminate-bridge-ready-hook)
        ;; Drain queue
        (when llminate-bridge--prompt-queue
          (let ((next (pop llminate-bridge--prompt-queue)))
            (llminate-bridge-claude--send-prompt (car next) (cdr next)))))))))

;;;; Process sentinel

(defun llminate-bridge-claude--process-sentinel (proc event)
  "Handle process state changes for PROC (Claude Code per-turn process).
EVENT describes the change.

Three things have to happen when the process goes away, and only the
first used to:

1. Flush the line buffer.  The filter only dispatches NEWLINE-TERMINATED
   lines, so a final `result' that arrives without its newline sits in
   `llminate-bridge-claude--line-buffer' and is lost -- taking the end of
   the turn with it.

2. End a turn that is still in flight.  Whatever the reason the process
   is gone, leaving the state at `streaming' wedges the bridge: the
   Claude adapter reports \"running\" for any state but `stopped', so
   `llminate-bridge-start' then refuses with \"already running\" forever.

3. Call it a crash only if it was one.  A per-turn process reaching exit
   0 is how every normal turn ends."
  (let ((status (process-status proc))
        (code (process-exit-status proc)))
    (unless (eq status 'run)
      ;; 1. Flush whatever is left in the line buffer.
      (let ((tail (string-trim (or llminate-bridge-claude--line-buffer ""))))
        (setq llminate-bridge-claude--line-buffer "")
        (unless (string-empty-p tail)
          (llminate-bridge-claude--handle-line tail)))
      (setq llminate-bridge-claude--process nil)
      ;; 2 and 3.  If the flush produced the `result', the turn has
      ;; already ended and the state is `idle' -- nothing to do here.
      (when (memq llminate-bridge--state '(streaming tool-executing))
        (let* ((clean (and (eq status 'exit) (eq code 0)))
               (msg (unless clean
                      (format "Claude Code process exited unexpectedly: %s"
                              (string-trim event))))
               (callback llminate-bridge--response-callback)
               (text llminate-bridge--accumulated-text))
          (setq llminate-bridge--response-callback nil)
          (setq llminate-bridge--state 'idle)
          (if msg
              (progn
                (run-hook-with-args 'llminate-bridge-error-hook msg)
                (when callback (funcall callback 'error msg)))
            ;; Clean exit, no `result' seen: the turn is over.  Close it
            ;; the way a result would, so the reply that did arrive is
            ;; finalised instead of being reported as a failure.
            (run-hook-with-args 'llminate-bridge-end-hook "complete")
            (when callback (funcall callback 'end text)))
          ;; After the hooks, for the same reason as in handle-result.
          (setq llminate-bridge--accumulated-text "")
          (run-hooks 'llminate-bridge-ready-hook)
          ;; Drain queue
          (when llminate-bridge--prompt-queue
            (let ((next (pop llminate-bridge--prompt-queue)))
              (llminate-bridge-claude--send-prompt
               (car next) (cdr next)))))))))

;;;; Setup and self-registration

(defun llminate-bridge-claude--setup ()
  "Setup function for the Claude Code backend.
Ensures the Emacs server is running for emacsclient access."
  (require 'server)
  (unless (server-running-p)
    (server-start)
    (message "[llminate] Started Emacs server for emacsclient access")))

;; Declare server-running-p for the setup function
(declare-function server-running-p "server" (&optional name))

(defun llminate-bridge-claude--resume (session-id dir)
  "Resume Claude Code SESSION-ID in DIR.

Claude Code spawns one process per turn, so there is nothing to hand a
flag to at start time: the id must be recorded in
`llminate-bridge-claude--session-id', which
`llminate-bridge-claude--build-args' reads when it builds the NEXT
turn's command line.

The generic fallback in `llminate-session-resume' cannot do this.  It
binds `llminate-bridge-extra-args' around `llminate-bridge-start', and
for this backend start spawns nothing, so the binding has unwound long
before a turn is sent -- the resume silently continued the current
conversation instead of the requested one."
  (setq llminate-bridge-claude--session-id session-id)
  ;; Also publish it through the bridge accessor.  Until the resumed
  ;; process emits its init event, `llminate-bridge-session-id' would
  ;; otherwise still name the PREVIOUS conversation -- and that is the id
  ;; the session save and the transcript export key off, so anything
  ;; exported in that window would be filed under the wrong session.
  (llminate-bridge-set-session-id session-id 'claude-code)
  (llminate-bridge-claude--start dir))

(llminate-bridge-register-backend
 '(:name           claude-code
   :label          "Claude Code CLI"
   :prefix         "cc"
   :start-fn       llminate-bridge-claude--start
   :stop-fn        llminate-bridge-claude--stop
   :running-p-fn   llminate-bridge-claude--running-p
   :send-prompt-fn llminate-bridge-claude--send-prompt
   :enrich-fn      llminate-bridge--emacsclient-instructions
   :setup-fn       llminate-bridge-claude--setup
   :resume-fn      llminate-bridge-claude--resume))

(provide 'llminate-bridge-claude)

;;; llminate-bridge-claude.el ends here
