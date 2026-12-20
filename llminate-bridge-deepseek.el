;;; llminate-bridge-deepseek.el --- DeepSeek via DSH headless backend -*- lexical-binding: t; -*-

;;; Commentary:
;; Backend adapter for using DeepSeek through the installed DeepSeek Harness
;; `dsh --profile headless --json' command.  Each turn runs one one-shot
;; process with the prompt on stdin.  The DSH session id printed in the
;; opening `session' event is fed back with `--session-id', so later turns
;; continue the same durable conversation.
;;
;; The user's headless profile has the saved credential store,
;; `authorization', and `deepseek-account' enabled.  Two auth routes are
;; available:
;;   - `api-key' (default): provider `deepseek-official', using the DeepSeek
;;     API key saved by the DSH GUI (or the usual environment fallback).
;;   - `account': apply the saved overlay selecting provider
;;     `deepseek-account', using the DeepSeek account signed in through the GUI.

;;; Code:

(require 'json)
(require 'cl-lib)
(require 'llminate-bridge)

(defgroup llminate-bridge-deepseek nil
  "DeepSeek backend through DeepSeek Harness headless mode."
  :group 'tools
  :prefix "llminate-bridge-deepseek-")

(defcustom llminate-bridge-deepseek-executable "dsh"
  "Path to the DeepSeek Harness `dsh' command."
  :type 'string
  :group 'llminate-bridge-deepseek)

(defcustom llminate-bridge-deepseek-profile "headless"
  "DSH profile used for DeepSeek headless turns."
  :type 'string
  :group 'llminate-bridge-deepseek)

(defcustom llminate-bridge-deepseek-auth 'api-key
  "Authentication route for DeepSeek.

`api-key' uses DSH's default `deepseek-official' provider and its saved
DeepSeek API key.  `account' applies `llminate-bridge-deepseek-account-patch'
to select the `deepseek-account' provider signed in through the DSH GUI.
DSH keeps these routes separate; it does not fall back between them."
  :type '(choice (const :tag "Saved DeepSeek API key" api-key)
                 (const :tag "Logged-in DSH GUI account" account))
  :group 'llminate-bridge-deepseek)

(defcustom llminate-bridge-deepseek-account-patch
  (expand-file-name ".dsh/profiles/headless/deepseek-account.patch.yml"
                    (or (getenv "USERPROFILE") (getenv "HOME") "~"))
  "DSH overlay selecting the logged-in GUI DeepSeek account."
  :type 'file
  :group 'llminate-bridge-deepseek)

(defcustom llminate-bridge-deepseek-permission-mode "workspace-write"
  "DSH permission preset for headless turns, or nil to use its default."
  :type '(choice (const :tag "DSH default" nil)
                 (const "read-only")
                 (const "workspace-write")
                 (const "danger-full-access"))
  :group 'llminate-bridge-deepseek)

(defcustom llminate-bridge-deepseek-approval-policy "never"
  "Approval policy for unattended headless turns, or nil for DSH's default.

Headless mode has no live approval-response channel.  `never' rejects a call
that would require human approval instead of waiting for an answer that
cannot arrive."
  :type '(choice (const :tag "DSH default" nil)
                 (const "ask")
                 (const "never"))
  :group 'llminate-bridge-deepseek)

(defcustom llminate-bridge-deepseek-extra-args nil
  "Extra command-line arguments appended before the stdin marker."
  :type '(repeat string)
  :group 'llminate-bridge-deepseek)

;;;; Internal state

(defvar llminate-bridge-deepseek--process nil
  "The current one-shot DSH process.")

(defvar llminate-bridge-deepseek--line-buffer ""
  "Accumulator for partial NDJSON lines from the DSH process.")

(defvar llminate-bridge-deepseek--finalized t
  "Non-nil once the current turn has received its terminal `final' or error.")

(defvar llminate-bridge-deepseek--session-dir nil
  "Normalized project directory of the current DSH session.")

;;;; Command line

(defun llminate-bridge-deepseek--effective-auth ()
  "Return the authentication route for the active DeepSeek backend."
  (if (or (eq llminate-bridge-backend 'deepseek-account)
          (eq llminate-bridge-deepseek-auth 'account))
      'account
    'api-key))

(defun llminate-bridge-deepseek--build-args ()
  "Build the DSH argument list for the next one-shot turn."
  (let ((args (list "--profile" llminate-bridge-deepseek-profile))
        (session-id (llminate-bridge-session-id llminate-bridge-backend)))
    ;; `--patch' is a launcher option and must precede the headless app's own
    ;; options such as `--json'.  Once the app option appears, the launcher
    ;; hands the remaining argv straight to `dsh-headless', which rejects it.
    (when (eq (llminate-bridge-deepseek--effective-auth) 'account)
      (let ((patch (expand-file-name llminate-bridge-deepseek-account-patch)))
        (unless (file-readable-p patch)
          (user-error "DeepSeek GUI-account overlay not found: %s" patch))
        (setq args (append args (list "--patch" patch)))))
    (setq args (append args (list "--json")))
    (when session-id
      (setq args (append args (list "--session-id" session-id))))
    (when llminate-bridge-deepseek-permission-mode
      (setq args (append args (list "--permission-mode"
                                    llminate-bridge-deepseek-permission-mode))))
    (when llminate-bridge-deepseek-approval-policy
      (setq args (append args (list "--approval-policy"
                                    llminate-bridge-deepseek-approval-policy))))
    (when llminate-bridge-deepseek-extra-args
      (setq args (append args llminate-bridge-deepseek-extra-args)))
    ;; A lone "-" tells dsh headless to read the full task verbatim from stdin.
    (append args (list "-"))))

;;;; Lifecycle

(defun llminate-bridge-deepseek--start (dir)
  "Activate the DeepSeek backend for project DIR.
DSH processes are one-shot, so no process is started until a prompt is sent."
  (let ((newdir (file-name-as-directory (expand-file-name dir))))
    ;; A DSH session is tied to its original working directory.  Do not try
    ;; to resume it after the user explicitly starts the backend in another.
    (when (and llminate-bridge-deepseek--session-dir
               (not (string= (file-name-as-directory
                              (expand-file-name llminate-bridge-deepseek--session-dir))
                             newdir)))
      (llminate-bridge-set-session-id nil llminate-bridge-backend)
      (setq llminate-bridge-deepseek--session-dir nil))
    (setq llminate-bridge--project-dir newdir
          llminate-bridge--state 'idle
          llminate-bridge--prompt-queue nil
          llminate-bridge--response-callback nil
          llminate-bridge--accumulated-text ""
          llminate-bridge-deepseek--line-buffer ""
          llminate-bridge-deepseek--finalized t)
    ;; The chat panels were created while the backend may have had a stale
    ;; startup directory.  Keep their local directory aligned with the
    ;; project actually handed to DSH.
    (dolist (get-buffer-fn '(llminate-chat--log-buffer
                             llminate-chat--prompt-buffer))
      (when (fboundp get-buffer-fn)
        (with-current-buffer (funcall get-buffer-fn)
          (setq default-directory newdir))))
    (run-hooks 'llminate-bridge-start-hook)
    (run-hooks 'llminate-bridge-ready-hook)
    (message "[deepseek] Backend ready via DSH headless (%s, dir: %s)"
             (if (eq (llminate-bridge-deepseek--effective-auth) 'account)
                 "GUI account" "saved API key")
             dir)))

(defun llminate-bridge-deepseek--stop ()
  "Stop the DeepSeek backend and kill any in-flight DSH process.
The session id is retained in the bridge's per-backend table so a later
start in the same project can resume."
  (setq llminate-bridge--state 'stopped
        llminate-bridge-deepseek--finalized t
        llminate-bridge--response-callback nil
        llminate-bridge--accumulated-text ""
        llminate-bridge--prompt-queue nil)
  (when (and llminate-bridge-deepseek--process
             (process-live-p llminate-bridge-deepseek--process))
    (delete-process llminate-bridge-deepseek--process))
  (setq llminate-bridge-deepseek--process nil
        llminate-bridge-deepseek--line-buffer "")
  (message "[deepseek] Stopped"))

(defun llminate-bridge-deepseek--running-p ()
  "Return non-nil when the DeepSeek backend is active."
  (not (eq llminate-bridge--state 'stopped)))

(defun llminate-bridge-deepseek--resume (session-id dir)
  "Resume DSH SESSION-ID in DIR.
The id is stored per backend; the next prompt passes it via --session-id."
  (let ((newdir (file-name-as-directory (expand-file-name dir))))
    (setq llminate-bridge-deepseek--session-dir newdir)
    (llminate-bridge-set-session-id session-id llminate-bridge-backend)
    (llminate-bridge-deepseek--start dir)))

;;;; Turn lifecycle

(defun llminate-bridge-deepseek--finish-success (reason)
  "Finish the current turn successfully with REASON."
  (let ((text llminate-bridge--accumulated-text)
        (callback llminate-bridge--response-callback))
    (setq llminate-bridge-deepseek--finalized t
          llminate-bridge--state 'idle
          llminate-bridge--response-callback nil
          llminate-bridge--accumulated-text "")
    ;; Every other adapter ends a turn with "complete"; DSH's own word
    ;; for it is "completed".  Hook consumers get the package's word.
    (ignore reason)
    (run-hook-with-args 'llminate-bridge-end-hook "complete")
    (unwind-protect
        (when callback
          (funcall callback 'end text))
      (run-hooks 'llminate-bridge-ready-hook))))

(defun llminate-bridge-deepseek--fail-turn (message-text)
  "Fail the current turn with MESSAGE-TEXT."
  (unless llminate-bridge-deepseek--finalized
    (setq llminate-bridge-deepseek--finalized t
          llminate-bridge--state 'idle
          llminate-bridge--accumulated-text "")
    (let ((callback llminate-bridge--response-callback))
      (setq llminate-bridge--response-callback nil)
      (run-hook-with-args 'llminate-bridge-error-hook message-text)
      (unwind-protect
          (when callback
            (funcall callback 'error message-text))
        (run-hooks 'llminate-bridge-ready-hook)))))

(defun llminate-bridge-deepseek--send-prompt (prompt callback)
  "Send PROMPT to DSH headless and register CALLBACK.
If the previous one-shot process is still alive, queue the prompt until it
exits.  The prompt itself is piped on stdin; only static options go in argv."
  (if (and llminate-bridge-deepseek--process
           (process-live-p llminate-bridge-deepseek--process))
      (push (cons prompt callback) llminate-bridge--prompt-queue)
    (let* ((default-directory (file-name-as-directory
                               (expand-file-name
                                (or llminate-bridge--project-dir default-directory))))
           (executable (executable-find llminate-bridge-deepseek-executable))
           (args (llminate-bridge-deepseek--build-args)))
      (unless executable
        (user-error "DeepSeek DSH executable not found: %s"
                    llminate-bridge-deepseek-executable))
      (setq llminate-bridge--response-callback callback
            llminate-bridge--accumulated-text ""
            llminate-bridge--state 'streaming
            llminate-bridge-deepseek--line-buffer ""
            llminate-bridge-deepseek--finalized nil)
      ;; Keep only the current turn's diagnostics in the stderr buffer.
      (with-current-buffer (llminate-bridge-process-stderr-buffer 'deepseek)
        (let ((inhibit-read-only t)) (erase-buffer)))
      (condition-case err
          (progn
            (setq llminate-bridge-deepseek--process
                  (make-process
                   :name "deepseek-dsh"
                   :buffer (llminate-bridge-process-buffer 'deepseek)
                   :command (cons executable args)
                   :connection-type 'pipe
                   :coding 'utf-8
                   :noquery t
                   :filter #'llminate-bridge-deepseek--process-filter
                   :sentinel #'llminate-bridge-deepseek--process-sentinel
                   :stderr (llminate-bridge-process-stderr-buffer 'deepseek)))
            (process-send-string llminate-bridge-deepseek--process
                                 (concat prompt "\n"))
            (process-send-eof llminate-bridge-deepseek--process)
            (message "[deepseek] Started DSH headless turn"))
        (error
         (setq llminate-bridge-deepseek--process nil
               llminate-bridge-deepseek--finalized t
               llminate-bridge--response-callback nil
               llminate-bridge--accumulated-text ""
               llminate-bridge--state 'idle)
         (signal (car err) (cdr err)))))))

;;;; NDJSON parser and event dispatch

(defun llminate-bridge-deepseek--process-filter (proc output)
  "Collect OUTPUT from PROC and dispatch complete NDJSON lines."
  (when (eq proc llminate-bridge-deepseek--process)
    (llminate-bridge-log-process-output output 'deepseek)
    (setq llminate-bridge-deepseek--line-buffer
          (concat llminate-bridge-deepseek--line-buffer output))
    (let ((start 0)
          nl)
      (while (setq nl (string-search "\n" llminate-bridge-deepseek--line-buffer start))
        (let ((line (substring llminate-bridge-deepseek--line-buffer start nl)))
          (when (string-suffix-p "\r" line)
            (setq line (substring line 0 -1)))
          (unless (string-empty-p line)
            (llminate-bridge-deepseek--handle-line line)))
        (setq start (1+ nl)))
      (setq llminate-bridge-deepseek--line-buffer
            (if (= start 0)
                llminate-bridge-deepseek--line-buffer
              (substring llminate-bridge-deepseek--line-buffer start))))))

(defun llminate-bridge-deepseek--handle-line (line)
  "Parse one NDJSON LINE from DSH and route it to the event handler."
  (let ((trimmed (string-trim line)))
    (unless (string-empty-p trimmed)
      (if (not (eq (aref trimmed 0) ?{))
          (when llminate-bridge-debug-process-output
            (message "[deepseek] Ignoring non-JSON stdout: %.120s" trimmed))
        (let ((event
               (condition-case err
                   (json-parse-string trimmed
                                      :object-type 'plist
                                      :array-type 'list
                                      :null-object nil
                                      :false-object nil)
                 (json-parse-error
                  (message "[deepseek] JSON parse error: %s (line: %.120s)"
                           (error-message-string err) trimmed)
                  nil))))
          (when event
            (condition-case err
                (llminate-bridge-deepseek--handle-event event)
              (error
               (message "[deepseek] Event handling error: %S" err)
               (llminate-bridge-deepseek--fail-turn
                (format "DeepSeek event handling failed: %s"
                        (error-message-string err)))))))))))

(defun llminate-bridge-deepseek--handle-event (event)
  "Dispatch one parsed DSH JSON EVENT."
  (pcase (plist-get event :type)
    ("session"
     (let ((session-id (plist-get event :sessionId)))
       (when session-id
         (llminate-bridge-set-session-id session-id llminate-bridge-backend)
         (setq llminate-bridge-deepseek--session-dir
               (file-name-as-directory
                (expand-file-name (or llminate-bridge--project-dir
                                      default-directory)))))))
    ("status"
     ;; turn_start/step_start/step_end/turn_end are progress markers.
     ;; Text is committed separately via the `text' events.
     nil)
    ("thinking"
     ;; Reasoning is streamed to DSH's stderr in normal mode.  JSON mode
     ;; exposes it here; llminate's chat UI has no reasoning display yet.
     nil)
    ("text"
     (let ((text (plist-get event :text)))
       (when (and (stringp text) (not (string-empty-p text)))
         (llminate-bridge--handle-message
          (list :role "assistant" :content text)))))
    ("tool_call"
     (let ((name (or (plist-get event :tool) "tool"))
           (input (plist-get event :input)))
       (llminate-bridge--handle-tool-use
        (list :name name :input input))))
    ("tool_result"
     (let* ((result (or (plist-get event :result) ""))
            (error-info (plist-get event :error))
            (error-msg (cond ((stringp error-info) error-info)
                             ((and (listp error-info)
                                   (stringp (plist-get error-info :message)))
                              (plist-get error-info :message))))
            (output (if (and error-msg
                             (string= (plist-get event :status) "error")
                             (not (string-empty-p error-msg)))
                        (if (string-empty-p result) error-msg
                          (concat result "\n" error-msg))
                      result)))
       (llminate-bridge--handle-tool-result (list :output output))))
    ("final"
     (unless llminate-bridge-deepseek--finalized
       (let* ((session-id (plist-get event :sessionId))
              (reason (plist-get event :reason))
              (kind (cond ((stringp reason) reason)
                          ((listp reason) (plist-get reason :kind))
                          (t nil)))
              (final-text (or (plist-get event :text) "")))
         (when session-id
           (llminate-bridge-set-session-id session-id llminate-bridge-backend))
         ;; Text normally arrives in committed `text' events before `final'.
         ;; If a provider produced a final answer with no separate text event,
         ;; still deliver it rather than finishing with an empty bubble.
         (when (and (string-empty-p llminate-bridge--accumulated-text)
                    (not (string-empty-p final-text)))
           (llminate-bridge--handle-message
            (list :role "assistant" :content final-text)))
         (if (equal kind "completed")
             (llminate-bridge-deepseek--finish-success kind)
           (llminate-bridge-deepseek--fail-turn
            (format "DeepSeek turn ended with reason: %S"
                    (or reason "unknown")))))))
    ("error"
     (let ((message-text (or (plist-get event :message)
                             "Unknown DeepSeek/DSH error")))
       (unless (stringp message-text)
         (setq message-text (format "%S" message-text)))
       (llminate-bridge-deepseek--fail-turn message-text)))
    (_
     (when llminate-bridge-debug-process-output
       (message "[deepseek] Unhandled DSH event type: %S"
                (plist-get event :type))))))

;;;; Process sentinel

(defun llminate-bridge-deepseek--process-sentinel (proc event)
  "Handle PROC state changes described by EVENT.
`final' normally marks the turn complete before the one-shot process exits.
An exit before a terminal event is reported as an error instead of leaving
the chat stuck in `streaming'."
  (unless (process-live-p proc)
    (when (eq proc llminate-bridge-deepseek--process)
      (setq llminate-bridge-deepseek--process nil)
      ;; DSH writes a newline after every JSON object, but handle a final
      ;; unterminated fragment defensively.
      (unless (string-empty-p llminate-bridge-deepseek--line-buffer)
        (let ((tail llminate-bridge-deepseek--line-buffer))
          (setq llminate-bridge-deepseek--line-buffer "")
          (llminate-bridge-deepseek--handle-line tail)))
      (unless llminate-bridge-deepseek--finalized
        (let* ((exit (process-exit-status proc))
               (stderr-text
                (with-current-buffer (llminate-bridge-process-stderr-buffer 'deepseek)
                  (string-trim (buffer-string))))
               (detail (if (string-empty-p stderr-text) ""
                         (concat ": "
                                 (car (last (split-string stderr-text "\n" t)))))))
          (llminate-bridge-deepseek--fail-turn
           (format "DeepSeek DSH process exited before final result (status %s, event %s)%s"
                   exit (string-trim event) detail))))
      ;; A prompt may have arrived while the previous one-shot process was
      ;; still being reaped.  Now that it is gone, start the queued turn.
      (when (and (eq llminate-bridge--state 'idle)
                 llminate-bridge--prompt-queue)
        (let ((next (pop llminate-bridge--prompt-queue)))
          (llminate-bridge-deepseek--send-prompt (car next) (cdr next)))))))

;;;; Self-registration

(llminate-bridge-register-backend
 '(:name           deepseek
   :label          "DeepSeek (DSH API key)"
   :prefix         "ds"
   :start-fn       llminate-bridge-deepseek--start
   :stop-fn        llminate-bridge-deepseek--stop
   :running-p-fn   llminate-bridge-deepseek--running-p
   :send-prompt-fn llminate-bridge-deepseek--send-prompt
   :resume-fn      llminate-bridge-deepseek--resume))

;; Same bridge with the saved GUI-account route selected explicitly.  Having
;; both names in the registry makes `C-c q b' offer both authentication modes.
(llminate-bridge-register-backend
 '(:name           deepseek-account
   :label          "DeepSeek (DSH GUI account)"
   :prefix         "dsa"
   :start-fn       llminate-bridge-deepseek--start
   :stop-fn        llminate-bridge-deepseek--stop
   :running-p-fn   llminate-bridge-deepseek--running-p
   :send-prompt-fn llminate-bridge-deepseek--send-prompt
   :resume-fn      llminate-bridge-deepseek--resume))

(provide 'llminate-bridge-deepseek)
;;; llminate-bridge-deepseek.el ends here
