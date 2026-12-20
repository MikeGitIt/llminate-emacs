;;; llminate-codex-test.el --- Codex CLI adapter, both transports -*- lexical-binding: t; -*-

;;; Commentary:

;; Fixtures are real output from codex-cli 0.174.0:
;;
;;   codex-exec.ndjson        `codex exec --json', a plain reply
;;   codex-exec-tool.ndjson   the same, with a command_execution item
;;   codex-appserver.ndjson   `codex app-server --stdio' traffic as the
;;                            adapter itself received it across two turns,
;;                            one plain and one running a command; the
;;                            account/MCP/remote-control notifications are
;;                            removed, nothing else is edited.

;;; Code:

(require 'llminate-test-helpers)

(defun llminate-codex-test--fixture-field (file regexp)
  "Return group 1 of the first REGEXP match in fixture FILE."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file llminate-test-fixtures))
    (goto-char (point-min))
    (and (re-search-forward regexp nil t) (match-string 1))))

(defun llminate-codex-test--reset ()
  "Put the Codex adapter in the state it has before a turn's first line."
  (llminate-test-reset-chat)
  (setq llminate-bridge-backend 'codex-cli
        llminate-bridge--state 'streaming
        llminate-bridge-codex--line-buffer ""
        llminate-bridge-codex--session-id nil
        llminate-bridge-codex--as-line-buffer ""
        llminate-bridge-codex--as-thread-id nil
        llminate-bridge-codex--as-next-id 0
        llminate-bridge-codex--as-pending (make-hash-table :test 'eql))
  (llminate-bridge-set-session-id nil 'codex-cli))

(defun llminate-codex-test--feed (file handler)
  "Feed each line of fixture FILE to HANDLER."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file llminate-test-fixtures))
    (goto-char (point-min))
    (while (not (eobp))
      (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
        (unless (string-empty-p line)
          (funcall handler line)
          ;; Between turns a real session goes through `llminate-chat-send'
          ;; and `llminate-bridge-send-prompt', which start a fresh assistant
          ;; turn and re-arm the response callback the adapter cleared at
          ;; turn end.  A fixture holding two turns needs the same at the
          ;; boundary, or the second turn is delivered to nobody.
          (when (string-match-p "\"turn[./]completed\"" line)
            (setq llminate-chat--assistant-turn-started nil
                  llminate-bridge--response-callback #'llminate-chat--response-handler))))
      (forward-line 1))))

;;;; exec transport

(ert-deftest llminate-codex/exec-plain-reply ()
  (llminate-codex-test--reset)
  (llminate-codex-test--feed "codex-exec.ndjson" #'llminate-bridge-codex--handle-line)
  (should (equal (llminate-bridge-session-id 'codex-cli)
                 (llminate-codex-test--fixture-field "codex-exec.ndjson" "\"thread_id\":\"\\([^\"]+\\)\"")))
  (should (eq llminate-bridge--state 'idle))
  (should (= 1 (llminate-test-count-matches "alpha beta gamma delta epsilon" (llminate-test-chat-text))))
  (should (equal (plist-get (seq-find (lambda (m) (equal (plist-get m :role) "assistant"))
                                      (llminate-chat-message-log))
                            :content)
                 "alpha beta gamma delta epsilon")))

(ert-deftest llminate-codex/exec-command-execution-is-a-tool-call ()
  (llminate-codex-test--reset)
  (llminate-codex-test--feed "codex-exec-tool.ndjson" #'llminate-bridge-codex--handle-line)
  (let* ((log (llminate-chat-message-log))
         (roles (mapcar (lambda (m) (plist-get m :role)) log))
         (use (seq-find (lambda (m) (equal (plist-get m :role) "tool_use")) log))
         (result (seq-find (lambda (m) (equal (plist-get m :role) "tool_result")) log)))
    (should (member "tool_use" roles))
    (should (member "tool_result" roles))
    (should (string-match-p "cat note.txt" (plist-get use :content)))
    (should (equal (plist-get result :content) "x = 1\n"))
    (should (= 1 (llminate-test-count-matches "DONE" (llminate-test-chat-text))))
    (should (eq llminate-bridge--state 'idle))))

(ert-deftest llminate-codex/exec-resume-is-a-subcommand ()
  (let ((llminate-bridge-codex--session-id nil)
        (llminate-bridge-model nil)
        (llminate-bridge-extra-args nil))
    (should (member "--json" (llminate-bridge-codex--build-args)))
    (should-not (member "resume" (llminate-bridge-codex--build-args))))
  (let ((llminate-bridge-codex--session-id "T-123")
        (llminate-bridge-model nil)
        (llminate-bridge-extra-args nil))
    (should (equal (last (llminate-bridge-codex--build-args) 2) '("resume" "T-123")))))

;;;; exec sentinel

(defconst llminate-codex-test--started "{\"type\":\"thread.started\",\"thread_id\":\"T-S\"}")
(defconst llminate-codex-test--turn "{\"type\":\"turn.started\"}")
(defconst llminate-codex-test--text
  "{\"type\":\"item.completed\",\"item\":{\"id\":\"i\",\"type\":\"agent_message\",\"text\":\"hello\"}}")
(defconst llminate-codex-test--done "{\"type\":\"turn.completed\",\"usage\":{}}")

(defun llminate-codex-test--sentinel (lines last-newline exit-cmd)
  "Feed LINES then end the process with EXIT-CMD.  Returns (STATE END ERROR)."
  (let (ends errs)
    (let ((llminate-bridge-end-hook (list (lambda (r) (push r ends))))
          (llminate-bridge-error-hook (list (lambda (m) (push m errs)))))
      (llminate-codex-test--reset)
      (let ((proc (start-process "probe" nil exit-cmd)))
        (llminate-bridge-codex--process-filter
         proc (concat (string-join lines "\n") (if last-newline "\n" "")))
        (while (process-live-p proc) (accept-process-output proc 0.05))
        (llminate-bridge-codex--process-sentinel
         proc (if (equal exit-cmd "false") "exited abnormally with code 1\n" "finished\n")))
      (list llminate-bridge--state (car ends) (car errs)))))

(ert-deftest llminate-codex/sentinel-normal-turn ()
  (pcase-let ((`(,state ,end ,err)
               (llminate-codex-test--sentinel
                (list llminate-codex-test--started llminate-codex-test--turn
                      llminate-codex-test--text llminate-codex-test--done)
                t "true")))
    (should (eq state 'idle)) (should (equal end "complete")) (should-not err)))

(ert-deftest llminate-codex/sentinel-flushes-unterminated-last-line ()
  (pcase-let ((`(,state ,end ,err)
               (llminate-codex-test--sentinel
                (list llminate-codex-test--started llminate-codex-test--turn
                      llminate-codex-test--text llminate-codex-test--done)
                nil "true")))
    (should (eq state 'idle)) (should (equal end "complete")) (should-not err)))

(ert-deftest llminate-codex/sentinel-clean-exit-closes-turn ()
  (pcase-let ((`(,state ,end ,err)
               (llminate-codex-test--sentinel
                (list llminate-codex-test--started llminate-codex-test--turn llminate-codex-test--text)
                t "true")))
    (should (eq state 'idle)) (should (equal end "complete")) (should-not err)))

(ert-deftest llminate-codex/sentinel-reports-real-crash ()
  (pcase-let ((`(,state ,end ,err)
               (llminate-codex-test--sentinel
                (list llminate-codex-test--started llminate-codex-test--turn llminate-codex-test--text)
                t "false")))
    (should (eq state 'idle)) (should-not end)
    (should (string-match-p "exited unexpectedly" err))))

;;;; app-server transport

(ert-deftest llminate-codex/app-server-two-turns-with-a-command ()
  "Real JSON-RPC traffic: streaming deltas render once per turn, the
thread id is captured, a command shows as a tool call with its output."
  (llminate-codex-test--reset)
  (setq llminate-bridge--state 'starting)
  (llminate-codex-test--feed "codex-appserver.ndjson" #'llminate-bridge-codex--as-handle-line)
  (should (equal (llminate-bridge-session-id 'codex-cli)
                 (llminate-codex-test--fixture-field "codex-appserver.ndjson" "\"threadId\":\"\\([^\"]+\\)\"")))
  (should (eq llminate-bridge--state 'idle))
  (let ((text (llminate-test-chat-text)))
    (should (= 1 (llminate-test-count-matches "alpha beta gamma delta epsilon" text)))
    (should (= 1 (llminate-test-count-matches "DONE" text))))
  (let* ((log (llminate-chat-message-log))
         (roles (mapcar (lambda (m) (plist-get m :role)) log)))
    (should (member "tool_use" roles))
    (should (seq-some (lambda (m) (and (equal (plist-get m :role) "tool_result")
                                       (string-match-p "x = 1" (or (plist-get m :content) ""))))
                      log))
    ;; Turn 1 is one reply; turn 2 is prose, the command, its output, then
    ;; "DONE" -- prose is split at the tool boundary so the record keeps
    ;; the order it happened in.
    (should (equal roles '("assistant" "assistant" "tool_use" "tool_result" "assistant")))))

(ert-deftest llminate-codex/app-server-ignores-replies-it-did-not-ask-for ()
  "A reply whose id matches no pending request is dropped, not an error."
  (llminate-codex-test--reset)
  (llminate-bridge-codex--as-handle-line "{\"id\":999,\"result\":{\"ok\":true}}")
  (llminate-bridge-codex--as-handle-line "not json at all")
  (should (eq llminate-bridge--state 'streaming)))

(ert-deftest llminate-codex/app-server-resume-asks-for-the-thread ()
  (let (sent)
    (cl-letf (((symbol-function 'llminate-bridge-codex--as-request)
               (lambda (method params &optional _cb) (push (cons method params) sent))))
      (let ((llminate-bridge-codex--as-resume-id "T-OLD")
            (llminate-bridge--project-dir "/tmp/"))
        (llminate-bridge-codex--as-initialized '(:ok t))
        (should (equal (car (car sent)) "thread/resume"))
        (should (equal (plist-get (cdr (car sent)) :threadId) "T-OLD")))
      (setq sent nil)
      (let ((llminate-bridge-codex--as-resume-id nil)
            (llminate-bridge--project-dir "/tmp/"))
        (llminate-bridge-codex--as-initialized '(:ok t))
        (should (equal (car (car sent)) "thread/start"))))))

;;;; live

(ert-deftest llminate-codex/live-app-server-turn ()
  :tags '(live)
  (skip-unless (and (llminate-test-live-p) (executable-find "codex")))
  (llminate-test-with-temp-dir dir
    (llminate-test-reset-chat)
    (let ((llminate-bridge-backend 'codex-cli)
          (llminate-bridge-codex-transport 'app-server)
          (llminate-bridge-codex-sandbox "read-only")
          errs)
      (add-hook 'llminate-bridge-error-hook (lambda (m) (push m errs)))
      (cl-letf (((symbol-function 'llminate-bridge-codex--setup) #'ignore))
        (llminate-bridge-start dir))
      (let ((deadline (+ (float-time) 60)))
        (while (and (< (float-time) deadline) (not (eq llminate-bridge--state 'idle)))
          (accept-process-output nil 0.05)))
      (should (eq llminate-bridge--state 'idle))
      (llminate-bridge-send-prompt "Reply with exactly: alpha beta gamma" #'llminate-chat--response-handler)
      (let ((deadline (+ (float-time) 180)))
        (while (and (< (float-time) deadline) (not (eq llminate-bridge--state 'idle)))
          (accept-process-output nil 0.05)))
      (should (eq llminate-bridge--state 'idle))
      (should-not errs)
      (should (= 1 (llminate-test-count-matches "alpha beta gamma" (llminate-test-chat-text))))
      (llminate-bridge-stop))))

;;; llminate-codex-test.el ends here
