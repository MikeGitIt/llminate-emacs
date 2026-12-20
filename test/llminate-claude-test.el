;;; llminate-claude-test.el --- Claude Code adapter -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(ert-deftest llminate-claude/partial-stream-renders-text-once ()
  "With --include-partial-messages the deltas AND the final assistant
event both carry the text.  It must appear exactly once."
  (llminate-test-reset-chat)
  (let ((chunks (llminate-test-feed-ndjson
                 (expand-file-name "claude-partial.ndjson" llminate-test-fixtures))))
    (should (= chunks 2))
    (should (= 1 (llminate-test-count-matches "alpha" (llminate-test-chat-text))))
    (should (= 1 (llminate-test-count-matches "epsilon" (llminate-test-chat-text))))
    (should (equal "alpha beta gamma delta epsilon"
                   (mapconcat (lambda (m) (plist-get m :content))
                              (seq-filter (lambda (m) (equal (plist-get m :role) "assistant"))
                                          (llminate-chat-message-log))
                              "")))))

(ert-deftest llminate-claude/plain-stream-still-works ()
  "Without partial messages the single assistant event is rendered."
  (llminate-test-reset-chat)
  (let ((chunks (llminate-test-feed-ndjson
                 (expand-file-name "claude-plain.ndjson" llminate-test-fixtures))))
    (should (= chunks 1))
    (should (= 1 (llminate-test-count-matches "alpha" (llminate-test-chat-text))))))

(ert-deftest llminate-claude/rate-limit-event-is-recorded ()
  "rate_limit_event carries per-window utilization; it must be kept."
  (llminate-test-reset-chat)
  (llminate-test-feed-ndjson (expand-file-name "claude-partial.ndjson" llminate-test-fixtures))
  (let* ((info (llminate-bridge-rate-limit))
         (seven (cdr (assoc "seven_day" (plist-get info :windows)))))
    (should (equal (plist-get info :status) "allowed"))
    (should (= 0.87 (plist-get seven :utilization)))
    (should (string-match-p "7d:87%" (llminate-mode--rate-limit-segment)))))

(ert-deftest llminate-claude/stream-partial-flag-is-passed ()
  (let ((llminate-bridge-claude-stream-partial t))
    (should (member "--include-partial-messages" (llminate-bridge-claude--build-args))))
  (let ((llminate-bridge-claude-stream-partial nil))
    (should-not (member "--include-partial-messages" (llminate-bridge-claude--build-args)))))

;;;; Sentinel

(defun llminate-claude-test--sentinel-scenario (lines last-newline exit-cmd)
  "Feed LINES (with or without LAST-NEWLINE) then end the process with EXIT-CMD.
Returns (STATE END-REASON ERROR-MESSAGE)."
  (let (ends errs)
    (let ((llminate-bridge-end-hook (list (lambda (r) (push r ends))))
          (llminate-bridge-error-hook (list (lambda (m) (push m errs)))))
      (setq llminate-bridge-backend 'claude-code
            llminate-bridge--state 'streaming
            llminate-bridge--accumulated-text ""
            llminate-bridge-claude--line-buffer ""
            llminate-bridge-claude--content-blocks (make-vector 0 nil)
            llminate-bridge-claude--streamed-message nil)
      (let ((proc (start-process "probe" nil exit-cmd)))
        (llminate-bridge-claude--process-filter
         proc (concat (string-join lines "\n") (if last-newline "\n" "")))
        (while (process-live-p proc) (accept-process-output proc 0.05))
        (llminate-bridge-claude--process-sentinel
         proc (if (equal exit-cmd "false") "exited abnormally with code 1\n" "finished\n")))
      (list llminate-bridge--state (car ends) (car errs)))))

(defconst llminate-claude-test--delta
  "{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"text_delta\",\"text\":\"hello\"}}}")
(defconst llminate-claude-test--start
  "{\"type\":\"stream_event\",\"event\":{\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"text\",\"text\":\"\"}}}")
(defconst llminate-claude-test--result
  "{\"type\":\"result\",\"subtype\":\"success\",\"session_id\":\"S1\"}")

(ert-deftest llminate-claude/sentinel-normal-turn ()
  (pcase-let ((`(,state ,end ,err)
               (llminate-claude-test--sentinel-scenario
                (list llminate-claude-test--start llminate-claude-test--delta llminate-claude-test--result)
                t "true")))
    (should (eq state 'idle)) (should (equal end "complete")) (should-not err)))

(ert-deftest llminate-claude/sentinel-flushes-unterminated-last-line ()
  "A final `result' without its newline used to be dropped, leaving the
turn open and reporting a clean exit as \"exited unexpectedly: finished\"."
  (pcase-let ((`(,state ,end ,err)
               (llminate-claude-test--sentinel-scenario
                (list llminate-claude-test--start llminate-claude-test--delta llminate-claude-test--result)
                nil "true")))
    (should (eq state 'idle)) (should (equal end "complete")) (should-not err)))

(ert-deftest llminate-claude/sentinel-clean-exit-without-result-closes-turn ()
  (pcase-let ((`(,state ,end ,err)
               (llminate-claude-test--sentinel-scenario
                (list llminate-claude-test--start llminate-claude-test--delta) t "true")))
    (should (eq state 'idle)) (should (equal end "complete")) (should-not err)))

(ert-deftest llminate-claude/sentinel-reports-real-crash ()
  (pcase-let ((`(,state ,end ,err)
               (llminate-claude-test--sentinel-scenario
                (list llminate-claude-test--start llminate-claude-test--delta) t "false")))
    (should (eq state 'idle)) (should-not end)
    (should (string-match-p "exited unexpectedly" err))))

;;;; Live

(ert-deftest llminate-claude/live-turn-streams-and-finishes ()
  "A real turn through the pipeline: text arrives in pieces, no error, idle at the end."
  :tags '(live)
  (skip-unless (and (llminate-test-live-p) (executable-find "claude")))
  (llminate-test-with-temp-dir dir
    (llminate-test-reset-chat)
    (let ((llminate-bridge-backend 'claude-code)
          (llminate-bridge-claude-stream-partial t)
          errs arrivals)
      (add-hook 'llminate-bridge-error-hook (lambda (m) (push m errs)))
      (llminate-bridge-start dir)
      (llminate-bridge-send-prompt
       "Count from 1 to 30, one number per line, nothing else."
       (lambda (type data) (when (eq type 'message) (push (length data) arrivals))))
      (let ((deadline (+ (float-time) 120)))
        (while (and (< (float-time) deadline) (not (eq llminate-bridge--state 'idle)))
          (accept-process-output nil 0.05)))
      (should (eq llminate-bridge--state 'idle))
      (should-not errs)
      (should (> (length arrivals) 1)))))

;;; llminate-claude-test.el ends here
