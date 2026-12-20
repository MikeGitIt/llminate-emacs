;;; llminate-chat-test.el --- Chat log behaviour -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(ert-deftest llminate-chat/prompt-buffer-is-forced-writable ()
  "`buffer-read-only' is permanent-local: once set it survives the mode.
The accessor must clear it, or the input buffer is stuck for good."
  (let ((b (llminate-chat--prompt-buffer)))
    (with-current-buffer b (setq buffer-read-only t))
    (with-current-buffer b (llminate-chat-prompt-mode))
    (should (buffer-local-value 'buffer-read-only b)) ; mode alone cannot clear it
    (llminate-chat--prompt-buffer)
    (should-not (buffer-local-value 'buffer-read-only b))))

(ert-deftest llminate-chat/settled-block-end ()
  (dolist (c '(("no blank line yet" . nil)
               ("para one\n\npara two" . 10)
               ("a\n\nb\n\nc" . 6)
               ("para\n\n```sh\nls -la" . 6)
               ("```sh\nls -la\n```\n\nafter" . 18)
               ("```sh\nunterminated\n" . nil)))
    (should (equal (llminate-chat--settled-block-end (car c)) (cdr c)))))

(ert-deftest llminate-chat/tool-calls-are-logged-in-order-with-full-output ()
  "Prose is split at tool boundaries so the record keeps the on-screen order,
and the tool output is recorded whole regardless of display limits."
  (llminate-test-reset-chat)
  (let ((big (mapconcat (lambda (i) (format "output line %d" i)) (number-sequence 1 40) "\n")))
    (llminate-chat--log-message "user" "run it")
    (setq llminate-bridge--accumulated-text "Let me check that:")
    (llminate-chat--response-handler 'tool-use '(:name "Bash" :input (:command "rg -n foo src/")))
    (llminate-chat--response-handler 'tool-result big)
    (setq llminate-bridge--accumulated-text "Let me check that:Found it.")
    (llminate-chat--flush-assistant-text)
    (should (equal (mapcar (lambda (m) (plist-get m :role)) (llminate-chat-message-log))
                   '("user" "assistant" "tool_use" "tool_result" "assistant")))
    (let ((result (seq-find (lambda (m) (equal (plist-get m :role) "tool_result"))
                            (llminate-chat-message-log)))
          (use (seq-find (lambda (m) (equal (plist-get m :role) "tool_use"))
                         (llminate-chat-message-log))))
      (should (equal (plist-get result :content) big))
      (should (equal (plist-get use :content) "Bash: rg -n foo src/")))))

(ert-deftest llminate-chat/tool-output-collapses-and-expands ()
  (llminate-test-reset-chat)
  (let ((big (mapconcat (lambda (i) (format "output line %d" i)) (number-sequence 1 40) "\n")))
    (llminate-chat--response-handler 'tool-use '(:name "Bash" :input (:command "ls")))
    (llminate-chat--response-handler 'tool-result big)
    (with-current-buffer (llminate-chat--log-buffer)
      (should (string-match-p "TAB to expand" (buffer-string)))
      (should-not (string-match-p "output line 40" (buffer-string)))
      (let ((pos (text-property-not-all (point-min) (point-max) 'llminate-tool-full nil)))
        (should pos)
        (llminate-chat-toggle-tool-result pos)
        (should (string-match-p "output line 40" (buffer-string)))
        (should (string-match-p "TAB to collapse" (buffer-string)))
        (llminate-chat-toggle-tool-result
         (text-property-not-all (point-min) (point-max) 'llminate-tool-full nil))
        (should-not (string-match-p "output line 40" (buffer-string)))))))

(ert-deftest llminate-chat/bash-tool-shows-the-command ()
  "Claude sends name \"Bash\" with the command in the input; the display
used to print just \"Bash\" and drop the command."
  (should (equal (llminate-chat--tool-use-detail "Bash" '(:command "rg -n foo src/"))
                 "Bash: rg -n foo src/")))

(ert-deftest llminate-chat/incremental-render-settles-blocks ()
  "Completed blocks render while streaming; an open fence holds."
  (skip-unless (and (require 'markdown-mode nil t) (fboundp 'gfm-view-mode)))
  (llminate-test-reset-chat)
  (let ((llminate-chat-render-backend 'markdown)
        (llminate-chat-render-incrementally t))
    (llminate-chat--begin-assistant-turn)
    (cl-flet ((feed (chunk)
                (setq llminate-chat--stream-pending (concat llminate-chat--stream-pending chunk))
                (llminate-chat--flush-stream)
                (- (marker-position llminate-chat--stream-render-marker)
                   (marker-position llminate-chat--stream-start-marker))))
      (should (= 0 (feed "Here is **bold**")))
      (should (> (feed " text.\n\n") 0))
      (let ((settled (feed "```sh\nls\n")))
        (should (= settled (feed "")))          ; open fence: nothing new settles
        (should (> (feed "```\n\nDone.\n") settled))))
    (llminate-chat--end-assistant-turn)))

;;; llminate-chat-test.el ends here
