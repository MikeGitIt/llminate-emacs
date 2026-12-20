;;; llminate-session-test.el --- Sessions, transcripts, resume -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(defun llminate-session-test--log (&rest pairs)
  "Fill the message log from PAIRS of role/content."
  (llminate-chat-clear-message-log)
  (while pairs
    (llminate-chat--log-message (pop pairs) (pop pairs))))

(ert-deftest llminate-session/sessions-file-round-trips-as-an-array ()
  "A list of plists must be written as a JSON array; `json-encode' on
a list of plists produced an object nobody could read back."
  (llminate-test-with-temp-dir dir
    (llminate-session--write-sessions
     (list (list :session_id "A" :project_dir dir :timestamp "2026-01-01T00:00:00")
           (list :session_id "B" :project_dir dir :timestamp "2026-01-02T00:00:00")))
    (let ((read (llminate-session--read-sessions)))
      (should (= 2 (length read)))
      (should (equal (mapcar (lambda (s) (plist-get s :session_id)) read) '("A" "B"))))))

(ert-deftest llminate-session/resume-targets-the-chosen-session-and-replays ()
  "Resuming OLD must make the next turn use OLD, and put its conversation
back in the chat log.  It used to continue the current session and leave
the chat untouched."
  (llminate-test-with-temp-dir dir
    (let ((llminate-bridge-backend 'claude-code))
      (llminate-session--write-sessions
       (list (list :session_id "OLD" :project_dir dir :timestamp (format-time-string "%Y-%m-%dT%H:%M:%S"))))
      ;; a saved conversation under OLD
      (llminate-bridge-set-session-id "OLD" 'claude-code)
      (setq llminate-bridge-claude--session-id "OLD")
      (llminate-session-test--log "user" "first question" "assistant" "first answer")
      (llminate-session-export-chatlog)
      ;; now a different live session with an empty log
      (llminate-chat-clear-message-log)
      (setq llminate-bridge-claude--session-id "CURRENT")
      (llminate-bridge-set-session-id "CURRENT" 'claude-code)
      (llminate-test-reset-chat)
      (cl-letf (((symbol-function 'llminate-bridge-claude--setup) #'ignore))
        (llminate-session-resume "OLD"))
      (should (equal llminate-bridge-claude--session-id "OLD"))
      (should (equal (llminate-bridge-session-id) "OLD"))
      (should (member "--resume" (llminate-bridge-claude--build-args)))
      (should (= 2 (length (llminate-chat-message-log))))
      (should (string-match-p "first question" (llminate-test-chat-text)))
      (llminate-bridge-stop))))

(ert-deftest llminate-session/export-refuses-to-shrink-a-transcript ()
  "Writing fewer messages than are on disk means the in-memory log is
incomplete; writing would destroy the record."
  (llminate-test-with-temp-dir dir
    (let ((llminate-bridge-backend 'claude-code))
      (llminate-bridge-set-session-id "G" 'claude-code)
      (llminate-session-test--log "user" "q1" "assistant" "a1" "user" "q2" "assistant" "a2")
      (llminate-session-export-chatlog)
      (llminate-session-test--log "user" "orphan")
      (should-not (llminate-session-export-chatlog))
      (should (= 4 (length (llminate-session-load-transcript "G")))))))

(ert-deftest llminate-session/markdown-transcript-parses-back-including-tools ()
  (llminate-test-with-temp-dir dir
    (let ((llminate-bridge-backend 'claude-code))
      (llminate-bridge-set-session-id "MD" 'claude-code)
      (llminate-chat-clear-message-log)
      (llminate-chat--log-message "user" "run it")
      (llminate-chat--log-entry '(:role "tool_use" :tool "Bash" :content "Bash: ls -la"))
      (llminate-chat--log-entry '(:role "tool_result" :content "total 0\ndrwx a\n"))
      (llminate-chat--log-message "assistant" "done")
      (llminate-session-export-chatlog)
      (let ((parsed (llminate-session--parse-markdown-transcript
                     (llminate-session--transcript-path "MD" "md"))))
        (should (equal (mapcar (lambda (m) (plist-get m :role)) parsed)
                       '("user" "tool_use" "tool_result" "assistant")))
        (should (equal (plist-get (nth 2 parsed) :content) "total 0\ndrwx a"))))))

(ert-deftest llminate-session/auto-resume-policy ()
  "nil never resumes; t always; a number only within that many seconds."
  (llminate-test-with-temp-dir dir
    (cl-flet ((saved-ago (secs)
                (llminate-session--write-sessions
                 (list (list :session_id "SAVED" :project_dir dir
                             :timestamp (format-time-string
                                         "%Y-%m-%dT%H:%M:%S"
                                         (time-subtract (current-time) secs)))))))
      (saved-ago 60)
      (dolist (case '((nil . nil) (t . "SAVED") (10 . nil) (28800 . "SAVED")))
        (let ((llminate-session-auto-resume (car case)))
          (should (equal (llminate-session-resume-candidate dir) (cdr case)))))
      (saved-ago (* 2 24 3600))
      (let ((llminate-session-auto-resume 28800))
        (should-not (llminate-session-resume-candidate dir)))
      (let ((llminate-session-auto-resume t))
        (should (equal (llminate-session-resume-candidate dir) "SAVED"))))))

(ert-deftest llminate-session/start-honours-auto-resume-without-advice ()
  (should-not (advice-member-p 'llminate-session--maybe-resume 'llminate-bridge-start))
  (llminate-test-with-temp-dir dir
    (let ((llminate-bridge-backend 'claude-code)
          (llminate-session-auto-resume t))
      (llminate-session--write-sessions
       (list (list :session_id "AUTO" :project_dir dir :timestamp (format-time-string "%Y-%m-%dT%H:%M:%S"))))
      (setq llminate-bridge-claude--session-id nil llminate-bridge--state 'stopped)
      (cl-letf (((symbol-function 'llminate-bridge-claude--setup) #'ignore))
        (llminate-bridge-start dir))
      (should (equal llminate-bridge-claude--session-id "AUTO"))
      (llminate-bridge-stop))))

;;; llminate-session-test.el ends here
