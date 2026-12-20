;;; llminate-deepseek-test.el --- DeepSeek via DSH headless -*- lexical-binding: t; -*-

;;; Commentary:

;; What is real here and what is not:
;;
;;   deepseek-error.ndjson    REAL output of `dsh --profile headless --json'
;;                            0.3.0-rc.4: the session, the status phases, and
;;                            a `final' whose reason is an error (no API key
;;                            in the launching environment).  Tests against
;;                            it exercise the session id capture, the status
;;                            events, and the failure path exactly as the
;;                            CLI produces them.
;;
;;   The successful-turn tests use the event shapes the adapter documents
;;   (`text', `tool_call', `tool_result', `final' with kind "completed").
;;   They have NOT been checked against a real successful turn, because no
;;   DeepSeek credential was available on the machine this suite was
;;   written on.  They prove the adapter handles what it says it handles;
;;   they do not prove the CLI says it.  `make test-live' with a credential
;;   present runs a real turn and is the check that closes that gap.

;;; Code:

(require 'llminate-test-helpers)

(defun llminate-deepseek-test--reset ()
  (llminate-test-reset-chat)
  (setq llminate-bridge-backend 'deepseek
        llminate-bridge--state 'streaming
        llminate-bridge-deepseek--line-buffer ""
        llminate-bridge-deepseek--finalized nil)
  (llminate-bridge-set-session-id nil 'deepseek))

(defun llminate-deepseek-test--feed-lines (lines)
  (dolist (l lines) (llminate-bridge-deepseek--handle-line l)))

(defun llminate-deepseek-test--feed-fixture (file)
  (with-temp-buffer
    (insert-file-contents (expand-file-name file llminate-test-fixtures))
    (goto-char (point-min))
    (while (not (eobp))
      (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
        (unless (string-empty-p line) (llminate-bridge-deepseek--handle-line line)))
      (forward-line 1))))

;;;; Real output: the failure path

(ert-deftest llminate-deepseek/real-error-turn-fails-cleanly ()
  "A turn DSH ends with an error reason reports the error and goes idle.
Captured from a real run without a credential."
  (llminate-deepseek-test--reset)
  (let (errs)
    (let ((llminate-bridge-error-hook (list (lambda (m) (push m errs)))))
      (llminate-deepseek-test--feed-fixture "deepseek-error.ndjson"))
    (should (equal (llminate-bridge-session-id 'deepseek)
                   "session-00e46361-9fc2-426f-bb45-b0d628ef0aa5"))
    (should (eq llminate-bridge--state 'idle))
    (should llminate-bridge-deepseek--finalized)
    (should (= 1 (length errs)))
    (should (string-match-p "no API key" (car errs)))
    ;; nothing was rendered as a reply
    (should-not (seq-find (lambda (m) (equal (plist-get m :role) "assistant"))
                          (llminate-chat-message-log)))))

;;;; Argument construction

(ert-deftest llminate-deepseek/args-for-a-fresh-and-a-resumed-turn ()
  (let ((llminate-bridge-backend 'deepseek)
        (llminate-bridge-deepseek-auth 'api-key)
        (llminate-bridge-deepseek-extra-args nil))
    (llminate-bridge-set-session-id nil 'deepseek)
    (let ((args (llminate-bridge-deepseek--build-args)))
      (should (equal (seq-take args 2) (list "--profile" llminate-bridge-deepseek-profile)))
      (should (member "--json" args))
      (should-not (member "--session-id" args))
      (should (equal (car (last args)) "-")))      ; prompt on stdin
    (llminate-bridge-set-session-id "session-abc" 'deepseek)
    (let ((args (llminate-bridge-deepseek--build-args)))
      (should (equal (nth (1+ (seq-position args "--session-id")) args) "session-abc")))
    (llminate-bridge-set-session-id nil 'deepseek)))

(ert-deftest llminate-deepseek/account-route-needs-its-overlay-file ()
  (let ((llminate-bridge-backend 'deepseek)
        (llminate-bridge-deepseek-auth 'account)
        (llminate-bridge-deepseek-account-patch "/nonexistent/overlay.yml"))
    (should-error (llminate-bridge-deepseek--build-args) :type 'user-error)))

;;;; Documented shapes: the success path (not yet verified against the CLI)

(ert-deftest llminate-deepseek/documented-success-turn ()
  (llminate-deepseek-test--reset)
  (llminate-deepseek-test--feed-lines
   (list "{\"type\":\"session\",\"sessionId\":\"session-ok\",\"cwd\":\"/tmp\"}"
         "{\"type\":\"status\",\"phase\":\"turn_start\",\"turn\":1}"
         "{\"type\":\"text\",\"text\":\"alpha beta \"}"
         "{\"type\":\"text\",\"text\":\"gamma\"}"
         "{\"type\":\"final\",\"sessionId\":\"session-ok\",\"reason\":{\"kind\":\"completed\"},\"text\":\"alpha beta gamma\"}"))
  (should (equal (llminate-bridge-session-id 'deepseek) "session-ok"))
  (should (eq llminate-bridge--state 'idle))
  (should (= 1 (llminate-test-count-matches "alpha beta gamma" (llminate-test-chat-text)))))

(ert-deftest llminate-deepseek/documented-final-text-is-used-only-when-nothing-streamed ()
  "`final' carries the whole reply; it must not be rendered a second time
after `text' events already delivered it."
  (llminate-deepseek-test--reset)
  (llminate-deepseek-test--feed-lines
   (list "{\"type\":\"session\",\"sessionId\":\"s\"}"
         "{\"type\":\"text\",\"text\":\"only once\"}"
         "{\"type\":\"final\",\"sessionId\":\"s\",\"reason\":{\"kind\":\"completed\"},\"text\":\"only once\"}"))
  (should (= 1 (llminate-test-count-matches "only once" (llminate-test-chat-text))))
  (llminate-deepseek-test--reset)
  (llminate-deepseek-test--feed-lines
   (list "{\"type\":\"session\",\"sessionId\":\"s\"}"
         "{\"type\":\"final\",\"sessionId\":\"s\",\"reason\":{\"kind\":\"completed\"},\"text\":\"from final\"}"))
  (should (= 1 (llminate-test-count-matches "from final" (llminate-test-chat-text)))))

(ert-deftest llminate-deepseek/documented-tool-call-and-result ()
  (llminate-deepseek-test--reset)
  (llminate-deepseek-test--feed-lines
   (list "{\"type\":\"session\",\"sessionId\":\"s\"}"
         "{\"type\":\"tool_call\",\"tool\":\"bash\",\"input\":{\"command\":\"cat note.txt\"}}"
         "{\"type\":\"tool_result\",\"status\":\"ok\",\"result\":\"x = 1\\n\"}"
         "{\"type\":\"tool_call\",\"tool\":\"bash\",\"input\":{\"command\":\"false\"}}"
         "{\"type\":\"tool_result\",\"status\":\"error\",\"result\":\"\",\"error\":{\"message\":\"exit 1\"}}"
         "{\"type\":\"final\",\"sessionId\":\"s\",\"reason\":{\"kind\":\"completed\"},\"text\":\"DONE\"}"))
  (let* ((log (llminate-chat-message-log))
         (results (seq-filter (lambda (m) (equal (plist-get m :role) "tool_result")) log)))
    (should (= 2 (seq-count (lambda (m) (equal (plist-get m :role) "tool_use")) log)))
    (should (equal (plist-get (nth 0 results) :content) "x = 1\n"))
    (should (string-match-p "exit 1" (plist-get (nth 1 results) :content)))
    (should (eq llminate-bridge--state 'idle))))

;;;; Sentinel

(ert-deftest llminate-deepseek/exit-before-final-is-an-error-and-flushes-the-tail ()
  (llminate-deepseek-test--reset)
  (let (errs ends)
    (let ((llminate-bridge-error-hook (list (lambda (m) (push m errs))))
          (llminate-bridge-end-hook (list (lambda (r) (push r ends)))))
      ;; a turn whose final line arrives without its newline, then exit 0
      (let ((proc (start-process "probe" nil "true")))
        (setq llminate-bridge-deepseek--process proc)
        (llminate-bridge-deepseek--process-filter
         proc (concat "{\"type\":\"session\",\"sessionId\":\"s\"}\n"
                      "{\"type\":\"final\",\"sessionId\":\"s\",\"reason\":{\"kind\":\"completed\"},\"text\":\"tail\"}"))
        (while (process-live-p proc) (accept-process-output proc 0.05))
        (llminate-bridge-deepseek--process-sentinel proc "finished\n"))
      (should (equal (car ends) "complete"))
      (should-not errs)
      ;; and a process that dies with no final at all
      (llminate-deepseek-test--reset)
      (let ((proc (start-process "probe" nil "false")))
        (setq llminate-bridge-deepseek--process proc)
        (llminate-bridge-deepseek--process-filter proc "{\"type\":\"session\",\"sessionId\":\"s\"}\n")
        (while (process-live-p proc) (accept-process-output proc 0.05))
        (llminate-bridge-deepseek--process-sentinel proc "exited abnormally with code 1\n"))
      (should (string-match-p "exited before final" (car errs)))
      (should (eq llminate-bridge--state 'idle)))))

;;;; Live

(ert-deftest llminate-deepseek/live-turn ()
  "A real DSH turn.  Needs a DeepSeek credential in the environment."
  :tags '(live)
  (skip-unless (and (llminate-test-live-p) (executable-find "dsh")))
  (llminate-test-with-temp-dir dir
    (llminate-test-reset-chat)
    (let ((llminate-bridge-backend 'deepseek) errs)
      (add-hook 'llminate-bridge-error-hook (lambda (m) (push m errs)))
      (llminate-bridge-start dir)
      (llminate-bridge-send-prompt "Reply with exactly: alpha beta gamma" #'llminate-chat--response-handler)
      (let ((deadline (+ (float-time) 180)))
        (while (and (< (float-time) deadline) (not (eq llminate-bridge--state 'idle)))
          (accept-process-output nil 0.05)))
      (should (eq llminate-bridge--state 'idle))
      (should-not errs)
      (should (= 1 (llminate-test-count-matches "alpha beta gamma" (llminate-test-chat-text))))
      (llminate-bridge-stop))))

;;; llminate-deepseek-test.el ends here
