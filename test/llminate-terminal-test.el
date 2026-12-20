;;; llminate-terminal-test.el --- Project terminal -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(defun llminate-terminal-test--wait-for (buffer regexp &optional secs)
  "Wait until BUFFER's text matches REGEXP, up to SECS.  Returns non-nil on match."
  (let ((deadline (+ (float-time) (or secs 8))))
    (while (and (< (float-time) deadline)
                (not (string-match-p regexp (with-current-buffer buffer (buffer-string)))))
      (accept-process-output nil 0.1))
    (and (string-match-p regexp (with-current-buffer buffer (buffer-string))) t)))

(defun llminate-terminal-test--kill (buffer)
  (when (buffer-live-p buffer)
    (when-let* ((p (get-buffer-process buffer))) (set-process-query-on-exit-flag p nil))
    (kill-buffer buffer)))

(ert-deftest llminate-terminal/vterm-needs-its-compiled-module ()
  "vterm.el on the load path with no vterm-module.so is not a usable vterm."
  (llminate-test-with-temp-dir dir
    (with-temp-file (expand-file-name "vterm.el" dir) (insert ";; sources only\n(provide 'vterm)\n"))
    (let ((load-path (cons dir load-path)))
      (cl-letf (((symbol-function 'vterm) #'ignore))
        (should (fboundp 'vterm))
        (should-not (llminate-terminal--vterm-module-p))
        (should-not (memq 'vterm (llminate-terminal-available-backends)))))))

(ert-deftest llminate-terminal/shell-and-eshell-send-and-capture ()
  (dolist (backend '(shell eshell))
    (llminate-test-with-temp-dir dir
      (let* ((llminate-terminal-backend backend)
             (buf (llminate-terminal)))
        (unwind-protect
            (progn
              (should (equal (buffer-local-value 'default-directory buf) dir))
              (llminate-terminal--send buf "echo LLMINATE_OK_42" t)
              (should (llminate-terminal-test--wait-for buf "LLMINATE_OK_42"))
              (with-current-buffer (llminate-chat--prompt-buffer) (erase-buffer))
              (llminate-terminal-to-prompt 10)
              (should (string-match-p "LLMINATE_OK_42"
                                      (with-current-buffer (llminate-chat--prompt-buffer) (buffer-string)))))
          (llminate-terminal-test--kill buf))))))

(ert-deftest llminate-terminal/reruns-the-agents-last-command ()
  (llminate-test-with-temp-dir dir
    (llminate-chat-clear-message-log)
    (llminate-chat--log-entry '(:role "tool_use" :tool "Bash" :content "Bash: echo FROM_THE_AGENT"))
    (should (equal (llminate-terminal-last-agent-command) "echo FROM_THE_AGENT"))
    (let ((llminate-terminal-backend 'shell)
          (llminate-terminal-confirm-run nil))
      (llminate-terminal-run-last-command t)
      (let ((buf (get-buffer (llminate-terminal-buffer-name))))
        (unwind-protect
            (should (llminate-terminal-test--wait-for buf "FROM_THE_AGENT"))
          (llminate-terminal-test--kill buf))))))

;;; llminate-terminal-test.el ends here
