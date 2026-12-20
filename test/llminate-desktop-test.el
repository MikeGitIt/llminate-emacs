;;; llminate-desktop-test.el --- desktop-save-mode round trip -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)
(require 'desktop)

(ert-deftest llminate-desktop/panels-survive-a-desktop-round-trip ()
  "The panel buffers are saved by desktop and recreated in their modes,
and a prompt saved read-only comes back writable.
`desktop-read' is a no-op in batch, so the saved file is loaded the way
it would load it."
  (llminate-test-with-temp-dir dir
    (let ((desktop-restore-frames nil)
          (desktop-base-file-name ".emacs.desktop")
          (names '("*llminate Chat*" "*llminate Prompt*" "*llminate Activity*"
                   "*llminate Process: claude-code*")))
      (llminate-chat--log-buffer)
      (with-current-buffer (llminate-chat--prompt-buffer) (setq buffer-read-only t))
      (llminate-layout--activity-buffer)
      (llminate-bridge-process-buffer 'claude-code)
      (desktop-save dir t)
      (dolist (n names) (kill-buffer n))
      (should-not (seq-some #'get-buffer names))
      (defvar desktop-first-buffer) (defvar desktop-buffer-ok-count) (defvar desktop-buffer-fail-count)
      (setq desktop-first-buffer nil desktop-buffer-ok-count 0 desktop-buffer-fail-count 0)
      (load (expand-file-name ".emacs.desktop" dir) nil t)
      (run-hooks 'desktop-after-read-hook)
      (should (= 0 desktop-buffer-fail-count))
      (should (equal (mapcar (lambda (n) (buffer-local-value 'major-mode (get-buffer n))) names)
                     '(llminate-chat-mode llminate-chat-prompt-mode llminate-activity-mode
                       llminate-process-log-mode)))
      (should-not (buffer-local-value 'buffer-read-only (get-buffer "*llminate Prompt*"))))))

;;; llminate-desktop-test.el ends here
