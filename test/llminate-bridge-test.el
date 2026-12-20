;;; llminate-bridge-test.el --- Bridge state machine -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(ert-deftest llminate-bridge/failed-native-start-does-not-wedge ()
  "A spawn that fails must leave the state at `stopped', not `starting'.
Otherwise every later `llminate-bridge-start' refuses with
\"already running\" and the bridge is dead for the session."
  (llminate-test-with-temp-dir dir
    (let ((llminate-bridge-backend 'llminate)
          (llminate-bridge-executable "llminate-definitely-not-on-path"))
      (setq llminate-bridge--state 'stopped)
      (should-error (llminate-bridge-start dir) :type 'file-missing)
      (should (eq llminate-bridge--state 'stopped))
      (should-not (llminate-bridge-running-p)))))

(ert-deftest llminate-bridge/switch-backend-resets-state ()
  "State does not leak from one backend to the next.
The Claude adapter reads \"not stopped\" as running, so a stale
`starting' from the native backend made it refuse to start."
  (llminate-test-with-temp-dir dir
    (let ((llminate-bridge-backend 'llminate))
      (setq llminate-bridge--state 'starting)
      (cl-letf (((symbol-function 'llminate-bridge-claude--setup) #'ignore))
        (llminate-bridge-switch-backend 'claude-code))
      (should (eq llminate-bridge-backend 'claude-code))
      (should (eq llminate-bridge--state 'stopped))
      (should-not (llminate-bridge-running-p))
      (llminate-bridge-start dir)
      (should (eq llminate-bridge--state 'idle))
      (llminate-bridge-stop))))

(ert-deftest llminate-bridge/context-tolerates-window-buffer-mismatch ()
  "Collecting context from a buffer the selected window does not show
must not signal.  It measured line numbers in one buffer from positions
in another and died with \"Args out of range\", taking the prompt send
down with it."
  (with-temp-buffer
    (insert "small")
    ;; The selected window shows *scratch* (or whatever), not this buffer.
    (should (listp (llminate-bridge--collect-editor-context)))))

(ert-deftest llminate-bridge/git-status-reports-every-changed-file ()
  "Status sent to the agent lists all modified files, not the first line."
  (skip-unless (executable-find "git"))
  (llminate-test-with-temp-dir dir
    (llminate-test-make-git-repo dir '(("a.txt" . "1\n") ("b.txt" . "1\n")))
    (with-temp-file (expand-file-name "a.txt" dir) (insert "2\n"))
    (with-temp-file (expand-file-name "b.txt" dir) (insert "2\n"))
    (let* ((default-directory dir)
           (status (llminate-bridge--git-status)))
      (should (string-match-p "a.txt" status))
      (should (string-match-p "b.txt" status)))))

(ert-deftest llminate-bridge/system-prompt-git-guidance-matches-availability ()
  "The prompt says to use magit only when magit is actually usable."
  (let ((text (llminate-bridge--emacsclient-instructions)))
    (should-not (string-match-p "@@LLMINATE" text))
    (if (llminate-magit-available-p)
        (should (string-match-p "ALWAYS use the magit" text))
      (should (string-match-p "magit is NOT available" text)))))

;;; llminate-bridge-test.el ends here
