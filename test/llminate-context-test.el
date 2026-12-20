;;; llminate-context-test.el --- Sending code and applying replies -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(ert-deftest llminate-context/snippets-carry-provenance ()
  (llminate-test-with-temp-dir dir
    (let* ((f (expand-file-name "x.el" dir))
           (b (progn (with-temp-file f (insert "(a)\n(b)\n(c)\n(d)\n")) (find-file-noselect f))))
      (unwind-protect
          (with-current-buffer b
            (let* ((beg (progn (goto-char (point-min)) (forward-line 1) (point)))
                   (end (progn (forward-line 2) (point)))
                   (snippet (llminate-context--snippet nil beg end)))
              (should (string-match-p "x.el lines 2-4 (emacs-lisp-mode):" snippet))
              (should (string-match-p "```elisp\n(b)\n(c)\n```" snippet))))
        (kill-buffer b)))))

(ert-deftest llminate-context/attachments-ride-one-prompt-then-clear ()
  (llminate-test-with-temp-dir dir
    (let ((f1 (expand-file-name "one.txt" dir)) (f2 (expand-file-name "two.txt" dir)))
      (with-temp-file f1 (insert "first\n")) (with-temp-file f2 (insert "second\n"))
      (llminate-context-clear)
      (llminate-attach-file f1) (llminate-attach-file f2)
      (should (= 2 (length llminate-context--items)))
      (let ((preamble (llminate-context-preamble)))
        (should (string-match-p "first" preamble))
        (should (string-match-p "second" preamble)))
      (should-not llminate-context--items))))

(ert-deftest llminate-context/large-attachments-are-truncated-with-a-note ()
  (let ((llminate-context-max-attachment-chars 50))
    (with-temp-buffer
      (insert (make-string 500 ?x))
      (let ((s (llminate-context--snippet)))
        (should (< (length s) 300))
        (should (string-match-p "truncated: 450 more characters" s))))))

(ert-deftest llminate-context/prompt-buffer-is-appended-not-erased ()
  (with-current-buffer (llminate-chat--prompt-buffer)
    (erase-buffer) (insert "my half-written question"))
  (cl-letf (((symbol-function 'llminate-chat-show) #'ignore))
    (llminate-context--to-prompt "Explain this:\n```\ncode\n```\n" nil))
  (should (string-match-p "my half-written question"
                          (with-current-buffer (llminate-chat--prompt-buffer) (buffer-string)))))

(ert-deftest llminate-context/apply-last-code-block-replaces-region ()
  (llminate-chat-clear-message-log)
  (llminate-chat--log-entry '(:role "assistant" :content "Try:\n\n```elisp\n(defun fixed () 'yes)\n```\n"))
  (should (equal (llminate-context--last-code-block) "(defun fixed () 'yes)\n"))
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun broken () 'no)\n")
    (let ((llminate-context-confirm-apply nil))
      (set-mark (point-min)) (goto-char (point-max)) (activate-mark)
      (llminate-apply-last-code-block))
    (should (equal (string-trim (buffer-string)) "(defun fixed () 'yes)"))))

(ert-deftest llminate-context/palette-discovers-commands ()
  (let (found)
    (mapatoms (lambda (s) (when (and (commandp s) (string-prefix-p "llminate-" (symbol-name s))
                                     (not (string-match-p "--" (symbol-name s))))
                            (push s found))))
    (dolist (c '(llminate-terminal llminate-doctor llminate-apply-last-code-block
                 llminate-diff-show llminate-magit-commit-agent-changes))
      (should (memq c found)))))

;;; llminate-context-test.el ends here
