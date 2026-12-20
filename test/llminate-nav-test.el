;;; llminate-nav-test.el --- Navigating the chat log -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(defun llminate-nav-test--conversation (dir)
  "Two exchanges, one with tool output naming files under DIR."
  (with-temp-file (expand-file-name "a.el" dir) (insert "(defun one ())\n(defun two ())\n(defun three ())\n"))
  (with-temp-file (expand-file-name "b.el" dir) (insert "(defvar x)\n(defvar y)\n"))
  (llminate-test-reset-chat)
  (with-current-buffer (llminate-chat--log-buffer) (llminate-chat-nav-setup))
  (llminate-test-say "where is it?" "In a.el."
                     "rg -n defun a.el"
                     "a.el:3:(defun three ())\nb.el:2:(defvar y)\nnot/real/z.el:9:nope\n")
  (llminate-test-say "and the var?" "See b.el."))

(ert-deftest llminate-nav/turns-are-indexed-and-walkable ()
  (llminate-test-with-temp-dir dir
    (llminate-nav-test--conversation dir)
    (with-current-buffer (llminate-chat--log-buffer)
      (should (= 5 (length (llminate-chat-nav--turn-positions))))
      (should (equal (mapcar (lambda (e) (substring (car e) 0 4)) (llminate-chat-nav-imenu-index))
                     '("You " "AI  " "Tool" "You " "AI  ")))
      (goto-char (point-min))
      (llminate-chat-next-turn)
      (should (looking-at "Assistant: "))
      (llminate-chat-next-turn)
      (should (looking-at "\\[Tool\\]"))
      (llminate-chat-previous-turn)
      (should (looking-at "Assistant: "))
      (llminate-chat-last-turn)
      (should (looking-at "Assistant: See b.el")))))

(ert-deftest llminate-nav/only-existing-files-become-links ()
  (llminate-test-with-temp-dir dir
    (llminate-nav-test--conversation dir)
    (with-current-buffer (llminate-chat--log-buffer)
      (let ((links (mapcar (lambda (p) (cons (get-text-property p 'llminate-file)
                                             (get-text-property p 'llminate-file-line)))
                           (llminate-chat-nav--error-positions))))
        (should (member '("a.el" . 3) links))
        (should (member '("b.el" . 2) links))
        (should-not (seq-find (lambda (l) (string-match-p "z.el" (car l))) links))))))

(ert-deftest llminate-nav/next-error-walks-the-references ()
  (llminate-test-with-temp-dir dir
    (llminate-nav-test--conversation dir)
    (setq llminate-chat-nav--error-pos nil)
    (with-current-buffer (llminate-chat--log-buffer) (goto-char (point-min)))
    (let (visits)
      (condition-case nil
          (dotimes (_ 10)
            (llminate-chat-nav-next-error 1)
            (push (cons (file-name-nondirectory (buffer-file-name)) (line-number-at-pos)) visits))
        (user-error nil))
      ;; prose mentions a.el and b.el too (no line); the tool output adds a.el:3 and b.el:2
      (should (member '("a.el" . 3) visits))
      (should (member '("b.el" . 2) visits))
      (should (< (length (seq-uniq visits)) 10)))
    (dolist (n '("a.el" "b.el"))
      (when-let* ((b (find-buffer-visiting (expand-file-name n dir)))) (kill-buffer b)))))

(ert-deftest llminate-nav/outline-sees-turns-as-headings ()
  (llminate-test-with-temp-dir dir
    (llminate-nav-test--conversation dir)
    (with-current-buffer (llminate-chat--log-buffer)
      (should outline-minor-mode)
      (goto-char (point-min))
      (let ((n 0))
        (while (llminate-chat-nav--outline-search)
          (cl-incf n) (forward-char 1))
        (should (= n 4))))))

(ert-deftest llminate-nav/refresh-does-real-work ()
  (llminate-test-with-temp-dir dir
    (llminate-nav-test--conversation dir)
    (with-current-buffer (llminate-chat--log-buffer)
      (let ((msg (llminate-chat-refresh)))
        (should (string-match-p "file link(s)" msg))
        (should (> (length (llminate-chat-nav--error-positions)) 0))))))

;;; llminate-nav-test.el ends here
