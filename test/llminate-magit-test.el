;;; llminate-magit-test.el --- Git work through magit -*- lexical-binding: t; -*-

;;; Commentary:

;; Every test here skips unless magit can be loaded.  `make test
;; EXTRA_LOAD_PATH=dir1:dir2' supplies it where it is not installed.

;;; Code:

(require 'llminate-test-helpers)

(ert-deftest llminate-magit/guidance-tells-the-truth ()
  (let ((llminate-magit-enabled nil))
    (should (string-match-p "NOT available" (llminate-magit-prompt-guidance))))
  (llminate-test-skip-unless-magit)
  (let ((llminate-magit-enabled t))
    (should (string-match-p "ALWAYS use the magit" (llminate-magit-prompt-guidance)))
    (should (string-match-p "llminate-magit-commit-with-message" (llminate-magit-prompt-guidance)))))

(ert-deftest llminate-magit/whitelist-names-commands-that-exist ()
  (llminate-test-skip-unless-magit)
  (dolist (c '("magit-stage-files" "magit-unstage-files" "magit-status" "llminate-magit-commit-with-message"))
    (should (assoc c llminate-emacs-commands--registry))
    (should (fboundp (intern c))))
  (should (eq 'deny (cdr (assoc "magit-commit" llminate-emacs-commands--registry)))))

(ert-deftest llminate-magit/diff-show-uses-magit-for-the-agents-files-only ()
  (llminate-test-skip-unless-magit)
  (llminate-test-with-temp-dir dir
    (llminate-test-make-git-repo dir '(("calc.py" . "x = 1\n") ("other.py" . "y = 1\n")))
    (let ((llminate-magit-enabled t)
          (f (expand-file-name "calc.py" dir)))
      (with-temp-file (expand-file-name "other.py" dir) (insert "y = 2\n"))
      (llminate-diff-new-turn)
      (llminate-diff--on-tool-use "Edit" (list :file_path f))
      (llminate-test-write f "x = 2\n")
      (llminate-diff--collect)
      (llminate-diff-show)
      (let ((b (seq-find (lambda (b) (with-current-buffer b (derived-mode-p 'magit-diff-mode)))
                         (buffer-list))))
        (should b)
        (let ((text (with-current-buffer b (buffer-string))))
          (should (string-match-p "calc.py" text))
          (should-not (string-match-p "other.py" text)))
        (kill-buffer b)))))

(ert-deftest llminate-magit/git-commands-by-the-agent-are-noticed ()
  (llminate-test-skip-unless-magit)
  (llminate-test-with-temp-dir dir
    (llminate-test-make-git-repo dir '(("f.txt" . "a\n")))
    (let ((llminate-magit-enabled t))
      (llminate-magit--on-tool-use "Bash" '(:command "git log --oneline"))
      (should (eq llminate-magit--pending-git 'read))
      (llminate-magit--on-tool-use "Bash" '(:command "git commit -am wip"))
      (should (eq llminate-magit--pending-git 'state))
      (llminate-magit--on-tool-result "ok")
      (should-not llminate-magit--pending-git)
      (let ((status (seq-find (lambda (b) (with-current-buffer b (derived-mode-p 'magit-status-mode)))
                              (buffer-list))))
        (should status)
        (kill-buffer status)))))

(ert-deftest llminate-magit/commit-agent-changes-stages-only-the-agents-files ()
  (llminate-test-skip-unless-magit)
  (llminate-test-with-temp-dir dir
    (llminate-test-make-git-repo dir '(("calc.py" . "x = 1\n") ("other.py" . "y = 1\n")))
    (let ((llminate-magit-enabled t) (f (expand-file-name "calc.py" dir)))
      (with-temp-file (expand-file-name "other.py" dir) (insert "y = 2\n"))
      (llminate-diff-new-turn)
      (llminate-diff--on-tool-use "Edit" (list :file_path f))
      (llminate-test-write f "x = 2\n")
      (llminate-diff--collect)
      (cl-letf (((symbol-function 'magit-commit-create) #'ignore))
        (llminate-magit-commit-agent-changes))
      (should (equal (llminate-test-git dir "diff" "--cached" "--name-only") "calc.py"))
      (should (equal (llminate-test-git dir "diff" "--name-only") "other.py")))))

(defun llminate-magit-test--simulate-user (action)
  "Stand in for `recursive-edit': act on the commit buffer, wait for the outcome."
  (let ((deadline (+ (float-time) 20)) buf)
    (while (and (< (float-time) deadline)
                (not (setq buf (seq-find (lambda (b) (with-current-buffer b (bound-and-true-p git-commit-mode)))
                                         (buffer-list)))))
      (accept-process-output nil 0.1))
    (should buf)
    ;; A person takes at least a moment here.  with-editor shows its
    ;; "Type C-c C-c to finish" hint from a 0.01 s timer; finishing before
    ;; it fires -- which only a script could -- leaves it a dead buffer to
    ;; message into.  Let it fire, as it would for anyone real.
    (accept-process-output nil 0.1)
    (with-current-buffer buf
      (should (string-match-p "update f" (git-commit-buffer-message)))
      (should (string-match-p "Proposed by the agent" (format "%s" header-line-format)))
      (pcase action
        ('finish (goto-char (point-min)) (insert "feat: ") (with-editor-finish nil))
        ('cancel (with-editor-cancel nil))))
    (while (and (< (float-time) deadline) (null llminate-magit--commit-outcome))
      (accept-process-output nil 0.1))))

(ert-deftest llminate-magit/agent-commit-goes-through-the-user ()
  (llminate-test-skip-unless-magit)
  (llminate-test-with-temp-dir dir
    (llminate-test-make-git-repo dir '(("f.txt" . "a\n")))
    (let ((llminate-magit-enabled t)
          (with-editor-emacsclient-executable nil) ; batch has no server: sleeping editor
          (f (expand-file-name "f.txt" dir)))
      (with-temp-file f (insert "b\n"))
      (cl-letf (((symbol-function 'llminate-magit--wait-for-commit)
                 (lambda () (llminate-magit-test--simulate-user 'finish))))
        (should (string-match-p "\\`committed [0-9a-f]+: feat: update f"
                                (llminate-magit-commit-with-message "update f" (list f)))))
      (should (equal (llminate-test-git dir "log" "-1" "--pretty=%s") "feat: update f"))
      (with-temp-file f (insert "c\n"))
      (cl-letf (((symbol-function 'llminate-magit--wait-for-commit)
                 (lambda () (llminate-magit-test--simulate-user 'cancel))))
        (should (string-match-p "aborted by the user"
                                (llminate-magit-commit-with-message "update f" (list f)))))
      (should (equal (llminate-test-git dir "log" "-1" "--pretty=%s") "feat: update f")))))

;;; llminate-magit-test.el ends here
