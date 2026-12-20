;;; llminate-diff-test.el --- What the agent changed on disk -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(defun llminate-diff-test--hunks ()
  "Count hunks in the changes panel."
  (with-current-buffer (llminate-diff--buffer)
    (llminate-test-count-matches "^@@" (buffer-string))))

(ert-deftest llminate-diff/records-what-landed-and-highlights-the-line ()
  (llminate-test-with-temp-dir dir
    (let* ((llminate-magit-enabled nil)
           (f (expand-file-name "calc.py" dir))
           (b (progn (with-temp-file f (insert "def add(a, b):\n    return a - b\n"))
                     (find-file-noselect f))))
      (unwind-protect
          (progn
            (llminate-diff-new-turn)
            (llminate-diff--on-tool-use "Edit" (list :file_path f))
            (llminate-test-write f "def add(a, b):\n    return a + b\n")
            (llminate-revert-buffer b)
            (should (= 1 (length (llminate-diff--collect))))
            (llminate-diff--render)
            (with-current-buffer (llminate-diff--buffer)
              (should (derived-mode-p 'diff-mode))
              (should (string-match-p (concat "^\\+\\+\\+ " (regexp-quote f)) (buffer-string)))
              (should (string-match-p "^-    return a - b" (buffer-string)))
              (should (string-match-p "^\\+    return a \\+ b" (buffer-string))))
            (with-current-buffer b
              (let ((ovs (seq-filter (lambda (o) (overlay-get o 'llminate-diff))
                                     (overlays-in (point-min) (point-max)))))
                (should (equal (mapcar (lambda (o) (line-number-at-pos (overlay-start o))) ovs)
                               '(2))))))
        (with-current-buffer b (set-buffer-modified-p nil))
        (kill-buffer b)))))

(ert-deftest llminate-diff/reject-hunk-undoes-it-on-disk ()
  "`r' must write the rejection through; an unsaved buffer is not a rejection."
  (llminate-test-with-temp-dir dir
    (let* ((llminate-magit-enabled nil)
           (f (expand-file-name "calc.py" dir))
           (gap (make-string 8 ?\n)))
      (with-temp-file f (insert "def add(a, b):\n    return a - b\n" gap "def mul(a, b):\n    return a / b\n"))
      (llminate-diff-new-turn)
      (llminate-diff--on-tool-use "Edit" (list :file_path f))
      (llminate-test-write f (concat "def add(a, b):\n    return a + b\n" gap "def mul(a, b):\n    return a * b\n"))
      (llminate-diff--collect)
      (llminate-diff--render)
      (should (= 2 (llminate-diff-test--hunks)))
      (with-current-buffer (llminate-diff--buffer)
        (goto-char (point-min))
        (diff-hunk-next)
        (let ((inhibit-message t)) (llminate-diff-reject-hunk)))
      (with-temp-buffer
        (insert-file-contents f)
        (should (string-match-p "return a - b" (buffer-string)))   ; first hunk rejected
        (should (string-match-p "return a \\* b" (buffer-string)))) ; second kept
      (should (= 1 (llminate-diff-test--hunks)))
      (when-let* ((b (find-buffer-visiting f))) (kill-buffer b)))))

(ert-deftest llminate-diff/show-falls-back-to-panel-without-magit ()
  (let ((llminate-magit-enabled nil) (called nil))
    (cl-letf (((symbol-function 'llminate-magit-diff-agent-changes)
               (lambda () (setq called t))))
      (llminate-diff-show))
    (should-not called)
    (should (eq (buffer-local-value 'major-mode (get-buffer "*llminate Changes*"))
                'llminate-diff-mode))))

;;; llminate-diff-test.el ends here
