;;; llminate-revert-test.el --- Buffers follow agent edits -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(defmacro llminate-revert-test--with-file (dir name content var &rest body)
  "Create NAME in DIR with CONTENT, visit it, bind the buffer to VAR, run BODY."
  (declare (indent 4))
  `(let* ((path (expand-file-name ,name ,dir))
          (,var (progn (with-temp-file path (insert ,content))
                       (find-file-noselect path))))
     (unwind-protect (progn ,@body)
       (with-current-buffer ,var (set-buffer-modified-p nil))
       (kill-buffer ,var))))

(ert-deftest llminate-revert/edit-tool-refreshes-clean-buffer ()
  (llminate-test-with-temp-dir dir
    (llminate-revert-test--with-file dir "a.txt" "original\n" b
      (llminate-test-write (buffer-file-name b) "agent wrote this\n")
      (llminate-revert--on-tool-use "Edit" (list :file_path (buffer-file-name b)))
      (should (equal (with-current-buffer b (buffer-string)) "agent wrote this\n"))
      (should-not (buffer-modified-p b)))))

(ert-deftest llminate-revert/unsaved-changes-are-never-overwritten ()
  (llminate-test-with-temp-dir dir
    (llminate-revert-test--with-file dir "b.txt" "original\n" b
      (with-current-buffer b (goto-char (point-max)) (insert "my unsaved edit\n"))
      (llminate-test-write (buffer-file-name b) "agent wrote this\n")
      (llminate-revert--on-tool-use "Edit" (list :file_path (buffer-file-name b)))
      (should (string-match-p "my unsaved edit" (with-current-buffer b (buffer-string))))
      (should (buffer-modified-p b)))))

(ert-deftest llminate-revert/sweep-catches-shell-changes ()
  (llminate-test-with-temp-dir dir
    (llminate-revert-test--with-file dir "c.txt" "original\n" b
      (llminate-test-write (buffer-file-name b) "sed -i did this\n")
      (should (llminate-revert--stale-p b))
      (llminate-revert-sweep)
      (should (equal (with-current-buffer b (buffer-string)) "sed -i did this\n")))))

(ert-deftest llminate-revert/read-only-tools-do-nothing ()
  (llminate-test-with-temp-dir dir
    (llminate-revert-test--with-file dir "d.txt" "original\n" b
      (llminate-test-write (buffer-file-name b) "changed\n")
      (llminate-revert--on-tool-use "Read" (list :file_path (buffer-file-name b)))
      (should (equal (with-current-buffer b (buffer-string)) "original\n")))))

(ert-deftest llminate-revert/point-is-restored-by-line ()
  "After a refresh that changes every line's length, the cursor stays on
the same line number rather than the same character offset."
  (llminate-test-with-temp-dir dir
    (llminate-revert-test--with-file dir "e.txt"
        (mapconcat (lambda (i) (format "line %d" i)) (number-sequence 1 200) "\n") b
      (with-current-buffer b (goto-char (point-min)) (forward-line 120))
      (llminate-test-write (buffer-file-name b)
                           (mapconcat (lambda (i) (format "line %d!" i)) (number-sequence 1 200) "\n"))
      (llminate-revert--on-tool-use "Write" (list :file_path (buffer-file-name b)))
      (should (= 121 (with-current-buffer b (line-number-at-pos))))
      (should (string-match-p "line 1!" (with-current-buffer b (buffer-string)))))))

;;; llminate-revert-test.el ends here
