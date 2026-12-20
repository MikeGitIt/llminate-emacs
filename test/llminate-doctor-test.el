;;; llminate-doctor-test.el --- Environment report -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(ert-deftest llminate-doctor/every-check-runs-and-reports-a-status ()
  (llminate-test-with-temp-dir dir
    (let ((inhibit-message t))
      (llminate-doctor))
    (let ((results llminate-doctor--results))
      (should (>= (length results) 15))
      (dolist (r results)
        (should (memq (nth 0 r) '(ok warn fail)))
        (should (stringp (nth 1 r)))
        (should (stringp (nth 2 r)))
        ;; a check that blew up reports that, it does not vanish
        (should-not (string-empty-p (nth 2 r)))))
    (with-current-buffer "*llminate Doctor*"
      (should (derived-mode-p 'llminate-doctor-mode))
      (should (string-match-p "ok, [0-9]+ warning" (buffer-string))))))

(ert-deftest llminate-doctor/catches-stale-byte-compiled-files ()
  "A .elc older than its .el is loaded in preference to the source by
`require', so edits appear to do nothing.  The doctor must say so."
  (llminate-test-with-temp-dir dir
    (let ((el (expand-file-name "llminate.el" dir))
          (elc (expand-file-name "llminate.elc" dir)))
      (with-temp-file elc (insert ";; stale"))
      (set-file-times elc (time-subtract (current-time) 100))
      (with-temp-file el (insert ";; newer"))
      (cl-letf (((symbol-function 'locate-library) (lambda (&rest _) el)))
        (llminate-doctor--run-checks))
      (let ((r (seq-find (lambda (r) (equal (nth 1 r) "Stale byte-compiled files"))
                         llminate-doctor--results)))
        (should (eq 'fail (nth 0 r)))
        (should (string-match-p "llminate.elc" (nth 2 r)))))))

;;; llminate-doctor-test.el ends here
