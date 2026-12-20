;;; run-tests.el --- Run the llminate ERT suite in batch -*- lexical-binding: t; -*-

;;; Commentary:

;; Invoked by `make test'.  Loads every test file, then runs the suite.
;; Tests tagged `live' call a real backend and cost money and time; they
;; run only when LLMINATE_LIVE is set (`make test-live').

;;; Code:

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (add-to-list 'load-path dir)
  (require 'llminate-test-helpers)
  (dolist (file (directory-files dir t "-test\\.el\\'"))
    (load file nil t)))

(ert-run-tests-batch-and-exit
 (if (getenv "LLMINATE_LIVE") t '(not (tag live))))

;;; run-tests.el ends here
