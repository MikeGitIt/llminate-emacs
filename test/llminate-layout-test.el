;;; llminate-layout-test.el --- Panels and display-buffer -*- lexical-binding: t; -*-

;;; Code:

(require 'llminate-test-helpers)

(ert-deftest llminate-layout/panels-are-side-windows-by-default ()
  (llminate-chat-show)
  (unwind-protect
      (progn
        (should (eq 'right (window-parameter (get-buffer-window "*llminate Chat*") 'window-side)))
        (should (eq 'bottom (window-parameter (get-buffer-window "*llminate Prompt*") 'window-side)))
        ;; weak dedication: display-buffer will not reuse the panel, but
        ;; switch-to-buffer in it does not throw the selection elsewhere
        (should (eq 'side (window-dedicated-p (get-buffer-window "*llminate Prompt*")))))
    (llminate-chat-hide)))

(ert-deftest llminate-layout/display-buffer-alist-wins ()
  "Users place llminate windows the way they place any others."
  (llminate-chat-hide)
  (let ((display-buffer-alist '(("\\`\\*llminate Chat\\*\\'" (display-buffer-same-window)))))
    (llminate-chat-show)
    (unwind-protect
        (progn
          (should-not (window-parameter (get-buffer-window "*llminate Chat*") 'window-side))
          (should (eq 'bottom (window-parameter (get-buffer-window "*llminate Prompt*") 'window-side))))
      ;; teardown must not signal even though the chat is in the main window
      (llminate-chat-hide))))

(ert-deftest llminate-layout/a-panel-can-be-suppressed ()
  (llminate-chat-hide)
  (let ((display-buffer-alist '(("\\`\\*llminate Prompt\\*\\'" (display-buffer-no-window) (allow-no-window . t)))))
    (llminate-chat-show)
    (unwind-protect
        (should-not (get-buffer-window "*llminate Prompt*"))
      (llminate-chat-hide))))

;;; llminate-layout-test.el ends here
