;;; llminate-desktop.el --- Survive desktop-save-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; `desktop-save-mode' saves the window layout of every frame, llminate's
;; side panels included, but it does not save the panel BUFFERS: they
;; visit no file and set no `desktop-save-buffer', so desktop skips them.
;; On the next start the frameset asks for windows showing *llminate
;; Chat* and *llminate Prompt*, finds no such buffers, substitutes
;; " *temp*", and then cannot size a side window around a placeholder:
;;
;;     Error (frameset): Cannot resize window #<window 3 on  *temp*>
;;
;; Two things fix that.  The panel buffers register with desktop, so they
;; are saved and recreated before the frameset is applied and the layout
;; comes back whole.  And windows whose buffers cannot be recreated -- a
;; terminal, a magit buffer -- are closed just before the final save at
;; exit, so the frameset never asks for them.

;;; Code:

(require 'seq)

(declare-function llminate-chat--log-buffer "llminate-chat" ())
(declare-function llminate-chat--prompt-buffer "llminate-chat" ())
(declare-function llminate-layout--activity-buffer "llminate-layout" ())
(declare-function llminate-bridge-process-buffer "llminate-bridge" (&optional backend))
(declare-function llminate-diff--buffer "llminate-diff" ())
(declare-function llminate-process-log-mode "llminate-bridge" ())

(defvar desktop-save-buffer)
(defvar desktop-buffer-mode-handlers)
(defvar desktop-save-mode)

;;;; Buffers desktop can bring back

(defconst llminate-desktop--restorable
  '((llminate-chat-mode        . llminate-chat--log-buffer)
    (llminate-chat-prompt-mode . llminate-chat--prompt-buffer)
    (llminate-activity-mode    . llminate-layout--activity-buffer)
    (llminate-diff-mode        . llminate-diff--buffer))
  "Panel modes and the accessor that recreates their buffer.")

(defun llminate-desktop--restore (_file name _misc)
  "Recreate the llminate panel buffer NAME for desktop.
Called by `desktop-create-buffer' with `desktop-buffer-major-mode' bound."
  (let ((accessor (alist-get (bound-and-true-p desktop-buffer-major-mode)
                             llminate-desktop--restorable)))
    (cond
     ((and accessor (fboundp accessor)) (funcall accessor))
     ;; Process logs are per backend; recreate by name in the right mode.
     ((eq (bound-and-true-p desktop-buffer-major-mode) 'llminate-process-log-mode)
      (with-current-buffer (get-buffer-create name)
        (unless (derived-mode-p 'llminate-process-log-mode)
          (llminate-process-log-mode))
        (current-buffer)))
     (t nil))))

(defun llminate-desktop--mark-saveable ()
  "Ask desktop to save this buffer.  On the panel modes' hooks."
  (setq-local desktop-save-buffer #'ignore))

(defun llminate-desktop--prompt-writable ()
  "Make sure a restored prompt buffer can be typed in.

desktop restores `buffer-read-only' from the saved state after the
handler returns, so a prompt that was read-only when the desktop was
written comes back read-only -- and `buffer-read-only' is permanent-local,
so re-running the mode does not clear it.  That is one way the input
buffer got stuck read-only in the first place."
  (when (fboundp 'llminate-chat--prompt-buffer)
    (when-let* ((buf (get-buffer "*llminate Prompt*")))
      (with-current-buffer buf
        (setq buffer-read-only nil)))))

;;;; Windows desktop cannot bring back

(defun llminate-desktop--unrestorable-window-p (window)
  "Return non-nil if WINDOW shows a buffer no desktop handler can recreate."
  (with-current-buffer (window-buffer window)
    (or (derived-mode-p 'term-mode 'vterm-mode 'eshell-mode 'shell-mode 'eat-mode)
        (derived-mode-p 'magit-mode)
        (and (string-prefix-p "*llminate" (buffer-name))
             (not (assq major-mode llminate-desktop--restorable))
             (not (derived-mode-p 'llminate-process-log-mode))))))

(defun llminate-desktop--close-unrestorable-panels ()
  "Close windows the next desktop restore could not rebuild.

On `kill-emacs-hook', ahead of desktop's own exit save, so the saved
frameset only names windows it can restore.  Not run on autosave: that
fires on an idle timer, and closing panels under the user every few
minutes is worse than the error it would prevent."
  (when (bound-and-true-p desktop-save-mode)
    (dolist (frame (frame-list))
      (dolist (w (window-list frame 'no-minibuf))
        (when (and (window-live-p w)
                   (llminate-desktop--unrestorable-window-p w)
                   (window-deletable-p w))
          (ignore-errors (delete-window w)))))))

;;;; Wiring

(with-eval-after-load 'desktop
  (dolist (entry llminate-desktop--restorable)
    (add-to-list 'desktop-buffer-mode-handlers
                 (cons (car entry) #'llminate-desktop--restore)))
  (add-to-list 'desktop-buffer-mode-handlers
               (cons 'llminate-process-log-mode #'llminate-desktop--restore))
  (add-hook 'desktop-after-read-hook #'llminate-desktop--prompt-writable))

(dolist (mode '(llminate-chat-mode llminate-chat-prompt-mode llminate-activity-mode
                llminate-diff-mode llminate-process-log-mode))
  (add-hook (intern (format "%s-hook" mode)) #'llminate-desktop--mark-saveable))

;; `kill-emacs-hook' runs its functions newest-first, and llminate loads
;; after `desktop-save-mode' is enabled in a typical init file, so this
;; runs before `desktop-kill'.  If desktop is enabled later than llminate,
;; it runs after and does nothing useful -- harmless.
(add-hook 'kill-emacs-hook #'llminate-desktop--close-unrestorable-panels)

(provide 'llminate-desktop)

;;; llminate-desktop.el ends here
