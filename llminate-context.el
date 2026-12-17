;;; llminate-context.el --- Send buffers and regions, and apply what comes back -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Getting code to the agent, and getting the answer back into the buffer.
;;
;; The existing region commands sent the text and nothing else -- no file
;; name, no line numbers.  An agent given a fenced block of Rust can talk
;; about it, but it cannot edit it, because it has no idea where it lives.
;; Everything here carries provenance, so "fix this" can become an edit
;; rather than a suggestion.
;;
;;   M-x llminate-ask-about-region   region + your own question
;;   M-x llminate-send-region        region, explained
;;   M-x llminate-send-buffer        the whole file
;;   M-x llminate-send-defun         the function at point
;;   M-x llminate-attach-buffer      add a buffer to the next prompt
;;   M-x llminate-attach-dired-marked  add everything marked in dired
;;   M-x llminate-context-show       what is attached, and drop any of it
;;   M-x llminate-apply-last-code-block
;;                                   put the reply's code back in the
;;                                   buffer, over the region or at point
;;
;; Attachments accumulate until they are sent, then clear: they describe
;; the next question, not the conversation.

;;; Code:

(require 'subr-x)
(require 'seq)

(declare-function llminate-bridge-ensure-running "llminate-bridge" ())
(declare-function llminate-chat-show "llminate-chat" ())
(declare-function llminate-chat-send "llminate-chat" ())
(declare-function llminate-chat--prompt-buffer "llminate-chat" ())
(declare-function llminate-chat-message-log "llminate-chat" ())
(declare-function llminate--smart-select-region "llminate-mode" ())
(declare-function dired-get-marked-files "dired" (&optional localp arg filter distinguish-one-marked error))
(declare-function project-root "project" (project))
(declare-function project-current "project" (&optional maybe-prompt directory))

(defvar llminate-completion--mode-language-alist)

(defgroup llminate-context nil
  "Sending buffers and regions to the agent, and applying replies."
  :group 'llminate)

(defcustom llminate-context-max-attachment-chars 100000
  "Largest attachment to send, in characters.
A larger file is sent truncated with a note saying so, rather than
silently filling the context window."
  :type 'integer
  :group 'llminate-context)

(defcustom llminate-context-confirm-apply t
  "Whether `llminate-apply-last-code-block' confirms before replacing text."
  :type 'boolean
  :group 'llminate-context)

;;;; Provenance

(defun llminate-context--language (&optional buffer)
  "Return a markdown language tag for BUFFER (default current)."
  (with-current-buffer (or buffer (current-buffer))
    (or (and (boundp 'llminate-completion--mode-language-alist)
             (alist-get major-mode llminate-completion--mode-language-alist))
        (string-remove-suffix "-mode" (symbol-name major-mode)))))

(defun llminate-context--where (&optional buffer beg end)
  "Describe where BEG..END in BUFFER came from.

This is the part that was missing: a fenced snippet with no path and no
line numbers can only be discussed.  With them, the agent can open the
file and edit exactly those lines."
  (with-current-buffer (or buffer (current-buffer))
    (let* ((file (buffer-file-name))
           (root (and file (fboundp 'project-current)
                      (when-let* ((p (project-current))) (project-root p))))
           (shown (cond ((and file root) (file-relative-name file root))
                        (file (abbreviate-file-name file))
                        (t (format "buffer %s" (buffer-name)))))
           (lines (when (and beg end)
                    (format " lines %d-%d"
                            (line-number-at-pos beg t)
                            (line-number-at-pos end t)))))
      (format "%s%s (%s)" shown (or lines "") major-mode))))

(defun llminate-context--snippet (&optional buffer beg end)
  "Return a fenced snippet of BEG..END in BUFFER, with provenance."
  (with-current-buffer (or buffer (current-buffer))
    (let* ((beg (or beg (point-min)))
           (end (or end (point-max)))
           (text (buffer-substring-no-properties beg end))
           (truncated (when (> (length text) llminate-context-max-attachment-chars)
                        (prog1 (- (length text) llminate-context-max-attachment-chars)
                          (setq text (substring text 0 llminate-context-max-attachment-chars))))))
      (concat (format "%s:\n" (llminate-context--where buffer beg end))
              "```" (llminate-context--language buffer) "\n"
              text
              (unless (string-suffix-p "\n" text) "\n")
              "```\n"
              (when truncated
                (format "(truncated: %d more characters not shown)\n" truncated))))))

;;;; Putting text in the prompt buffer

(defun llminate-context--to-prompt (text &optional send)
  "Put TEXT in the prompt buffer, and send it when SEND.

Appends rather than erasing.  The old region commands called
`erase-buffer' on the prompt, so a half-written question was destroyed
by asking about a region."
  (let ((buffer (llminate-chat--prompt-buffer)))
    (with-current-buffer buffer
      (goto-char (point-max))
      (unless (or (bobp) (bolp)) (insert "\n"))
      (unless (bobp) (insert "\n"))
      (insert text)
      (goto-char (point-max)))
    (llminate-chat-show)
    (if send
        (llminate-chat-send)
      (when-let* ((win (get-buffer-window buffer)))
        (select-window win)
        (goto-char (point-max))))
    buffer))

;;;; Attachments

(defvar llminate-context--items nil
  "Snippets attached to the next prompt: list of (LABEL . TEXT).")

(defun llminate-context--attach (label text)
  "Attach TEXT under LABEL, replacing any previous entry for LABEL."
  (setq llminate-context--items
        (cons (cons label text)
              (seq-remove (lambda (i) (equal (car i) label)) llminate-context--items)))
  (message "[llminate] Attached %s (%d attachment(s) pending)"
           label (length llminate-context--items)))

;;;###autoload
(defun llminate-attach-buffer (buffer)
  "Attach BUFFER's contents to the next prompt."
  (interactive (list (read-buffer "Attach buffer: " (current-buffer) t)))
  (let ((buffer (get-buffer buffer)))
    (llminate-context--attach (llminate-context--where buffer)
                              (llminate-context--snippet buffer))))

;;;###autoload
(defun llminate-attach-region (beg end)
  "Attach the region between BEG and END to the next prompt."
  (interactive "r")
  (llminate-context--attach (llminate-context--where nil beg end)
                            (llminate-context--snippet nil beg end)))

;;;###autoload
(defun llminate-attach-file (file)
  "Attach FILE's contents to the next prompt."
  (interactive "fAttach file: ")
  (with-temp-buffer
    (insert-file-contents file)
    (setq buffer-file-name file)
    (set-auto-mode)
    ;; Label it the same way an attached buffer is labelled, so the two
    ;; routes to the same file do not read as two different things.
    (llminate-context--attach (llminate-context--where)
                              (llminate-context--snippet))
    ;; Do not let the temp buffer think it owns the file.
    (setq buffer-file-name nil)))

;;;###autoload
(defun llminate-attach-dired-marked ()
  "Attach every file marked in the current dired buffer."
  (interactive)
  (unless (derived-mode-p 'dired-mode)
    (user-error "Not in a dired buffer"))
  (let ((files (seq-filter #'file-regular-p (dired-get-marked-files))))
    (if (null files)
        (user-error "No files marked")
      (dolist (f files) (llminate-attach-file f))
      (message "[llminate] Attached %d file(s)" (length files)))))

;;;###autoload
(defun llminate-context-clear ()
  "Drop every pending attachment."
  (interactive)
  (let ((n (length llminate-context--items)))
    (setq llminate-context--items nil)
    (message "[llminate] Cleared %d attachment(s)" n)))

;;;###autoload
(defun llminate-context-show ()
  "List pending attachments, and offer to drop one."
  (interactive)
  (if (null llminate-context--items)
      (message "[llminate] Nothing attached")
    (let* ((labels (mapcar #'car llminate-context--items))
           (choice (completing-read
                    (format "%d attached (RET to drop one, C-g to keep all): "
                            (length labels))
                    labels nil t)))
      (when (and choice (not (string-empty-p choice)))
        (setq llminate-context--items
              (seq-remove (lambda (i) (equal (car i) choice)) llminate-context--items))
        (message "[llminate] Dropped %s; %d left" choice
                 (length llminate-context--items))))))

(defun llminate-context-preamble ()
  "Return the attached text for the prompt being sent, and clear it.

Called by `llminate-chat-send'.  Attachments describe one question, so
they are consumed rather than accumulated across a conversation."
  (when llminate-context--items
    (let ((text (mapconcat #'cdr (reverse llminate-context--items) "\n")))
      (setq llminate-context--items nil)
      (concat "Attached context:\n\n" text "\n"))))

;;;; Sending

;;;###autoload
(defun llminate-send-region (beg end &optional question)
  "Send BEG..END to the agent, with QUESTION or a request to explain it."
  (interactive "r")
  (llminate-bridge-ensure-running)
  (llminate-context--to-prompt
   (concat (or question "Explain this code") ":\n\n"
           (llminate-context--snippet nil beg end))
   t))

;;;###autoload
(defun llminate-ask-about-region (beg end question)
  "Ask QUESTION about the region between BEG and END."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end) (read-string "Ask about region: "))
     (let ((bounds (llminate--smart-select-region)))
       (unless bounds (user-error "No region and no code unit at point"))
       (pulse-momentary-highlight-region (car bounds) (cdr bounds))
       (list (car bounds) (cdr bounds) (read-string "Ask about this code: ")))))
  (when (string-empty-p (string-trim question))
    (user-error "No question asked"))
  (llminate-send-region beg end question))

;;;###autoload
(defun llminate-send-buffer (&optional question)
  "Send the whole buffer, with QUESTION or a request to explain it."
  (interactive (list (read-string "Ask about this buffer (RET to explain): ")))
  (llminate-bridge-ensure-running)
  (llminate-context--to-prompt
   (concat (if (string-empty-p (string-trim (or question "")))
               "Explain this file"
             question)
           ":\n\n" (llminate-context--snippet))
   t))

;;;###autoload
(defun llminate-send-defun (&optional question)
  "Send the code unit at point, with QUESTION or a request to explain it."
  (interactive (list (read-string "Ask about this code (RET to explain): ")))
  (let ((bounds (llminate--smart-select-region)))
    (unless bounds (user-error "No code unit at point"))
    (pulse-momentary-highlight-region (car bounds) (cdr bounds))
    (llminate-send-region (car bounds) (cdr bounds)
                          (unless (string-empty-p (string-trim (or question "")))
                            question))))

;;;; Applying a reply back into the buffer

(defun llminate-context--last-code-block ()
  "Return the last fenced code block from the agent, or nil."
  (when (fboundp 'llminate-chat-message-log)
    (seq-some
     (lambda (m)
       (and (equal (plist-get m :role) "assistant")
            (let ((content (or (plist-get m :content) "")))
              (when (string-match
                     "```[a-zA-Z0-9_+-]*\n\\(\\(?:.\\|\n\\)*?\\)```"
                     content)
                (match-string 1 content)))))
     (reverse (llminate-chat-message-log)))))

;;;###autoload
(defun llminate-copy-last-code-block ()
  "Copy the agent's most recent code block to the kill ring."
  (interactive)
  (let ((code (llminate-context--last-code-block)))
    (unless code (user-error "No code block in the agent's replies"))
    (kill-new code)
    (message "[llminate] Copied %d line(s)" (length (split-string code "\n")))))

;;;###autoload
(defun llminate-apply-last-code-block ()
  "Put the agent's most recent code block into this buffer.

Replaces the region when one is active, otherwise inserts at point.  The
other half of the round trip: without it the reply to \\='fix this\\=' is
something you retype.  Undo reverses it like any other edit."
  (interactive)
  (let ((code (llminate-context--last-code-block)))
    (unless code (user-error "No code block in the agent's replies"))
    (when buffer-read-only
      (user-error "Buffer is read-only"))
    (let* ((replacing (use-region-p))
           (beg (if replacing (region-beginning) (point)))
           (end (if replacing (region-end) (point)))
           (lines (length (split-string code "\n"))))
      (when (and replacing llminate-context-confirm-apply
                 (not (yes-or-no-p
                       (format "Replace %d line(s) at %s with %d line(s) from the agent? "
                               (count-lines beg end)
                               (llminate-context--where nil beg end)
                               lines))))
        (user-error "Not applied"))
      (save-excursion
        (when replacing (delete-region beg end))
        (goto-char beg)
        (insert code)
        (unless (string-suffix-p "\n" code) (insert "\n")))
      (deactivate-mark)
      (message "[llminate] %s %d line(s)%s"
               (if replacing "Replaced with" "Inserted")
               lines
               (if replacing " — C-/ to undo" "")))))

;;;; Diagnostics, beyond flymake

(defun llminate-context--flycheck-diagnostics ()
  "Return flycheck diagnostics for this buffer as strings, if any."
  (when (and (bound-and-true-p flycheck-mode)
             (boundp 'flycheck-current-errors))
    (mapcar (lambda (err)
              (format "  Line %s: [%s] %s"
                      (or (funcall (intern "flycheck-error-line") err) "?")
                      (or (funcall (intern "flycheck-error-level") err) "?")
                      (or (funcall (intern "flycheck-error-message") err) "")))
            (symbol-value 'flycheck-current-errors))))

(defun llminate-context--compilation-errors ()
  "Return the most recent compilation output, if any, as a string."
  (when-let* ((buf (seq-find (lambda (b)
                               (with-current-buffer b
                                 (derived-mode-p 'compilation-mode)))
                             (buffer-list))))
    (with-current-buffer buf
      (let ((text (string-trim (buffer-string))))
        (unless (string-empty-p text)
          (cons (buffer-name buf) text))))))

;;;###autoload
(defun llminate-send-compilation-errors ()
  "Send the most recent compilation output to the agent."
  (interactive)
  (let ((found (llminate-context--compilation-errors)))
    (unless found (user-error "No compilation buffer with output"))
    (llminate-bridge-ensure-running)
    (llminate-context--to-prompt
     (format "This is the output of my last compile (%s). Diagnose and fix it:\n\n```\n%s\n```\n"
             (car found)
             (let ((text (cdr found)))
               (if (> (length text) llminate-context-max-attachment-chars)
                   (substring text (- (length text) llminate-context-max-attachment-chars))
                 text)))
     t)))

(provide 'llminate-context)

;;; llminate-context.el ends here
