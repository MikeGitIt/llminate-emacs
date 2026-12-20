;;; llminate-chat-nav.el --- Navigate the chat log like an Emacs buffer -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A long conversation is a document, and in Emacs a document is expected
;; to support the motions, indexes and references every other document
;; supports.  Without them the chat log is a wall of text you can only
;; scroll:
;;
;;   n / p             move between turns
;;   TAB               expand or collapse the tool output at point
;;   C-c @ ...         outline folding, whole turns at a time
;;   imenu             jump to any turn by its opening words
;;   RET / mouse-2     open the file named under point, at its line
;;   M-g M-n           step through every file:line the agent reported,
;;                     via the standard `next-error' machinery
;;   w / o             copy or open the code block at point
;;
;; Everything anchors on the `llminate-turn' text property written when a
;; turn is inserted, rather than on a regexp over the buffer: a reply that
;; quotes "Assistant: " is ordinary prose, not a turn boundary.

;;; Code:

(require 'subr-x)
(require 'seq)

(declare-function llminate-chat--log-buffer "llminate-chat" ())
(declare-function llminate-chat-toggle-tool-result "llminate-chat" (&optional pos))
(declare-function llminate-chat-expand-all-tool-results "llminate-chat" ())
(declare-function llminate-chat-rerender-all "llminate-chat" ())

(defvar llminate-chat-mode-map)
(defvar llminate-chat-mode-hook)

(defgroup llminate-chat-nav nil
  "Navigating the llminate chat log."
  :group 'llminate)

;;;; Turn motion

(defun llminate-chat-nav--recenter (&optional arg)
  "Recenter to ARG, but only when this buffer is in the selected window.
`recenter' signals otherwise, and these commands are perfectly reasonable
to call with the chat displayed somewhere else -- or not displayed at
all, as when a script drives them."
  (when (eq (window-buffer (selected-window)) (current-buffer))
    (recenter arg)))

(defun llminate-chat-nav--turn-positions ()
  "Return the positions of every turn label in the buffer, in order."
  (let (positions (pos (point-min)))
    (when (get-text-property pos 'llminate-turn)
      (push pos positions))
    (while (setq pos (next-single-property-change pos 'llminate-turn))
      (when (get-text-property pos 'llminate-turn)
        (push pos positions)))
    (nreverse positions)))

(defun llminate-chat-next-turn (&optional n)
  "Move to the start of the Nth next turn (default 1)."
  (interactive "p")
  (let* ((n (or n 1))
         (positions (llminate-chat-nav--turn-positions))
         (here (point))
         (candidates (if (> n 0)
                         (seq-filter (lambda (p) (> p here)) positions)
                       (nreverse (seq-filter (lambda (p) (< p here)) positions))))
         (target (nth (1- (abs n)) candidates)))
    (if target
        (progn (goto-char target) (llminate-chat-nav--recenter 0))
      (message "[llminate] No %s turn" (if (> n 0) "next" "previous")))))

(defun llminate-chat-previous-turn (&optional n)
  "Move to the start of the Nth previous turn (default 1)."
  (interactive "p")
  (llminate-chat-next-turn (- (or n 1))))

(defun llminate-chat-last-turn ()
  "Move to the start of the most recent turn."
  (interactive)
  (let ((positions (llminate-chat-nav--turn-positions)))
    (if positions
        (progn (goto-char (car (last positions))) (llminate-chat-nav--recenter 0))
      (goto-char (point-max)))))

;;;; imenu

(defun llminate-chat-nav--turn-summary (pos)
  "Return a one-line summary of the turn starting at POS."
  (save-excursion
    (goto-char pos)
    (let* ((role (get-text-property pos 'llminate-turn))
           (line-end (line-end-position))
           (text (string-trim (buffer-substring-no-properties pos line-end)))
           (text (if (> (length text) 60) (concat (substring text 0 60) "…") text)))
      (format "%-5s %s"
              (pcase role ("user" "You") ("assistant" "AI") ("tool" "Tool") (_ role))
              (string-remove-prefix
               (pcase role ("user" "You: ") ("assistant" "Assistant: ") (_ ""))
               text)))))

(defun llminate-chat-nav-imenu-index ()
  "Return an imenu index of the conversation, one entry per turn."
  (mapcar (lambda (pos)
            (cons (llminate-chat-nav--turn-summary pos) pos))
          (llminate-chat-nav--turn-positions)))

;;;; Outline folding

(defun llminate-chat-nav--outline-level ()
  "Return the outline level of the turn at point."
  (if (equal (get-text-property (line-beginning-position) 'llminate-turn) "tool") 2 1))

(defun llminate-chat-nav--outline-search (&optional bound move backward looking-at)
  "Outline search over turn properties.
Implements the `outline-search-function' protocol: BOUND, MOVE, BACKWARD
and LOOKING-AT as documented there.  A property search rather than a
regexp, so prose that quotes a turn label is not mistaken for one."
  (if looking-at
      (and (get-text-property (point) 'llminate-turn) t)
    (let* ((positions (llminate-chat-nav--turn-positions))
           (here (point))
           (candidates (if backward
                           (nreverse (seq-filter (lambda (p) (< p here)) positions))
                         (seq-filter (lambda (p) (> p here)) positions)))
           (candidates (if bound
                           (seq-filter (lambda (p) (if backward (>= p bound) (<= p bound)))
                                       candidates)
                         candidates))
           (target (car candidates)))
      (cond (target (goto-char target) t)
            (move (goto-char (if backward (point-min) (point-max))) nil)
            (t nil)))))

;;;; File references: buttons and next-error

(defcustom llminate-chat-nav-linkify t
  "Whether to turn file references in the chat log into clickable links."
  :type 'boolean
  :group 'llminate-chat-nav)

(defconst llminate-chat-nav--file-regexp
  (rx (group (or (seq "/" (+ (not (any " \t\n\"'()[]{}<>:,;"))))
                 (seq (** 1 3 (seq (? ".") "/"))
                      (+ (not (any " \t\n\"'()[]{}<>:,;"))))
                 (seq (+ (any "A-Za-z0-9_.-")) "."
                      (or "el" "rs" "py" "js" "ts" "tsx" "jsx" "go" "c" "h"
                          "cpp" "hpp" "java" "rb" "sh" "json" "toml" "yaml"
                          "yml" "md" "org" "txt"))))
      (? (seq ":" (group (+ digit))
              (? (seq ":" (group (+ digit)))))))
  "Matches PATH, PATH:LINE and PATH:LINE:COLUMN in tool output.")

(defun llminate-chat-nav--resolve (file)
  "Resolve FILE against the project directory.  Returns a path or nil."
  (let* ((root (or (and (boundp 'llminate-bridge--project-dir)
                        (symbol-value 'llminate-bridge--project-dir))
                   default-directory))
         (candidates (list file (expand-file-name file root))))
    (seq-find #'file-readable-p candidates)))

(defun llminate-chat-nav--reference-at (pos)
  "Return (FILE LINE COLUMN) for the reference at POS in the chat buffer, or nil."
  (with-current-buffer (llminate-chat--log-buffer)
    (when (and (>= pos (point-min)) (< pos (point-max)))
      (when-let* ((file (get-text-property pos 'llminate-file)))
        (list file
              (get-text-property pos 'llminate-file-line)
              (get-text-property pos 'llminate-file-column))))))

(defun llminate-chat-nav-visit-file (&optional pos)
  "Open the file reference at POS (point by default).

Reads the reference from the CHAT buffer explicitly.  Called from
`next-error' after an earlier reference has been visited, the current
buffer is that file, and a lookup at POS there is meaningless or out of
range."
  (interactive)
  (let* ((pos (or pos (point)))
         (ref (llminate-chat-nav--reference-at pos))
         (file (nth 0 ref))
         (line (nth 1 ref))
         (col  (nth 2 ref))
         (path (and file (llminate-chat-nav--resolve file))))
    (cond
     ((null file) (message "[llminate] No file reference at point"))
     ((null path) (message "[llminate] Not found on disk: %s" file))
     (t
      ;; Select first, then move.  Setting buffer point before
      ;; `pop-to-buffer' loses to the window's own saved position whenever
      ;; the file is already on screen -- which it is as soon as you visit
      ;; a second reference into the same file.
      (pop-to-buffer (find-file-noselect path))
      (when line
        (goto-char (point-min))
        (forward-line (1- line))
        (when col (move-to-column col))
        (llminate-chat-nav--recenter))))))

(defun llminate-chat-nav-visit-file-mouse (event)
  "Open the file reference clicked on by EVENT."
  (interactive "e")
  (let ((pos (posn-point (event-start event))))
    (when pos
      (select-window (posn-window (event-start event)))
      (llminate-chat-nav-visit-file pos))))

(defvar llminate-chat-nav-file-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'llminate-chat-nav-visit-file)
    (define-key map [mouse-2]   #'llminate-chat-nav-visit-file-mouse)
    map)
  "Keymap on a file reference in the chat log.")

(defun llminate-chat-nav-linkify-region (beg end)
  "Turn file references between BEG and END into clickable links.
Only references that resolve to a readable file are linked, so ordinary
prose containing a colon and a number is left alone."
  (when llminate-chat-nav-linkify
    (save-excursion
      (goto-char beg)
      (while (re-search-forward llminate-chat-nav--file-regexp end t)
        (let* ((file (match-string-no-properties 1))
               (line (and (match-string 2) (string-to-number (match-string 2))))
               (col  (and (match-string 3) (string-to-number (match-string 3))))
               (mb (match-beginning 0))
               (me (match-end 0)))
          (when (llminate-chat-nav--resolve file)
            (add-text-properties
             mb me
             (list 'llminate-file file
                   'llminate-file-line line
                   'llminate-file-column col
                   'keymap llminate-chat-nav-file-map
                   'mouse-face 'highlight
                   'help-echo (format "RET or mouse-2: visit %s%s"
                                      file (if line (format " line %d" line) ""))))
            (add-face-text-property mb me 'link t)))))))

;;;; next-error

(defun llminate-chat-nav--error-positions ()
  "Return positions of every linked file reference, in buffer order."
  (let (hits (pos (point-min)))
    (while (setq pos (text-property-not-all pos (point-max) 'llminate-file nil))
      (push pos hits)
      (setq pos (or (next-single-property-change pos 'llminate-file) (point-max))))
    (nreverse hits)))

(defvar llminate-chat-nav--error-pos nil
  "Position of the file reference `next-error' last visited.
Global rather than buffer-local: `next-error' leaves the visited file
current, so a buffer-local cursor in the chat buffer would be invisible
to the next call.")

(defun llminate-chat-nav-next-error (&optional n reset)
  "Visit the Nth next file reference in the chat log.

Implements `next-error-function', so \\[next-error] and
\\[previous-error] step through what the agent touched the same way they
step through a compilation.

The scan is anchored on the chat buffer explicitly and the cursor it
keeps is buffer-local rather than plain point: visiting a reference
selects the file\'s buffer, so by the next call point is wherever the
reader left it in that file, which would restart the walk from the top
every time."
  (with-current-buffer (llminate-chat--log-buffer)
    (let* ((positions (llminate-chat-nav--error-positions))
           (here (cond (reset (point-min))
                       (llminate-chat-nav--error-pos)
                       (t (point))))
           (n (or n 1))
           (forward (> n 0))
           (candidates (if forward
                           (seq-filter (lambda (p) (> p here)) positions)
                         (nreverse (seq-filter (lambda (p) (< p here)) positions))))
           (target (nth (1- (max 1 (abs n))) candidates)))
      (when (null target)
        (user-error "No more file references in the llminate chat log"))
      (setq llminate-chat-nav--error-pos target)
      (goto-char target)
      (let ((win (get-buffer-window (current-buffer))))
        (when win (set-window-point win target)))
      target))
  ;; Visit OUTSIDE the `with-current-buffer', so the function leaves the
  ;; visited file current and selected -- what `next-error' callers expect,
  ;; and what compilation does.
  (llminate-chat-nav-visit-file llminate-chat-nav--error-pos))

;;;; Code blocks

(defun llminate-chat-nav--code-block-at (pos)
  "Return (BEG END LANG) for the code block around POS, or nil.
A rendered block is the run of lines carrying `face' from
`markdown-code-face' or a fence that survived rendering."
  (save-excursion
    (goto-char pos)
    (let ((faces (get-text-property pos 'face)))
      (when (and faces
                 (seq-some (lambda (f)
                             (memq f '(markdown-code-face markdown-pre-face)))
                           (if (listp faces) faces (list faces))))
        (let ((beg (or (previous-single-property-change pos 'face) (point-min)))
              (end (or (next-single-property-change pos 'face) (point-max))))
          (list beg end nil))))))

(defun llminate-chat-copy-code-block ()
  "Copy the code block at point to the kill ring."
  (interactive)
  (if-let* ((block (llminate-chat-nav--code-block-at (point))))
      (let ((text (buffer-substring-no-properties (nth 0 block) (nth 1 block))))
        (kill-new text)
        (message "[llminate] Copied %d line(s)" (length (split-string text "\n"))))
    ;; Fall back to the tool output at point, which is the other thing in
    ;; this buffer worth copying whole.
    (if-let* ((full (get-text-property (point) 'llminate-tool-full)))
        (progn (kill-new full)
               (message "[llminate] Copied tool output (%d chars)" (length full)))
      (message "[llminate] No code block or tool output at point"))))

(defun llminate-chat-open-code-block ()
  "Open the code block at point in its own buffer for editing."
  (interactive)
  (let* ((block (llminate-chat-nav--code-block-at (point)))
         (text (cond (block (buffer-substring-no-properties (nth 0 block) (nth 1 block)))
                     ((get-text-property (point) 'llminate-tool-full))
                     (t nil))))
    (if (null text)
        (message "[llminate] No code block or tool output at point")
      (let ((buf (get-buffer-create "*llminate Snippet*")))
        (with-current-buffer buf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert text)
            (goto-char (point-min))))
        (pop-to-buffer buf)
        (message "[llminate] M-x <your-mode> to fontify, C-x C-w to save")))))

;;;; Mode wiring

(defun llminate-chat-nav-setup ()
  "Set up navigation in the current chat log buffer."
  (setq-local imenu-create-index-function #'llminate-chat-nav-imenu-index)
  (setq-local next-error-function #'llminate-chat-nav-next-error)
  ;; Emacs 29 gained `outline-search-function'; fall back to a regexp on
  ;; older versions rather than losing folding entirely.
  (if (boundp 'outline-search-function)
      (setq-local outline-search-function #'llminate-chat-nav--outline-search)
    (setq-local outline-regexp "\\(You\\|Assistant\\|\\[Tool\\]\\): "))
  (setq-local outline-level #'llminate-chat-nav--outline-level)
  (outline-minor-mode 1)
  ;; Make this buffer a legitimate `next-error' target, so M-g M-n works
  ;; from anywhere once you have visited the chat.
  (setq next-error-last-buffer (current-buffer)))

(defun llminate-chat-nav--install-keys (map)
  "Add the navigation bindings to MAP."
  (define-key map (kbd "n")       #'llminate-chat-next-turn)
  (define-key map (kbd "p")       #'llminate-chat-previous-turn)
  (define-key map (kbd "M-n")     #'llminate-chat-next-turn)
  (define-key map (kbd "M-p")     #'llminate-chat-previous-turn)
  (define-key map (kbd "<")       #'beginning-of-buffer)
  (define-key map (kbd ">")       #'llminate-chat-last-turn)
  (define-key map (kbd "RET")     #'llminate-chat-nav-visit-file)
  (define-key map (kbd "w")       #'llminate-chat-copy-code-block)
  (define-key map (kbd "o")       #'llminate-chat-open-code-block)
  (define-key map (kbd "i")       #'imenu)
  map)

(with-eval-after-load 'llminate-chat
  (llminate-chat-nav--install-keys llminate-chat-mode-map)
  (add-hook 'llminate-chat-mode-hook #'llminate-chat-nav-setup))

(provide 'llminate-chat-nav)

;;; llminate-chat-nav.el ends here
