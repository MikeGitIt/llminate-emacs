;;; llminate-chat.el --- Chat UI for llminate -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Provides the chat interface for the llminate coding assistant:
;;  - *llminate Chat*  : read-only chat log with streaming display
;;  - *llminate Prompt* : multi-line input buffer
;;
;; Uses side-window display and overlays for in-progress streaming text.
;; EmacsCommand calls are shown inline: "[Emacs] command args -> result"
;; History navigation in the prompt buffer with M-p / M-n.

;;; Code:

(declare-function llminate-chat-nav-linkify-region "llminate-chat-nav" (beg end))
(defvar savehist-additional-variables)
(declare-function llminate-context-preamble "llminate-context" ())
(declare-function llminate-diff-new-turn "llminate-diff" ())
(declare-function llminate-chat-nav--error-positions "llminate-chat-nav" ())

(declare-function llminate-display-panel "llminate-layout" (buffer alist))
(declare-function llminate-quit-panel "llminate-layout" (name))

(require 'cl-lib)
;; For `diff-added' / `diff-removed' / `diff-hunk-header', used to face
;; the inline diffs shown for file-editing tool calls.
(require 'diff-mode)
;; For `color-name-to-rgb' / `color-rgb-to-hex', used to derive the
;; added/removed bands from the active theme.
(require 'color)
(require 'llminate-bridge)

;;;; Customization

(defgroup llminate-chat nil
  "Chat interface for the llminate coding assistant."
  :group 'llminate
  :prefix "llminate-chat-")

(defcustom llminate-chat-log-width 0.40
  "Width of the chat log side-window as a fraction of the frame."
  :type 'number
  :group 'llminate-chat)

(defcustom llminate-chat-prompt-height 5
  "Height (in lines) of the prompt side-window."
  :type 'integer
  :group 'llminate-chat)

(defcustom llminate-chat-timestamp-format "%H:%M:%S"
  "Format string for timestamps in the chat log."
  :type 'string
  :group 'llminate-chat)

(defcustom llminate-chat-max-history 100
  "Maximum number of prompt history entries to keep."
  :type 'integer
  :group 'llminate-chat)

(defcustom llminate-chat-render-backend 'markdown
  "Backend for rendering assistant markdown responses.
markdown — GFM font-lock with hidden markup (fast, good for streaming)
shr      — pandoc→HTML→shr rich rendering (best visual quality)
org      — pandoc→org with org-mode fontification"
  :type '(choice (const :tag "Markdown (gfm-view-mode font-lock)" markdown)
                 (const :tag "HTML (shr + pandoc)" shr)
                 (const :tag "Org (pandoc + org-mode)" org))
  :group 'llminate-chat)

;;;; Faces

(defface llminate-chat-user-face
  '((t :foreground "#61AFEF" :weight bold))
  "Face for the user label in the chat log."
  :group 'llminate-chat)

(defface llminate-chat-assistant-face
  '((t :foreground "#98C379" :weight bold))
  "Face for the assistant label in the chat log."
  :group 'llminate-chat)

(defface llminate-chat-streaming-face
  '((t :foreground "#ABB2BF" :slant italic))
  "Face for in-progress streaming text."
  :group 'llminate-chat)

(defface llminate-chat-tool-face
  '((t :foreground "#E5C07B" :weight bold))
  "Face for tool use entries."
  :group 'llminate-chat)

(defface llminate-chat-emacs-face
  '((t :foreground "#C678DD" :weight bold))
  "Face for EmacsCommand entries."
  :group 'llminate-chat)

(defface llminate-chat-error-face
  '((t :foreground "#E06C75" :weight bold))
  "Face for error entries."
  :group 'llminate-chat)

(defface llminate-chat-separator-face
  '((t :foreground "#4B5263"))
  "Face for separators between turns."
  :group 'llminate-chat)

(defface llminate-chat-timestamp-face
  '((t :foreground "#5C6370" :height 0.85))
  "Face for timestamps."
  :group 'llminate-chat)

;;;; Markdown rendering faces

(defface llminate-chat-md-code-face
  '((t :family "Menlo" :foreground "#E06C75" :background "#2C313C"))
  "Face for inline code spans (`code`)."
  :group 'llminate-chat)

(defface llminate-chat-md-code-block-face
  '((t :family "Menlo" :background "#2C313C" :extend t))
  "Face for fenced code blocks."
  :group 'llminate-chat)

(defface llminate-chat-md-code-block-header-face
  '((t :foreground "#5C6370" :background "#2C313C" :extend t))
  "Face for code block delimiters and language labels."
  :group 'llminate-chat)

(defface llminate-chat-md-bold-face
  '((t :weight bold))
  "Face for **bold** text."
  :group 'llminate-chat)

(defface llminate-chat-md-heading-1-face
  '((t :weight bold :height 1.3 :foreground "#61AFEF"))
  "Face for # H1 headings."
  :group 'llminate-chat)

(defface llminate-chat-md-heading-2-face
  '((t :weight bold :height 1.15 :foreground "#61AFEF"))
  "Face for ## H2 headings."
  :group 'llminate-chat)

(defface llminate-chat-md-heading-3-face
  '((t :weight bold :height 1.05 :foreground "#61AFEF"))
  "Face for ### H3+ headings."
  :group 'llminate-chat)

(defface llminate-chat-md-link-face
  '((t :foreground "#61AFEF" :underline t))
  "Face for [text](url) links."
  :group 'llminate-chat)

(defface llminate-chat-md-bullet-face
  '((t :foreground "#E5C07B"))
  "Face for list bullets and numbers."
  :group 'llminate-chat)

;;;; Markdown rendering backends

(defun llminate-chat--delete-invisible-text ()
  "Delete all characters with the `invisible' property in the current buffer.
Processes backwards to preserve earlier positions.  This is used after
gfm-view-mode font-lock to strip markup delimiters (**, #, etc.)
that are marked invisible, since the chat buffer lacks the matching
`buffer-invisibility-spec'."
  (let ((pos (point-max)))
    (while (> pos (point-min))
      (if (get-text-property (1- pos) 'invisible)
          (let ((start (or (previous-single-property-change pos 'invisible)
                           (point-min))))
            (delete-region start pos)
            (setq pos start))
        (setq pos (or (previous-single-property-change pos 'invisible)
                      (point-min)))))))

(defun llminate-chat--render-response (beg end &optional md-text)
  "Render the markdown response between BEG and END.
Dispatches to the backend selected by `llminate-chat-render-backend'.
Stores original markdown in `llminate-md-source' property for re-rendering.
If MD-TEXT is provided, use it as the source instead of reading from the buffer.
Returns the new END position (may differ if backend changes text length)."
  (let ((md-text (or md-text (buffer-substring-no-properties beg end))))
    (condition-case err
        (pcase llminate-chat-render-backend
          ('markdown (llminate-chat--render-via-markdown beg end md-text))
          ('shr      (llminate-chat--render-via-shr beg end md-text))
          ('org      (llminate-chat--render-via-org beg end md-text))
          (_         end))
      (error
       (message "[llminate] Render error (%s): %s"
                llminate-chat-render-backend (error-message-string err))
       end))))

(defcustom llminate-chat-fontify-code-blocks-max 40
  "Most fenced code blocks in one reply to fontify in their own language.

Native fontification costs roughly 16 ms per block, because markdown-mode
brings up the block's major mode to colour it: measured here, 34 ms for a
2-block reply, 194 ms for 12 blocks, and 3.0 SECONDS for a 200-block one
-- against 14 ms for the same 200 blocks with it off.  It is 99.9%% of the
turn-end render cost.

Beyond this many blocks the reply is rendered without per-language
colour, which keeps a pathological answer from freezing Emacs for
seconds.  nil means never cap."
  :type '(choice integer (const :tag "No cap" nil))
  :group 'llminate)

(defun llminate-chat--count-code-fences (text)
  "Return the number of fenced code blocks in TEXT."
  (/ (let ((n 0) (start 0))
       (while (string-match "^```" text start)
         (setq n (1+ n) start (match-end 0)))
       n)
     2))

(defun llminate-chat--render-via-markdown (beg end md-text)
  "Render MD-TEXT via gfm-view-mode font-lock.  Replace BEG..END.
Strips invisible markup characters so faces render correctly in the
chat buffer without needing a matching `buffer-invisibility-spec'.
Returns new end position."
  (let ((rendered
         (with-temp-buffer
           ;; `gfm-view-mode' is a VIEW mode: it makes this temp buffer
           ;; read-only, and `llminate-chat--delete-invisible-text' then
           ;; deletes in it.  That only works today because every caller
           ;; happens to bind `inhibit-read-only' around the render; call
           ;; this function from anywhere else and it signals.  Bind it
           ;; here so the function stands on its own.
           (let ((inhibit-read-only t))
           (insert md-text)
           (delay-mode-hooks (gfm-view-mode))
           (setq-local markdown-fontify-code-blocks-natively
                       (or (null llminate-chat-fontify-code-blocks-max)
                           (<= (llminate-chat--count-code-fences md-text)
                               llminate-chat-fontify-code-blocks-max)))
           (setq-local markdown-hide-markup t)
           (font-lock-ensure)
           ;; Actually delete chars marked invisible (**, #, ```, etc.)
           ;; so they don't show as raw markup in the chat buffer
           (llminate-chat--delete-invisible-text)
           (buffer-string)))))
    (delete-region beg end)
    (goto-char beg)
    (insert rendered)
    (let ((new-end (point)))
      (put-text-property beg new-end 'llminate-md-source md-text)
      new-end)))

(defun llminate-chat--render-via-shr (beg end md-text)
  "Render MD-TEXT via pandoc->HTML->shr.  Replace BEG..END.
Returns new end position."
  (let* ((html (with-temp-buffer
                 (insert md-text)
                 (let ((exit-code
                        (call-process-region (point-min) (point-max)
                                             "pandoc" t t nil
                                             "-f" "markdown" "-t" "html")))
                   (unless (eq exit-code 0)
                     (error "pandoc exited with code %s" exit-code)))
                 (buffer-string)))
         (rendered (with-temp-buffer
                     (let ((dom (with-temp-buffer
                                  (insert html)
                                  (libxml-parse-html-region (point-min) (point-max)))))
                       (shr-insert-document dom)
                       (buffer-string)))))
    (delete-region beg end)
    (goto-char beg)
    (insert rendered)
    (let ((new-end (point)))
      (put-text-property beg new-end 'llminate-md-source md-text)
      new-end)))

(defun llminate-chat--render-via-org (beg end md-text)
  "Render MD-TEXT via pandoc->org->org-mode font-lock.  Replace BEG..END.
Returns new end position."
  (let* ((org-text (with-temp-buffer
                     (insert md-text)
                     (let ((exit-code
                            (call-process-region (point-min) (point-max)
                                                 "pandoc" t t nil
                                                 "-f" "markdown" "-t" "org")))
                       (unless (eq exit-code 0)
                         (error "pandoc exited with code %s" exit-code)))
                     (buffer-string)))
         (rendered (with-temp-buffer
                     (insert org-text)
                     (delay-mode-hooks (org-mode))
                     (font-lock-ensure)
                     (buffer-string))))
    (delete-region beg end)
    (goto-char beg)
    (insert rendered)
    (let ((new-end (point)))
      (put-text-property beg new-end 'llminate-md-source md-text)
      new-end)))

(defun llminate-chat-set-render-backend (backend)
  "Set the markdown rendering BACKEND and re-render all responses."
  (interactive
   (list (intern (completing-read "Render backend: "
                                  '("markdown" "shr" "org")
                                  nil t))))
  (setq llminate-chat-render-backend backend)
  (llminate-chat-rerender-all)
  (message "[llminate] Render backend: %s" backend))

(defun llminate-chat-rerender-all ()
  "Re-render all assistant responses using the current backend.
Handles both tagged regions (with `llminate-md-source' property) and
untagged regions from before the rendering code was loaded.  Untagged
responses are found by searching for \"Assistant: \" labels and locating
the response text up to the timestamp line."
  (interactive)
  (let ((buf (llminate-chat--log-buffer)))
    (with-current-buffer buf
      (let ((inhibit-read-only t)
            (regions nil))
        ;; Pass 1: collect tagged regions (have llminate-md-source)
        (let ((pos (point-min)))
          (while (< pos (point-max))
            (let ((source (get-text-property pos 'llminate-md-source)))
              (if source
                  (let ((region-end (next-single-property-change
                                     pos 'llminate-md-source nil (point-max))))
                    (push (list pos region-end source) regions)
                    (setq pos region-end))
                (setq pos (or (next-single-property-change
                               pos 'llminate-md-source nil (point-max))
                              (point-max)))))))
        ;; Pass 2: find untagged assistant responses
        ;; Pattern: "Assistant: " <response> "\n  HH:MM:SS\n"
        (save-excursion
          (goto-char (point-min))
          (while (search-forward "Assistant: " nil t)
            (let ((resp-beg (point)))
              (unless (get-text-property resp-beg 'llminate-md-source)
                (let ((resp-end
                       (save-excursion
                         (if (re-search-forward
                              "\n  [0-9][0-9]:[0-9][0-9]:[0-9][0-9]\n" nil t)
                             (match-beginning 0)
                           (point-max)))))
                  (when (< resp-beg resp-end)
                    (push (list resp-beg resp-end nil) regions)))))))
        ;; Process in reverse position order so edits don't shift earlier regions
        (setq regions (sort regions (lambda (a b) (> (car a) (car b)))))
        (let ((count 0))
          (dolist (region regions)
            (let ((beg (nth 0 region))
                  (end (nth 1 region))
                  (source (nth 2 region)))
              (llminate-chat--render-response
               beg end
               (or source (buffer-substring-no-properties beg end)))
              (cl-incf count)))
          count)))))

;;;; Chat log mode

(defvar llminate-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q")     #'quit-window)
    (define-key map (kbd "g")     #'llminate-chat-refresh)
    (define-key map (kbd "C-c C-c") #'llminate-bridge-stop)
    (define-key map (kbd "G")     #'end-of-buffer)
    (define-key map (kbd "TAB")   #'llminate-chat-toggle-tool-result)
    (define-key map (kbd "C-c C-e") #'llminate-chat-expand-all-tool-results)
    map)
  "Keymap for `llminate-chat-mode'.")

(define-derived-mode llminate-chat-mode special-mode "llminate Chat"
  "Major mode for the llminate chat log buffer.
Read-only display of the conversation with streaming support.

\\{llminate-chat-mode-map}"
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (setq-local cursor-type nil)
  ;; With the default `scroll-conservatively' of 0, every time point moves
  ;; past the bottom Emacs RECENTERS the window -- the text jumps half a
  ;; screen instead of scrolling.  During streaming that happens on every
  ;; batch, which is most of what makes the feed look glitchy.  A large
  ;; value scrolls line by line instead.
  (setq-local scroll-conservatively 101)
  (setq-local scroll-margin 0)
  (setq-local buffer-read-only t))

;;;; Prompt mode

(defvar llminate-chat--prompt-history nil
  "List of previous prompts (newest first).")

;; Registered with savehist so the history survives a restart, the way
;; every other Emacs history does.  Losing the last thing you asked
;; because Emacs restarted is a small thing that is irritating daily.
(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'llminate-chat--prompt-history))

(defvar llminate-chat--prompt-history-index -1
  "Current index into the prompt history (-1 means not navigating).")

(defvar llminate-chat-prompt-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map text-mode-map)
    (define-key map (kbd "C-c C-c") #'llminate-chat-send)
    (define-key map (kbd "C-c C-k") #'llminate-chat-cancel)
    (define-key map (kbd "M-p")     #'llminate-chat-prompt-history-prev)
    (define-key map (kbd "M-n")     #'llminate-chat-prompt-history-next)
    (define-key map (kbd "<up>")    #'llminate-chat-prompt-up)
    (define-key map (kbd "<down>")  #'llminate-chat-prompt-down)
    map)
  "Keymap for `llminate-chat-prompt-mode'.")

(define-derived-mode llminate-chat-prompt-mode text-mode "llminate Prompt"
  "Major mode for the llminate prompt input buffer.
Multi-line input area.

Keybindings:
  C-c C-c  -- Send the current prompt
  C-c C-k  -- Cancel / clear the prompt
  Up/M-p   -- Previous prompt from history (Up at first line)
  Down/M-n -- Next prompt from history (Down at last line)
  RET      -- Insert newline (multi-line input)

\\{llminate-chat-prompt-mode-map}"
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

;;;; Message log (for chat log export)

(defvar llminate-chat--message-log nil
  "Ordered list of messages in the current conversation.
Each entry is a plist with keys :role, :content, :timestamp.
Appended to by `llminate-chat-send' (user) and
`llminate-chat--end-assistant-turn' (assistant).")

(defvar llminate-chat--logged-text-chars 0
  "Characters of the current turn's accumulated text already logged.
The assistant's prose is logged in segments split at tool calls, so the
saved conversation preserves the order it appeared in; this marks how
much of `llminate-bridge--accumulated-text' each segment has consumed.")

(defun llminate-chat--log-entry (entry)
  "Append ENTRY, a plist, to the message log.
Stamps `:timestamp' when ENTRY carries none.  Roles in use: \"user\",
\"assistant\", \"tool_use\", \"tool_result\"."
  (setq llminate-chat--message-log
        (append llminate-chat--message-log
                (list (if (plist-get entry :timestamp)
                          entry
                        (plist-put (copy-sequence entry) :timestamp
                                   (format-time-string "%Y-%m-%dT%H:%M:%S")))))))

(defun llminate-chat--flush-assistant-text ()
  "Log the assistant prose produced since the last flush, if any.
Called at every tool call and at turn end.  Logging the turn as one
block at the end instead would file every tool entry before all of the
prose, which is not the order any of it happened in."
  (let* ((text (or (bound-and-true-p llminate-bridge--accumulated-text) ""))
         (tail (if (> (length text) llminate-chat--logged-text-chars)
                   (substring text llminate-chat--logged-text-chars)
                 "")))
    (setq llminate-chat--logged-text-chars (length text))
    (unless (string-empty-p (string-trim tail))
      (llminate-chat--log-entry (list :role "assistant" :content tail)))))

(defun llminate-chat--log-message (role content &optional timestamp)
  "Append a message with ROLE and CONTENT to the message log.
TIMESTAMP defaults to now; replaying a saved conversation passes the
message\'s original timestamp so a re-export does not restamp the whole
history with the moment it was resumed."
  (setq llminate-chat--message-log
        (append llminate-chat--message-log
                (list (list :role role
                            :content content
                            :timestamp (or timestamp
                                           (format-time-string "%Y-%m-%dT%H:%M:%S")))))))

(defun llminate-chat-message-log ()
  "Return the current message log (list of plists)."
  llminate-chat--message-log)

(defun llminate-chat-clear-message-log ()
  "Clear the message log (e.g., on session restart)."
  (setq llminate-chat--message-log nil))

(defvar llminate-chat-turn-end-hook nil
  "Hook run after each assistant turn ends and is logged.
Used by `llminate-session' to trigger chat log export.")

;;;; Internal state

(defvar llminate-chat--current-turn nil
  "Plist tracking the current turn state:
  :role       - \"user\" or \"assistant\"
  :start-pos  - buffer position where this turn's text begins
  :streaming  - t while still receiving chunks")

;; -- Streaming state (overlay-free, batched insertion) --

(defvar llminate-chat--stream-start-marker nil
  "Marker at the beginning of the current streaming region.
Used to apply/remove face properties when the turn ends.")

(defvar llminate-chat--stream-insert-marker nil
  "Marker at the insertion point for streaming text.
Has right-gravity so it advances automatically on insert.")

(defvar llminate-chat--stream-render-marker nil
  "Marker at the end of the already-rendered part of the current reply.
Text before it is final; text between it and
`llminate-chat--stream-insert-marker' is raw markdown still arriving.
Left-gravity, so inserting after it does not drag it along.")

(defcustom llminate-chat-render-incrementally t
  "Render each block of a reply as soon as it is complete.

With this off, the whole reply is held on screen as raw markdown and
replaced by its rendered form when the turn ends -- every line of it
re-wrapping at once, because hiding `**' and fence markers shortens the
text.  Rendering block by block means each paragraph settles when its
blank line arrives and never moves again; only the lines still being
written are raw.

A block is complete at a blank line outside a code fence.  An open fence
holds everything from its opening line back, since a fence cannot be
fontified before its closing delimiter arrives."
  :type 'boolean
  :group 'llminate-chat)

(defvar llminate-chat--stream-pending ""
  "Text accumulated between flush timer ticks.
Flushed into the buffer every 30 ms by `llminate-chat--flush-stream'.")

(defvar llminate-chat--stream-flush-timer nil
  "Timer for batched text insertion during streaming (~30 ms).")

;;;; Buffer helpers

(defun llminate-chat--log-buffer ()
  "Get or create the *llminate Chat* buffer."
  (let ((buf (get-buffer-create "*llminate Chat*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'llminate-chat-mode)
        (llminate-chat-mode)))
    buf))

(defun llminate-chat--prompt-buffer ()
  "Get or create the *llminate Prompt* buffer.

The buffer is forced writable on every call.  `buffer-read-only' carries
a non-nil `permanent-local' property, so it survives
`kill-all-local-variables' and therefore survives a major-mode change:
once anything has made this buffer read-only -- another llminate mode
applied to it by mistake, `read-only-mode', a package acting on the
selected window -- re-running `llminate-chat-prompt-mode' does NOT clear
it, and the input buffer stays permanently untypable with no recovery
path short of killing it.  An input buffer is never legitimately
read-only, so assert it here rather than hope nothing sets it."
  (let ((buf (get-buffer-create "*llminate Prompt*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'llminate-chat-prompt-mode)
        (llminate-chat-prompt-mode))
      (when buffer-read-only
        (setq buffer-read-only nil)))
    buf))

;;;; Chat log insertion helpers

(defun llminate-chat--insert (text &optional face)
  "Insert TEXT into the chat log with optional FACE.
Must be called with the log buffer current and inhibit-read-only t."
  (let ((start (point)))
    (insert text)
    (when face
      (add-text-properties start (point) (list 'face face)))))

(defun llminate-chat--insert-label (label face role)
  "Insert LABEL in FACE and mark it as the start of a ROLE turn.

The marker is a text property, not a regexp over the buffer.  Navigation,
imenu, outlining and transcript export all need to agree on where a turn
begins, and an \"^Assistant: \" regexp also matches those words quoted
inside a reply -- which is exactly the sort of thing that works until a
conversation happens to discuss itself."
  (let ((start (point)))
    (insert label)
    (add-text-properties start (point)
                         (list 'face face
                               'llminate-turn role
                               'front-sticky '(llminate-turn)))))

(defun llminate-chat--insert-timestamp ()
  "Insert a right-aligned timestamp on a new line."
  (let ((ts (format-time-string llminate-chat-timestamp-format)))
    (llminate-chat--insert (format "  %s\n" ts) 'llminate-chat-timestamp-face)))

(defun llminate-chat--insert-separator ()
  "Insert a visual separator between turns."
  (llminate-chat--insert
   (concat (make-string 40 ?─) "\n") 'llminate-chat-separator-face))

(defun llminate-chat--close-stream-segment ()
  "Finalize the streaming segment in progress, if there is one.
Flushes any buffered text and renders it, then re-arms the markers at
the end of the buffer so later text forms a new segment.

Called before inserting a non-markdown block such as a tool call or its
output.  `llminate-chat--stream-insert-marker' has right gravity, so
anything appended while a turn is live would otherwise be swallowed into
the markdown-rendered region -- and markdown treats a backslash as an
escape, so `markdown-hide-markup' silently rendered a literal \"\\n\" in
tool output as a bare \"n\"."
  (when llminate-chat--stream-insert-marker
    (when llminate-chat--stream-flush-timer
      (cancel-timer llminate-chat--stream-flush-timer)
      (setq llminate-chat--stream-flush-timer nil))
    (llminate-chat--flush-stream)
    ;; Bind the log buffer explicitly: the markers point into it, and
    ;; applying their positions to whatever buffer happens to be current
    ;; signals "Args out of range".
    (with-current-buffer (llminate-chat--log-buffer)
      (let ((inhibit-read-only t)
            (beg (and llminate-chat--stream-start-marker
                      (marker-position llminate-chat--stream-start-marker)))
            (end (and llminate-chat--stream-insert-marker
                      (marker-position llminate-chat--stream-insert-marker))))
        (when (and beg end (< beg end) (<= end (point-max)))
          (remove-text-properties beg end '(face nil))
          (llminate-chat--render-response beg end))))))

(defun llminate-chat--rearm-stream-markers ()
  "Point the streaming markers at the end of the buffer.
Lets a turn continue after a tool block without re-labelling it, while
keeping the tool block outside the region that gets rendered."
  (when llminate-chat--stream-insert-marker
    (with-current-buffer (llminate-chat--log-buffer)
      (let ((pos (point-max)))
        (when llminate-chat--stream-start-marker
          (set-marker llminate-chat--stream-start-marker pos))
        (when llminate-chat--stream-render-marker
          (set-marker llminate-chat--stream-render-marker pos))
        (set-marker llminate-chat--stream-insert-marker pos)))))

(defun llminate-chat--append-to-log (label text &optional face)
  "Append a LABEL + TEXT entry to the chat log.
FACE is applied to the TEXT portion.

The entry always starts on its own line and is kept out of the
markdown-rendered streaming region; see
`llminate-chat--close-stream-segment'."
  (let ((buf (llminate-chat--log-buffer)))
    (with-current-buffer buf
      (let ((inhibit-read-only t)
            (at-end (eobp))
            (win (get-buffer-window buf)))
        (llminate-chat--close-stream-segment)
        (save-excursion
          (goto-char (point-max))
          ;; Streamed text does not end with a newline, so without this
          ;; the entry ran on from the assistant's prose: "...apply:[Tool] Bash".
          (unless (bolp) (insert "\n"))
          (insert label)
          (when face
            (let ((start (point)))
              (insert text)
              (add-text-properties start (point) (list 'face face)))
            (goto-char (point-max)))
          (unless face
            (insert text))
          (insert "\n"))
        (llminate-chat--rearm-stream-markers)
        ;; Auto-scroll if we were at the end
        (when (and win at-end)
          (with-selected-window win
            (goto-char (point-max))
            (recenter -1)))))))

;;;; Streaming support

(defun llminate-chat--begin-assistant-turn ()
  "Start a new assistant turn in the chat log.
Uses markers instead of an overlay — no per-token `move-overlay'
calls that force redisplay of the entire streaming region."
  (setq llminate-chat--logged-text-chars 0)
  (let ((buf (llminate-chat--log-buffer)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (goto-char (point-max))
        (llminate-chat--insert-label
         "Assistant: " 'llminate-chat-assistant-face "assistant")
        ;; Record where streaming content begins
        (let ((pos (point)))
          (setq llminate-chat--stream-start-marker (copy-marker pos))
          (setq llminate-chat--stream-insert-marker (copy-marker pos t)) ; right-gravity
          (setq llminate-chat--stream-render-marker (copy-marker pos))   ; left-gravity
          (setq llminate-chat--stream-pending "")
          (setq llminate-chat--current-turn
                (list :role "assistant"
                      :start-pos pos
                      :streaming t)))))))

(defvar llminate-chat--scroll-timer nil
  "Timer for batched auto-scroll during streaming (~50 ms).")

(defun llminate-chat--settled-block-end (raw)
  "Return how much of RAW consists of complete markdown blocks, or nil.

A block is complete at a blank line.  An odd number of fence markers
means a code fence is still open, so nothing from its opening line
onward can be rendered yet and the answer is capped there."
  (let ((limit (length raw))
        (fences 0)
        (last-open 0)
        (pos 0))
    ;; Where does an unterminated fence begin, if any?
    (while (string-match "^```" raw pos)
      (setq fences (1+ fences))
      (when (cl-oddp fences)
        (setq last-open (match-beginning 0)))
      (setq pos (match-end 0)))
    (when (cl-oddp fences)
      (setq limit last-open))
    ;; The last blank line at or before that point.
    (let ((best nil) (p 0) hit)
      (while (and (setq hit (string-search "\n\n" raw p))
                  (<= (+ hit 2) limit))
        (setq best (+ hit 2))
        (setq p (1+ hit)))
      best)))

(defun llminate-chat--render-settled-blocks ()
  "Render the blocks of the current reply that are already complete.

Called after each streaming flush.  Everything it renders is final: the
reader sees a paragraph arrive raw for a moment and then settle, instead
of the entire reply being rewritten when the turn ends."
  (when (and llminate-chat-render-incrementally
             llminate-chat--stream-render-marker
             llminate-chat--stream-insert-marker)
    (let ((beg (marker-position llminate-chat--stream-render-marker))
          (end (marker-position llminate-chat--stream-insert-marker)))
      (when (and beg end (< beg end))
        (let* ((raw (buffer-substring-no-properties beg end))
               (cut (llminate-chat--settled-block-end raw)))
          (when (and cut (> cut 0))
            (let ((inhibit-redisplay t)
                  (inhibit-read-only t))
              ;; Drop the streaming face first: this text is settled now.
              (remove-text-properties beg (+ beg cut) '(face nil))
              (set-marker llminate-chat--stream-render-marker
                          (llminate-chat--render-response beg (+ beg cut))))))))))

(defun llminate-chat--stream-chunk (text)
  "Append TEXT to the pending stream buffer.
Actual buffer insertion is batched — text accumulates in
`llminate-chat--stream-pending' and is flushed every 30 ms by
`llminate-chat--flush-stream'.  This reduces per-token buffer
operations from hundreds/sec to ~33/sec."
  (when (and text llminate-chat--stream-insert-marker)
    (setq llminate-chat--stream-pending
          (concat llminate-chat--stream-pending text))
    ;; Schedule a flush if one isn't already pending
    (unless llminate-chat--stream-flush-timer
      (setq llminate-chat--stream-flush-timer
            (run-at-time 0.03 nil #'llminate-chat--flush-stream)))))

(defun llminate-chat--flush-stream ()
  "Flush accumulated streaming text into the chat log buffer.
Applies `llminate-chat-streaming-face' as a text property (not an
overlay) so no per-insertion redisplay of the entire region."
  (setq llminate-chat--stream-flush-timer nil)
  (when (and (> (length llminate-chat--stream-pending) 0)
             llminate-chat--stream-insert-marker)
    (let ((buf (llminate-chat--log-buffer)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (let* ((win (get-buffer-window buf))
                 ;; Decided BEFORE the insert: at the old end means the
                 ;; reader is following the stream.
                 (following (or (null win)
                                (>= (window-point win) (point-max))))
                 (inhibit-read-only t)
                 (text llminate-chat--stream-pending))
            (setq llminate-chat--stream-pending "")
            (goto-char llminate-chat--stream-insert-marker)
            (let ((start (point)))
              (insert text)
              (add-text-properties start (point)
                                   (list 'face 'llminate-chat-streaming-face)))
            ;; Render whatever just became a complete block, so the text
            ;; on screen settles as it arrives instead of all at once.
            (llminate-chat--render-settled-blocks)
            ;; Schedule auto-scroll (separate timer, 50 ms), but only when
            ;; the window is actually sitting at the tail.  Following
            ;; unconditionally yanks the view back down from whatever the
            ;; reader scrolled up to read.
            (when (and following (not llminate-chat--scroll-timer))
              (setq llminate-chat--scroll-timer
                    (run-at-time 0.05 nil #'llminate-chat--do-scroll)))))))))

(defun llminate-chat--do-scroll ()
  "Follow the tail of the chat log in its window.
Called from a short timer to batch rapid streaming updates.

Moves point and lets redisplay scroll, rather than calling `recenter',
which repositions the whole window on every batch and is what made
streamed text jump instead of scroll.  `scroll-conservatively' is set
buffer-locally by `llminate-chat-mode' so the scroll stays line by line.

`point-max' MUST be read with the chat buffer current.  This runs from a
timer and from the tail of `llminate-chat--end-assistant-turn', so the
current buffer is whatever the reader happens to be sitting in -- usually
*llminate Prompt*.  Reading `point-max' there yields that buffer's size
and applies it as a position in the chat buffer, which jumps the view to
a character a few hundred in: the \"chat buffer scrolls back to the top\"
bug.  The buffer's own point stays at the tail, so clicking in the window
snapped straight back to the bottom."
  (setq llminate-chat--scroll-timer nil)
  (let* ((buf (llminate-chat--log-buffer))
         (win (get-buffer-window buf)))
    (when (and (buffer-live-p buf) win (window-live-p win))
      (with-current-buffer buf
        (set-window-point win (point-max))))))

(defun llminate-chat--end-assistant-turn ()
  "Finalize the current streaming assistant turn.
Flushes remaining text, removes the streaming face, adds
timestamp + separator, and cleans up markers."
  ;; 1. Cancel pending timers
  (when llminate-chat--stream-flush-timer
    (cancel-timer llminate-chat--stream-flush-timer)
    (setq llminate-chat--stream-flush-timer nil))
  (when llminate-chat--scroll-timer
    (cancel-timer llminate-chat--scroll-timer)
    (setq llminate-chat--scroll-timer nil))
  ;; 2. Flush any remaining accumulated text
  (when (and llminate-chat--stream-pending
             (> (length llminate-chat--stream-pending) 0))
    (setq llminate-chat--stream-flush-timer nil) ; ensure flush doesn't re-schedule
    (llminate-chat--flush-stream))
  ;; 3. Cancel scroll timer that flush may have set
  (when llminate-chat--scroll-timer
    (cancel-timer llminate-chat--scroll-timer)
    (setq llminate-chat--scroll-timer nil))
  ;; 4. Finalize in the buffer
  ;;
  ;; This replaces the streamed text with its rendered form: the region is
  ;; deleted and reinserted.  Each step is a separate buffer change, and
  ;; without `inhibit-redisplay' Emacs paints the intermediate states --
  ;; the reply visibly disappears and comes back, which is the flicker you
  ;; see after a turn finishes.  One binding around the whole sequence
  ;; makes it a single repaint.  The window's scroll position is restored
  ;; too, so a long reply does not jump under you while you are reading it.
  (when llminate-chat--stream-start-marker
    (let ((buf (llminate-chat--log-buffer)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (let* ((win (get-buffer-window buf))
                 (was-at-end (and win
                                  (>= (window-end win t) (1- (point-max)))))
                 (win-start (and win (window-start win)))
                 (inhibit-redisplay t)
                 (inhibit-read-only t)
                 ;; Only the tail still needs rendering: everything up to
                 ;; the render marker settled while it streamed.
                 (beg (or (and llminate-chat-render-incrementally
                               llminate-chat--stream-render-marker
                               (marker-position llminate-chat--stream-render-marker))
                          (marker-position llminate-chat--stream-start-marker)))
                 (end (marker-position llminate-chat--stream-insert-marker)))
            ;; Remove the italic streaming face from the completed response
            (when (< beg end)
              (remove-text-properties beg end '(face nil)))
            ;; Render markdown using the selected backend
            (let ((new-end (if (< beg end)
                               (llminate-chat--render-response beg end)
                             end)))
              ;; Append newline, timestamp, separator after the rendered response
              (goto-char new-end)
              (insert "\n")
              (llminate-chat--insert-timestamp)
              (llminate-chat--insert-separator))
            ;; Keep the view where the reader left it.  Following the tail
            ;; is only right when they were already at the tail.
            (when (and win (window-live-p win))
              (if was-at-end
                  (set-window-point win (point-max))
                (set-window-start win win-start t))))))))
  ;; 5. Clean up markers
  (when llminate-chat--stream-start-marker
    (set-marker llminate-chat--stream-start-marker nil)
    (setq llminate-chat--stream-start-marker nil))
  (when llminate-chat--stream-insert-marker
    (set-marker llminate-chat--stream-insert-marker nil)
    (setq llminate-chat--stream-insert-marker nil))
  (when llminate-chat--stream-render-marker
    (set-marker llminate-chat--stream-render-marker nil)
    (setq llminate-chat--stream-render-marker nil))
  (setq llminate-chat--stream-pending "")
  (setq llminate-chat--current-turn nil)
  ;; 6. Log the assistant prose written since the last tool call
  (llminate-chat--flush-assistant-text)
  (setq llminate-chat--logged-text-chars 0)
  ;; 7. Auto-save chat log (runs the export hook if configured)
  (run-hooks 'llminate-chat-turn-end-hook)
  ;; 8. Final scroll
  (llminate-chat--do-scroll))

;;;; Side-window display

(defun llminate-chat-show ()
  "Show the llminate chat panels as side windows."
  (interactive)
  (let ((log-buf (llminate-chat--log-buffer))
        (prompt-buf (llminate-chat--prompt-buffer)))
    ;; Chat log on the right
    (llminate-display-panel
     log-buf
     `((side . right)
       (window-width . ,llminate-chat-log-width)
       (slot . 0)
       (window-parameters . ((no-delete-other-windows . t)))))
    ;; Prompt at the bottom
    (llminate-display-panel
     prompt-buf
     `((side . bottom)
       (window-height . ,llminate-chat-prompt-height)
       (slot . 1)
       (window-parameters . ((no-delete-other-windows . t)))))
    ;; Focus the prompt
    (when-let* ((win (get-buffer-window prompt-buf)))
      (select-window win))
    (message "[llminate] Chat panel ready — C-c C-c to send")))

(defun llminate-chat-hide ()
  "Hide the llminate chat panels."
  (interactive)
  (dolist (name '("*llminate Chat*" "*llminate Prompt*"))
    (llminate-quit-panel name)))

(defun llminate-chat-toggle ()
  "Toggle the chat panel visibility."
  (interactive)
  (if (get-buffer-window "*llminate Chat*")
      (llminate-chat-hide)
    (llminate-chat-show)))

(defun llminate-chat-refresh ()
  "Re-render the conversation and relink its file references.

Was a placeholder that printed \"Chat log refreshed\" without refreshing
anything, which is worse than no command at all: it reports success for
work that never happened."
  (interactive)
  (let ((rendered 0) (linked 0))
    (with-current-buffer (llminate-chat--log-buffer)
      (let ((inhibit-read-only t))
        (setq rendered (or (llminate-chat-rerender-all) 0))
        (when (fboundp 'llminate-chat-nav-linkify-region)
          (llminate-chat-nav-linkify-region (point-min) (point-max))
          (setq linked (length (llminate-chat-nav--error-positions))))))
    (message "[llminate] Re-rendered %d response(s), %d file link(s)"
             rendered linked)))

;;;; Sending prompts

(defvar llminate-chat--assistant-turn-started nil
  "Non-nil when an assistant turn has been opened for the current response.")

(defun llminate-chat-send ()
  "Read the prompt buffer, send to llminate, display the conversation."
  (interactive)
  (let* ((prompt-buf (llminate-chat--prompt-buffer))
         (typed (with-current-buffer prompt-buf
                  (string-trim (buffer-string))))
         ;; Buffers and files attached with `llminate-attach-*' ride along
         ;; with this one prompt and are then consumed.
         (attached (when (fboundp 'llminate-context-preamble)
                     (llminate-context-preamble)))
         (prompt (if attached (concat attached "\n" typed) typed)))
    (when (string-empty-p prompt)
      (user-error "Empty prompt"))
    ;; Save to history
    (llminate-chat--history-push prompt)
    ;; The changes panel answers "what did it just do", so each prompt
    ;; starts a fresh set rather than accumulating across the session.
    (when (fboundp 'llminate-diff-new-turn) (llminate-diff-new-turn))
    ;; Clear the prompt buffer
    (with-current-buffer prompt-buf
      (erase-buffer))
    ;; Insert the user message into the chat log
    (let ((buf (llminate-chat--log-buffer)))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (llminate-chat--insert-label "You: " 'llminate-chat-user-face "user")
          (let ((msg-beg (point)))
            (insert prompt "\n")
            ;; Render markdown in the user message too
            (llminate-chat--render-response msg-beg (point)))
          (llminate-chat--insert-timestamp)
          (llminate-chat--insert-separator))))
    ;; Log the user message for chat export
    (llminate-chat--log-message "user" prompt)
    ;; Mark that the assistant turn is NOT yet started — it will be
    ;; created lazily when the first assistant message chunk arrives.
    (setq llminate-chat--assistant-turn-started nil)
    ;; Send to the bridge — use context-enriched variant so the AI
    ;; knows about the Emacs environment and available EmacsCommands
    (llminate-bridge-send-prompt-with-context prompt #'llminate-chat--response-handler)))

(defun llminate-chat--ensure-assistant-turn ()
  "Start the assistant turn if it hasn't been started yet for this response."
  (unless llminate-chat--assistant-turn-started
    (llminate-chat--begin-assistant-turn)
    (setq llminate-chat--assistant-turn-started t)))

(defun llminate-chat--tool-use-detail (name input)
  "Build a clean display string for a tool-use event.
NAME is the tool or command name.  INPUT is a plist of parameters.
Returns a compact, readable string."
  (cond
   ;; Bash-style command: show just the command, not the JSON wrapper
   ((and (stringp name)
         (or (string-prefix-p "bash " name)
             (string-prefix-p "Bash" name)
             ;; Codex sends the full command as the name
             (string-match-p "^[a-z/].*" name)))
    (let ((cmd (and (listp input) (plist-get input :command))))
      (cond
       ;; Claude Code sends name "Bash" with the command in the input.
       ;; Falling through to the name alone printed "[Tool] Bash" and
       ;; dropped the command -- the one part that says what actually ran.
       ((and (stringp cmd) (not (string= cmd name)))
        (format "Bash: %s" (llminate-chat--shorten-command cmd)))
       ;; Codex sends the whole command as the name.
       (cmd (format "Bash: %s" (llminate-chat--shorten-command name)))
       (t (format "%s" (llminate-chat--shorten-command name))))))
   ;; Named tool (Read, Grep, Edit, etc.) with input parameters
   ((and (stringp name) input)
    (let* ((file (or (and (listp input) (plist-get input :file_path))
                     (and (listp input) (plist-get input :path))
                     (and (listp input) (plist-get input :pattern))))
           (short (if (and file (stringp file))
                      (abbreviate-file-name file)
                    (let ((json-encoding-pretty-print nil))
                      (json-encode input)))))
      (format "%s %s" name
              (if (> (length short) 80)
                  (concat (substring short 0 80) "...")
                short))))
   ;; Fallback
   (t (or name "unknown tool"))))

(defun llminate-chat--shorten-command (cmd)
  "Shorten a shell command CMD for display.
Strips `bash -lc' wrapper and truncates to 100 chars."
  (let ((cleaned cmd))
    ;; Strip common shell wrappers
    (when (string-match "^bash\\s+-[a-z]*c\\s+\\(.+\\)" cleaned)
      (setq cleaned (match-string 1 cleaned)))
    ;; Strip outer quotes
    (when (and (> (length cleaned) 1)
               (memq (aref cleaned 0) '(?\" ?'))
               (eq (aref cleaned 0) (aref cleaned (1- (length cleaned)))))
      (setq cleaned (substring cleaned 1 -1)))
    (if (> (length cleaned) 100)
        (concat (substring cleaned 0 100) "...")
      cleaned)))

;;;; Inline diffs for file-editing tools

(defcustom llminate-chat-show-tool-diffs t
  "Whether to render an inline diff for file-editing tool calls.
When non-nil, an Edit/Write/MultiEdit tool call whose input carries
`old_string'/`new_string' (or `content') is followed by a unified diff in
the chat log.  Before this existed the chat showed only the file path, so
there was no way to see what a change actually did without opening an
ediff from an approval prompt."
  :type 'boolean
  :group 'llminate-chat)

(defcustom llminate-chat-tool-diff-max-lines 120
  "Maximum diff lines to show inline.  nil means no limit.
Raised from 40, which clipped routine edits with \"… N more diff
lines\" often enough to hide the part being discussed."
  :type '(choice integer (const :tag "No limit" nil))
  :group 'llminate-chat)

(defconst llminate-chat--edit-tools
  '("Edit" "Write" "MultiEdit" "FileEdit" "FileWrite" "NotebookEdit")
  "Tool names whose input is treated as a file edit for diff display.")

(defun llminate-chat--unified-diff (old new)
  "Return a unified diff between strings OLD and NEW, or nil.
Returns nil when the two sides are identical or `diff' is unavailable."
  (let ((old (or old ""))
        (new (or new "")))
    (unless (string= old new)
      (let ((f1 (make-temp-file "llminate-diff-old"))
            (f2 (make-temp-file "llminate-diff-new")))
        (unwind-protect
            (progn
              ;; Terminate with a newline so `diff' does not report
              ;; "\\ No newline at end of file", but leave an empty side
              ;; genuinely empty -- otherwise a new-file diff shows a
              ;; spurious removed blank line.
              (with-temp-file f1
                (insert old)
                (unless (or (string-empty-p old) (string-suffix-p "\n" old))
                  (insert "\n")))
              (with-temp-file f2
                (insert new)
                (unless (or (string-empty-p new) (string-suffix-p "\n" new))
                  (insert "\n")))
              (with-temp-buffer
                (ignore-errors
                  (call-process (or (bound-and-true-p diff-command) "diff")
                                nil t nil "-u" f1 f2))
                ;; Drop the ---/+++ header, which only names temp files.
                (goto-char (point-min))
                (when (re-search-forward "^@@" nil t)
                  (beginning-of-line)
                  (delete-region (point-min) (point)))
                (let ((out (string-trim-right (buffer-string))))
                  (unless (string-empty-p out) out))))
          (ignore-errors (delete-file f1))
          (ignore-errors (delete-file f2)))))))

(defun llminate-chat--fontify-as (text file)
  "Return TEXT fontified using the major mode Emacs would pick for FILE.

Mode selection goes through `set-auto-mode' with `buffer-file-name'
bound, which is what Emacs itself does when visiting a file.  That
honours `auto-mode-alist', `magic-mode-alist', interpreter lines, and --
importantly -- `major-mode-remap-alist', so a user who has remapped a
language to its tree-sitter mode gets that mode's highlighting rather
than the classic one.  Consulting `auto-mode-alist' directly would miss
the remap and silently fall back to the non-tree-sitter mode.

Returns TEXT unchanged if no mode can be determined or fontification
fails."
  (if (not (and file (stringp file) (stringp text)))
      text
    (condition-case nil
        (with-temp-buffer
          (insert text)
          (let ((buffer-file-name file)
                ;; Never execute file-local variable forms from content
                ;; that arrived over the wire.
                (enable-local-variables nil)
                (enable-dir-local-variables nil)
                (inhibit-message t))
            (delay-mode-hooks (set-auto-mode)))
          (if (derived-mode-p 'fundamental-mode)
              text
            (let ((font-lock-verbose nil)
                  (inhibit-message t))
              (font-lock-ensure))
            (buffer-string)))
      (error text))))

(defcustom llminate-chat-diff-band-intensity 0.3
  "How strongly added/removed bands are tinted, from 0.0 to 1.0.
0.0 leaves the buffer background untouched; 1.0 uses the theme's
`diff-added'/`diff-removed' background as-is."
  :type 'number
  :group 'llminate-chat)

(defun llminate-chat--blend-colors (a b alpha)
  "Blend colour A into colour B with weight ALPHA, returning a hex string.
Returns A unchanged if either colour cannot be parsed."
  (let ((ca (color-name-to-rgb a))
        (cb (color-name-to-rgb b)))
    (if (and ca cb)
        (apply #'color-rgb-to-hex
               (append (cl-mapcar (lambda (x y)
                                    (+ (* alpha x) (* (- 1.0 alpha) y)))
                                  ca cb)
                       (list 2)))
      a)))

(defun llminate-chat--color-distance (a b)
  "Return the RGB euclidean distance between colours A and B, 0.0 to ~1.73.
Returns 1.0 when either colour cannot be parsed, so callers treat it as
sufficiently distinct."
  (let ((ca (color-name-to-rgb a))
        (cb (color-name-to-rgb b)))
    (if (and ca cb)
        (sqrt (apply #'+ (cl-mapcar (lambda (x y) (expt (- x y) 2)) ca cb)))
      1.0)))

(defun llminate-chat--diff-band (face)
  "Return a background-only face spec marking FACE's kind of change.

Two problems rule out using FACE directly beneath the syntax faces.
Its FOREGROUND wins wherever a syntax face sets none, and that
foreground is picked to sit on FACE's own background -- so removed
docstrings rendered as near-invisible text on their own band.  And a
theme's `diff-removed' background is often light while the syntax
colours assume the buffer's dark background, so even background-only
leaves dark text on a light band.

So the band is derived instead: FACE's background blended toward the
frame's actual background by `llminate-chat-diff-band-intensity'.  That
keeps the theme's red/green hue while staying in the same tonal range as
the buffer, where the language's own font-lock colours stay legible.

Falls back to FACE when either colour is unavailable."
  (let* ((bg (face-attribute face :background nil t))
         (fg (face-attribute face :foreground nil t))
         (base (face-attribute 'default :background nil t))
         (ok (lambda (c) (and c (not (eq c 'unspecified))))))
    (cond
     ((not (funcall ok base)) face)
     (t
      (let ((cand (and (funcall ok bg)
                       (llminate-chat--blend-colors
                        bg base llminate-chat-diff-band-intensity))))
        (cond
         ;; Usable tint derived from the theme's diff background.
         ((and cand (> (llminate-chat--color-distance cand base) 0.04))
          (list :background cand :extend t))
         ;; Some themes set a diff background that is darker than, or
         ;; practically identical to, the buffer background -- blending
         ;; toward the buffer then yields no visible band at all.  Fall
         ;; back to the face's FOREGROUND hue (the green/red the theme
         ;; already uses for this kind of change), heavily diluted so it
         ;; stays dark enough for syntax colours to read on top.
         ((funcall ok fg)
          (list :background (llminate-chat--blend-colors fg base 0.18)
                :extend t))
         (t face)))))))

(defun llminate-chat--fontify-diff (diff file)
  "Return DIFF as a propertized string with syntax-highlighted hunk bodies.

FILE selects the major mode used to fontify the content, so an elisp
change is coloured as elisp and so on.

`diff-mode' can do this itself via `diff-font-lock-syntax', but only
lazily through jit-lock -- `font-lock-ensure' does not trigger it, so
rendering a diff into a string that way yields diff faces and no syntax
colouring at all.

The old and new sides are fontified as whole blocks rather than
line-by-line, so constructs spanning several lines (strings, comments)
are highlighted correctly.  The diff face is then layered underneath
with APPEND, letting syntax faces supply the foreground while the diff
face supplies the added/removed background."
  (let* ((lines (split-string (string-trim-right diff) "\n"))
         (old-src nil) (new-src nil))
    ;; Split into the two sides, preserving order.
    (dolist (l lines)
      (cond
       ((string-prefix-p "@@" l) nil)
       ((string-prefix-p "-" l) (push (substring l 1) old-src))
       ((string-prefix-p "+" l) (push (substring l 1) new-src))
       (t (push (if (string-prefix-p " " l) (substring l 1) l) old-src)
          (push (if (string-prefix-p " " l) (substring l 1) l) new-src))))
    (let* ((old-lines (split-string
                       (llminate-chat--fontify-as
                        (mapconcat #'identity (nreverse old-src) "\n") file)
                       "\n"))
           (new-lines (split-string
                       (llminate-chat--fontify-as
                        (mapconcat #'identity (nreverse new-src) "\n") file)
                       "\n"))
           (added-band (llminate-chat--diff-band 'diff-added))
           (removed-band (llminate-chat--diff-band 'diff-removed))
           (oi 0) (ni 0))
      (mapconcat
       (lambda (l)
         (cond
          ((string-prefix-p "@@" l)
           (propertize l 'face 'diff-hunk-header))
          ((string-prefix-p "-" l)
           (let ((body (or (nth oi old-lines) (substring l 1))))
             (setq oi (1+ oi))
             (setq body (copy-sequence body))
             (add-face-text-property 0 (length body) removed-band t body)
             (concat (propertize "-" 'face 'diff-indicator-removed) body)))
          ((string-prefix-p "+" l)
           (let ((body (or (nth ni new-lines) (substring l 1))))
             (setq ni (1+ ni))
             (setq body (copy-sequence body))
             (add-face-text-property 0 (length body) added-band t body)
             (concat (propertize "+" 'face 'diff-indicator-added) body)))
          (t
           (let ((body (or (nth ni new-lines)
                           (if (string-prefix-p " " l) (substring l 1) l))))
             (setq oi (1+ oi))
             (setq ni (1+ ni))
             (concat " " body)))))
       lines "\n"))))

(defun llminate-chat--propertize-diff (diff &optional file)
  "Fontify DIFF for FILE and indent it, honouring the line limit."
  (let* ((fontified (condition-case nil
                        (llminate-chat--fontify-diff diff file)
                      (error diff)))
         (all (split-string fontified "\n"))
         (total (length all))
         (limit llminate-chat-tool-diff-max-lines)
         (kept (if (and limit (> total limit)) (seq-take all limit) all))
         (rendered (mapconcat (lambda (line) (concat "     " line))
                              kept "\n")))
    (if (and limit (> total limit))
        (concat rendered (format "\n     … %d more diff line%s"
                                 (- total limit)
                                 (if (= (- total limit) 1) "" "s")))
      rendered)))

(defun llminate-chat--tool-diff (name input)
  "Return a propertized inline diff for tool NAME with INPUT, or nil."
  (when (and llminate-chat-show-tool-diffs
             (stringp name)
             (member name llminate-chat--edit-tools)
             (listp input))
    (let* ((old (plist-get input :old_string))
           (new (plist-get input :new_string))
           ;; Write/create supplies whole-file content with no old side.
           (content (plist-get input :content))
           (file (or (plist-get input :file_path) (plist-get input :path)))
           (diff (cond
                  ((and (stringp old) (stringp new))
                   (llminate-chat--unified-diff old new))
                  ((stringp content)
                   (llminate-chat--unified-diff "" content)))))
      (when diff
        ;; Pass the path so `diff-mode' can pick the right major mode for
        ;; syntax-highlighting the hunk bodies.
        (llminate-chat--propertize-diff diff file)))))

;;;; Tool result rendering

(defcustom llminate-chat-tool-result-max-lines 14
  "Maximum lines of tool output to show in the chat log.
Remaining lines are replaced by a count.  Set to 1 for the old
single-line behaviour, or to nil for no line limit."
  :type '(choice integer (const :tag "No limit" nil))
  :group 'llminate-chat)

(defcustom llminate-chat-tool-result-max-chars 2000
  "Maximum characters of tool output to show in the chat log.
Applied after `llminate-chat-tool-result-max-lines'.  nil means no
character limit."
  :type '(choice integer (const :tag "No limit" nil))
  :group 'llminate-chat)

(defun llminate-chat--format-tool-result (output)
  "Format tool OUTPUT for the chat log.
Returns a string of indented lines, trimmed according to
`llminate-chat-tool-result-max-lines' and
`llminate-chat-tool-result-max-chars', with a trailing note when
anything was elided.  Previously only the first line was shown, capped
at 120 characters, which discarded nearly all real tool output."
  (let* ((text (string-trim-right (or output "")))
         (all (split-string text "\n"))
         (total (length all))
         (limit llminate-chat-tool-result-max-lines)
         (kept (if (and limit (> total limit)) (seq-take all limit) all))
         (body (mapconcat (lambda (l) (concat "     " l)) kept "\n"))
         (elided (and limit (> total limit) (- total limit))))
    (when (and llminate-chat-tool-result-max-chars
               (> (length body) llminate-chat-tool-result-max-chars))
      (setq body (concat (substring body 0
                                    llminate-chat-tool-result-max-chars)
                         " …"))
      (setq elided (or elided 0)))
    (concat body
            (when (and elided (> elided 0))
              (format "\n     … %d more line%s"
                      elided (if (= elided 1) "" "s"))))))

(defun llminate-chat--tool-result-truncated-p (full)
  "Return non-nil when FULL would be shortened by the display limits."
  (let* ((text (string-trim-right (or full "")))
         (lines (length (split-string text "\n"))))
    (or (and llminate-chat-tool-result-max-lines
             (> lines llminate-chat-tool-result-max-lines))
        (and llminate-chat-tool-result-max-chars
             (> (length text) llminate-chat-tool-result-max-chars)))))

(defvar llminate-chat-tool-result-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "TAB")   #'llminate-chat-toggle-tool-result)
    (define-key map (kbd "<tab>") #'llminate-chat-toggle-tool-result)
    (define-key map (kbd "RET")   #'llminate-chat-toggle-tool-result)
    (define-key map [mouse-1]     #'llminate-chat-toggle-tool-result-mouse)
    map)
  "Keymap active on a tool-output block in the chat log.")

(defun llminate-chat--tool-result-display (full &optional expanded)
  "Return the display string for tool output FULL.
Collapsed by default to `llminate-chat-tool-result-max-lines' /
`-max-chars'; EXPANDED shows everything.  The complete output is carried
on the `llminate-tool-full' text property either way, so expanding never
needs to go back to the process -- and the saved transcript holds the
full text regardless of how it is displayed here."
  (let* ((text (string-trim-right (or full "")))
         (body (if expanded
                   (mapconcat (lambda (l) (concat "     " l))
                              (split-string text "\n") "\n")
                 (llminate-chat--format-tool-result text)))
         (hint (cond (expanded "\n     [TAB to collapse]")
                     ((llminate-chat--tool-result-truncated-p text)
                      "\n     [TAB to expand]")
                     (t ""))))
    (propertize (concat body hint)
                'llminate-tool-full text
                'llminate-tool-expanded (and expanded t)
                'keymap llminate-chat-tool-result-map
                'help-echo "TAB or mouse-1: expand/collapse full tool output")))

(defun llminate-chat-toggle-tool-result (&optional pos)
  "Expand or collapse the tool output at POS (point by default)."
  (interactive)
  (let* ((pos (or pos (point)))
         (full (get-text-property pos 'llminate-tool-full)))
    (if (null full)
        (message "[llminate] No tool output at point")
      (let* ((beg (or (previous-single-property-change
                       (min (point-max) (1+ pos)) 'llminate-tool-full)
                      (point-min)))
             (end (or (next-single-property-change pos 'llminate-tool-full)
                      (point-max)))
             (expanded (get-text-property pos 'llminate-tool-expanded))
             (inhibit-read-only t))
        (save-excursion
          (delete-region beg end)
          (goto-char beg)
          (insert (llminate-chat--tool-result-display full (not expanded))))
        (goto-char beg)))))

(defun llminate-chat-toggle-tool-result-mouse (event)
  "Expand or collapse the tool output clicked on by EVENT."
  (interactive "e")
  (let ((pos (posn-point (event-start event))))
    (when pos
      (select-window (posn-window (event-start event)))
      (llminate-chat-toggle-tool-result pos))))

(defun llminate-chat-expand-all-tool-results ()
  "Expand every collapsed tool output in the chat log."
  (interactive)
  (with-current-buffer (llminate-chat--log-buffer)
    (let ((pos (point-min)) (n 0))
      (while (setq pos (text-property-not-all pos (point-max)
                                              'llminate-tool-full nil))
        (unless (get-text-property pos 'llminate-tool-expanded)
          (llminate-chat-toggle-tool-result pos)
          (setq n (1+ n)))
        (setq pos (or (next-single-property-change pos 'llminate-tool-full)
                      (point-max))))
      (message "[llminate] Expanded %d tool output block(s)" n))))

(defun llminate-chat--response-handler (type data)
  "Handle bridge response events of TYPE with DATA."
  (cond
   ((eq type 'message)
    ;; Streaming text chunk — lazily start the assistant turn on first chunk
    (when data
      (llminate-chat--ensure-assistant-turn)
      (llminate-chat--stream-chunk data)))

   ((eq type 'tool-use)
    ;; Display tool invocation — clean, compact format
    (llminate-chat--ensure-assistant-turn)
    (let* ((name (plist-get data :name))
           (input (plist-get data :input))
           ;; Extract the most useful display string from input
           (detail (llminate-chat--tool-use-detail name input))
           (diff (llminate-chat--tool-diff name input)))
      ;; Close off the prose written before this call so the saved
      ;; conversation keeps the on-screen order.
      (llminate-chat--flush-assistant-text)
      ;; The record keeps the command in full; `detail' is shortened to
      ;; 100 characters for the log line, which is a display choice and
      ;; must not decide what gets written down.
      (llminate-chat--log-entry
       (list :role "tool_use" :tool (format "%s" (or name "tool"))
             :content (or (and (listp input)
                               (stringp (plist-get input :command))
                               (concat "Bash: " (plist-get input :command)))
                          detail)
             :input (let ((json-encoding-pretty-print nil))
                      (ignore-errors (json-encode input)))))
      (let ((beg (with-current-buffer (llminate-chat--log-buffer) (point-max))))
        (llminate-chat--append-to-log
         (propertize "[Tool] " 'face 'llminate-chat-tool-face
                     'llminate-turn "tool" 'llminate-tool-name (format "%s" (or name "tool")))
         detail
         'llminate-chat-tool-face)
        (when (fboundp 'llminate-chat-nav-linkify-region)
          (with-current-buffer (llminate-chat--log-buffer)
            (let ((inhibit-read-only t))
              (llminate-chat-nav-linkify-region beg (point-max))))))
      ;; For a file edit, follow the path with what actually changed.
      (when diff
        (llminate-chat--append-to-log "" diff))))

   ((eq type 'tool-result)
    ;; The FULL output is recorded; the display starts collapsed and
    ;; expands in place with TAB.  What a tool actually printed is how you
    ;; tell what a turn did to your machine, so it is kept whole.
    (let ((output (if (stringp data)
                      data
                    (let ((json-encoding-pretty-print nil))
                      (json-encode data)))))
      (unless (string-empty-p (string-trim (or output "")))
        (llminate-chat--log-entry
         (list :role "tool_result" :content output))
        (let ((beg (with-current-buffer (llminate-chat--log-buffer) (point-max))))
          (llminate-chat--append-to-log
           "  =>\n" (llminate-chat--tool-result-display output))
          ;; File paths the tool printed become clickable here, which is
          ;; what makes `next-error' able to walk them afterwards.
          (when (fboundp 'llminate-chat-nav-linkify-region)
            (with-current-buffer (llminate-chat--log-buffer)
              (let ((inhibit-read-only t))
                (llminate-chat-nav-linkify-region beg (point-max)))))))))

   ((eq type 'tool-approval)
    ;; Show that approval is being requested
    (llminate-chat--ensure-assistant-turn)
    (let ((tool-name (plist-get data :tool_name)))
      (llminate-chat--append-to-log
       (propertize "[Approval] " 'face 'llminate-chat-tool-face)
       (format "Waiting for approval: %s" tool-name))))

   ((eq type 'end)
    ;; Finalize the assistant turn (only if one was started)
    (when llminate-chat--assistant-turn-started
      (llminate-chat--end-assistant-turn)
      (setq llminate-chat--assistant-turn-started nil)))

   ((eq type 'error)
    ;; Display error
    (when llminate-chat--assistant-turn-started
      (llminate-chat--end-assistant-turn)
      (setq llminate-chat--assistant-turn-started nil))
    (llminate-chat--append-to-log
     (propertize "[Error] " 'face 'llminate-chat-error-face)
     (or data "Unknown error")
     'llminate-chat-error-face))))

;;;; EmacsCommand display (hooked into the bridge)

(defun llminate-chat--display-emacs-eval (command args request-id)
  "Display an EmacsEval event in the chat log.
COMMAND, ARGS, and REQUEST-ID describe the call."
  (llminate-chat--append-to-log
   (propertize "[Emacs] " 'face 'llminate-chat-emacs-face)
   (format "%s%s"
           command
           (if args (format " %S" args) ""))
   'llminate-chat-emacs-face))

;; Register the hook
(add-hook 'llminate-bridge-emacs-eval-hook #'llminate-chat--display-emacs-eval)

;;;; Session resume — replay previous conversation into the chat log

(defun llminate-chat--on-session-resume (messages)
  "Replay MESSAGES (list of plists) into the chat log buffer.
Each entry has :role, :content, :timestamp."
  ;; Clear old state
  (llminate-chat-clear-message-log)
  (let ((buf (llminate-chat--log-buffer)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (llminate-chat--insert
         (propertize "── Resumed session ──\n\n"
                     'face 'llminate-chat-separator-face))
        (dolist (msg messages)
          (let ((role (plist-get msg :role))
                (content (plist-get msg :content)))
            (cond
             ((string= role "user")
              (llminate-chat--insert-label "You: " 'llminate-chat-user-face "user")
              (let ((msg-beg (point)))
                (insert (or content "") "\n")
                (llminate-chat--render-response msg-beg (point)))
              (llminate-chat--insert-separator))
             ((string= role "assistant")
              (llminate-chat--insert-label "Assistant: " 'llminate-chat-assistant-face "assistant")
              (let ((msg-beg (point)))
                (insert (or content "") "\n")
                (llminate-chat--render-response msg-beg (point)))
              (llminate-chat--insert-separator))
             ;; Tool activity is replayed exactly as it was displayed
             ;; live, collapsed output included, so a resumed
             ;; conversation shows which commands ran and what they
             ;; produced rather than prose with the middle missing.
             ((string= role "tool_use")
              (unless (bolp) (insert "\n"))
              (llminate-chat--insert "[Tool] " 'llminate-chat-tool-face)
              (llminate-chat--insert (concat (or content "") "\n")
                                     'llminate-chat-tool-face))
             ((string= role "tool_result")
              (unless (bolp) (insert "\n"))
              (insert "  =>\n")
              (insert (llminate-chat--tool-result-display (or content "")))
              (insert "\n")))))
        ;; Scroll to bottom
        (goto-char (point-max))
        (let ((win (get-buffer-window buf)))
          (when win (set-window-point win (point-max))))))
    ;; Rebuild the message log for export.  This is not cosmetic: the
    ;; exporter serializes this log and OVERWRITES <id>.md/.html/.org, so a
    ;; resumed session whose log was not rebuilt truncates its own
    ;; transcript to whatever was said after the resume.
    (dolist (msg messages)
      (llminate-chat--log-message
       (plist-get msg :role)
       (or (plist-get msg :content) "")
       (plist-get msg :timestamp)))))

(add-hook 'llminate-bridge-session-resume-hook #'llminate-chat--on-session-resume)

;;;; Prompt history navigation — arrow keys + M-p/M-n

(defun llminate-chat-prompt-up ()
  "In the prompt buffer: navigate history when at the first line.
Otherwise move the cursor up normally.  This mirrors shell/REPL
behavior — arrow keys cycle history at buffer boundaries."
  (interactive)
  (if (= (line-number-at-pos) 1)
      (llminate-chat-prompt-history-prev)
    (forward-line -1)))

(defun llminate-chat-prompt-down ()
  "In the prompt buffer: navigate history when at the last line.
Otherwise move the cursor down normally."
  (interactive)
  (if (= (line-number-at-pos) (line-number-at-pos (point-max)))
      (llminate-chat-prompt-history-next)
    (forward-line 1)))

(defun llminate-chat--history-push (prompt)
  "Add PROMPT to the history, respecting `llminate-chat-max-history'."
  (push prompt llminate-chat--prompt-history)
  (when (> (length llminate-chat--prompt-history) llminate-chat-max-history)
    (setq llminate-chat--prompt-history
          (cl-subseq llminate-chat--prompt-history
                     0 llminate-chat-max-history)))
  (setq llminate-chat--prompt-history-index -1))

(defun llminate-chat-prompt-history-prev ()
  "Navigate to the previous entry in prompt history."
  (interactive)
  (when llminate-chat--prompt-history
    (let ((new-index (min (1+ llminate-chat--prompt-history-index)
                          (1- (length llminate-chat--prompt-history)))))
      (setq llminate-chat--prompt-history-index new-index)
      (let ((entry (nth new-index llminate-chat--prompt-history)))
        (erase-buffer)
        (insert entry)))))

(defun llminate-chat-prompt-history-next ()
  "Navigate to the next entry in prompt history."
  (interactive)
  (cond
   ((< llminate-chat--prompt-history-index 0)
    ;; Already at the newest — do nothing
    nil)
   ((= llminate-chat--prompt-history-index 0)
    ;; Return to empty prompt
    (setq llminate-chat--prompt-history-index -1)
    (erase-buffer))
   (t
    (cl-decf llminate-chat--prompt-history-index)
    (let ((entry (nth llminate-chat--prompt-history-index
                      llminate-chat--prompt-history)))
      (erase-buffer)
      (insert entry)))))

(defun llminate-chat-cancel ()
  "Clear the prompt buffer."
  (interactive)
  (erase-buffer)
  (setq llminate-chat--prompt-history-index -1)
  (message "[llminate] Prompt cleared"))

(provide 'llminate-chat)

;;; llminate-chat.el ends here
