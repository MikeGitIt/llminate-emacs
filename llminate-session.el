;;; llminate-session.el --- Session persistence for llminate -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:
;; Persist and resume llminate sessions across Emacs restarts.
;; Sessions are stored in ~/.emacs.d/llminate-sessions.json.
;; Uses llminate's --resume SESSION_ID flag to restore context.

;;; Code:

(require 'json)
(require 'cl-lib)
(require 'llminate-bridge)

;;;; Customization

(defgroup llminate-session nil
  "Session persistence for the llminate coding assistant."
  :group 'llminate
  :prefix "llminate-session-")

(defcustom llminate-session-file
  (expand-file-name "llminate-sessions.json" user-emacs-directory)
  "File for persisting llminate sessions."
  :type 'file
  :group 'llminate-session)

(defcustom llminate-session-max-entries 50
  "Maximum number of saved sessions."
  :type 'integer
  :group 'llminate-session)

(defcustom llminate-session-auto-save t
  "Whether to auto-save the session on `kill-emacs-hook'."
  :type 'boolean
  :group 'llminate-session)

(defcustom llminate-session-auto-resume nil
  "Whether `llminate-bridge-start' resumes the project's last session.

  nil      -- never resume; always start fresh.
  NUMBER   -- resume only if that session was saved within NUMBER
              seconds.  Recommended: picking a conversation back up
              minutes later is almost always wanted, resuming one from
              weeks ago almost never is.
  t        -- always resume the most recent session, however old.

A prefix argument to `llminate-bridge-start' overrides this and forces
a fresh session."
  :type '(choice (const :tag "Never" nil)
                 (const :tag "Always" t)
                 (integer :tag "Only if newer than N seconds"))
  :group 'llminate-session)

;;;; Internal helpers

(defun llminate-session--read-sessions ()
  "Read the sessions alist from the sessions file.
Returns a list of plists, each with keys:
  :session_id :project_dir :timestamp :model :excerpt"
  (if (file-exists-p llminate-session-file)
      (condition-case err
          (let* ((json-object-type 'plist)
                 (json-array-type 'list)
                 (json-key-type 'keyword)
                 (json-false nil)
                 (data (json-read-file llminate-session-file)))
            (cond
             ;; A file written by the old encoder decodes to a single
             ;; plist rather than a list of them (see
             ;; `llminate-session--write-sessions').  Such a file holds no
             ;; recoverable entries, so report it instead of handing the
             ;; session picker malformed data.
             ((keywordp (car-safe data))
              (message "[llminate-session] %s is in the old corrupt format; \
it will be rewritten on the next save"
                       llminate-session-file)
              nil)
             ;; Keep only entries that actually look like session records.
             ((listp data)
              (seq-filter (lambda (s)
                            (and (listp s)
                                 (stringp (plist-get s :session_id))))
                          data))
             (t nil)))
        (error
         (message "[llminate-session] Error reading sessions: %s"
                  (error-message-string err))
         nil))
    nil))

(defun llminate-session--write-sessions (sessions)
  "Write SESSIONS to the sessions file.
SESSIONS is a list of plists.

The list is converted to a vector first.  `json-encode' on a list of
plists is ambiguous: it inspects the outer list, finds that its car is a
cons, and encodes the whole thing as an ALIST -- producing a single JSON
object whose one key is the first entry's first keyword and whose value is
every remaining element flattened into an array.  That is unreadable by
`llminate-session--read-sessions', which is why saved sessions could not
be resumed.  A vector is unambiguously a JSON array."
  (let ((json-encoding-pretty-print t)
        (json-false :json-false)
        (json-null :null)
        ;; The excerpt contains Unicode (chat separators, model output).
        ;; Without an explicit UTF-8 write coding, Emacs may prompt for a
        ;; safe coding system from inside a process filter, which stalls
        ;; turn completion and leaves the bridge in `streaming' state.
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file llminate-session-file
      (insert (json-encode (vconcat sessions))))))

(defun llminate-session--chat-excerpt ()
  "Return a short excerpt from the chat log for session metadata."
  (let ((buf (get-buffer "*llminate Chat*")))
    (if (and buf (buffer-live-p buf))
        (with-current-buffer buf
          (let* ((text (buffer-substring-no-properties
                        (point-min)
                        (min (point-max) (+ (point-min) 300))))
                 (trimmed (string-trim text)))
            (if (> (length trimmed) 200)
                (concat (substring trimmed 0 197) "...")
              trimmed)))
      "")))

;;;; Save

;;;###autoload
(cl-defun llminate-session-save ()
  "Save the current llminate session to the sessions file.
No-op if there is no active session.

Defined with `cl-defun' because the body uses `cl-return-from', which
needs the implicit block that `cl-defun' provides; under plain `defun' it
signalled \"No catch for tag\" every time there was no active session."
  (interactive)
  (let ((session-id (llminate-bridge-session-id))
        (project-dir llminate-bridge--project-dir)
        (model (llminate-bridge-model)))
    (unless session-id
      (when (called-interactively-p 'interactive)
        (message "[llminate-session] No active session to save"))
      (cl-return-from llminate-session-save))
    (let* ((sessions (llminate-session--read-sessions))
           ;; Remove any existing entry for this session-id
           (sessions (cl-remove-if
                      (lambda (s) (string= (plist-get s :session_id) session-id))
                      sessions))
           (entry (list :session_id session-id
                        :project_dir (or project-dir "")
                        :timestamp (format-time-string "%Y-%m-%dT%H:%M:%S")
                        :model (or model "")
                        :excerpt (llminate-session--chat-excerpt))))
      ;; Prepend newest entry
      (push entry sessions)
      ;; Trim to max
      (when (> (length sessions) llminate-session-max-entries)
        (setq sessions (cl-subseq sessions 0 llminate-session-max-entries)))
      (llminate-session--write-sessions sessions)
      (message "[llminate-session] Saved session %s" session-id))))

;;;; Resume

;;;###autoload
(defun llminate-session-resume (session-id)
  "Resume a session identified by SESSION-ID.
Delegates to the current backend's `:resume-fn' if one is registered,
otherwise falls back to passing `--resume SESSION-ID' to `llminate-bridge-start'."
  (interactive
   (list (llminate-session--pick-session "Resume session: ")))
  (unless session-id
    (user-error "No session selected"))
  ;; Find the session entry for the project dir
  (let* ((sessions (llminate-session--read-sessions))
         (entry (cl-find-if
                 (lambda (s) (string= (plist-get s :session_id) session-id))
                 sessions))
         (project-dir (when entry (plist-get entry :project_dir)))
         (desc (llminate-bridge--get-backend))
         (resume-fn (plist-get desc :resume-fn)))
    ;; Stop current session if running
    (when (llminate-bridge-running-p)
      (llminate-bridge-stop)
      (sit-for 0.3))
    (if resume-fn
        ;; Backend-specific resume
        (funcall resume-fn session-id (or project-dir default-directory))
      ;; Default: pass --resume to llminate-bridge-start
      (let ((llminate-bridge-extra-args
             (append llminate-bridge-extra-args
                     (list "--resume" session-id))))
        (llminate-bridge-start (or project-dir default-directory))))
    ;; The resumed id is the current session from here on.  Backends that
    ;; report it themselves (via an init/Start event) will set the same
    ;; value again; backends that do not would otherwise leave
    ;; `llminate-bridge-session-id' naming the previous conversation.
    (llminate-bridge-set-session-id session-id)
    ;; Put the conversation back on screen.  Starting the backend restores
    ;; the model's context, not the user's: without this the chat buffer
    ;; still shows whatever was in it before.
    (llminate-session-replay-transcript session-id)
    (message "[llminate-session] Resuming session %s" session-id)))

(defun llminate-session--pick-session (prompt)
  "Let the user pick a session ID using `completing-read'.
PROMPT is the prompt string."
  (let* ((sessions (llminate-session--read-sessions))
         (candidates
          (mapcar (lambda (s)
                    (let ((id (plist-get s :session_id))
                          (dir (plist-get s :project_dir))
                          (ts (plist-get s :timestamp))
                          (model (plist-get s :model)))
                      (cons (format "%s  %s  %s  %s"
                                    (or ts "?")
                                    (or model "?")
                                    (file-name-nondirectory
                                     (directory-file-name (or dir "?")))
                                    (or id "?"))
                            id)))
                  sessions)))
    (when candidates
      (cdr (assoc (completing-read prompt candidates nil t) candidates)))))

;;;; Auto-resume for project

(defun llminate-session--latest-for-project (project-dir)
  "Return the most recent session-id for PROJECT-DIR, or nil."
  (let* ((sessions (llminate-session--read-sessions))
         (matches (cl-remove-if-not
                   (lambda (s)
                     (string= (expand-file-name (or (plist-get s :project_dir) ""))
                              (expand-file-name project-dir)))
                   sessions)))
    (when matches
      (plist-get (car matches) :session_id))))

;;;; List / manage sessions

;;;###autoload
(defun llminate-session-list ()
  "Display saved sessions in a buffer.
RET to resume, d to delete, q to quit."
  (interactive)
  (let* ((sessions (llminate-session--read-sessions))
         (buf (get-buffer-create "*llminate Sessions*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "llminate Sessions\n" 'face 'bold))
        (insert (make-string 60 ?─) "\n")
        (insert (format "%-20s %-12s %-20s %s\n"
                        "Timestamp" "Model" "Project" "Session ID"))
        (insert (make-string 60 ?─) "\n")
        (if (null sessions)
            (insert "(no saved sessions)\n")
          (dolist (s sessions)
            (let ((start (point))
                  (id (plist-get s :session_id))
                  (dir (plist-get s :project_dir))
                  (ts (plist-get s :timestamp))
                  (model (plist-get s :model)))
              (insert (format "%-20s %-12s %-20s %s\n"
                              (or ts "?")
                              (or model "?")
                              (file-name-nondirectory
                               (directory-file-name (or dir "?")))
                              (or id "?")))
              (put-text-property start (point) 'llminate-session-id id)))))
      (llminate-session-list-mode))
    (display-buffer buf)))

(defvar llminate-session-list-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'llminate-session-list-resume)
    (define-key map (kbd "d")   #'llminate-session-list-delete)
    (define-key map (kbd "q")   #'quit-window)
    (define-key map (kbd "g")   #'llminate-session-list)
    map)
  "Keymap for `llminate-session-list-mode'.")

(define-derived-mode llminate-session-list-mode special-mode "llminate Sessions"
  "Mode for the llminate sessions list buffer.
\\{llminate-session-list-mode-map}"
  (setq-local truncate-lines t))

(defun llminate-session-list--id-at-point ()
  "Return the session ID at point, or nil."
  (get-text-property (line-beginning-position) 'llminate-session-id))

(defun llminate-session-list-resume ()
  "Resume the session at point."
  (interactive)
  (let ((id (llminate-session-list--id-at-point)))
    (unless id (user-error "No session at point"))
    (llminate-session-resume id)))

(defun llminate-session-list-delete ()
  "Delete the session at point from the sessions file."
  (interactive)
  (let ((id (llminate-session-list--id-at-point)))
    (unless id (user-error "No session at point"))
    (when (yes-or-no-p (format "Delete session %s? " id))
      (let* ((sessions (llminate-session--read-sessions))
             (sessions (cl-remove-if
                        (lambda (s) (string= (plist-get s :session_id) id))
                        sessions)))
        (llminate-session--write-sessions sessions)
        (llminate-session-list)
        (message "[llminate-session] Deleted session %s" id)))))

;;;; Chat log export — markdown, HTML, org
;;
;; After each assistant turn, export the full conversation in 3 formats
;; into the project's conversations directory (default: .llminate/conversations/).

(defcustom llminate-session-chatlog-auto-save t
  "When non-nil, auto-export chat logs after each assistant turn."
  :type 'boolean
  :group 'llminate-session)

(defcustom llminate-session-pandoc-executable "pandoc"
  "Path to the pandoc executable for HTML/org conversion."
  :type 'string
  :group 'llminate-session)

(defcustom llminate-session-conversations-dir ".llminate/conversations/"
  "Relative directory (under the project root) for exported chat logs."
  :type 'string
  :group 'llminate-session)

(defun llminate-session--conversations-dir ()
  "Return the conversations directory for the current project.
Creates it if necessary."
  (let ((dir (expand-file-name llminate-session-conversations-dir
                                (or llminate-bridge--project-dir
                                    default-directory))))
    (make-directory dir t)
    dir))

(defun llminate-session--build-markdown ()
  "Build a markdown document from `llminate-chat-message-log'.
Returns a string."
  (let ((messages (llminate-chat-message-log))
        (session-id (or (llminate-bridge-session-id) "unknown"))
        (model (or (llminate-bridge-model) "unknown")))
    (with-temp-buffer
      (insert (format "---\nsession: %s\nmodel: %s\ndate: %s\n---\n\n"
                      session-id model
                      (format-time-string "%Y-%m-%d %H:%M:%S")))
      (dolist (msg messages)
        (let ((role (plist-get msg :role))
              (content (plist-get msg :content))
              (ts (plist-get msg :timestamp)))
          (cond
           ((string= role "user")
            (insert (format "## You — %s\n\n%s\n\n---\n\n" (or ts "") (or content ""))))
           ((string= role "assistant")
            (insert (format "## Assistant — %s\n\n%s\n\n---\n\n" (or ts "") (or content ""))))
           ;; Tool activity, in the order it happened.  The output is
           ;; written whole -- the display limits are a reading
           ;; convenience, not a record policy: the point of keeping it is
           ;; being able to see later what a command actually did.
           ((string= role "tool_use")
            (let ((tool (or (plist-get msg :tool) "tool"))
                  (body (or content "")))
              (insert (format "## Tool — %s\n\n%s\n\n---\n\n"
                              (or ts "")
                              (if (string-prefix-p tool body)
                                  body
                                (format "`%s` %s" tool body))))))
           ((string= role "tool_result")
            (insert (format "## Tool output — %s\n\n```\n%s\n```\n\n---\n\n"
                            (or ts "")
                            (string-trim-right (or content ""))))))))
      (buffer-string))))

(defun llminate-session--save-markdown (md-text session-id)
  "Save MD-TEXT as SESSION-ID.md in the conversations directory."
  (let ((path (expand-file-name (format "%s.md" session-id)
                                 (llminate-session--conversations-dir)))
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file path
      (insert md-text))
    path))

(defcustom llminate-session-export-async t
  "Run the pandoc HTML/org conversions in the background.

pandoc re-converts the WHOLE transcript on every turn, and the whole
transcript keeps growing.  Measured on a 141 KB conversation: 692 ms for
HTML plus 142 ms for org of completely blocked Emacs, every turn, at the
exact moment the reply finishes and you want to type again.  Nothing
reads those files between turns, so there is no reason to wait for them.

Set to nil to convert synchronously -- batch scripts that exit
immediately after exporting need that, since a background process is
killed with the Emacs that started it."
  :type 'boolean
  :group 'llminate-session)

(defun llminate-session--pandoc (md-text path args label)
  "Convert MD-TEXT with pandoc ARGS, writing the result to PATH.
LABEL names the format in any error message.  Honours
`llminate-session-export-async'.  Returns PATH -- which, when
asynchronous, is where the file WILL be, not proof that it is there."
  (condition-case err
      (if (not llminate-session-export-async)
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-buffer
              (insert md-text)
              (let ((exit-code (apply #'call-process-region
                                      (point-min) (point-max)
                                      llminate-session-pandoc-executable
                                      t t nil args)))
                (if (eq exit-code 0)
                    (progn (write-region (point-min) (point-max) path nil 'quiet)
                           path)
                  (message "[llminate-session] pandoc %s exit code %s" label exit-code)
                  nil))))
        ;; Hand pandoc a FILE, do not pipe the document to it.  Writing
        ;; the transcript down a pipe blocks Emacs until pandoc drains it
        ;; -- measured at 405 ms for a 151 KB transcript, which is most of
        ;; what "asynchronous" was supposed to remove.  Writing a temp file
        ;; and passing its name costs a few ms and the spawn returns
        ;; immediately.
        (let* ((coding-system-for-write 'utf-8-unix)
               (tmp (make-temp-file "llminate-pandoc-" nil ".md" md-text))
               (buf (generate-new-buffer (format " *llminate-pandoc-%s*" label)))
               (proc (make-process
                      :name (format "llminate-pandoc-%s" label)
                      :buffer buf
                      :noquery t
                      :connection-type 'pipe
                      :command (append (list llminate-session-pandoc-executable)
                                       args (list "-o" path tmp))
                      :sentinel
                      (lambda (proc _event)
                        (unless (process-live-p proc)
                          (unless (eq (process-exit-status proc) 0)
                            (message "[llminate-session] pandoc %s failed (%s): %s"
                                     label (process-exit-status proc)
                                     (with-current-buffer (process-buffer proc)
                                       (string-trim (buffer-string)))))
                          (ignore-errors (delete-file tmp))
                          (kill-buffer (process-buffer proc)))))))
          (ignore proc)
          path))
    (error
     (message "[llminate-session] %s export failed: %s"
              label (error-message-string err))
     nil)))

(defun llminate-session--save-html (md-text session-id)
  "Convert MD-TEXT to HTML via pandoc and save as SESSION-ID.html."
  (llminate-session--pandoc
   md-text
   (expand-file-name (format "%s.html" session-id)
                     (llminate-session--conversations-dir))
   (list "-f" "markdown" "-t" "html" "--standalone"
         "--metadata" "title=Chat Log")
   "HTML"))

(defun llminate-session--save-org (md-text session-id)
  "Convert MD-TEXT to org via pandoc and save as SESSION-ID.org."
  (llminate-session--pandoc
   md-text
   (expand-file-name (format "%s.org" session-id)
                     (llminate-session--conversations-dir))
   (list "-f" "markdown" "-t" "org")
   "org"))

(cl-defun llminate-session-export-chatlog ()
  "Export the current chat log in all 3 formats (md, html, org).
Returns a plist (:md PATH :html PATH :org PATH) of saved files.

Defined with `cl-defun' for the same reason as `llminate-session-save':
the body's `cl-return-from' calls need an enclosing block."
  (interactive)
  (let ((session-id (llminate-bridge-session-id)))
    (unless session-id
      (when (called-interactively-p 'interactive)
        (message "[llminate-session] No active session"))
      (cl-return-from llminate-session-export-chatlog nil))
    (let ((messages (llminate-chat-message-log)))
      (unless messages
        (when (called-interactively-p 'interactive)
          (message "[llminate-session] No messages to export"))
        (cl-return-from llminate-session-export-chatlog nil))
      ;; Refuse to shrink an existing transcript.  The exporter serializes
      ;; the in-memory message log and OVERWRITES the files, so writing
      ;; fewer messages than are already on disk means the log is
      ;; incomplete -- a resumed session whose history was never replayed,
      ;; say -- and writing would destroy the record.  Within one session
      ;; id a transcript only ever grows.
      (let ((on-disk (length (llminate-session-load-transcript session-id))))
        (when (> on-disk (length messages))
          (message "[llminate-session] Refusing to export %d message(s) over \
a %d-message transcript for %s -- the in-memory log is incomplete"
                   (length messages) on-disk session-id)
          (cl-return-from llminate-session-export-chatlog nil)))
      (let* ((md-text (llminate-session--build-markdown))
             (md-path (llminate-session--save-markdown md-text session-id))
             (html-path (llminate-session--save-html md-text session-id))
             (org-path (llminate-session--save-org md-text session-id))
             (json-path (llminate-session--save-transcript messages session-id)))
        (when (called-interactively-p 'interactive)
          (message "[llminate-session] Exported: %s (.md .html .org .json)"
                   (file-name-directory md-path)))
        (list :md md-path :html html-path :org org-path :json json-path)))))

(defun llminate-session--auto-export-chatlog ()
  "Auto-export chat log after each turn (if enabled)."
  (when (and llminate-session-chatlog-auto-save
             (llminate-bridge-session-id))
    (llminate-session-export-chatlog)))

;;;; Conversation transcript (machine-readable)
;;
;; The .md/.html/.org exports are for reading.  Replaying a conversation
;; needs the messages back as data, so the same turn-end export also
;; writes <session-id>.json.  Sessions recorded before this existed are
;; recovered by parsing their .md, which is why the loader falls back.

(defun llminate-session--transcript-path (session-id &optional ext)
  "Return the path of SESSION-ID\'s transcript file with EXT (default \"json\")."
  (expand-file-name (format "%s.%s" session-id (or ext "json"))
                    (llminate-session--conversations-dir)))

(defun llminate-session--save-transcript (messages session-id)
  "Write MESSAGES for SESSION-ID as JSON.  Returns the path.
MESSAGES is a list of plists; it is written as a vector because
`json-encode\' encodes a list of plists as a single object, not an array."
  (let ((path (llminate-session--transcript-path session-id))
        (json-encoding-pretty-print t)
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file path
      (insert (json-encode
               `((session_id . ,session-id)
                 (model . ,(or (llminate-bridge-model) "unknown"))
                 (exported . ,(format-time-string "%Y-%m-%dT%H:%M:%S"))
                 (messages . ,(vconcat messages))))))
    path))

(defun llminate-session--unfence (text)
  "Strip a surrounding ``` fence from TEXT, if there is one.
Tool output is written fenced so the markdown renders; the replayed
text should be what the tool printed, not the fence around it."
  (let ((lines (split-string (or text "") "\n")))
    (when (and lines (string-prefix-p "```" (car lines)))
      (setq lines (cdr lines)))
    (when (and lines (string-prefix-p "```" (car (last lines))))
      (setq lines (butlast lines)))
    (string-join lines "\n")))

(defun llminate-session--parse-markdown-transcript (path)
  "Parse an exported .md transcript at PATH back into message plists.

Fallback for conversations exported before the JSON transcript existed.
Splits on the `## You -- TIMESTAMP\' / `## Assistant -- TIMESTAMP\'
headers written by `llminate-session--build-markdown\'.  A message whose
body contains a line that looks like one of those headers would split
wrongly; the JSON transcript is authoritative where both exist."
  (when (file-readable-p path)
    (with-temp-buffer
      (insert-file-contents path)
      (goto-char (point-min))
      (let ((re "^## \\(You\\|Assistant\\|Tool output\\|Tool\\) \u2014 \\(.*\\)$")
            msgs)
        (while (re-search-forward re nil t)
          (let* ((role (pcase (match-string 1)
                         ("You" "user")
                         ("Assistant" "assistant")
                         ("Tool" "tool_use")
                         ("Tool output" "tool_result")
                         (_ "assistant")))
                 (ts (string-trim (match-string 2)))
                 (body-beg (min (point-max) (1+ (line-end-position))))
                 (body-end (if (re-search-forward re nil t)
                               (progn (goto-char (match-beginning 0))
                                      (match-beginning 0))
                             (point-max))))
            (goto-char body-end)
            (let ((body (string-trim
                         (replace-regexp-in-string
                          "\n---\\s-*\\'" ""
                          (buffer-substring-no-properties body-beg body-end)))))
              (when (string= role "tool_result")
                (setq body (llminate-session--unfence body)))
              (push (list :role role :content body :timestamp ts) msgs))))
        (nreverse msgs)))))

(defun llminate-session-load-transcript (session-id)
  "Return SESSION-ID\'s conversation as a list of message plists.
Prefers the JSON transcript, falls back to parsing the exported .md,
and returns nil when neither exists."
  (let ((json-path (llminate-session--transcript-path session-id))
        (md-path (llminate-session--transcript-path session-id "md")))
    (or (when (file-readable-p json-path)
          (condition-case err
              (let* ((json-object-type 'plist)
                     (json-array-type 'list)
                     (json-key-type 'keyword)
                     (json-false nil)
                     (data (json-read-file json-path))
                     (msgs (plist-get data :messages)))
                (seq-filter (lambda (m) (and (listp m) (plist-get m :role))) msgs))
            (error
             (message "[llminate-session] Unreadable transcript %s: %s"
                      json-path (error-message-string err))
             nil)))
        (llminate-session--parse-markdown-transcript md-path))))

(defun llminate-session-replay-transcript (session-id)
  "Load SESSION-ID\'s conversation and put it back in the chat log.

Runs `llminate-bridge-session-resume-hook\', the same hook the native
llminate protocol\'s SessionResume event runs, so the chat buffer is
repainted and `llminate-chat--message-log\' is rebuilt by the handler
that already exists.  Backends other than the native one emit no such
event, which is why resuming on them left the previous conversation on
screen.  Returns the number of messages replayed."
  (let ((messages (llminate-session-load-transcript session-id)))
    (if (null messages)
        (progn
          (message "[llminate-session] No saved transcript for %s -- \
chat log left as it is" session-id)
          0)
      (run-hook-with-args 'llminate-bridge-session-resume-hook messages)
      (message "[llminate-session] Replayed %d message(s) from %s"
               (length messages) session-id)
      (length messages))))

;;;; Auto-resume
;;
;; `llminate-session-auto-resume' was declared but never read anywhere in
;; the package, so setting it had no effect at all.  The policy below
;; supplies the behaviour it promised; `llminate-bridge-start' consults
;; `llminate-session-resume-candidate' and acts on it.  The policy lives
;; here with the rest of the session code, the dispatch lives there with
;; the rest of the start path, and neither file patches the other.

(defvar llminate-bridge--project-dir)
(declare-function llminate-bridge--get-backend "llminate-bridge")

(defun llminate-session--entry-time (entry)
  "Return ENTRY's `:timestamp' as a Lisp time value, or nil."
  (condition-case nil
      (date-to-time (plist-get entry :timestamp))
    (error nil)))

(defun llminate-session--latest-entry-for-project (project-dir)
  "Return the most recently saved session entry for PROJECT-DIR, or nil."
  (let ((want (file-name-as-directory (expand-file-name project-dir)))
        best best-time)
    (dolist (s (llminate-session--read-sessions))
      (let ((dir (plist-get s :project_dir)))
        (when (and dir
                   (string= (file-name-as-directory (expand-file-name dir))
                            want))
          (let ((tm (llminate-session--entry-time s)))
            (when (or (null best)
                      (null best-time)
                      (and tm (time-less-p best-time tm)))
              (setq best s best-time tm))))))
    best))

(defun llminate-session-resume-candidate (project-dir)
  "Return the session id worth auto-resuming for PROJECT-DIR, or nil.
Applies the policy in `llminate-session-auto-resume'."
  (when llminate-session-auto-resume
    (let* ((entry (llminate-session--latest-entry-for-project project-dir))
           (id (plist-get entry :session_id))
           (ts (and entry (llminate-session--entry-time entry))))
      (cond
       ((null id) nil)
       ((eq llminate-session-auto-resume t) id)
       ((and (numberp llminate-session-auto-resume)
             ts
             (< (float-time (time-subtract (current-time) ts))
                llminate-session-auto-resume))
        id)
       (t nil)))))


;;;; Auto-save on kill-emacs

(defun llminate-session--auto-save ()
  "Auto-save hook for `kill-emacs-hook'."
  (when (and llminate-session-auto-save
             (llminate-bridge-running-p))
    (llminate-session-save)
    (llminate-session-export-chatlog)))

(add-hook 'kill-emacs-hook #'llminate-session--auto-save)

(defun llminate-session--auto-save-turn ()
  "Record the current session after each assistant turn.

Without this, `llminate-session--auto-save' on `kill-emacs-hook' was the
only thing that ever wrote `llminate-session-file' -- so a crash, a
SIGKILL, or a power loss left the session unrecorded and therefore
impossible to resume.  Saving per turn keeps the entry current without
waiting for a clean exit.

The save is silent: `llminate-session-save' reports every write, which
would otherwise put a message in the echo area and `*Messages*' after
every single turn."
  (when (and llminate-session-auto-save
             (llminate-bridge-session-id))
    (let ((inhibit-message t)
          (message-log-max nil))
      (llminate-session-save))))

;; Hook into the chat turn-end to auto-export the transcript and to keep
;; the resumable session entry up to date.
(with-eval-after-load 'llminate-chat
  (add-hook 'llminate-chat-turn-end-hook #'llminate-session--auto-export-chatlog)
  (add-hook 'llminate-chat-turn-end-hook #'llminate-session--auto-save-turn))

(provide 'llminate-session)

;;; llminate-session.el ends here
