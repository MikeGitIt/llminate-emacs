;;; llminate-test-helpers.el --- Shared setup for the ERT suite -*- lexical-binding: t; -*-

;;; Commentary:

;; Loaded first by every test file.  Puts the package on the load path,
;; switches off everything that would touch the real environment (session
;; files, transcript exports, auto-resume, panels opening themselves), and
;; provides the fixtures the tests share: a scratch directory, a scratch
;; git repository, a scripted conversation, a way to feed captured backend
;; output through the adapter.
;;
;; magit is optional.  Tests that need it call
;; `llminate-test-skip-unless-magit', and `make test' accepts
;; EXTRA_LOAD_PATH (colon-separated) to put magit, markdown-mode and other
;; optional packages on the path when they are not installed system-wide.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)

;; The machine this suite was written on cannot native-compile
;; trampolines (its linker is broken); magit's process handling triggers
;; one.  Harmless everywhere else.
(setq native-comp-enable-subr-trampolines nil)

(defconst llminate-test-root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The package directory.")

(defconst llminate-test-fixtures
  (expand-file-name "fixtures" (file-name-directory (or load-file-name buffer-file-name)))
  "Directory of captured backend output and other fixtures.")

(add-to-list 'load-path llminate-test-root)

(require 'llminate)

;; Nothing in the suite may write into the developer's real session.
(setq llminate-session-chatlog-auto-save nil
      llminate-session-auto-resume nil
      llminate-chat-render-backend 'none
      llminate-diff-auto-show nil
      llminate-revert-report nil
      llminate-bridge-permission-mode "ask"
      llminate-bridge-debug-process-output nil)

;;;; Scratch directories

(defmacro llminate-test-with-temp-dir (var &rest body)
  "Run BODY with VAR bound to a fresh directory, removed afterwards.
The project directory and session file point into it for the duration."
  (declare (indent 1))
  `(let* ((,var (file-name-as-directory (make-temp-file "llminate-test-" t)))
          (llminate-bridge--project-dir ,var)
          (llminate-session-file (expand-file-name "sessions.json" ,var)))
     (unwind-protect
         (progn ,@body)
       (ignore-errors (delete-directory ,var t)))))

(defun llminate-test-write (path content)
  "Write CONTENT to PATH and bump its mtime past any buffer's recorded one."
  (with-temp-file path (insert content))
  ;; Edits within one second look unchanged to `verify-visited-file-modtime'.
  (set-file-times path (time-add (current-time) 2))
  path)

(defun llminate-test-git (dir &rest args)
  "Run git ARGS in DIR, returning stdout.  Signals on failure."
  (let ((default-directory dir))
    (with-temp-buffer
      (let ((code (apply #'call-process "git" nil t nil
                         "-c" "user.name=t" "-c" "user.email=t@t" args)))
        (unless (eq code 0)
          (error "git %s failed (%s): %s" (string-join args " ") code (buffer-string)))
        (string-trim (buffer-string))))))

(defun llminate-test-make-git-repo (dir &optional files)
  "Initialise a git repository in DIR with FILES, an alist of (NAME . CONTENT)."
  (llminate-test-git dir "init" "-q")
  (llminate-test-git dir "commit" "-q" "--allow-empty" "-m" "init")
  (dolist (f files)
    (with-temp-file (expand-file-name (car f) dir) (insert (cdr f))))
  (when files
    (llminate-test-git dir "add" ".")
    (llminate-test-git dir "commit" "-q" "-m" "files"))
  dir)

;;;; magit

(defun llminate-test-magit-available-p ()
  "Return non-nil if magit can be loaded here."
  (and (require 'magit nil t) (require 'magit-ediff nil t) (require 'magit-apply nil t)))

(defmacro llminate-test-skip-unless-magit ()
  "Skip the current test when magit is not on the load path."
  `(skip-unless (llminate-test-magit-available-p)))

;;;; Chat fixtures

(defun llminate-test-reset-chat ()
  "Empty the chat log and message log and arm the chat's response handler."
  (llminate-chat-clear-message-log)
  (with-current-buffer (llminate-chat--log-buffer)
    (let ((inhibit-read-only t)) (erase-buffer)))
  (setq llminate-chat--assistant-turn-started nil
        llminate-bridge--accumulated-text ""
        llminate-bridge--response-callback #'llminate-chat--response-handler))

(defun llminate-test-say (prompt reply &optional tool-command tool-output)
  "Script one exchange: PROMPT, then REPLY, with an optional Bash TOOL-COMMAND
and its TOOL-OUTPUT in between.  Drives the real response handler."
  (with-current-buffer (llminate-chat--log-buffer)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (llminate-chat--insert-label "You: " 'llminate-chat-user-face "user")
      (insert prompt "\n")
      (llminate-chat--insert-separator)))
  (llminate-chat--log-message "user" prompt)
  (setq llminate-chat--assistant-turn-started nil
        llminate-bridge--accumulated-text "")
  (llminate-chat--response-handler 'message reply)
  (when tool-command
    (llminate-chat--response-handler 'tool-use (list :name "Bash" :input (list :command tool-command)))
    (llminate-chat--response-handler 'tool-result (or tool-output "")))
  (llminate-chat--flush-stream)
  (llminate-chat--end-assistant-turn))

(defun llminate-test-feed-ndjson (file)
  "Feed each line of FILE through the Claude adapter, as the process filter would.
Returns the number of text chunks that reached the bridge."
  (setq llminate-bridge-backend 'claude-code
        llminate-bridge-claude--content-blocks (make-vector 0 nil)
        llminate-bridge-claude--streamed-message nil
        llminate-bridge--accumulated-text "")
  (let ((chunks 0))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
          (unless (string-empty-p line)
            (let ((before (length llminate-bridge--accumulated-text)))
              (llminate-bridge-claude--handle-line line)
              (when (> (length llminate-bridge--accumulated-text) before)
                (cl-incf chunks)))))
        (forward-line 1)))
    chunks))

(defun llminate-test-count-matches (regexp string)
  "Return how many times REGEXP occurs in STRING."
  (let ((n 0) (start 0))
    (while (string-match regexp string start)
      (cl-incf n)
      (setq start (match-end 0)))
    n))

(defun llminate-test-chat-text ()
  "Return the chat log's text."
  (with-current-buffer (llminate-chat--log-buffer)
    (buffer-substring-no-properties (point-min) (point-max))))

(defun llminate-test-live-p ()
  "Return non-nil when live tests (real backend calls) are enabled."
  (getenv "LLMINATE_LIVE"))

(provide 'llminate-test-helpers)

;;; llminate-test-helpers.el ends here
