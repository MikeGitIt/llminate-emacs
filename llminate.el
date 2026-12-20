;;; llminate.el --- AI coding assistant for Emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: llminate project
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (transient "0.4") (magit "4.0"))
;; URL: https://github.com/mickillah/llminate-emacs
;; Keywords: ai tools convenience

;;; Commentary:

;; llminate is an Emacs integration for the llminate AI coding assistant.
;; It provides:
;;
;;  - A bidirectional JSON-lines bridge to the llminate subprocess
;;  - Streaming chat UI with markdown rendering
;;  - IDE-style multi-panel layout (treemacs, chat, activity, prompt)
;;  - Tool approval interface with diff preview (ediff)
;;  - Whitelisted Emacs command execution from AI
;;  - Session persistence and resume
;;  - Buffers kept in step with the files the agent edits
;;  - A project terminal that can re-run what the agent ran
;;  - A panel of what the agent changed on disk, with ediff and per-hunk revert
;;  - Copilot-style ghost text code completion
;;
;; Quick start:
;;
;;   (require 'llminate)
;;   (llminate-mode 1)
;;
;; Then use C-c q to access all llminate commands.
;; See README.md for full documentation.

;;; Code:

(require 'llminate-bridge)

;; magit is part of the bootstrap: git work is routed through it whenever
;; it is installed.  Loading it here, before the backends and the chat,
;; means every later decision ("is magit available?") has one answer.
;; A missing magit warns once and everything falls back to diff-mode,
;; ediff and raw git; it never stops llminate loading.
(require 'llminate-magit)
(llminate-magit-load)

;; Backend adapters — each self-registers via llminate-bridge-register-backend
(require 'llminate-bridge-claude)
(require 'llminate-bridge-gemini nil t)  ; optional — loaded if available
(require 'llminate-bridge-codex nil t)   ; optional — loaded if available
(require 'llminate-bridge-aider nil t)   ; optional — loaded if available
(require 'llminate-bridge-deepseek)      ; DeepSeek through DSH headless

(require 'llminate-chat)
(require 'llminate-chat-nav)
(require 'llminate-context)
(require 'llminate-layout)
(require 'llminate-approval)
(require 'llminate-emacs-commands)
(require 'llminate-session)
(require 'llminate-revert)
(require 'llminate-diff)
(require 'llminate-terminal)
(require 'llminate-doctor)
(require 'llminate-desktop)
(require 'llminate-mode)

;; Optional — loaded only if the completion server binary exists
(require 'llminate-completion nil t)

(provide 'llminate)
;;; llminate.el ends here
