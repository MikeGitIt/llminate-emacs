#!/usr/bin/env bash
# llminate-permission-hook.sh --- Claude Code PermissionRequest hook for llminate
#
# Routes Claude Code tool-permission requests into the llminate approval UI
# running inside Emacs.
#
# Why this exists: the Claude Code backend runs `claude -p', which has no
# interactive permission prompt and no Agent SDK host.  Without a hook, every
# tool call that needs approval is denied with nothing shown to the user.
#
# Protocol (see Claude Code hooks documentation):
#   stdin   JSON request, including .tool_name and .tool_input
#   stdout  JSON decision, exit 0
#   no output + exit 0  ->  defer to Claude Code's normal permission flow
#
# Deferring is the safe failure mode and is used whenever we cannot get a real
# answer: no socket configured, Emacs unreachable, jq missing, or the user did
# not answer in time.  We never synthesise a denial, because a denial is
# indistinguishable to the user from a decision they made themselves.
#
# Environment (set by llminate-bridge-claude when it registers the hook):
#   LLMINATE_EMACSCLIENT  absolute path to emacsclient
#   LLMINATE_EMACS_SOCKET absolute path to the Emacs server socket
#
# The socket must be an absolute path: emacsclient resolves a bare socket name
# against its own $TMPDIR, which differs from the Emacs process's.

set -uo pipefail

EMACSCLIENT="${LLMINATE_EMACSCLIENT:-emacsclient}"
SOCKET="${LLMINATE_EMACS_SOCKET:-}"

defer() { exit 0; }

command -v jq >/dev/null 2>&1 || defer
[ -n "$SOCKET" ] || defer

input=$(cat)
[ -n "$input" ] || defer

tool_name=$(printf '%s' "$input" | jq -r '.tool_name // empty' 2>/dev/null) || defer
[ -n "$tool_name" ] || defer

tool_input=$(printf '%s' "$input" | jq -c '.tool_input // {}' 2>/dev/null) || defer
description=$(printf '%s' "$input" | jq -r '.tool_input.description // ""' 2>/dev/null) || description=""

# Escape for an Emacs Lisp string literal: backslashes first, then quotes.
esc() { printf '%s' "${1-}" | sed -e 's/\\/\\\\/g' -e 's/"/\\"/g'; }

verdict=$("$EMACSCLIENT" -s "$SOCKET" -e \
  "(llminate-approval-cli-request \"$(esc "$tool_name")\" \"$(esc "$tool_input")\" \"$(esc "$description")\")" \
  2>/dev/null | tr -d '"' | tr -d '\n')

case "$verdict" in
  allow)
    jq -n '{hookSpecificOutput:{hookEventName:"PermissionRequest",permissionDecision:"allow",permissionDecisionReason:"Approved in Emacs"}}'
    ;;
  deny)
    jq -n '{hookSpecificOutput:{hookEventName:"PermissionRequest",permissionDecision:"deny",permissionDecisionReason:"Denied in Emacs"}}'
    ;;
  *)
    # "defer", empty (Emacs unreachable), or anything unrecognised.
    ;;
esac

exit 0
