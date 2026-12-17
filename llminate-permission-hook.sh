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

# Diagnostic trace.  Every exit path below is a silent `defer' by design, so
# without this there is no way to tell "Claude Code never called the hook"
# apart from "the hook ran and bailed out".  Set LLMINATE_HOOK_LOG to a path
# to record invocations; unset, this costs nothing.
HOOK_LOG="${LLMINATE_HOOK_LOG:-}"
hooklog() { [ -n "$HOOK_LOG" ] && printf '%s %s\n' "$(date +%H:%M:%S)" "$*" >>"$HOOK_LOG" 2>/dev/null; return 0; }
hooklog "invoked pid=$$"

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

# The PermissionRequest schema is `decision'/`reason'.  NOT
# `permissionDecision'/`permissionDecisionReason' -- those belong to
# PreToolUse, and PermissionRequest silently ignores them, so an approval
# the user actually gave in Emacs comes back as an automatic denial.
case "$verdict" in
  allow)
    hooklog "verdict=allow"
    jq -n '{hookSpecificOutput:{hookEventName:"PermissionRequest",decision:"allow",reason:"Approved in Emacs"}}'
    ;;
  deny)
    hooklog "verdict=deny"
    jq -n '{hookSpecificOutput:{hookEventName:"PermissionRequest",decision:"deny",reason:"Denied in Emacs"}}'
    ;;
  *)
    # "defer", empty (Emacs unreachable), or anything unrecognised.
    #
    # NOTE: the bridge runs the CLI with `--permission-prompts none', which
    # is what makes this hook fire at all (with the default `host', the CLI
    # routes the prompt to an SDK host that llminate does not provide, and
    # never consults the hook).  The trade-off is that emitting no decision
    # no longer falls back to an interactive prompt -- there isn't one --
    # so the request is denied.  Still the right failure mode: a deliberate
    # denial here would be indistinguishable from the user's own choice,
    # and the denial is at least reported rather than silently applied.
    hooklog "verdict=defer (no decision emitted)"
    ;;
esac

exit 0
