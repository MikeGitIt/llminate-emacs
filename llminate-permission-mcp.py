#!/usr/bin/env python3
"""llminate-permission-mcp.py --- permission prompt bridge for llminate.

Routes Claude Code tool-permission requests into the llminate approval UI
running inside Emacs, by exposing a single MCP tool that the CLI calls as
its `--permission-prompt-tool'.

WHY THIS EXISTS, AND WHY IT IS NOT A HOOK
-----------------------------------------
llminate drives `claude -p', which has no interactive permission prompt.
The obvious mechanism -- a `PermissionRequest' hook -- does not work there,
and fails in two separate ways that were each verified against Claude Code
2.1.260:

  1. The hook never runs.  `--permission-prompts' defaults to `host', and
     with `host' the CLI routes the prompt to an SDK host / prompt tool and
     never consults the hook.  Only `--permission-prompts none' makes a
     PermissionRequest hook fire at all.

  2. Even when it fires, its answer is discarded.  Under `-p' the CLI
     ignores a PermissionRequest `allow' regardless of which JSON dialect
     it is written in -- `decision'/`reason' (the documented one),
     `permissionDecision'/`permissionDecisionReason', `behavior', or a
     top-level `decision'.  All five were tested; all five were denied.

`--permission-prompt-tool' is the mechanism the CLI's own `--help' names
for print mode ("host (the SDK host or --permission-prompt-tool)"), and it
does grant permission: a tool call approved through here actually runs.

PROTOCOL
--------
MCP over stdio, newline-delimited JSON-RPC 2.0.  The CLI calls the tool
with arguments {tool_name, input, tool_use_id} and expects a single text
content block holding JSON:

    {"behavior": "allow", "updatedInput": {...}}
    {"behavior": "deny",  "message": "..."}

`updatedInput' must be echoed back or the tool runs with no arguments.

FAILURE MODE
------------
Anything that is not an explicit approval denies, with a message saying
why.  There is no third option: unlike a hook, declining to answer is not
a deferral to some other prompt -- this IS the prompt.  A silent allow
would hand over approval the user never gave.

ENVIRONMENT
-----------
  LLMINATE_EMACSCLIENT   absolute path to emacsclient
  LLMINATE_EMACS_SOCKET  absolute path to the Emacs server socket
  LLMINATE_MCP_LOG       optional path; logs each request when set

The socket must be absolute: emacsclient resolves a bare socket name
against its own $TMPDIR, which differs from the Emacs process's.
"""

import json
import os
import subprocess
import sys

EMACSCLIENT = os.environ.get("LLMINATE_EMACSCLIENT", "emacsclient")
SOCKET = os.environ.get("LLMINATE_EMACS_SOCKET", "")
LOG_PATH = os.environ.get("LLMINATE_MCP_LOG", "")

SERVER_NAME = "llminate"
TOOL_NAME = "approve"

# Generous: the user is a human being looking at a preview buffer.  Emacs
# releases its own wait at `llminate-approval-cli-timeout' (240s default),
# so this only has to outlast that.
EMACS_TIMEOUT = 600


def log(msg):
    if not LOG_PATH:
        return
    try:
        with open(LOG_PATH, "a") as fh:
            fh.write(msg + "\n")
    except OSError:
        pass


def send(obj):
    sys.stdout.write(json.dumps(obj) + "\n")
    sys.stdout.flush()


def elisp_string(s):
    """Quote S as an Emacs Lisp string literal (backslashes first)."""
    return '"' + (s or "").replace("\\", "\\\\").replace('"', '\\"') + '"'


def ask_emacs(tool_name, tool_input, description):
    """Return "allow", "deny", or "defer" from the Emacs approval UI."""
    if not SOCKET:
        log("no LLMINATE_EMACS_SOCKET set")
        return "defer"
    form = "(llminate-approval-cli-request {} {} {})".format(
        elisp_string(tool_name),
        elisp_string(json.dumps(tool_input or {})),
        elisp_string(description),
    )
    try:
        proc = subprocess.run(
            [EMACSCLIENT, "-s", SOCKET, "-e", form],
            capture_output=True, text=True, timeout=EMACS_TIMEOUT,
        )
    except (subprocess.TimeoutExpired, OSError) as exc:
        log("emacsclient failed: {}".format(exc))
        return "defer"
    if proc.returncode != 0:
        log("emacsclient rc={} stderr={}".format(
            proc.returncode, proc.stderr.strip()[:300]))
        return "defer"
    verdict = proc.stdout.strip().strip('"')
    log("verdict={}".format(verdict))
    return verdict if verdict in ("allow", "deny") else "defer"


def decide(args):
    tool_name = args.get("tool_name") or ""
    tool_input = args.get("input") or {}
    description = ""
    if isinstance(tool_input, dict):
        description = str(tool_input.get("description") or "")

    log("request tool={} id={}".format(tool_name, args.get("tool_use_id")))
    verdict = ask_emacs(tool_name, tool_input, description)

    if verdict == "allow":
        # Echoing the input back is required; omitting it runs the tool
        # with empty arguments.
        return {"behavior": "allow", "updatedInput": tool_input}
    if verdict == "deny":
        return {"behavior": "deny", "message": "Denied in Emacs"}
    return {
        "behavior": "deny",
        "message": ("No approval received from Emacs (unreachable or timed "
                    "out), so the call was not permitted."),
    }


TOOL = {
    "name": TOOL_NAME,
    "description": ("Ask the user, in Emacs, whether a tool call may "
                    "proceed."),
    "inputSchema": {
        "type": "object",
        "properties": {
            "tool_name": {"type": "string"},
            "input": {"type": "object"},
            "tool_use_id": {"type": "string"},
        },
        "required": ["tool_name", "input"],
    },
}


def main():
    for line in sys.stdin:
        line = line.strip()
        if not line:
            continue
        try:
            req = json.loads(line)
        except ValueError as exc:
            log("unparseable request: {}".format(exc))
            continue

        method = req.get("method")
        rid = req.get("id")

        if method == "initialize":
            send({
                "jsonrpc": "2.0", "id": rid,
                "result": {
                    "protocolVersion": (req.get("params") or {}).get(
                        "protocolVersion", "2025-06-18"),
                    "capabilities": {"tools": {}},
                    "serverInfo": {"name": SERVER_NAME, "version": "1.0.0"},
                },
            })
        elif method == "tools/list":
            send({"jsonrpc": "2.0", "id": rid, "result": {"tools": [TOOL]}})
        elif method == "tools/call":
            params = req.get("params") or {}
            payload = decide(params.get("arguments") or {})
            send({"jsonrpc": "2.0", "id": rid,
                  "result": {"content": [{"type": "text",
                                          "text": json.dumps(payload)}]}})
        elif rid is not None:
            # Notifications carry no id and need no reply.
            send({"jsonrpc": "2.0", "id": rid,
                  "error": {"code": -32601,
                            "message": "unsupported method: {}".format(method)}})


if __name__ == "__main__":
    main()
