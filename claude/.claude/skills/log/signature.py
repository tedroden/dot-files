#!/usr/bin/env python3
"""Print a signature for the current conversation state, ignoring /log invocations.

Usage: signature.py <session-id>

Prints the UUID of the last user message that is NOT a /log slash command.
Prints "EMPTY" if no such message exists.

The signature is used by log.sh to detect whether anything substantive has
happened since the previous /log run. If the signature hasn't changed, the
user ran /log twice in a row with nothing in between.
"""
import glob
import json
import os
import sys


def find_session(session_id: str) -> str:
    matches = glob.glob(
        os.path.expanduser(f"~/.claude/projects/*/{session_id}.jsonl")
    )
    if not matches:
        sys.exit(f"No session file found for {session_id}")
    return matches[0]


def is_tool_result(content) -> bool:
    """User records that are really tool results (not real user messages)."""
    if isinstance(content, list) and content:
        return all(
            isinstance(b, dict) and b.get("type") == "tool_result"
            for b in content
        )
    return False


def is_log_invocation(content) -> bool:
    marker = "<command-name>/log</command-name>"
    if isinstance(content, str):
        return marker in content
    if isinstance(content, list):
        for block in content:
            if isinstance(block, dict) and block.get("type") == "text":
                if marker in block.get("text", ""):
                    return True
    return False


def main():
    if len(sys.argv) != 2:
        sys.exit("Usage: signature.py <session-id>")
    src = find_session(sys.argv[1])
    last_uuid = "EMPTY"
    with open(src) as f:
        for line in f:
            line = line.strip()
            if not line:
                continue
            try:
                rec = json.loads(line)
            except json.JSONDecodeError:
                continue
            if rec.get("type") != "user":
                continue
            msg = rec.get("message", {})
            content = msg.get("content", "")
            if is_tool_result(content):
                continue
            if is_log_invocation(content):
                continue
            uuid = rec.get("uuid")
            if uuid:
                last_uuid = uuid
    print(last_uuid)


if __name__ == "__main__":
    main()
