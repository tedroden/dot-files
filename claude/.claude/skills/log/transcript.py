#!/usr/bin/env python3
"""Convert a Claude Code session JSONL to readable markdown.

Usage: transcript.py <session-id> <output.md>
Searches ~/.claude/projects/*/<session-id>.jsonl
"""
import glob
import json
import os
import sys
from pathlib import Path


def find_session(session_id: str) -> Path:
    matches = glob.glob(
        os.path.expanduser(f"~/.claude/projects/*/{session_id}.jsonl")
    )
    if not matches:
        sys.exit(f"No session file found for {session_id}")
    return Path(matches[0])


def render_content(content) -> str:
    """Render message content (string or list of blocks) to markdown."""
    if isinstance(content, str):
        return content
    if not isinstance(content, list):
        return str(content)
    parts = []
    for block in content:
        if not isinstance(block, dict):
            parts.append(str(block))
            continue
        btype = block.get("type")
        if btype == "text":
            parts.append(block.get("text", ""))
        elif btype == "tool_use":
            name = block.get("name", "?")
            inp = block.get("input", {})
            parts.append(f"\n**[tool: {name}]**\n```json\n{json.dumps(inp, indent=2)[:2000]}\n```")
        elif btype == "tool_result":
            raw = block.get("content", "")
            text = render_content(raw) if isinstance(raw, list) else str(raw)
            if len(text) > 2000:
                text = text[:2000] + "\n... [truncated]"
            parts.append(f"\n**[tool result]**\n```\n{text}\n```")
        elif btype == "thinking":
            parts.append(f"\n_<thinking>_\n{block.get('thinking', '')}\n_</thinking>_")
        else:
            parts.append(f"\n[{btype}]")
    return "\n".join(p for p in parts if p)


def main():
    if len(sys.argv) != 3:
        sys.exit("Usage: transcript.py <session-id> <output.md>")
    session_id, out_path = sys.argv[1], sys.argv[2]
    src = find_session(session_id)
    out = Path(os.path.expanduser(out_path))
    out.parent.mkdir(parents=True, exist_ok=True)

    lines = [f"# Conversation transcript", f"", f"Session: `{session_id}`", f"Source: `{src}`", ""]
    with src.open() as f:
        for line in f:
            line = line.strip()
            if not line:
                continue
            try:
                rec = json.loads(line)
            except json.JSONDecodeError:
                continue
            if rec.get("type") not in ("user", "assistant"):
                continue
            msg = rec.get("message", {})
            role = msg.get("role", rec.get("type", "?"))
            content = render_content(msg.get("content", ""))
            if not content.strip():
                continue
            lines.append(f"## {role}")
            lines.append("")
            lines.append(content)
            lines.append("")

    out.write_text("\n".join(lines))
    print(out)


if __name__ == "__main__":
    main()
