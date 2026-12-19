#!/usr/bin/env python3
"""PreToolUse hook for Bash: refuse `pgrep -f` / `pkill -f` patterns that match their own shell.

The Bash tool runs each command through a shell whose command line contains
the whole command, so `pgrep -f foo.py` inside it always finds that shell, and
`until ! pgrep -f foo.py; do sleep 5; done` never ends. A pattern with a
bracket expression, like '[f]oo.py', still matches foo.py but not its own text.
"""

import json
import re
import shlex
import sys

TOOLS = {"pgrep", "pkill"}
# Words after which the next word is a command.
COMMAND_START = {"!", "if", "then", "else", "elif", "while", "until", "do", "time", "sudo", "exec", "command", "nohup", "watch"}


def self_matching(command: str) -> list[str]:
    """Patterns of `pgrep -f`/`pkill -f` calls in `command` that would match the command itself."""
    lexer = shlex.shlex(command, posix=True, punctuation_chars=";&|()<>")
    lexer.whitespace_split = True
    try:
        tokens = list(lexer)
    except ValueError:  # unbalanced quotes: fall back to whitespace
        tokens = command.split()
    found = []
    for i, token in enumerate(tokens):
        name = token.lstrip("$(`")
        if name.rsplit("/", 1)[-1] not in TOOLS:
            continue
        # Only where a command starts, not as an argument (echo pgrep -f x).
        substituted = name != token
        before = tokens[i - 1] if i else None
        if not (substituted or before is None or before in COMMAND_START or re.fullmatch(r"[;&|()]+", before)):
            continue
        full, pattern, j = False, None, i + 1
        while j < len(tokens) and not re.fullmatch(r"[;&|()<>]+", tokens[j]):
            arg = tokens[j]
            if arg == "--full" or (re.fullmatch(r"-[a-zA-Z]+", arg) and "f" in arg):
                full = True
            elif arg in ("-u", "-U", "-g", "-G", "-P", "-s", "-t", "-F", "--signal", "-d", "--delimiter"):
                j += 1  # option with a value
            elif not arg.startswith("-") and pattern is None:
                pattern = arg
            j += 1
        if full and pattern and "[" not in pattern:
            found.append(pattern)
    return found


def main() -> None:
    payload = json.load(sys.stdin)
    patterns = self_matching(payload.get("tool_input", {}).get("command", ""))
    if not patterns:
        return
    first = patterns[0]
    fixed = f"[{first[0]}]{first[1:]}" if first else first
    reason = (
        f"pgrep/pkill -f '{first}' matches the shell this command runs in (its command line contains the "
        f"pattern), so it always finds a process and a wait loop on it never ends. Use a bracket expression "
        f"that cannot match its own text, e.g. pgrep -f '{fixed}', or wait on a PID you know "
        f"(kill -0 $pid / tail --pid=$pid), or use run_in_background and wait for its notification."
    )
    json.dump(
        {
            "hookSpecificOutput": {
                "hookEventName": "PreToolUse",
                "permissionDecision": "deny",
                "permissionDecisionReason": reason,
            }
        },
        sys.stdout,
    )


if __name__ == "__main__":
    main()
