"""Copy a reference to Zed's cursor or selection, for an agent's prompt.

Run as a Zed task, which provides the ZED_* environment variables;
ZED_SELECTED_TEXT is unset when nothing is selected.

With no selection, the reference is just `path:row`. With one, it is
`path:first-last` followed by the selected text in a fence, so the agent
sees exactly what was meant even if the file has unsaved changes.

The single argument is the command that reads stdin into the clipboard
(given by the Nix wrapper).
"""

import os
import re
import subprocess
import sys


def selection_lines(path, row, selection):
    """The first and last line (1-based) the selection occupies on disk.

    Zed only gives the cursor's row, which may be at either end of the
    selection, or at the start of the line after it for whole-line
    selections. So this finds the occurrence of the selected text whose
    lines contain that row. Returns None when there is none: the buffer
    differs from the file on disk.
    """
    try:
        with open(path, encoding="utf-8", errors="replace") as f:
            text = f.read()
    except OSError:
        return None

    # A selection of whole lines ends with their final newline; that
    # newline doesn't start another line.
    body = selection.removesuffix("\n")
    if not body:
        return None
    for match in re.finditer(re.escape(body), text):
        first = text.count("\n", 0, match.start()) + 1
        last = first + body.count("\n")
        # The row after `last` counts too, for the whole-line case.
        if first <= row <= last + 1:
            return first, last
    return None


def fence_for(body):
    """A backtick fence longer than any run of backticks in `body`."""
    longest = max((len(run) for run in re.findall("`+", body)), default=2)
    return "`" * (max(longest, 2) + 1)


def reference(path, rel, row, selection):
    if not selection:
        return f"{rel}:{row}"

    lines = selection_lines(path, row, selection)
    if lines is None:
        # The cursor row is the best anchor available; the fenced text
        # says the rest.
        where = str(row)
    else:
        first, last = lines
        where = str(first) if first == last else f"{first}-{last}"

    body = selection.removesuffix("\n")
    fence = fence_for(body)
    _, dot, ext = os.path.basename(path).rpartition(".")
    lang = ext if dot else ""
    # The trailing blank line leaves the cursor on an empty line after
    # pasting, ready to say what to do with the excerpt.
    return f"{rel}:{where}\n{fence}{lang}\n{body}\n{fence}\n\n"


def main():
    if len(sys.argv) != 2:
        sys.exit(f"usage: {sys.argv[0]} CLIPBOARD-COMMAND")
    clipboard = sys.argv[1]
    env = os.environ
    path = env.get("ZED_FILE")
    row = env.get("ZED_ROW")
    if not path or not row:
        sys.exit("not run from a Zed editor task (ZED_FILE/ZED_ROW unset)")
    text = reference(
        path,
        env.get("ZED_RELATIVE_FILE") or path,
        int(row),
        env.get("ZED_SELECTED_TEXT", ""),
    )
    subprocess.run([clipboard], input=text.encode(), check=True)


if __name__ == "__main__":
    main()
