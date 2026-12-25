"""Search and maintain command, directory and file histories shared by these shells."""

import fcntl
import io
import os
import re
import signal
import subprocess
import sys
import tempfile
from pathlib import Path


def records(data, *, deleting):
    # A Bash timestamp starts a record that can span several lines. Keep the
    # original bytes alongside each command so retained records stay intact.
    plain, *dated = re.split(rb"(?m)(?=^#[0-9]+\n)", data)
    # In mixed files a line after a timestamp may also be a separate command.
    if deleting and plain and dated:
        sys.exit("Mixed history timestamp formats. Use my ch edit to remove lines.")
    for line in io.BytesIO(plain):
        yield line.rstrip(b"\n"), line
    for record in dated:
        yield record.partition(b"\n")[2].removesuffix(b"\n"), record


def pick(commands, action, words):
    if not commands:
        sys.exit("History is empty.")
    # NUL separators keep multiline commands together in both directions.
    args = [
        "fzf",
        "--scheme=history",
        "--read0",
        "--print0",
        "--query",
        " ".join(words),
        "--prompt",
        f"{action} > ",
    ]
    if action == "delete":
        args.extend(["--multi", "--header", "Tab marks entries. Enter asks for confirmation."])
    result = subprocess.run(args, check=False, input=b"\0".join(commands), stdout=subprocess.PIPE)
    if result.returncode or not result.stdout:
        sys.exit(result.returncode or 1)
    selected = result.stdout.removesuffix(b"\0").split(b"\0")
    if any(command not in commands for command in selected):
        sys.exit("Unexpected selection from fzf.")
    return selected


def delete(path, original, entries, selected, kind):
    count = sum(command in selected for command, _ in entries)
    noun = "entry" if count == 1 else "entries"
    print(
        f"Delete {count} matching history {noun}? [y/N] ",
        end="",
        file=sys.stderr,
        flush=True,
    )
    if sys.stdin.readline().strip().lower() != "y":
        return

    retained = (raw for key, raw in entries if key not in selected)
    if kind != "ch":
        # Other shells prepend and reorder paths. Share rewrite_history's lock
        # only during the commit, never while waiting for user input.
        with open(f"{path}.lock", "a") as lock:
            fcntl.flock(lock, fcntl.LOCK_EX)
            rewrite(path, original, retained)
    else:
        rewrite(path, original, retained)


def trim_command(command):
    stripped = command.rstrip(b" \t")
    # An odd number of backslashes quotes the first space or tab as argument data.
    if (len(stripped) - len(stripped.rstrip(b"\\"))) % 2:
        return command[: len(stripped) + 1]
    return stripped


def clean(path, original, entries):
    # Work backwards so each command keeps its newest timestamp and position.
    seen = set()
    kept = []
    trimmed = 0
    for command, raw in reversed(entries):
        key = trim_command(command)
        if key and key in seen:
            continue
        seen.add(key)
        if key != command:
            newline = b"\n" if raw.endswith(b"\n") else b""
            raw = raw.removesuffix(command + newline) + key + newline
            trimmed += 1
        kept.append(raw)
    count = len(entries) - len(kept)
    if count or trimmed:
        rewrite(path, original, reversed(kept))
    print(f"Removed {count} duplicate history {'entry' if count == 1 else 'entries'}.")
    if trimmed:
        noun = "command" if trimmed == 1 else "commands"
        print(f"Trimmed trailing whitespace from {trimmed} {noun}.")


def rewrite(path, original, retained):
    # Keep new commands appended by other panes. Abort on a conflicting edit.
    changed = "History changed. Run the command again."
    current = path.read_bytes()
    if not current.startswith(original):
        sys.exit(changed)
    with tempfile.TemporaryDirectory(dir=path.parent) as directory:
        updated = Path(directory) / "history"
        updated.touch(mode=0o600)
        with updated.open("wb") as output:
            output.writelines(retained)
            output.write(current[len(original) :])
        if path.read_bytes() != current:
            sys.exit(changed)
        updated.replace(path)


def highlight(text, folded, terms):
    # Mark the union of all hits, including overlapping ones.
    marked = bytearray(len(folded))
    for term in terms:
        start = 0
        while (hit := folded.find(term, start)) != -1:
            marked[hit : hit + len(term)] = b"\x01" * len(term)
            start = hit + 1

    # One original character can cover several folded positions, e.g. ß becomes ss.
    parts = []
    offset = 0
    active = False
    for char in text:
        end = offset + len(char.casefold())
        matched = any(marked[offset:end])
        if matched != active:
            parts.append("\033[1;33m" if matched else "\033[0m")
            active = matched
        parts.append(char)
        offset = end
    if active:
        parts.append("\033[0m")
    return "".join(parts).encode(errors="surrogateescape")


def repository_roots(directories):
    # Ask Git about each visit so nested repositories and linked worktrees
    # resolve to their own roots. Ignore stale paths and non-repositories.
    for directory in directories:
        result = subprocess.run(
            ["git", "-C", directory, "rev-parse", "--show-toplevel"],
            stdout=subprocess.PIPE,
            stderr=subprocess.DEVNULL,
            check=False,
        )
        if result.returncode == 0:
            yield result.stdout.removesuffix(b"\n")


def main(kind, filename, action, *words):
    delete_matches = False
    if action == "list" and words:
        if words[0] == "--":
            words = words[1:]
        elif words[-1] == "--delete":
            delete_matches = True
            words = words[:-1]
    if kind == "rh" and delete_matches:
        print("Repository history is read-only. Use my dh to manage visits.", file=sys.stderr)
        sys.exit(2)
    if delete_matches and not any(word.strip() for word in words):
        print(f"Usage: my {kind} list <term> [term ...] --delete", file=sys.stderr)
        sys.exit(2)

    path = Path(filename).resolve()
    if not path.is_file():
        sys.exit(f"No history file at {path}")
    original = path.read_bytes()
    if kind != "ch":
        # Path histories list newest first. Spaces and #digits are path data.
        entries = [(line.removesuffix(b"\n"), line) for line in io.BytesIO(original)]
        newest = entries
    else:
        entries = list(records(original, deleting=action in ("delete", "clean") or delete_matches))
        if action == "clean":
            clean(path, original, entries)
            return
        newest = reversed(entries)
    commands = dict.fromkeys(key for key, _ in newest if key)
    if kind == "rh":
        commands = dict.fromkeys(repository_roots(commands))
    if action == "list":
        # Allow consumers such as head to stop reading early.
        signal.signal(signal.SIGPIPE, signal.SIG_DFL)
        terms = [word.casefold() for word in words if word]
        color = sys.stdout.isatty() and not os.getenv("NO_COLOR") and os.getenv("TERM") != "dumb"
        to_delete = set()
        for command in commands:
            # History can contain non-UTF-8 bytes. Keep the original bytes for display and deletion.
            text = command.decode(errors="surrogateescape")
            folded = text.casefold()
            if not all(term in folded for term in terms):
                continue
            if delete_matches:
                to_delete.add(command)
            line = highlight(text, folded, terms) if color and terms else command
            sys.stdout.buffer.write(line + b"\n")
        if to_delete:
            sys.stdout.buffer.flush()
            delete(path, original, entries, to_delete, kind)
    elif action in ("copy", "cd"):
        sys.stdout.buffer.write(pick(commands, action, words)[0])
    elif action == "delete":
        delete(path, original, entries, set(pick(commands, action, words)), kind)


if __name__ == "__main__":
    try:
        main(*sys.argv[1:])
    except KeyboardInterrupt:
        sys.exit(130)
    except OSError as error:
        sys.exit(f"my {sys.argv[1]}: {error}")
