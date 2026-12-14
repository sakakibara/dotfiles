#!/usr/bin/env python3
"""commit-msg and prepare-commit-msg hook: hold the message to the rules in
commit_rules.

This runs whatever produced the commit - an agent, a bare terminal, an editor,
lazygit, a rebase - so it is the layer that does not depend on the harness.
Exit 1 -> git aborts the commit and keeps the message for another try."""
import os
import re
import subprocess
import sys

sys.dont_write_bytecode = True   # the hook dir is read-only inside sandboxes
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import commit_rules


REPLAY_STATE = ("CHERRY_PICK_HEAD", "REVERT_HEAD", "sequencer", "rebase-merge", "rebase-apply")


ADDED_TRAILER = re.compile(r"\(cherry picked from commit [0-9a-f]+\)|Signed-off-by: .+")


def git(*args):
    return subprocess.run(["git", *args], capture_output=True, text=True, timeout=10,
                          check=True).stdout


def without_merge_shortlog(text):
    try:
        with open(os.path.join(git("rev-parse", "--git-dir").strip(), "MERGE_HEAD")) as fh:
            heads = fh.read().split()
        subjects = {s for head in heads for s in git("log", "--format=%s", f"HEAD..{head}").splitlines()}
    except Exception:
        return text

    def generated(paragraph):
        lines = paragraph.strip("\n").split("\n")
        return (len(lines) > 1 and re.fullmatch(r"\* .+:", lines[0]) is not None
                and all(l.startswith("  ") and (l[2:] in subjects or l[2:] == "...") for l in lines[1:]))

    paragraphs = text.split("\n\n")
    kept = paragraphs[:1] + [p for p in paragraphs[1:] if not generated(p)]
    return "\n\n".join(kept).rstrip("\n") + "\n"


def squashing():
    try:
        git_dir = git("rev-parse", "--git-dir").strip()
    except Exception:
        return False
    return os.path.exists(os.path.join(git_dir, "rebase-merge", "current-fixups"))


def replayed(text):
    try:
        git_dir = git("rev-parse", "--git-dir").strip()
    except Exception:
        return False
    if not any(os.path.exists(os.path.join(git_dir, name)) for name in REPLAY_STATE):
        return False
    new = text.strip()
    for rev in ("CHERRY_PICK_HEAD", "REBASE_HEAD", "HEAD"):
        try:
            old = git("log", "-1", "--format=%B", rev).strip()
        except Exception:
            continue
        if old and new.startswith(old) and all(
                ADDED_TRAILER.fullmatch(line.strip())
                for line in new[len(old):].split("\n") if line.strip()):
            return True
    return False


def main():
    args = sys.argv[1:]
    if os.environ.get("COMMIT_RULES") == "off":
        return 0
    prepare = args[:1] == ["--prepare"]
    if prepare:
        args = args[1:]
        if len(args) < 2 or args[1] not in ("message", "merge") or os.environ.get("GIT_EDITOR") not in (":", "true") \
                or squashing():
            return 0
    if not args:
        return 0
    try:
        with open(args[0]) as fh:
            raw = fh.read()
    except OSError:
        return 0

    text = commit_rules.strip_git_comments(raw)
    if not text.strip() or replayed(text):
        return 0
    text = without_merge_shortlog(text)

    try:
        found = commit_rules.check(text)
    except Exception:
        # A rule that cannot run must not wedge every commit on the machine.
        return 0
    if not found:
        return 0

    print("commit rejected: the message does not match this repository's "
          "convention:", file=sys.stderr)
    for f in found:
        print(f"  - {f}", file=sys.stderr)
    print("  The message was kept; edit it and commit again.", file=sys.stderr)
    print("  Inspect the convention with: git log -10 --format='%B'",
          file=sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main())
