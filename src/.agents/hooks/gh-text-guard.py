#!/usr/bin/env python3
import json
import os
import re
import shlex
import sys

sys.dont_write_bytecode = True

SEPARATORS = {";", "&&", "||", "|", "&", "\n"}
TEXT_VERBS = {
    "pr": {"create", "edit", "comment", "review"},
    "issue": {"create", "edit", "comment"},
    "release": {"create", "edit"},
}
ITEM = re.compile(r"^\s*([-*+]|\d+[.)])\s")
BLOCK = re.compile(r"^\s*(#|>|<!--|</?(details|summary|div|p|pre|table|thead|tbody|tr|td|th|ul|ol|li|dl|dt|dd|h[1-6]|hr|blockquote|section|figure|img|picture)\b)", re.I)
ROW = re.compile(r"^\s*\|")
LINKDEF = re.compile(r"^\s*\[[^]]+\]:\s")
SENTENCE_END = re.compile(r"([.!?:。！？：」』）)]|[すただんいるうよねか])[*_`\"']*\s*$|(  |\\)$")
TRAILER = re.compile(r"^\s*(Fixes|Closes|Resolves|Refs|Co-authored-by|Signed-off-by)\b", re.I)
FENCE = re.compile(r"^\s*(```|~~~)")
DYNAMIC = re.compile(r"\$\(|`|\$\{?[A-Za-z_]")


def segments(cmd):
    lex = shlex.shlex(cmd, posix=True, punctuation_chars=";&|")
    lex.whitespace_split = True
    lex.commenters = ""
    seg = []
    try:
        for tok in lex:
            if tok in SEPARATORS or set(tok) <= set(";&|"):
                if seg:
                    yield seg
                seg = []
            else:
                seg.append(tok)
    except ValueError:
        yield None
        return
    if seg:
        yield seg


def wrapped_lines(text):
    found = []
    lines = text.replace("\r", "").split("\n")
    fence = False
    for i, line in enumerate(lines):
        if FENCE.match(line):
            fence = not fence
            continue
        if fence or i == 0:
            continue
        prev = lines[i - 1]
        if not line.strip() or not prev.strip():
            continue
        if FENCE.match(prev) or BLOCK.match(prev) or ROW.match(prev) or TRAILER.match(prev) or LINKDEF.match(prev) or SENTENCE_END.search(prev):
            continue
        if ITEM.match(line) or BLOCK.match(line) or TRAILER.match(line) or LINKDEF.match(line):
            continue
        if line.startswith("    ") and not prev.startswith("    ") and not ITEM.match(prev):
            continue
        found.append(line.strip())
    return found


def body_sources(args, api):
    out = []
    i = 0
    while i < len(args):
        a = args[i]
        nxt = args[i + 1] if i + 1 < len(args) else None
        if api:
            field = None
            if a in ("-f", "-F", "--field", "--raw-field") and nxt is not None:
                field, i = nxt, i + 1
            elif re.match(r"^-[fF].+=", a):
                field = a[2:]
            elif a.startswith(("--field=", "--raw-field=")):
                field = a.split("=", 1)[1]
            if field is not None and field.split("=", 1)[0] == "body":
                value = field.split("=", 1)[1] if "=" in field else ""
                if a in ("-F", "--field") or a.startswith(("-F", "--field=")):
                    if value.startswith("@"):
                        out.append(("file", value[1:]) if value != "@-" else ("unreadable", "stdin"))
                        i += 1
                        continue
                out.append(("inline", value))
            elif a == "--input" and nxt is not None:
                out.append(("unreadable", "--input"))
                i += 1
            i += 1
            continue
        if a in ("--body", "-b", "--notes", "-n") and nxt is not None:
            out.append(("inline", nxt))
            i += 2
            continue
        if a.startswith(("--body=", "--notes=")):
            out.append(("inline", a.split("=", 1)[1]))
        elif a in ("--body-file", "--notes-file", "-F") and nxt is not None:
            out.append(("file", nxt) if nxt != "-" else ("unreadable", "stdin"))
            i += 2
            continue
        elif a.startswith(("--body-file=", "--notes-file=")):
            v = a.split("=", 1)[1]
            out.append(("file", v) if v != "-" else ("unreadable", "stdin"))
        elif a in ("--fill", "--fill-first", "--fill-verbose", "-f"):
            out.append(("unreadable", "--fill copies the commit message"))
        elif a == "--notes-from-tag":
            out.append(("unreadable", "--notes-from-tag copies the tag message"))
        i += 1
    return out


def gh_args(seg):
    i = 0
    while i < len(seg) and re.match(r"^[A-Za-z_][A-Za-z0-9_]*=", seg[i]):
        i += 1
    if i < len(seg) and seg[i] in ("command", "exec", "env"):
        i += 1
    if i >= len(seg) or os.path.basename(seg[i]) != "gh":
        return None
    rest = seg[i + 1:]
    words = [w for w in rest if not w.startswith("-")]
    if len(words) >= 1 and words[0] == "api":
        if not any(w.startswith(("repos/", "/repos/")) or w == "graphql" for w in words[1:]):
            return None
        return rest, True
    if len(words) >= 2 and words[1] in TEXT_VERBS.get(words[0], set()):
        return rest, False
    return None


def check(cmd, cwd):
    here = cwd or os.getcwd()
    for seg in segments(cmd):
        if seg is None:
            if re.search(r"\bgh\b", cmd):
                return "the command cannot be parsed, so the text it posts cannot be checked"
            return None
        if seg and seg[0] == "cd" and len(seg) > 1:
            here = os.path.join(here, os.path.expanduser(seg[1]))
            continue
        found = gh_args(seg)
        if not found:
            continue
        args, api = found
        for kind, value in body_sources(args, api):
            if kind == "unreadable":
                return (f"the body comes from {value}, so it cannot be checked before it is "
                        "posted. Write it to a file and pass --body-file <file>.")
            if kind == "inline":
                if DYNAMIC.search(value):
                    return ("the body is built by a command substitution or variable, so it "
                            "cannot be checked before it is posted. Write it to a file and "
                            "pass --body-file <file>.")
                text = value
            else:
                path = os.path.join(here, os.path.expanduser(value))
                try:
                    with open(path, encoding="utf-8") as f:
                        text = f.read()
                except OSError as e:
                    return (f"the body file {value} cannot be read ({e.strerror}). Write it in an "
                            "earlier step than the command that posts it, so it can be checked first.")
            lines = wrapped_lines(text)
            if lines:
                shown = "\n".join(f"    {l[:72]}" for l in lines[:3])
                return ("the body is hard-wrapped. GitHub shows every newline as a line "
                        "break, so put each paragraph and each list item on one line "
                        "(keep code in fences). Lines that continue the one before:\n" + shown)
    return None


def main():
    try:
        payload = json.load(sys.stdin)
        cmd = payload.get("tool_input", {}).get("command", "")
        cwd = payload.get("cwd") or None
    except Exception:
        return 0
    if not cmd or not re.search(r"\bgh\b", cmd):
        return 0
    why = check(cmd, cwd)
    if why:
        print(f"BLOCKED: {why}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
