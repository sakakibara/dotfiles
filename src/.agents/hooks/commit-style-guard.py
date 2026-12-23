#!/usr/bin/env python3
"""PreToolUse(Bash) guard: hold a git commit to the rules in commit_rules.

This is the early net - it reports before the command runs, so the message can
be rewritten rather than rejected afterwards. The commit-msg hook is the
authoritative layer; it sees every commit whatever produced it.

Message sources understood here: -m (a $(cat <<EOF) heredoc included),
-F <file>, -F - with a heredoc, and the message a --amend or -C/-c would
reuse. A piped message cannot be read, so it is
refused rather than waved through. A commit inside a heredoc fed to a shell is
read too. Commit aliases are derived from the repository's own configuration
and the command's own `-c alias.*`, never assumed.
Exit 2 -> model rewrites the message."""
import json
import os
import re
import shlex
import subprocess
import sys

sys.dont_write_bytecode = True   # the hook dir is read-only inside sandboxes
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import commit_rules
import shell_lex

HEREDOC = re.compile(r"(?<!<)<<(?!<)-?\s*(['\"]?)([A-Za-z_][A-Za-z0-9_]*)\1")
UNVERIFIABLE = "\x00unverifiable\x00"


NO_VERIFY_TEXT = re.compile(r"--no-v|(?<!\S)-[a-zA-Z]*n[a-zA-Z]*(?!\S)")
ENV_ALIAS = re.compile(r"(?i)--config-env(?:=|\s+)alias\.|GIT_CONFIG_(?:KEY_\d+\s*=[^\s;&|]*alias|PARAMETERS\s*=.*alias)")
RAW_NO_VERIFY = re.compile(r"\bgit\b[^\n]*(?<!\S)--no-v")
NO_VERIFY_VERBS = {"merge", "pull", "am", "rebase"}
UNREADABLE = "\x00unreadable\x00"


def alias_definition(value):
    key, sep, text = value.partition("=")
    if sep and key.lower().startswith("alias.") and len(key) > len("alias."):
        return key[len("alias."):].lower(), text
    return None


def command_aliases(cmd):
    found = shell_lex.words(cmd) or []
    out = {}
    for k, w in enumerate(found):
        value = found[k + 1] if w == "-c" and k + 1 < len(found) else w[2:] if w.startswith("-c") else ""
        definition = alias_definition(value)
        if definition:
            out[definition[0]] = definition[1]
    return out


def repo_aliases(cdir=None):
    try:
        raw = subprocess.run(
            ["git"] + (["-C", cdir] if cdir else [])
            + ["config", "--get-regexp", r"^alias\."],
            capture_output=True, text=True, timeout=10).stdout
    except Exception:
        return {}
    defined = {}
    for line in raw.splitlines():
        key, _, value = line.partition(" ")
        if key.lower().startswith("alias."):
            defined[key[len("alias."):].lower()] = value.strip()
    return defined


def alias_verb(name, defined, seen=()):
    value = defined.get(name.lower())
    if value is None or name.lower() in seen:
        return None
    if value.startswith("!"):
        text = " ".join(shell_lex.words(value[1:]) or [value[1:]])
        target = re.search(r"\bgit\b(?:\s+-\S+(?:\s+(?!-)\S+)?)*\s+([\w.-]+)", text)
        verb = target.group(1).lower() if target else ""
    else:
        parts = shell_lex.words(value) or []
        while parts and parts[0].startswith("-"):
            parts = parts[2:] if parts[0] in GIT_VALUED else parts[1:]
        verb = parts[0].lower() if parts else ""
    if verb in NO_VERIFY_VERBS or verb == "commit":
        return verb
    return alias_verb(verb, defined, seen + (name.lower(),)) if verb in defined else None


def resolve_aliases(defined):
    """{alias: extra tokens it supplies after `commit`} for every alias in
    defined that resolves to a commit; the definitions come from the
    repository's own configuration and the command's `-c alias.*`. Chained
    aliases are followed. A shell alias is recognised; it supplies
    `--no-verify` when its text names that, and no other tokens, since its
    arguments cannot be placed reliably."""
    resolved, changed = {}, True
    while changed:
        changed = False
        for name, value in defined.items():
            if name in resolved:
                continue
            if value.startswith("!"):
                text = " ".join(shell_lex.words(value[1:]) or [value[1:]])
                target = re.search(r"\bgit\b(?:\s+-\S+(?:\s+(?!-)\S+)?)*\s+([\w.-]+)", text)
                verb = target.group(1).lower() if target else ""
                if verb == "commit" or verb in NO_VERIFY_VERBS or verb in resolved:
                    resolved[name] = resolved.get(verb, []) + (["--no-verify"] if NO_VERIFY_TEXT.search(text) else [])
                    changed = True
                continue
            try:
                parts = shlex.split(value)
            except ValueError:
                continue
            while parts and parts[0].startswith("-"):
                parts = parts[2:] if parts[0] in GIT_VALUED else parts[1:]
            if not parts:
                continue
            verb = parts[0].lower()
            if verb == "commit":
                resolved[name], changed = parts[1:], True
            elif verb in NO_VERIFY_VERBS:
                if any(len(w) >= len("--no-v") and "--no-verify".startswith(w) for w in parts[1:]):
                    resolved[name], changed = ["--no-verify"], True
            elif verb in resolved:
                resolved[name], changed = resolved[verb] + parts[1:], True
    return resolved


CAT_HEREDOC = re.compile(r"\$\(\s*cat\s*<<(-?)\s*(['\"]?)([A-Za-z_][A-Za-z0-9_]*)\2[ \t]*$")


def substitution_marker(n):
    return f"\x02{n}\x03"


def quote_state(text, state=None):
    i = 0
    while i < len(text):
        ch = text[i]
        if state == "'":
            if ch == "'":
                state = None
        elif ch == "\\":
            i += 1
        elif state == '"':
            if ch == '"':
                state = None
        elif state == "$'":
            if ch == "'":
                state = None
        elif text.startswith("$$", i):
            i += 1
        elif text.startswith("$'", i):
            state = "$'"
            i += 1
        elif ch in "'\"":
            state = ch
        i += 1
    return state


DEFINITION = re.compile(r"\(\s*\)|\bfunction\b|\balias\b")
HOOK_KEY = re.compile(r"(?i)hookspath|\bhook\.[\w-]+|\binclude(?:if\.[^\s=]*)?\.path\b")
HOOK_ENV = re.compile(r"\bGIT_CONFIG_\w*|\bCOMMIT_RULES\b|(?<![\w-])(?:HOME|XDG_CONFIG_HOME)\+?=")
ENV_WORD = re.compile(r"\benv\b")
ENV_RESET = re.compile(r"\s-\w*[iu]|--ignore-environment|--unset|\s-(?!\S)")
LASTING = re.compile(r"^\s*(?:export|declare|typeset|readonly|local)\b.*(?<![\w$])(?:HOME|XDG_CONFIG_HOME|GIT_CONFIG_\w*|COMMIT_RULES)\+?="
                     r"|^\s*unset\b.*(?<![\w$])(?:HOME|XDG_CONFIG_HOME)\b"
                     r"|^\s*(?:[A-Za-z_]\w*\+?=\S*\s+)*(?:HOME|XDG_CONFIG_HOME|GIT_CONFIG_\w*|COMMIT_RULES)\+?=\S*"
                     r"(?:\s+[A-Za-z_]\w*\+?=\S*)*\s*$")
CONFIG_FILE_WRITE = re.compile(r">>?\s*\S*(?:\.git/config|\.gitconfig|/git/config)(?![\w.-])")
WRITE_SUBCOMMANDS = {"commit", "merge", "cherry-pick", "rebase", "revert", "pull", "am", "commit-tree", "fast-import"}
CONFIG_VALUED = {"-f", "--file", "--blob", "--type", "--default", "--comment", "--value", "--url"}
CONFIG_WRITE_FLAGS = {"--unset", "--unset-all", "--add", "--replace-all", "--remove-section", "--rename-section",
                      "-e", "--edit"}
GIT_VALUED = {"-C", "-c", "--git-dir", "--work-tree", "--namespace", "--config-env", "--exec-path"}
UNSURE = ("#", "`", "$(", "${", "$[", "((", "=(")


def quote_states(text):
    n = len(text)
    states, state, i = [None] * (n + 1), None, 0
    while i < n:
        states[i] = state
        ch = text[i]
        if state == "'":
            if ch == "'":
                state = None
        elif ch == "\\":
            states[i + 1] = state
            i += 2
            continue
        elif state == '"':
            if ch == '"':
                state = None
        elif state == "$'":
            if ch == "'":
                state = None
        elif text.startswith("$$", i):
            states[i + 1] = state
            i += 2
            continue
        elif text.startswith("$'", i):
            states[i + 1] = state
            state = "$'"
            i += 2
            continue
        elif ch in "'\"":
            state = ch
        i += 1
    if i == n:
        states[n] = state
    return states


class Prefix:
    def __init__(self, tokens):
        self.tokens, self.state, self.seen, self.definition = tokens, None, set(), False

    def add(self, line):
        self.state = quote_state(line + "\n", self.state)
        self.seen.update(t for t in self.tokens if t in line)
        self.definition = self.definition or bool(DEFINITION.search(line))

    def unsure(self, part):
        return bool(self.seen) or any(t in part for t in self.tokens) or self.definition \
            or bool(DEFINITION.search(part))


def lift_cat_substitutions(cmd, strict=False):
    lines, out, bodies, i, done = cmd.split("\n"), [], [], 0, Prefix(UNSURE + ("<<",))
    while i < len(lines):
        line = lines[i]
        m = CAT_HEREDOC.search(line)
        if not m or done.unsure(line[:m.start()]) or quote_state(line[:m.start()], done.state) != '"':
            out.append(line)
            done.add(line)
            i += 1
            continue
        dash, delim = m.group(1) == "-", m.group(3)
        body, j, rest = [], i + 1, None
        unsafe = ("'\"`()" if m.group(2) else "'\"`()$\\") if strict else ""
        while j < len(lines):
            probe = lines[j].lstrip("\t") if dash else lines[j]
            if probe != delim and any(c in probe for c in unsafe):
                break
            if probe == delim:
                k = j + 1
                while k < len(lines) and not lines[k].strip():
                    k += 1
                if k < len(lines) and lines[k].lstrip(" \t").startswith(")"):
                    rest, j = lines[k].lstrip(" \t")[1:], k
                break
            body.append(probe)
            j += 1
        if rest is None:
            out.append(line)
            done.add(line)
            i += 1
            continue
        lines[j] = line[:m.start()] + substitution_marker(len(bodies)) + rest
        bodies.append("\n".join(body).rstrip("\n"))
        i = j
    return "\n".join(out), bodies


MESSAGE_VALUE = re.compile(r"""(?<!\S)(?:-[a-zA-Z]*m|--message)(?:\s+|=)?('[^']*'|"(?:[^"\\]|\\.)*"|(?:[^\s\\'"$;&|<>()`]|\\.)+)""")


def without_messages(cmd):
    text = lift_cat_substitutions(cmd, strict=True)[0]
    lines, out, i, sure, done = text.split("\n"), [], 0, True, Prefix(UNSURE)
    while i < len(lines):
        line = lines[i]
        out.append(line)
        i += 1
        for m in HEREDOC.finditer(line) if sure else ():
            part = line[:m.start()]
            if part[-1:] == "\\" or quote_state(part, done.state) is not None \
                    or done.seen or any(t in part for t in UNSURE) \
                    or line[m.end():m.end() + 1] not in ("", " ", "\t", ";", "&", "|", "<", ">", ")"):
                sure = False
                break
            dash, delim = line[m.start():m.start() + 3] == "<<-", m.group(2)
            while i < len(lines):
                probe = lines[i].lstrip("\t") if dash else lines[i]
                i += 1
                if probe == delim:
                    break
        done.add(line)
    text, kept, pos = "\n".join(out), [], 0
    states = quote_states(text)
    for m in MESSAGE_VALUE.finditer(text):
        if m.start() >= pos and states[m.start()] is None:
            kept.append(text[pos:m.start()] + "-m MSG")
            pos = m.end()
    return "".join(kept) + text[pos:]


def escaped(text, i):
    k = i - 1
    while k >= 0 and text[k] == "\\":
        k -= 1
    return (i - 1 - k) % 2 == 1


def joined(text):
    out, i, state, comment = [], 0, None, False
    while i < len(text):
        ch = text[i]
        if comment:
            comment = ch != "\n"
        elif state == "'":
            state = None if ch == "'" else state
        elif ch == "\\":
            if text.startswith("\\\n", i) and state != "$'":
                i += 2
                continue
            out.append(text[i:i + 2])
            i += 2
            continue
        elif state:
            state = None if ch == state[-1] else state
        elif text.startswith("$$", i):
            out.append("$$")
            i += 2
            continue
        elif text.startswith("$'", i):
            state = "$'"
            out.append("$'")
            i += 2
            continue
        elif ch in "'\"":
            state = ch
        elif ch == "#" and (not out or out[-1] in (" ", "\t", "\n", ";", "&", "|", "(", ")")):
            comment = True
        out.append(ch)
        i += 1
    return "".join(out)


def without_comments(text):
    out, i, states = [], 0, quote_states(text)
    while i < len(text):
        if text[i] == "#" and (i == 0 or text[i - 1] in " \t\n;&|(" and not escaped(text, i - 1)) \
                and states[i] is None:
            end = text.find("\n", i)
            i = len(text) if end < 0 else end
            continue
        out.append(text[i])
        i += 1
    return "".join(out)


def split_outside_quotes(text):
    parts, start, i, states = [], 0, 0, quote_states(text)
    while i < len(text):
        two = text[i:i + 2]
        if (two in ("&&", "||") or text[i] in ";&|\n") and states[i] is None:
            parts.append(text[start:i])
            i += 2 if two in ("&&", "||") else 1
            start = i
            continue
        i += 1
    parts.append(text[start:])
    return parts


def git_subcommand(segment):
    try:
        words = shlex.split(segment)
    except ValueError:
        words = [re.sub(r"[\"'\\]", "", w) for w in segment.split()]
    for k, w in enumerate(words):
        w = w.lstrip("(")
        if w != "git" and not w.endswith("/git"):
            continue
        j = k + 1
        while j < len(words) and words[j].startswith("-"):
            j += 2 if words[j] in GIT_VALUED else 1
        if j < len(words):
            return words[j], words[j + 1:], " ".join(words[:j + 1])
        return None, [], " ".join(words)
    return None, [], ""


def config_change(rest):
    if rest[:1] in (["get"], ["list"]):
        return None
    if rest[:1] in (["set"], ["unset"], ["edit"], ["rename-section"], ["remove-section"]):
        return rest
    positional, i = [], 0
    while i < len(rest):
        w = rest[i]
        if w.startswith("--get") or w in ("-l", "--list"):
            return None
        if w in CONFIG_WRITE_FLAGS:
            return rest
        if w.startswith("-") and len(positional) != 1:
            i += 2 if w in CONFIG_VALUED else 1
            continue
        positional.append(w)
        i += 1
    return rest if len(positional) >= 2 else None


def overrides_hooks(cmd, aliases, alias_values=()):
    bare = without_messages(cmd)
    for text in (joined(bare), bare.replace("\\\n", " ")):
        if any(overrides_in(variant, aliases) for variant in (without_comments(text), text)):
            return True
    if any(HOOK_KEY.search(value) or HOOK_ENV.search(value) for value in alias_values):
        return True
    lexed = shell_lex.lex(cmd)
    if lexed.ok:
        evaluated = shell_lex.evaluated(lexed)
        if any(c.depth > 0 and overrides_in(c.text, aliases) for c in lexed.commands):
            return True
        for doc in lexed.heredocs:
            if doc.body and (evaluated or shell_lex.fed_to_shell(doc, lexed)) and overrides_in(doc.body, aliases):
                return True
    return False


def overrides_in(text, aliases):
    if CONFIG_FILE_WRITE.search(re.sub(r"[\"'\\]", "", text)):
        return True
    writes, lasting = False, False
    for segment in split_outside_quotes(text):
        sub, rest, head = git_subcommand(segment)
        flat = re.sub(r"[\"'\\]", "", segment)
        if sub in ("commit-tree", "fast-import", "filter-branch") or sub == "hash-object" and "commit" in rest \
                or sub == "replace" and any(w in ("--edit", "-e", "--graft") for w in rest):
            return True
        change = config_change(rest) if sub == "config" else None
        sections = change is not None and any(
            w in ("--remove-section", "--rename-section", "remove-section", "rename-section") for w in change)
        if change is not None and (HOOK_KEY.search(" ".join(change)) or any(w in ("-e", "--edit", "edit") for w in change)
                                   or sections and any(re.fullmatch(r"(?i)(?:core|include|hook)(?:\..*)?", w)
                                                       for w in change if not w.startswith("-"))):
            return True
        if sub in WRITE_SUBCOMMANDS or sub in aliases:
            writes = True
            env = ENV_WORD.search(head)
            if HOOK_KEY.search(head) or HOOK_ENV.search(head) or env and ENV_RESET.search(head, env.end()):
                return True
        if LASTING.search(flat):
            lasting = True
    return writes and lasting


def split_heredocs(cmd):
    """The command with heredoc bodies lifted out, plus those bodies in the
    order they were opened. Lifting them first keeps the shell-word parse from
    tripping over message text, and `-F -` reads its message back."""
    lines, out, bodies, i = cmd.split("\n"), [], [], 0
    while i < len(lines):
        line = lines[i]
        out.append(line)
        opened = [(m.group(2), line[m.start():m.start() + 3].startswith("<<-"))
                  for m in HEREDOC.finditer(line)]
        i += 1
        for delim, dash in opened:
            body = []
            while i < len(lines):
                probe = lines[i].lstrip("\t") if dash else lines[i]
                if probe == delim:
                    i += 1
                    break
                body.append(lines[i])
                i += 1
            bodies.append("\n".join(body))
    return "\n".join(out), bodies


def message_from(target, heredocs, cdir):
    """Message behind `-F <target>`: the first heredoc for `-`, else the file's
    contents, a relative path read from the directory git runs in. A pipe
    leaves nothing to read."""
    if target == "-":
        return heredocs[0] if heredocs else UNVERIFIABLE
    try:
        with open(os.path.join(cdir or ".", os.path.expanduser(target))) as fh:
            return fh.read()
    except OSError:
        return ""


def message_from_rev(rev, cdir):
    """The message `--amend`, `-C` or `-c` would reuse."""
    try:
        return subprocess.run(
            ["git"] + (["-C", cdir] if cdir else [])
            + ["log", "-1", "--format=%B", rev],
            capture_output=True, text=True, timeout=10, check=True).stdout.strip()
    except Exception:
        return ""


# A commit's arguments end at the next command. Without this the scan runs on
# into unrelated words - a later `sed -n` reads as the commit's own `-n`.
NEWLINE = "\x01nl\x01"
STOP = {"git", ";", "&&", "||", "|", "&", "(", ")", "{", "}", NEWLINE}


VALUED = set("mFCct")
VALUED_GLUED = set("Su")


VALUED_LONG = ("--message", "--file", "--reuse-message", "--reedit-message",
               "--template", "--trailer", "--author", "--date", "--cleanup",
               "--fixup", "--squash", "--pathspec-from-file")


def expand_clusters(argv):
    """`-nm msg` is `-n -m msg`, `-am` is `-a -m`, `-mfoo` is `-m foo`: bundled
    short flags are split so each is seen on its own. The first value-taking
    letter ends the split: what follows it is that option's value, not more
    flags. A stop word is left whole, and `scan_args` ends the scan there.
    The word a flag consumes is a value, never a cluster: a message may
    itself start with a dash."""
    out = []
    take_value = False
    for w in argv:
        if take_value:
            take_value = False
            out.append(w)
            continue
        if w in ("-m", "-F", "-C", "-c", "-t") or (w.startswith("--") and w in VALUED_LONG):
            take_value = True
            out.append(w)
            continue
        if w in STOP or not re.fullmatch(r"-[a-zA-Z]{2,}.*", w):
            out.append(w)
            continue
        i = 1
        while i < len(w):
            ch = w[i]
            if ch in VALUED_GLUED:
                out.append("-" + w[i:])
                break
            if ch in VALUED:
                out.append("-" + ch)
                if i + 1 < len(w):
                    out.append(w[i + 1:])
                else:
                    take_value = True
                break
            out.append("-" + ch)
            i += 1
    return out


def scan_args(argv, heredocs, cdir):
    """Message and bypass flag from the arguments following `commit`."""
    argv = expand_clusters(argv)
    messages, k, amend, reuse, no_verify = [], 0, False, None, False
    while k < len(argv):
        w = argv[k]
        if w in STOP:
            break
        if w == "-n" or len(w) >= len("--no-v") and "--no-verify".startswith(w):
            no_verify = True
            k += 1
            continue
        if w == "--amend":
            amend = True
            k += 1
            continue
        if w in ("-C", "--reuse-message", "-c", "--reedit-message") and k + 1 < len(argv):
            reuse = argv[k + 1]
            k += 2
            continue
        if w.startswith(("--reuse-message=", "--reedit-message=")):
            reuse = w.split("=", 1)[1]
            k += 1
            continue
        if w in ("-m", "--message") and k + 1 < len(argv):
            messages.append(argv[k + 1])
            k += 2
            continue
        if w in ("-F", "--file") and k + 1 < len(argv):
            messages.append(message_from(argv[k + 1], heredocs, cdir))
            k += 2
            continue
        if w.startswith("--file="):
            messages.append(message_from(w.split("=", 1)[1], heredocs, cdir))
        elif re.fullmatch(r"-F.+", w):
            messages.append(message_from(w[2:], heredocs, cdir))
        elif w.startswith("--message="):
            messages.append(w.split("=", 1)[1])
        elif re.fullmatch(r"-m.+", w):
            messages.append(w[2:])
        k += 1

    messages = [m for m in messages if m.strip()]
    if not messages and (reuse or amend):
        messages = [m for m in [message_from_rev(reuse or "HEAD", cdir)] if m.strip()]
    return ("\n\n".join(messages) if messages else ""), no_verify


def runs_git_verb(command, names):
    found = command.words()
    if found is None:
        return True
    for k, w in enumerate(found):
        head = w.lstrip("($`")
        if (head == "git" or head.endswith("/git")) and any(v.lower() in names for v in found[k + 1:]):
            return True
    return False


def commit_messages(cmd, defined, base=None, depth=0, nested=True):
    """Message, target directory and bypass flag for each commit in the command.
    The target directory follows `git -C <path>` and any `cd <path>` earlier in
    the command, so the message is judged against the repository the commit
    actually lands in, not the session's working directory."""
    lexed = shell_lex.lex(cmd)
    aliases = resolve_aliases(defined)
    cmd, substituted = lift_cat_substitutions(cmd)
    cmd, heredocs = split_heredocs(cmd)
    # shlex folds a newline into ordinary whitespace, which would let the scan
    # run from one command straight into the next.
    cmd = cmd.replace("\n", f" {NEWLINE} ")
    words = shell_lex.words(cmd)
    if words is None:
        words = shell_lex.words(without_comments(cmd.replace(f" {NEWLINE} ", "\n")).replace("\n", f" {NEWLINE} "))
    if words is None:
        names = {"commit", *NO_VERIFY_VERBS, *aliases}
        if lexed.ok and not lexed.ambiguous and not any(runs_git_verb(c, names) for c in lexed.commands):
            return []
        pattern = "|".join(re.escape(v) for v in sorted(names))
        return [(UNREADABLE, base, False)] if re.search(rf"\bgit\b[^;&|\n]*\b({pattern})\b", cmd) else []

    for n, body in enumerate(substituted):
        words = [w.replace(substitution_marker(n), body) for w in words]

    out, i, cwd = [], 0, base
    while i < len(words):
        if words[i] == "cd" and i + 1 < len(words) and not words[i + 1].startswith("-"):
            dest = os.path.expanduser(words[i + 1])
            cwd = dest if os.path.isabs(dest) else os.path.join(cwd or ".", dest)
            i += 2
            continue
        head = words[i].lstrip("($`")
        if head != "git" and not head.endswith("/git"):
            i += 1
            continue
        j, cdir, local = i + 1, cwd, {}
        while j < len(words) and words[j].startswith("-"):
            if words[j] == "-C" and j + 1 < len(words):
                dest = os.path.expanduser(words[j + 1])
                cdir = dest if os.path.isabs(dest) else os.path.join(cdir or ".", dest)
                j += 2
                continue
            if words[j] == "-c" and j + 1 < len(words):
                local.update([alias_definition(words[j + 1])] if alias_definition(words[j + 1]) else [])
                j += 2
                continue
            if words[j].startswith("-c") and alias_definition(words[j][2:]):
                local.update([alias_definition(words[j][2:])])
            j += 2 if words[j] in GIT_VALUED and j + 1 < len(words) else 1
        verbs = {"commit": [], **(resolve_aliases({**defined, **local}) if local else aliases)}
        if j < len(words) and (words[j] in NO_VERIFY_VERBS or alias_verb(words[j], {**defined, **local})
                               in NO_VERIFY_VERBS):
            for w in words[j + 1:]:
                if w in STOP:
                    break
                if len(w) >= len("--no-v") and "--no-verify".startswith(w):
                    out.append(("", cdir, True))
                    break
        if j >= len(words) or words[j].lower() not in verbs and words[j] not in verbs:
            i += 1
            continue
        message, no_verify = scan_args(verbs.get(words[j], verbs.get(words[j].lower(), [])) + words[j + 1:],
                                       heredocs, cdir)
        if message or no_verify:
            out.append((message, cdir, no_verify))
        i = j + 1
    if depth < 3 and lexed.ok:
        evaluated = shell_lex.evaluated(lexed)
        for doc in lexed.heredocs:
            if doc.body and (evaluated or shell_lex.fed_to_shell(doc, lexed)):
                out.extend(commit_messages(doc.body, defined, base, depth + 1))
        if nested:
            for c in lexed.commands:
                out.extend((m, d, True) for m, d, skip in commit_messages(c.text, defined, base, depth + 1, False)
                           if skip)
    if nested and (not lexed.ok or lexed.ambiguous) and RAW_NO_VERIFY.search(cmd):
        out.append(("", base, True))
    return out


def main():
    try:
        payload = json.load(sys.stdin)
        cmd = payload.get("tool_input", {}).get("command", "")
        base = payload.get("cwd") or None
    except Exception:
        return 0
    if not cmd:
        return 0
    defined = repo_aliases(base)
    here, written = command_aliases(cmd), {}
    lexed = shell_lex.lex(cmd)
    for c in lexed.commands if lexed.ok else ():
        found = c.words() or []
        for k, w in enumerate(found):
            definition = alias_definition(w[2:] if w.startswith("-c") else w)
            if definition:
                here[definition[0]] = definition[1]
            elif w.lower().startswith("alias.") and "config" in found[:k] and k + 1 < len(found):
                written[w[len("alias."):].lower()] = found[k + 1]
    defined.update(written)
    aliases = resolve_aliases({**defined, **here})
    verbs = "|".join(re.escape(v) for v in ["commit", *NO_VERIFY_VERBS, *aliases])
    dequoted = " ".join(w for c in (lexed.commands if lexed.ok else ()) for w in (c.words() or []))
    if ENV_ALIAS.search(cmd) or ENV_ALIAS.search(dequoted):
        print("BLOCKED: an alias set from an environment variable cannot be checked. "
              "Commit without it.", file=sys.stderr)
        return 2
    if re.search(r"\bgit\b", cmd) and overrides_hooks(cmd, aliases, here.values()):
        print("BLOCKED: this command changes how git finds or runs its hooks, which "
              "would let a commit skip the machine-wide message check. Commit without it.",
              file=sys.stderr)
        return 2
    if not re.search(rf"\bgit\b[^;&|\n]*\b({verbs})\b", cmd) \
            and not re.search(rf"\bgit\b[^;&|\n]*\b({verbs})\b", dequoted):
        return 0

    for message, cdir, no_verify in commit_messages(cmd, defined, base):
        if no_verify:
            print("BLOCKED: --no-verify skips the commit-msg hook, which is the "
                  "machine-wide message check. Commit without it.", file=sys.stderr)
            return 2
        if message == UNREADABLE:
            print("BLOCKED: this command's commit arguments cannot be read (an unbalanced quote?), "
                  "so its message cannot be checked. Rewrite the command.", file=sys.stderr)
            return 2
        if message == UNVERIFIABLE:
            print("BLOCKED: the commit message is piped in, so it cannot be "
                  "checked. Pass it with -m or a heredoc instead.", file=sys.stderr)
            return 2
        found = commit_rules.check(message, cdir)
        if found:
            print("BLOCKED: commit message does not match this repository's "
                  "convention:", file=sys.stderr)
            for f in found:
                print(f"  - {f}", file=sys.stderr)
            print("  Inspect it with: git log -10 --format='%B'", file=sys.stderr)
            return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
