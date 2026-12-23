import re
import shlex

MAX_DEPTH = 64
MAX_WORD = 256
PLACEHOLDER = "SUBST"
SHELLS = {"sh", "bash", "zsh", "dash", "ksh", "mksh", "ash", "fish", "ssh"}
SINKS = {"cat", "tee", "wc", "head", "tail", "pbcopy", "wl-copy", "xclip", "xsel"}
PLAIN_WORDS = SINKS | {"git", "gh", "cd", "mkdir", "echo", "printf", "true", ":"}
GIT_SINKS = {"commit", "tag", "notes"}
GH_SINKS = {"pr", "issue", "release", "api"}
GH_STDIN = {"--body-file", "-F", "--input", "--notes-file"}
REBINDS = ("exec", "eval", "source", "alias", "hash", "builtin", "enable", "functions", "commands",
           "command_not_found", "BASH_CMDS", "PATH", "path=", "()")
REDIRECT = re.compile(r"\d*(?:>>|>\||&>>|&>|>&|<&|<<<|<<-|<<|<>|>|<)(.*)")
ASSIGNMENT = re.compile(r"[A-Za-z_][A-Za-z0-9_]*(?:\[[^]]*\])?\+?=")
SIMPLE_PARAM = re.compile(r"\$\{[A-Za-z_][A-Za-z0-9_]*\}")
PLAIN_PARAM = re.compile(r"\$(?:[A-Za-z_][A-Za-z0-9_]*|\{[A-Za-z_][A-Za-z0-9_]*\})")
IDENT_TAIL = re.compile(r"(?:^|[\s;&|()])[A-Za-z_][A-Za-z0-9_]*$")


class Unclosed(Exception):
    pass


class Heredoc:
    def __init__(self, delim, strip, quoted, depth, lexer):
        self.delim, self.strip, self.quoted, self.depth, self.lexer = delim, strip, quoted, depth, lexer
        self.start = self.end = None
        self.terminated = False
        self.command = None
        self.body = ""
        self.top = False


class Command:
    def __init__(self, depth):
        self.parts, self.terminator, self.heredocs, self.depth = [], None, [], depth
        self.last, self.tail, self.empty, self.redirect, self.next = "", "", True, False, None
        self.cached = False

    def add(self, s, redirect=False):
        if not s:
            return
        self.parts.append(s)
        self.last, self.redirect = s[-1], redirect
        self.tail = (self.tail + s)[-64:]
        if s.strip():
            self.empty = False

    @property
    def text(self):
        return "".join(self.parts)

    def words(self):
        if self.cached is False:
            self.cached = words(self.text)
        return self.cached


class Lexed:
    def __init__(self):
        self.commands, self.heredocs = [], []
        self.ok, self.ambiguous, self.compound = True, False, False


class Lexer:
    def __init__(self, text, out, depth=0):
        self.text, self.out, self.depth = text, out, depth
        self.blank = True

    def enter(self):
        self.depth += 1
        self.out.compound = True
        if self.depth > MAX_DEPTH:
            raise Unclosed("depth")

    def command(self):
        cmd = Command(self.depth)
        self.out.commands.append(cmd)
        return cmd

    def command_list(self, i, closer=None):
        text, cmd, pending, joined = self.text, self.command(), [], False
        self.blank = True
        while i < len(text):
            c = text[i]
            if closer and c == closer:
                cmd.terminator = closer
                self.blank = False
                return i + 1, pending
            if c == "\\":
                if text.startswith("\\\n", i):
                    i += 2
                    continue
                cmd.add(text[i:i + 2])
                self.blank = False
                i += 2
                continue
            if c == "\n":
                if not (joined and cmd.empty):
                    cmd.terminator = "\n"
                    cmd = self.command()
                self.blank = True
                i = self.bodies(i + 1, pending)
                pending = []
                continue
            if c in " \t":
                cmd.add(c)
                self.blank = True
                i += 1
                continue
            if c == "#":
                if self.blank:
                    end = text.find("\n", i)
                    i = len(text) if end < 0 else end
                    continue
                if cmd.empty or cmd.last in "()<>":
                    self.out.ambiguous = True
            if c in ";&|":
                if c == "&" and (cmd.redirect or text.startswith("&>", i)) or c == "|" and cmd.redirect:
                    cmd.add(c)
                    self.blank = False
                    i += 1
                    continue
                op = c
                for candidate in (";;&", "&&", "||", "|&", ";;", ";&"):
                    if text.startswith(candidate, i):
                        op = candidate
                        break
                cmd.terminator = op
                previous, cmd = cmd, self.command()
                if op in ("|", "|&"):
                    previous.next = cmd
                joined = op in ("|", "|&", "&&", "||")
                self.blank = False
                i += len(op)
                continue
            if c == "(" and cmd.empty:
                self.enter()
                if text.startswith("((", i):
                    end = self.arith(i + 2)
                    cmd.add(PLACEHOLDER)
                else:
                    end, inner = self.command_list(i + 1, ")")
                    self.unterminated(inner)
                self.depth -= 1
                self.blank = False
                i = end
                continue
            if c in "<>=" and text.startswith("(", i + 1) and (c != "=" or self.blank):
                self.enter()
                end, inner = self.command_list(i + 2, ")")
                self.unterminated(inner)
                self.depth -= 1
                cmd.add(PLACEHOLDER)
                self.blank = False
                i = end
                continue
            if c == "<" and text.startswith("<<", i) and not text.startswith("<<<", i):
                i = self.heredoc(i, cmd, pending)
                self.blank = False
                continue
            if c in "<>":
                cmd.add(c, redirect=True)
                self.blank = False
                i += 1
                continue
            if c == "[" and not self.blank and IDENT_TAIL.search(cmd.tail) or c in "()":
                self.out.ambiguous = True
            i = self.word(i, cmd, False)
            self.blank = False
        if closer:
            raise Unclosed(closer)
        self.unterminated(pending)
        return i, []

    def unterminated(self, pending):
        for doc in pending:
            doc.start = doc.end = len(self.text)

    def bodies(self, i, pending):
        text = self.text
        for doc in pending:
            doc.start = i
            while i < len(text):
                line_start = i
                end = text.find("\n", i)
                line = text[i:] if end < 0 else text[i:end]
                i = len(text) if end < 0 else end + 1
                while not doc.quoted and (len(line) - len(line.rstrip("\\"))) % 2 == 1 and i < len(text):
                    end = text.find("\n", i)
                    line = line[:-1] + (text[i:] if end < 0 else text[i:end])
                    i = len(text) if end < 0 else end + 1
                probe = line.lstrip("\t") if doc.strip else line
                if probe == doc.delim:
                    doc.end, doc.terminated = line_start, True
                    break
                if probe.startswith(doc.delim) or doc.quoted and line.endswith("\\"):
                    self.out.ambiguous = True
            else:
                doc.end = len(text)
            doc.body = text[doc.start:doc.end]
            if self.depth > 0 and ")" in doc.body:
                self.out.ambiguous = True
            if not doc.quoted:
                self.substitutions(doc.body)
        return i

    def substitutions(self, body):
        inner = Lexer(body, self.out, self.depth + 1)
        scratch, i = Command(self.depth + 1), 0
        while i < len(body):
            if body[i] == "\\":
                i += 2
            elif body[i] == "`" or body.startswith(("$(", "${", "$["), i):
                i = inner.word(i, scratch, True)
            else:
                i += 1

    def heredoc(self, i, cmd, pending):
        text = self.text
        strip = text.startswith("<<-", i)
        j = i + (3 if strip else 2)
        while j < len(text) and text[j] in " \t":
            j += 1
        k, delim, quoted = j, [], False
        while k < len(text) and text[k] not in " \t\n;&|<>()":
            ch = text[k]
            if ch == "$" and text[k + 1:k + 2] in ("'", '"'):
                self.out.ambiguous = True
                k += 1
                continue
            if ch in "'\"":
                end = text.find(ch, k + 1)
                if end < 0:
                    raise Unclosed(ch)
                if ch == '"' and "\\" in text[k + 1:end]:
                    self.out.ambiguous = True
                delim.append(text[k + 1:end])
                quoted, k = True, end + 1
                continue
            if ch == "\\" and k + 1 < len(text):
                delim.append(text[k + 1])
                quoted, k = True, k + 2
                continue
            delim.append(ch)
            k += 1
        word = "".join(delim)
        if not word:
            raise Unclosed("heredoc delimiter")
        if "$" in text[j:k] or "`" in text[j:k]:
            self.out.ambiguous = True
        cmd.add(" " + text[i:k] + " ")
        doc = Heredoc(word, strip, quoted, self.depth, self)
        doc.command = cmd
        cmd.heredocs.append(doc)
        self.out.heredocs.append(doc)
        pending.append(doc)
        return k

    def arith(self, i):
        text, depth = self.text, 0
        while i < len(text):
            if depth == 0 and text.startswith("))", i):
                return i + 2
            c = text[i]
            if c in "'\"\\`" or text.startswith("${", i):
                self.out.ambiguous = True
            if c == "(":
                depth += 1
            elif c == ")":
                depth -= 1
            elif text.startswith("$(", i) and not text.startswith("$((", i):
                self.enter()
                i, inner = self.command_list(i + 2, ")")
                self.unterminated(inner)
                self.depth -= 1
                continue
            i += 1
        raise Unclosed("((")

    def word(self, i, cmd, quoted):
        text = self.text
        c = text[i]
        if c == "'" and not quoted:
            end = text.find("'", i + 1)
            if end < 0:
                raise Unclosed("'")
            span = text[i:end + 1]
            cmd.add(span if len(span) <= MAX_WORD else "'LONG'")
            return end + 1
        if text.startswith("$$", i):
            cmd.add("$$")
            return i + 2
        if text.startswith("$'", i) and not quoted:
            j = i + 2
            while j < len(text):
                if text[j] == "\\":
                    j += 2
                    continue
                if text[j] == "'":
                    span = text[i:j + 1]
                    cmd.add(span if len(span) <= MAX_WORD else "'LONG'")
                    return j + 1
                j += 1
            raise Unclosed("$'")
        if c == '"' and not quoted:
            return self.double(i, cmd)
        if c == "`":
            return self.backquote(i, cmd)
        if text.startswith("$((", i):
            self.enter()
            end = self.arith(i + 3)
            self.depth -= 1
            cmd.add(PLACEHOLDER)
            return end
        if text.startswith("$(", i):
            self.enter()
            end, inner = self.command_list(i + 2, ")")
            self.unterminated(inner)
            self.depth -= 1
            cmd.add(PLACEHOLDER)
            return end
        if text.startswith("${", i):
            end = self.brace(i + 2, quoted)
            span = text[i:end]
            cmd.add(span if SIMPLE_PARAM.fullmatch(span) else PLACEHOLDER)
            return end
        if text.startswith("$[", i):
            self.out.compound = True
            end = text.find("]", i)
            if end < 0:
                raise Unclosed("$[")
            cmd.add(PLACEHOLDER)
            return end + 1
        cmd.add(c)
        return i + 1

    def double(self, i, cmd):
        text = self.text
        inner = Command(self.depth)
        i += 1
        while i < len(text):
            c = text[i]
            if c == '"':
                span = '"' + inner.text + '"'
                cmd.add(span if len(span) <= MAX_WORD else '"LONG"')
                return i + 1
            if c == "\\":
                inner.add(text[i:i + 2])
                i += 2
                continue
            if c in "$`":
                i = self.word(i, inner, True)
                continue
            inner.add(c)
            i += 1
        raise Unclosed('"')

    def brace(self, i, quoted):
        text, scratch = self.text, Command(self.depth)
        while i < len(text):
            c = text[i]
            if c == "}":
                return i + 1
            if c == "{":
                self.out.ambiguous = True
            if c == "\\":
                i += 2
                continue
            if c in "'\"" and quoted or text.startswith("$'", i):
                self.out.ambiguous = True
            if c == "'" and not quoted:
                end = text.find("'", i + 1)
                if end < 0:
                    raise Unclosed("'")
                i = end + 1
                continue
            if c == '"':
                i = self.double(i, scratch)
                continue
            if c in "$`":
                i = self.word(i, scratch, True)
                continue
            i += 1
        raise Unclosed("${")

    def backquote(self, i, cmd):
        text, j, body = self.text, i + 1, []
        while j < len(text):
            c = text[j]
            if c == "\\" and j + 1 < len(text) and text[j + 1] in "`\\$":
                body.append(text[j + 1])
                j += 2
                continue
            if c == "`":
                self.enter()
                inner = Lexer("".join(body), self.out, self.depth)
                inner.command_list(0)
                self.depth -= 1
                cmd.add(PLACEHOLDER)
                return j + 1
            body.append(c)
            j += 1
        raise Unclosed("`")


def lex(text):
    out = Lexed()
    lexer = Lexer(text, out)
    if "[[" in text:
        out.ambiguous = True
    try:
        lexer.command_list(0)
    except Exception:
        out.ok = False
    for doc in out.heredocs:
        doc.top = doc.lexer is lexer and doc.depth == 0
    out.commands = [c for c in out.commands if not c.empty or c.heredocs]
    return out


ANSI_C = re.compile(r"\$'((?:[^'\\]|\\.)*)'")


def ansi_c(match):
    try:
        value = match.group(1).encode("latin-1", "backslashreplace").decode("unicode_escape")
    except (UnicodeDecodeError, ValueError):
        return match.group(0)
    return shlex.quote(value)


def words(text):
    try:
        return shlex.split(text)
    except ValueError:
        pass
    decoded = ANSI_C.sub(ansi_c, text)
    if decoded == text:
        return None
    try:
        return shlex.split(decoded)
    except ValueError:
        return None


def command_words(cmd):
    found = cmd.words()
    if found is None:
        return None, None
    i, assigned = 0, False
    while i < len(found):
        w = found[i]
        redirect = REDIRECT.fullmatch(w)
        if redirect:
            i += 1 if redirect.group(1) else 2
            continue
        if ASSIGNMENT.match(w):
            assigned = True
            i += 1
            continue
        break
    return found[i:], assigned


def fed_to_shell(doc, lexed=None):
    if lexed is not None and PLACEHOLDER in doc.command.text and any(
            w.rsplit("/", 1)[-1] in SHELLS for c in lexed.commands if c.depth > doc.depth for w in c.words() or []):
        return True
    cmd = doc.command
    while cmd is not None:
        found = cmd.words() or []
        if any(w.rsplit("/", 1)[-1] in SHELLS for w in found if not REDIRECT.fullmatch(w)):
            return True
        cmd = cmd.next if cmd.terminator in ("|", "|&") else None
    return False


def without_spans(text, spans):
    out, pos = [], 0
    for start, end in sorted(spans):
        if start < pos:
            continue
        out.append(text[pos:start])
        pos = end
    out.append(text[pos:])
    return "".join(out)


def reads_stdin_file(args, flags):
    for k, w in enumerate(args):
        if w in flags and k + 1 < len(args) and args[k + 1] == "-":
            return True
        if any(w == f + "=-" or len(f) == 2 and w == f + "-" for f in flags):
            return True
    return False


def is_sink(cmd):
    found, assigned = command_words(cmd)
    if not found or assigned:
        return False
    head = found[0]
    if head in SINKS:
        return True
    if head == "git":
        rest = found[1:]
        while rest[:1] == ["-C"] and len(rest) > 1:
            rest = rest[2:]
        if not rest or rest[0] not in GIT_SINKS:
            return False
        if rest[0] == "notes":
            if rest[1:2] not in (["add"], ["append"]):
                return False
            args = rest[2:]
        else:
            args = rest[1:]
        for w in args:
            if w == "--":
                break
            if w.startswith("--") and len(w) >= 3 and "--edit".startswith(w.split("=", 1)[0]):
                return False
            if re.fullmatch(r"-[A-Za-z]+", w) and "e" in w:
                return False
        return reads_stdin_file(args, {"-F", "--file"})
    if head == "gh":
        return len(found) > 2 and found[1] in GH_SINKS and reads_stdin_file(found[2:], GH_STDIN)
    return False


def plain(text):
    i, state = 0, None
    while i < len(text):
        c = text[i]
        if state == "'":
            state = None if c == "'" else state
            i += 1
            continue
        if state == '"':
            if c == "\\":
                i += 2
                continue
            if c == '"':
                state = None
            elif c == "`":
                return False
            elif c == "$":
                m = PLAIN_PARAM.match(text, i)
                if not m:
                    return False
                i = m.end()
                continue
            i += 1
            continue
        if c in "()[]{}*?!#\\`":
            return False
        if c == "$":
            m = PLAIN_PARAM.match(text, i)
            if not m:
                return False
            i = m.end()
            continue
        if c in "'\"":
            state = c
        i += 1
    return state is None


def data_heredocs(text, lexed=None):
    lexed = lexed or lex(text)
    if not lexed.ok or lexed.ambiguous or lexed.compound:
        return []
    top = [d for d in lexed.heredocs if d.top]
    outside = without_spans(text, [(d.start, d.end) for d in top if d.start is not None])
    if any(token in outside for token in REBINDS) or not plain(outside):
        return []
    for cmd in lexed.commands:
        found, assigned = command_words(cmd)
        if found is None or assigned or found and found[0] not in PLAIN_WORDS:
            return []
    spans = []
    for doc in top:
        if not doc.terminated or doc.command.terminator in ("|", "|&"):
            continue
        if not doc.quoted and any(c in doc.body for c in "$`\\"):
            continue
        if is_sink(doc.command):
            spans.append((doc.start, doc.end))
    return spans


def command_texts(text, lexed=None, depth=0):
    lexed = lexed or lex(text)
    if not lexed.ok:
        return []
    found = [c.text for c in lexed.commands]
    if depth < 3:
        for doc in lexed.heredocs:
            if doc.body and fed_to_shell(doc, lexed):
                found.extend(command_texts(doc.body, None, depth + 1))
    return found


def evaluated(lexed):
    for cmd in lexed.commands:
        found, _ = command_words(cmd)
        if found and found[0] in ("eval", "source", "."):
            return True
    return False
