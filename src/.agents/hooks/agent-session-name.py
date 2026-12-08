#!/usr/bin/env python3
"""Show the topic of each agent session in its herdr pane.

Usage: agent-session-name.py start|stop|update claude|codex, with the hook
input on stdin, or agent-session-name.py restore|sandbox.

The script writes one thing: the display name of the agent in its herdr pane,
reported as display-only pane metadata from the source agent-session-name and
tied to the agent, as "claude: <topic>". herdr shows it in place of the
agent's name, as in the sidebar's agent rows and, while the pane has no name
of its own, on its border; when the agent's process exits, however it ends,
herdr drops it. Workspace, tab and pane names, the agent's title and Rex
sessions stay with their owners. In an agent another agent started, the
script does nothing; outside herdr it does nothing either, except in an
agent-sandbox container, where start and stop leave the hand-off for sandbox.

start   SessionStart hook. Shows the name already made for the session, or
        the agent's plain name, before it returns, so a pane never shows the
        topic of a session that ran in it before; then names the session as
        update does.
stop    Stop hook.
        Each of these starts `update` in the background.
update  Reads the transcript from where it last stopped. When it holds a user
        prompt that came after the last name was made, asks the session's own
        agent for a short name: Claude (haiku) for a Claude session, Codex
        (its fast model) for a Codex session, each only through its
        subscription login. The name comes from the current name, the
        agent's own title, the first and latest prompts, and the first and
        latest replies, in Rex's form of two to four lowercase words joined
        by hyphens; the current name is kept while the topic holds. A failed
        call is tried again on the next hook; a missing login or three names
        out of form are not. Shows the name, or the agent's plain name while
        there is none, even after a failed pass; when it is about to ask,
        first shows the name it has. When herdr has not yet detected the
        agent, as just after the agent before it in the pane exited, when
        herdr drops its reports, shows the name again once it has, waiting
        up to SETTLE_SECONDS.
restore Startup command of the herdr plugin beside this script, which herdr
        runs when its server starts and when a new server takes over in a
        live handoff, which drops every display name. Shows again the name of
        each agent that still runs in a pane of that server, under the
        pane's shell, while the pane's record still names it, ordered just
        before the last hook that fired in the pane.
sandbox Event hook of the same plugin, run when herdr detects an agent in a
        pane or its status changes. When the pane runs an agent-sandbox
        container, whose hooks cannot reach herdr, reads the hand-off the
        container's start and stop hooks write, the agent and its
        transcript, in the folder agent-sandbox makes under STATE for the
        run and mounts at AGENT_SESSION_NAME_DIR, and names the session on
        the host as a stop hook would, with the docker process in the pane
        as the agent. The container controls those files, so it reads the
        hand-off without following a link or opening anything but a regular
        file, takes the transcript only from a session folder that container
        mounts from the host, keys the session by the hand-off folder rather
        than by any id from the container, and asks for a name at most once
        every SANDBOX_NAME_SECONDS.

An agent started inside another agent is told apart by its parent processes,
where an agent's own launcher (node running its package) does not count as a
second agent, and by the session variables Claude and Codex set for what they
run, which herdr removes from every new pane. Each pane also records the
agent process that last fired a hook in it; a hook from another agent
process, while that one still runs and is not suspended, is skipped, which
covers an agent started inside another and then detached from it. A Codex
session hosted by Codex's shared app server is skipped too: its hooks carry
the environment of whichever pane started that server, not of the session's
own pane.

Each report carries a sequence number taken when its hook fired, and herdr
drops a report older than the last one it took for the pane, so a late report
from before a /clear never replaces a newer one. A report goes only to the pane
its hook fired in, only while the agent process that fired it still runs, so a
report from an agent that has exited never reaches the agent that follows it,
and only to the terminal the pane held when the hook fired, or to the one a
live handoff gave it, which herdr shows as the pane's shell running that agent
while the pane's record still names that agent and session. When the pane's
terminal turns out to have changed just after a report, the report goes again
to the new terminal if it is such a one; otherwise a clear ordered after it and
before any later hook's reports removes it. The script speaks herdr's socket
protocol directly, so it keeps working while the herdr command and a running
server differ in version. One update runs per session at a time, holding a file
lock the system releases if it dies; hooks that come meanwhile make it run once
more when it ends, and each of their panes gets the name. A hook stays queued
until a pass has handled it, so the next update takes over the hooks of one
that died. When generation fails the name stays as it was. Session state older
than STATE_DAYS or written by another STATE_VERSION, the record of a pane whose
agent no longer runs, a hand-off folder left STATE_DAYS by a run that did not
remove it, and stray files, are dropped. Transcripts in Claude's and Codex's
session folders, which a sandboxed agent can write in, are read without
following a link or opening anything but a regular file, at most LINE_LIMIT a
line and READ_LIMIT a pass. Every error ends the hook silently; it never blocks
the agent.
"""
import ctypes
import ctypes.util
import fcntl
import hashlib
import json
import os
import re
import shutil
import socket
import stat
import subprocess
import sys
import tempfile
import time
from pathlib import Path

MAX_NAME = 40
NAME_FORM = re.compile(r"[a-z0-9]+(?:-[a-z0-9]+){1,3}")
GENERIC = {"claude", "codex", "session", "agent", "task", "work"}
SESSION_ID = re.compile(r"[A-Za-z0-9_-]{1,128}")
AGENTS = {"claude", "codex"}
RUNTIMES = {"node", "bun", "deno"}
SOURCE = "agent-session-name"
STATE_DAYS = 30
STATE_VERSION = 4
SESSION_FILES = (".json", ".again", ".queue.flock", ".run.flock")
STRAY_SECONDS = 3600
SETTLE_SECONDS = 20
SANDBOX_DIR = "sandbox-"
SANDBOX_HANDOFF = "handoff.json"
SANDBOX_NAME_SECONDS = 60
LINE_LIMIT = 4 << 20
READ_LIMIT = 64 << 20
SETTLE_POLL = 0.5

CODEX_FEATURES_OFF = ("apps", "browser_use", "browser_use_external", "collaboration_modes",
                      "computer_use", "goals", "hooks", "image_generation", "in_app_browser",
                      "multi_agent", "plugins", "shell_snapshot", "shell_tool",
                      "skill_mcp_dependency_install", "sleep_tool", "tool_suggest",
                      "unified_exec", "view_image")
SYSTEM_PROMPT = "指示どおりの名前だけを1行で出力する。"

STATE = Path(os.environ.get("XDG_STATE_HOME") or Path.home() / ".local" / "state") / "agent-session-name"

PROMPT = """AIエージェントとの作業セッションに、一覧で見分けるための短い名前を付けます。
条件:
- 英小文字の単語2〜4語をハイフンでつなぐ。数字は使ってよい。ほかの文字や記号は入れない
- 作業の対象か内容が一目で分かること。claude や session のような一般的な語だけにしない
- 日本語の案件名・資料名は、短い英語にするかローマ字にする
- 途中で話題が変わっていたら、今の話題を優先する
- 依頼がURLや「以下確認」のように中身を示していなければ、AIの返答から何の話かを読み取る
- 一般的な語の組み合わせより、固有の案件名・資料名・システム名を優先する
例(形だけ参考、語は流用しない): expense-report / hiring-page-redesign / payment-api-migration
名前だけを1行で出力。

"""


def load(path, default):
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return default


def save(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile("w", encoding="utf-8", dir=path.parent,
                                     prefix=path.name, delete=False) as tmp:
        json.dump(data, tmp, ensure_ascii=False)
    os.replace(tmp.name, path)


class Lock:
    def __init__(self, path):
        self.path = path.with_name(path.name + ".flock")
        self.handle = None

    def acquire(self, wait=True):
        self.path.parent.mkdir(parents=True, exist_ok=True)
        while True:
            handle = open(self.path, "a")
            try:
                fcntl.flock(handle, fcntl.LOCK_EX | (0 if wait else fcntl.LOCK_NB))
            except BlockingIOError:
                handle.close()
                return False
            try:
                linked = os.fstat(handle.fileno()).st_ino == os.stat(self.path).st_ino
            except FileNotFoundError:
                linked = False
            if linked:
                self.handle = handle
                return True
            handle.close()

    def release(self):
        if self.handle:
            self.handle.close()
            self.handle = None

    def __enter__(self):
        self.acquire()
        return self

    def __exit__(self, *exc):
        self.release()


def locked(path):
    return Lock(path)


def next_seq(count):
    path = STATE / "seq"
    with locked(path):
        last = load(path, 0)
        seq = max(last + 1 if type(last) is int else 0, time.time_ns() // 1000)
        save(path, seq + count - 1)
    return seq


def session_file(session):
    return STATE / "sessions" / f"{session}.json"


def text_of(content):
    if isinstance(content, list):
        return " ".join(x.get("text", "") for x in content
                        if isinstance(x, dict) and x.get("type") == "text")
    return content if isinstance(content, str) else ""


def flat(text):
    return " ".join(text.split())


def user_prompt(text):
    return text and not text.startswith(("<", "# AGENTS.md", "[Request interrupted", "Caveat:"))


def claude_entry(entry, st):
    kind = entry.get("type")
    if kind == "ai-title":
        st["own"] = entry.get("aiTitle") or st.get("own")
    elif kind in ("user", "assistant") and not (
            entry.get("isMeta") or entry.get("isSidechain") or entry.get("isCompactSummary")):
        yield kind, flat(text_of((entry.get("message") or {}).get("content")))


def codex_entry(entry, st):
    payload = entry.get("payload") or {}
    if entry.get("type") != "response_item" or payload.get("type") != "message":
        return
    role = payload.get("role")
    if role not in ("user", "assistant"):
        return
    for part in payload.get("content") or []:
        if part.get("type") in ("input_text", "output_text"):
            yield role, flat(part.get("text", ""))


def transcript_root(path):
    """The agent session folder holding path, which a sandboxed agent may also
    write in, or None."""
    home = Path.home()
    for root in (home / ".claude" / "projects", home / ".codex" / "sessions"):
        if inside(os.path.normpath(path), root):
            return root
    return None


def open_file(name, folder):
    """A read-only descriptor on the regular file name in the open folder,
    without following a link, blocking, or opening a device on the way."""
    flags = os.O_RDONLY | os.O_NONBLOCK | os.O_NOCTTY | os.O_NOFOLLOW
    if hasattr(os, "O_PATH") and os.path.isdir("/proc/self/fd"):
        handle = os.open(name, os.O_PATH | os.O_NOFOLLOW, dir_fd=folder)
        try:
            if not stat.S_ISREG(os.fstat(handle).st_mode):
                raise OSError(f"not a regular file: {name}")
            return os.open(f"/proc/self/fd/{handle}", flags & ~os.O_NOFOLLOW)
        finally:
            os.close(handle)
    seen = os.stat(name, dir_fd=folder, follow_symlinks=False)
    if not stat.S_ISREG(seen.st_mode):
        raise OSError(f"not a regular file: {name}")
    fd = os.open(name, flags, dir_fd=folder)
    opened = os.fstat(fd)
    if (opened.st_dev, opened.st_ino) != (seen.st_dev, seen.st_ino) or not stat.S_ISREG(opened.st_mode):
        os.close(fd)
        raise OSError(f"changed while opened: {name}")
    return fd


def open_regular(path, root=None):
    """A read-only descriptor on the regular file at path, opened as open_file
    does, and below root without following a link at any step."""
    if root is None:
        path = os.path.normpath(path)
        folder = os.open(os.path.dirname(path) or ".", os.O_RDONLY | os.O_DIRECTORY)
        try:
            return open_file(os.path.basename(path), folder)
        finally:
            os.close(folder)
    parts = Path(path).relative_to(root).parts
    if not parts or any(part in (".", "..") for part in parts):
        raise ValueError(path)
    folder = os.open(root, os.O_RDONLY | os.O_DIRECTORY)
    try:
        for part in parts[:-1]:
            inner = os.open(part, os.O_RDONLY | os.O_DIRECTORY | os.O_NOFOLLOW, dir_fd=folder)
            os.close(folder)
            folder = inner
        return open_file(parts[-1], folder)
    finally:
        os.close(folder)


def read_new(agent, path, st, root=None):
    """Fold the transcript lines added since the last read into st, at most
    READ_LIMIT bytes a pass, skipping lines longer than LINE_LIMIT."""
    markers = ('"ai-title"', '"type":"user"', '"type":"assistant"') if agent == "claude" \
        else ('"role":"user"', '"role":"assistant"')
    parse = claude_entry if agent == "claude" else codex_entry
    with os.fdopen(open_regular(path, root or transcript_root(path)), "rb") as handle:
        if os.fstat(handle.fileno()).st_size < st.get("offset", 0):
            for key in ("offset", "prompts", "first", "recent", "reply", "first_reply", "named_at",
                        "skipping"):
                st.pop(key, None)
        handle.seek(st.get("offset", 0))
        read = 0
        while read < READ_LIMIT:
            raw = handle.readline(LINE_LIMIT)
            if st.get("skipping") or not raw.endswith(b"\n") and len(raw) == LINE_LIMIT:
                st["offset"] = st.get("offset", 0) + len(raw)
                read += len(raw)
                st["skipping"] = not raw.endswith(b"\n")
                if not raw:
                    break
                continue
            if not raw.endswith(b"\n"):
                break
            read += len(raw)
            st["offset"] = st.get("offset", 0) + len(raw)
            line = raw.decode("utf-8", "replace")
            if not any(m in line for m in markers):
                continue
            try:
                found = list(parse(json.loads(line), st))
            except (ValueError, AttributeError, TypeError, RecursionError):
                continue
            for role, text in found:
                if role == "assistant":
                    if text:
                        st["reply"] = text[:500]
                elif user_prompt(text):
                    st["prompts"] = st.get("prompts", 0) + 1
                    if len(st.setdefault("first", [])) < 2:
                        st["first"].append(text[:200])
                    st["recent"] = (st.get("recent", []) + [text[:200]])[-5:]


def codex_own_title(session):
    home = Path(os.environ.get("CODEX_HOME") or Path.home() / ".codex")
    title = None
    try:
        handle = open(home / "session_index.jsonl", encoding="utf-8", errors="replace")
    except OSError:
        return None
    with handle:
        for line in handle:
            if session in line:
                try:
                    entry = json.loads(line)
                except ValueError:
                    continue
                if isinstance(entry, dict) and entry.get("id") == session:
                    title = entry.get("thread_name") or title
    return title


def context_of(st):
    context = ("最初の依頼:\n" + "\n".join("- " + x for x in st.get("first", []))
               + "\n最近の依頼:\n" + "\n".join("- " + x for x in st["recent"])
               + "\nAIの最初の返答(冒頭):\n" + st.get("first_reply", "")
               + "\nAIの直近の返答(冒頭):\n" + st.get("reply", ""))
    if st.get("own"):
        context = f"AIが会話の最初に付けた題(参考。話題が変わっていれば古い): {st['own']}\n" + context
    if st.get("name") and not name_problem(st["name"]):
        context = (f"今の名前: {st['name']}\n今の名前が今の話題の対象(案件名・資料名・システム名など)を"
                   "指しているなら、今の名前をそのまま出力する。指していない、または話題が変わっていれば付け直す\n"
                   + context)
    return context


def generate(agent, st):
    if not st.get("recent"):
        return None
    ask = (codex_asker if agent == "codex" else claude_asker)()
    if not ask:
        return None
    context = context_of(st)
    prompt = PROMPT + context
    for _ in range(3):
        lines = ask(prompt).strip().splitlines()
        name = flat(lines[-1]).strip("「」\"'`*. ").lower() if lines else ""
        problem = name_problem(name)
        if not problem:
            return name
        prompt = PROMPT + context + f"\n\n「{name}」は{problem}。条件どおりに付け直して。"
    return None


def child_env(*drop):
    return {k: v for k, v in os.environ.items() if not k.startswith(("HERDR_", *drop))}


def claude_asker():
    exe = shutil.which("claude")
    if not exe:
        return None
    # The child must not run these hooks again or report to this pane, and
    # carries no system prompt, tools, settings, MCP servers or thinking, so
    # a call costs a few hundred input tokens rather than tens of thousands.
    # It runs only on the claude.ai subscription login: every variable that
    # would switch it to an API key, another endpoint or a cloud provider is
    # dropped, and without that login there is no call at all.
    env = child_env("ANTHROPIC_", "CLAUDE_CODE_USE_")
    env["MAX_THINKING_TOKENS"] = "0"
    status = subprocess.run([exe, "auth", "status"], capture_output=True, text=True,
                            env=env, timeout=30, stdin=subprocess.DEVNULL)
    auth = json.loads(status.stdout) if status.returncode == 0 else {}
    if not auth.get("loggedIn") or auth.get("authMethod") != "claude.ai" \
            or auth.get("apiProvider") != "firstParty":
        return None

    def ask(prompt):
        done = subprocess.run(
            [exe, "-p", "--model", "haiku", "--no-session-persistence",
             "--settings", '{"disableAllHooks":true,"alwaysThinkingEnabled":false}',
             "--setting-sources", "", "--strict-mcp-config", "--tools", "",
             "--system-prompt", SYSTEM_PROMPT, prompt],
            capture_output=True, text=True, env=env, timeout=120, stdin=subprocess.DEVNULL)
        return done.stdout if done.returncode == 0 else ""
    return ask


def codex_asker():
    exe = shutil.which("codex")
    if not exe:
        return None
    # The child runs no hooks, rules, user config, tools beyond what Codex
    # always sends, or sandbox escapes, saves no session, and runs only on
    # the ChatGPT login: the variables that would switch it to an API key are
    # dropped, and without that login there is no call at all.
    env = child_env("OPENAI_", "CODEX_API_KEY", "CODEX_ACCESS_TOKEN")
    status = subprocess.run([exe, "login", "status"], capture_output=True, text=True,
                            env=env, timeout=30, stdin=subprocess.DEVNULL)
    if status.returncode != 0 or "ChatGPT" not in status.stdout + status.stderr:
        return None
    listed = subprocess.run([exe, "debug", "models"], capture_output=True, text=True,
                            env=env, timeout=30, stdin=subprocess.DEVNULL)
    models = json.loads(listed.stdout).get("models", []) if listed.returncode == 0 else []
    fast = [m.get("slug") for m in models if isinstance(m, dict) and m.get("visibility") == "list"
            and isinstance(m.get("slug"), str) and m["slug"].endswith("-luna")]
    command = [exe, "exec", "--ephemeral", "--ignore-user-config", "--ignore-rules",
               "--skip-git-repo-check", "-s", "read-only",
               "-c", 'approval_policy="never"', "-c", 'forced_login_method="chatgpt"',
               "-c", 'model_reasoning_effort="low"', "-c", "project_doc_max_bytes=0",
               "-c", 'web_search="disabled"', "-c", "skills.include_instructions=false",
               "-c", "include_permissions_instructions=false", "-c", "include_apps_instructions=false",
               "-c", "include_environment_context=false",
               "-c", "include_collaboration_mode_instructions=false",
               *[a for feature in CODEX_FEATURES_OFF for a in ("--disable", feature)],
               *(["-m", fast[0]] if fast else [])]

    def ask(prompt):
        with tempfile.TemporaryDirectory() as work:
            instructions = Path(work) / "instructions.md"
            instructions.write_text(SYSTEM_PROMPT + "\n", encoding="utf-8")
            last = Path(work) / "last.txt"
            done = subprocess.run(
                [*command, "-c", f"model_instructions_file={json.dumps(str(instructions))}",
                 "-C", work, "-o", str(last), "-"],
                input=prompt, capture_output=True, text=True, env=env, timeout=120)
            return last.read_text(encoding="utf-8") if done.returncode == 0 and last.exists() else ""
    return ask


def name_problem(name):
    if not name:
        return "空です"
    if len(name) > MAX_NAME:
        return f"長すぎます。{MAX_NAME}文字以内で"
    if not NAME_FORM.fullmatch(name):
        return "英小文字の単語2〜4語をハイフンでつないだ形ではありません"
    if set(name.split("-")) <= GENERIC:
        return "一般的な語だけでできています"
    return None


def process(pid):
    proc = Path("/proc") / str(pid)
    if proc.is_dir():
        stat = (proc / "stat").read_text(encoding="utf-8", errors="replace")
        name = stat[stat.index("(") + 1:stat.rindex(")")]
        rest = stat[stat.rindex(")") + 2:].split()
        args = [a.decode("utf-8", "replace") for a in (proc / "cmdline").read_bytes().split(b"\0") if a]
        return int(rest[1]), name, args, rest[19], rest[0] in ("T", "t")
    done = subprocess.run(["ps", "-o", "ppid=,stat=,lstart=,comm=", "-p", str(pid)],
                          capture_output=True, text=True, timeout=5,
                          env={**os.environ, "LC_ALL": "C", "TZ": "UTC"})
    fields = done.stdout.strip().split(None, 7)
    if done.returncode or len(fields) < 8:
        return None
    return (int(fields[0]), fields[7], darwin_args(pid) if sys.platform == "darwin" else [],
            " ".join(fields[2:7]), fields[1].startswith("T"))


def darwin_args(pid):
    libc = ctypes.CDLL(ctypes.util.find_library("c"))
    argmax, size = ctypes.c_int(), ctypes.c_size_t(ctypes.sizeof(ctypes.c_int))
    if libc.sysctl((ctypes.c_int * 2)(1, 8), 2, ctypes.byref(argmax), ctypes.byref(size), None, 0):
        return []
    buffer, size = ctypes.create_string_buffer(argmax.value), ctypes.c_size_t(argmax.value)
    if libc.sysctl((ctypes.c_int * 3)(1, 49, pid), 3, buffer, ctypes.byref(size), None, 0):
        return []
    raw = buffer.raw[:size.value]
    argc = int.from_bytes(raw[:4], sys.byteorder)
    rest = raw[4:].partition(b"\0")[2].lstrip(b"\0")
    return [a.decode("utf-8", "replace") for a in rest.split(b"\0")[:argc]]


def agent_kind(name, args):
    first = args[0] if args else ""
    names = {Path(name).name, Path(first).name}
    if names & AGENTS or "/claude/versions/" in first:
        return "native"
    script = next((a for a in args[1:] if not a.startswith("-")), "")
    if names & RUNTIMES and (Path(script).stem in AGENTS or "/@anthropic-ai/claude-code/" in script
                             or "/@openai/codex/" in script):
        return "launcher"
    return None


def own_agent(agent, session):
    outer = os.environ.get("CODEX_THREAD_ID")
    if outer and outer != session or agent == "codex" and os.environ.get("CLAUDE_CODE_SESSION_ID"):
        return None
    pid, agents, below, nearest, seen = os.getppid(), 0, None, 0, set()
    while pid > 1 and pid not in seen and len(seen) < 256:
        seen.add(pid)
        info = process(pid)
        if info is None:
            break
        parent, name, args = info[:3]
        kind = agent_kind(name, args)
        if agent == "codex" and kind == "native" and "app-server" in args:
            return None
        agents += bool(kind) and not (kind == "launcher" and below == "native")
        nearest = nearest or (pid if kind else 0)
        below = kind
        pid = parent
    return None if agents > 1 else nearest


def running(pid, start):
    info = process(pid)
    return info is not None and info[3] == start


def pane_record(socket_path, pane):
    digest = hashlib.sha256(socket_path.encode()).hexdigest()[:16]
    return STATE / "panes" / f"{digest}-{pane}.json"


def claim_pane(target, session):
    path = pane_record(target["socket"], target["pane"])
    with locked(path):
        owner = load(path, {})
        if isinstance(owner, dict) and type(owner.get("pid")) is int \
                and owner["pid"] != target["pid"]:
            info = process(owner["pid"])
            if info is not None and info[3] == owner.get("start") and not info[4]:
                return False
        save(path, {"pid": target["pid"], "start": target["start"], "session": session,
                    "agent": target["agent"], "seq": target["seq"]})
    return True


def in_pane(target, timeout):
    """Whether the pane's shell runs the hook's agent and the pane's record still names it."""
    owner = load(pane_record(target["socket"], target["pane"]), {})
    if not target.get("pid") or not isinstance(owner, dict) \
            or any(owner.get(key) != target.get(key) for key in ("pid", "start", "session")):
        return False
    result = herdr(target, "pane.process_info", {"pane_id": target["pane"]}, timeout)
    shell = ((result or {}).get("process_info") or {}).get("shell_pid")
    pid, seen = target["pid"], set()
    while type(pid) is int and pid > 1 and pid not in seen and len(seen) < 256:
        if pid == shell:
            return True
        seen.add(pid)
        info = process(pid)
        pid = info[0] if info else 0
    return False


def restore():
    socket_path = os.environ.get("HERDR_SOCKET_PATH")
    if not socket_path:
        return
    prefix = pane_record(socket_path, "").name[:-len(".json")]
    for path in (STATE / "panes").glob(prefix + "*.json"):
        try:
            owner = load(path, {})
            if not isinstance(owner, dict) or type(owner.get("pid")) is not int \
                    or owner.get("agent") not in AGENTS or type(owner.get("seq")) is not int:
                continue
            st = load(session_file(str(owner.get("session"))), {})
            name = st.get("name") if isinstance(st, dict) and st.get("version") == STATE_VERSION else None
            target = {"pane": path.name[len(prefix):-len(".json")], "socket": socket_path,
                      "agent": owner["agent"], "pid": owner["pid"], "start": owner.get("start"),
                      "session": owner.get("session"), "seq": owner["seq"]}
            target["terminal"] = terminal_of(target)
            if in_pane(target, 5):
                report(target, name, target["seq"] - 1)
        except Exception:
            pass


def herdr(target, method, params, timeout=5):
    deadline = time.monotonic() + timeout
    client = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    client.settimeout(timeout)
    try:
        client.connect(target["socket"])
        request = {"id": f"{SOURCE}:{os.getpid()}:{time.time_ns()}", "method": method, "params": params}
        client.sendall((json.dumps(request) + "\n").encode())
        data = b""
        while not data.endswith(b"\n"):
            client.settimeout(max(deadline - time.monotonic(), 0.001))
            chunk = client.recv(65536)
            if not chunk:
                break
            data += chunk
    finally:
        client.close()
    reply = json.loads(data)
    return reply.get("result") if isinstance(reply, dict) else None


def pane_of(target, timeout=5):
    result = herdr(target, "pane.get", {"pane_id": target["pane"]}, timeout)
    return (result or {}).get("pane") or {}


def terminal_of(target, timeout=5):
    return pane_of(target, timeout).get("terminal_id")


def report(target, name, seq, timeout=5, settle=0):
    if not target.get("terminal"):
        return
    if target.get("pid") and not running(target["pid"], target.get("start")):
        return
    deadline = time.monotonic() + timeout
    left = lambda: max(deadline - time.monotonic(), 0.001)
    terminal = pane_of(target, left()).get("terminal_id")
    if terminal != target["terminal"]:
        if not terminal or not in_pane(target, left()):
            return
        target = {**target, "terminal": terminal}
    params = {"pane_id": target["pane"], "source": SOURCE, "agent": target["agent"], "seq": seq}
    if name:
        params["display_agent"] = f"{target['agent']}: {name}"
    else:
        params["clear_display_agent"] = True
    try:
        herdr(target, "pane.report_metadata", params, left())
    finally:
        pane = pane_of(target, left())
        moved = pane.get("terminal_id") != target["terminal"]
        if moved and pane.get("terminal_id") and in_pane(target, left()):
            report({**target, "terminal": pane["terminal_id"]}, name, seq, left())
        elif moved:
            herdr(target, "pane.report_metadata",
                  {"pane_id": target["pane"], "source": SOURCE, "agent": target["agent"],
                   "seq": target["seq"] + 1, "clear_display_agent": True}, left())
    end = time.monotonic() + settle
    while not moved and pane.get("agent") != target["agent"] and time.monotonic() < end:
        time.sleep(SETTLE_POLL)
        pane = pane_of(target, timeout)
        if pane.get("terminal_id") != target["terminal"]:
            return
        if target.get("pid") and not running(target["pid"], target.get("start")):
            return
        if pane.get("agent") == target["agent"]:
            herdr(target, "pane.report_metadata", params, timeout)


def show(hooks, name, early=False):
    for hook in hooks:
        target = hook["herdr"]
        try:
            report(target, name, target["seq"] - 1 if early else target["seq"],
                   settle=0 if early else SETTLE_SECONDS)
        except Exception:
            pass


def target_of(hook):
    target = hook.get("herdr") if isinstance(hook, dict) else None
    if isinstance(target, dict) and isinstance(target.get("pane"), str) \
            and isinstance(target.get("socket"), str) and type(target.get("seq")) is int:
        return target
    return None


def pane_key(hook):
    return hook["herdr"]["socket"], hook["herdr"]["pane"]


def queued(path, hook=None):
    hooks = load(path, [])
    hooks = [h for h in hooks if target_of(h)] if isinstance(hooks, list) else []
    newest = {}
    for h in hooks + ([hook] if hook else []):
        key = pane_key(h)
        if key not in newest or h["herdr"]["seq"] > newest[key]["herdr"]["seq"]:
            newest[key] = h
    return sorted(newest.values(), key=lambda h: h["herdr"]["seq"])


def update(agent, hook, session):
    """Refresh the session's name and show it, then again for every hook that came meanwhile."""
    if not hook["herdr"].get("terminal"):
        try:
            hook["herdr"]["terminal"] = terminal_of(hook["herdr"])
        except Exception:
            hook["herdr"]["terminal"] = None
    queue = locked(STATE / "sessions" / f"{session}.queue")
    run = locked(STATE / "sessions" / f"{session}.run")
    again = STATE / "sessions" / f"{session}.again"
    with queue:
        hooks = queued(again, hook)
        save(again, hooks)
        if not run.acquire(wait=False):
            return
    try:
        while True:
            try:
                refresh(agent, hooks, session)
            except Exception:
                pass
            done = {pane_key(h): h["herdr"]["seq"] for h in hooks}
            with queue:
                hooks = [h for h in queued(again) if h["herdr"]["seq"] > done.get(pane_key(h), -1)]
                if hooks:
                    save(again, hooks)
                else:
                    again.unlink(missing_ok=True)
                    run.release()
                    return
    finally:
        run.release()


def refresh(agent, hooks, session):
    path = session_file(session)
    st = load(path, {})
    if not isinstance(st, dict) or st.get("version") != STATE_VERSION:
        st = {"version": STATE_VERSION}
    try:
        transcript = hooks[-1].get("transcript_path")
        boxed = session.startswith(SANDBOX_DIR)
        root = hooks[-1].get("transcript_root")
        if boxed and st.get("transcript", transcript) != transcript:
            st = {"version": STATE_VERSION, "named_time": st.get("named_time", 0)}
        if isinstance(transcript, str) and transcript and (not boxed or isinstance(root, str)):
            st["transcript"] = transcript
            read_new(agent, transcript, st, root if boxed else None)
        reply = hooks[-1].get("last_assistant_message")
        reply = flat(reply)[:500] if isinstance(reply, str) else ""
        if reply:
            st["reply"] = reply
            st.setdefault("first_reply", reply)
        if agent == "codex":
            st["own"] = codex_own_title(session) or st.get("own")
        if st.get("prompts", 0) > st.get("named_at", 0) \
                and not (boxed and time.time() - st.get("named_time", 0) < SANDBOX_NAME_SECONDS):
            show(hooks, st.get("name"), early=True)
            st["name"] = generate(agent, st) or st.get("name")
            st["named_at"] = st.get("prompts", 0)
            st["named_time"] = time.time()
    finally:
        try:
            save(path, st)
        finally:
            show(hooks, st.get("name"))
    prune()


def spawn(mode, agent, raw):
    child = subprocess.Popen([sys.executable, __file__, mode, agent],
                             stdin=subprocess.PIPE, stdout=subprocess.DEVNULL,
                             stderr=subprocess.DEVNULL, start_new_session=True)
    child.stdin.write(raw.encode())
    child.stdin.close()


def mtime(path):
    try:
        return path.stat().st_mtime
    except FileNotFoundError:
        return None


def prune():
    now = time.time()
    for path in STATE.iterdir():
        if path.name in ("sessions", "panes", "seq", "seq.flock"):
            continue
        if path.name.startswith(SANDBOX_DIR) and path.is_dir() and not path.is_symlink():
            if (mtime(path) or now) < now - STATE_DAYS * 86400:
                shutil.rmtree(path, ignore_errors=True)
            continue
        for stray in (path.iterdir() if path.is_dir() else [path]):
            if (mtime(stray) or now) < now - STRAY_SECONDS:
                stray.unlink(missing_ok=True)
        if path.is_dir() and not any(path.iterdir()):
            path.rmdir()
    sessions = set()
    for path in (STATE / "sessions").iterdir():
        session, dot, rest = path.name.partition(".")
        if dot + rest in SESSION_FILES:
            sessions.add(session)
        elif (mtime(path) or now) < now - STRAY_SECONDS:
            path.unlink(missing_ok=True)
    for session in sessions:
        try:
            prune_session(session, now - STATE_DAYS * 86400)
        except OSError:
            pass
    for path in (STATE / "panes").iterdir() if (STATE / "panes").is_dir() else []:
        if not path.name.endswith((".json", ".json.flock")) \
                and (mtime(path) or now) < now - STRAY_SECONDS:
            path.unlink(missing_ok=True)
    for path in (STATE / "panes").glob("*.json") if (STATE / "panes").is_dir() else []:
        with locked(path):
            owner = load(path, {})
            if not isinstance(owner, dict) or type(owner.get("pid")) is not int \
                    or not running(owner["pid"], owner.get("start")):
                path.unlink(missing_ok=True)
                path.with_name(path.name + ".flock").unlink(missing_ok=True)


def prune_session(session, cutoff):
    base = STATE / "sessions"
    files = [base / (session + suffix) for suffix in SESSION_FILES]
    times = [t for t in map(mtime, files) if t is not None]
    if not times or max(times) >= cutoff:
        return
    queue = locked(base / f"{session}.queue")
    run = locked(base / f"{session}.run")
    with queue:
        if not run.acquire(wait=False):
            return
        try:
            if any((mtime(p) or 0) >= cutoff for p in files[:2]):
                return
            for path in files:
                path.unlink(missing_ok=True)
        finally:
            run.release()


def begin(mode, agent, hook, session, target):
    """Claim the pane, show the stored name for a start, and start the update."""
    hook["herdr"] = target
    if target["pid"] and not claim_pane(target, session):
        return
    try:
        target["terminal"] = terminal_of(target, 2)
        if mode == "start":
            st = load(session_file(session), {})
            known = isinstance(st, dict) and st.get("version") == STATE_VERSION
            report(target, st.get("name") if known else None, target["seq"] - 1, 2)
    except Exception:
        pass
    spawn("update", agent, json.dumps(hook, ensure_ascii=False))


def inside(path, root):
    try:
        return os.path.commonpath([str(path), str(root)]) == str(root)
    except ValueError:
        return False


def sandbox_of(pane, socket_path):
    """The agent-sandbox `docker run` in the pane: its pid, the hand-off folder
    agent-sandbox made for it under STATE, and the host session folders it
    mounts at their own paths."""
    result = herdr({"socket": socket_path}, "pane.process_info", {"pane_id": pane}, 5)
    processes = ((result or {}).get("process_info") or {}).get("foreground_processes") or []
    home, state = Path.home(), STATE.resolve()
    roots = [(home / ".claude" / "projects").resolve(), (home / ".codex" / "sessions").resolve()]
    for proc in processes:
        argv = proc.get("argv") if isinstance(proc, dict) else None
        if not isinstance(argv, list) or not argv or not all(isinstance(a, str) for a in argv) \
                or os.path.basename(argv[0]) != "docker" or "run" not in argv \
                or type(proc.get("pid")) is not int:
            continue
        handoff, mounts = None, []
        for flag, value in zip(argv, argv[1:]):
            if flag not in ("-v", "--volume"):
                continue
            source, dest = value.split(":")[:2] if value.count(":") in (1, 2) else ("", "")
            if not source.startswith("/"):
                continue
            real = Path(source).resolve()
            if real.parent == state and real.name.startswith(SANDBOX_DIR) and dest != source:
                handoff = real
            elif source == dest and any(inside(real, root) for root in roots):
                mounts.append(Path(os.path.normpath(source)))
        if handoff:
            return proc["pid"], handoff, mounts
    return None


def sandbox():
    """Herdr plugin event hook: name the session of the agent in the event
    pane's agent-sandbox container from the hand-off its hooks leave."""
    pane = os.environ.get("HERDR_PANE_ID")
    socket_path = os.environ.get("HERDR_SOCKET_PATH")
    if not pane or not socket_path:
        return
    found = sandbox_of(pane, socket_path)
    if not found:
        return
    pid, folder, mounts = found
    with os.fdopen(open_regular(folder / SANDBOX_HANDOFF, folder), "rb") as handle:
        left = json.loads(handle.read(65536))
    if not isinstance(left, dict) or left.get("agent") not in AGENTS \
            or not isinstance(left.get("transcript"), str):
        return
    agent, transcript = left["agent"], os.path.normpath(left["transcript"])
    root = next((mount for mount in mounts if inside(transcript, mount)), None)
    info = process(pid)
    if root is None or info is None:
        return
    os.close(open_regular(transcript, root))
    session = SANDBOX_DIR + hashlib.sha256(str(folder).encode()).hexdigest()[:32]
    target = {"pane": pane, "socket": socket_path, "seq": next_seq(3) + 1, "agent": agent,
              "pid": pid, "start": info[3], "session": session}
    begin("stop", agent, {"session_id": session, "transcript_path": transcript,
                          "transcript_root": str(root)}, session, target)


def main():
    mode, agent = (sys.argv[1:3] + ["", ""])[:2]
    if mode == "restore":
        restore()
        return
    if mode == "sandbox":
        sandbox()
        return
    hook = json.loads(sys.stdin.read() or "{}")
    if not isinstance(hook, dict) or agent not in AGENTS or hook.get("agent_id"):
        return
    session = hook.get("session_id")
    if not isinstance(session, str) or not SESSION_ID.fullmatch(session):
        return
    if mode == "update":
        if target_of(hook):
            update(agent, hook, session)
        return
    if mode not in ("start", "stop"):
        return
    pane = os.environ.get("HERDR_PANE_ID")
    socket_path = os.environ.get("HERDR_SOCKET_PATH")
    if os.environ.get("HERDR_ENV") != "1" or not pane or not socket_path:
        folder = os.environ.get("AGENT_SESSION_NAME_DIR")
        if os.environ.get("AGENT_SANDBOX") == "1" and folder and os.path.isdir(folder) \
                and isinstance(hook.get("transcript_path"), str) \
                and own_agent(agent, session) is not None:
            save(Path(folder) / SANDBOX_HANDOFF,
                 {"agent": agent, "transcript": hook["transcript_path"]})
        return
    seq = next_seq(3) + 1
    pid = own_agent(agent, session)
    if pid is None:
        return
    info = process(pid) if pid else None
    pid = pid if info else 0
    begin(mode, agent, hook, session,
          {"pane": pane, "socket": socket_path, "seq": seq, "agent": agent,
           "pid": pid, "start": info[3] if info else None, "session": session})


if __name__ == "__main__":
    try:
        main()
    except Exception:
        pass
