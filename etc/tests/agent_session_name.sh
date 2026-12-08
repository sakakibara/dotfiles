#!/usr/bin/env bash
# Run with: bash etc/tests/agent_session_name.sh   (from the repo root)
#
# The session-naming hook against a fake herdr server and fake claude and
# codex commands: that it writes only the display name of the agent in the
# pane its hook fired in, and nothing once that agent has exited, when it asks for
# a name, which names it sends back, that it asks only through the
# subscription login, that it neither sets nor follows the agent's title,
# that late reports lose to newer ones, that one update runs per session,
# that agents started by other agents stay out, and that it leaves Rex
# sessions to Rex.

set -uo pipefail

REPO_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
HOOK="$REPO_DIR/src/.agents/hooks/agent-session-name.py"
work="$(mktemp -d)"
trap 'pkill -f "$work/" 2>/dev/null; pkill -f "$HOOK " 2>/dev/null; rm -rf "$work"' EXIT
fails=0; passes=0

mkdir -p "$work/bin" "$work/agents"
# A herdr server on the socket $1, speaking herdr's protocol of one JSON
# request and reply per line. It keeps its panes in $FAKE_HERDR: each pane's
# terminal, tokens, and the last sequence number taken from each source. Like
# herdr, it drops a report whose sequence number is not above the last one from
# its source, and keeps the display name a report sets ("display") with the
# agent it is tied to ("label"). The agent herdr has detected in a pane is its
# "agent", or while it has none the agent of its last report; while the pane is
# "blocked", as herdr is after an agent exits until it detects the next,
# reports are dropped. A pane's "shell" and "procs" are the shell pid and the
# foreground processes process_info gives. While the file $FAKE_HERDR.failget exists, it removes the file and
# closes the next connection without a reply; while $FAKE_HERDR.slow exists, it
# sends each reply a byte at a time, a tenth of a second apart; and while
# $FAKE_HERDR.respawn exists, it removes the file and gives the pane a new
# terminal and shell just before it takes the next report, as a pane restarted
# then, or with $FAKE_HERDR.handoff a new terminal only, as a live handoff.
cat > "$work/bin/herdr-server" <<'EOF'
#!/usr/bin/env python3
import json, os, socket, sys, threading, time
path, state = sys.argv[1], os.environ["FAKE_HERDR"]
lock = threading.Lock()
def handle(conn):
    with conn:
        data = b""
        while not data.endswith(b"\n"):
            chunk = conn.recv(65536)
            if not chunk:
                return
            data += chunk
        req = json.loads(data)
        params = req.get("params") or {}
        if os.path.exists(state + ".failget"):
            os.unlink(state + ".failget")
            return
        with lock:
            with open(state + ".log", "a") as log:
                shown = "clear" if params.get("clear_display_agent") else params.get("display_agent", "")
                log.write(f'{path} {req["method"]} {params.get("pane_id", "")} {params.get("seq", "")} '
                          f'{params.get("agent", "")} {shown}\n')
            st = json.load(open(state))
            pane = st["panes"].get(params.get("pane_id"))
            reply = {"id": req["id"], "error": {"code": "pane_not_found"}}
            if pane is not None and req["method"] == "pane.get":
                reply = {"id": req["id"], "result": {"type": "pane_info", "pane": {
                    "pane_id": params["pane_id"], "terminal_id": pane["terminal"],
                    "agent": pane["agent"] if "agent" in pane else pane.get("label") or "claude",
                    "display_agent": pane.get("display")}}}
            elif pane is not None and req["method"] == "pane.process_info":
                reply = {"id": req["id"], "result": {"type": "pane_process_info", "process_info": {
                    "pane_id": params["pane_id"], "shell_pid": pane.get("shell"),
                    "foreground_processes": pane.get("procs", [])}}}
            elif pane is not None and req["method"] == "pane.report_metadata" and pane.get("blocked"):
                reply = {"id": req["id"], "result": {"type": "ok"}}
            elif pane is not None and req["method"] == "pane.report_metadata":
                for change in ("respawn", "handoff"):
                    if os.path.exists(f"{state}.{change}"):
                        os.unlink(f"{state}.{change}")
                        pane.update(terminal=pane["terminal"] + "-new", seqs={})
                        pane.pop("display", None)
                        if change == "respawn":
                            pane.pop("shell", None)
                source, seq = params["source"], params.get("seq")
                if seq is None or seq > pane["seqs"].get(source, -1):
                    if seq is not None:
                        pane["seqs"][source] = seq
                    if params.get("clear_display_agent"):
                        pane.pop("display", None)
                    elif params.get("display_agent"):
                        pane["display"] = params["display_agent"]
                    pane["label"] = params.get("agent")
                    json.dump(st, open(state, "w"))
                reply = {"id": req["id"], "result": {"type": "ok"}}
        out = (json.dumps(reply) + "\n").encode()
        if os.path.exists(state + ".slow"):
            for i in range(len(out)):
                conn.sendall(out[i:i + 1])
                time.sleep(0.1)
        else:
            conn.sendall(out)
server = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
server.bind(path)
server.listen(16)
while True:
    conn, _ = server.accept()
    threading.Thread(target=handle, args=(conn,), daemon=True).start()
EOF
# claude waits for the file $FAKE_GATE before naming and for $FAKE_AUTH_GATE
# before `auth status`, when those are set, and answers one `auth status`
# with something other than JSON while $FAKE_AUTH_BREAK exists.
cat > "$work/bin/claude" <<'EOF'
#!/bin/sh
echo "$*" >> "$FAKE_CLAUDE_LOG"
_wait() { i=0; while [ ! -e "$1" ] && [ $i -lt 200 ]; do sleep 0.1; i=$((i+1)); done; }
if [ "$1" = auth ]; then
  [ -n "${FAKE_AUTH_GATE:-}" ] && _wait "$FAKE_AUTH_GATE"
  if [ -n "${FAKE_AUTH_BREAK:-}" ] && [ -e "$FAKE_AUTH_BREAK" ]; then rm -f "$FAKE_AUTH_BREAK"; echo broken; exit 0; fi
  printf '{"loggedIn":true,"authMethod":"%s","apiProvider":"firstParty"}\n' "${FAKE_AUTH:-claude.ai}"
  exit 0
fi
[ -n "${FAKE_GATE:-}" ] && _wait "$FAKE_GATE"
[ -n "${ANTHROPIC_API_KEY:-}" ] && { echo "leaked API key" >&2; exit 3; }
case "$*" in
  *付け直して*) echo "${FAKE_RETRY_NAME:-$FAKE_NAME}" ;;
  *) echo "$FAKE_NAME" ;;
esac
EOF
# codex answers `login status` with the ChatGPT login, or an API key one
# when $FAKE_CODEX_AUTH is api, lists models, and for `exec` writes the name
# to the file after -o, logging its arguments and prompt, once the file
# $FAKE_GATE exists when that is set.
cat > "$work/bin/codex" <<'EOF'
#!/usr/bin/env python3
import json, os, sys, time
args = sys.argv[1:]
if args[:2] == ["login", "status"]:
    print("API key configured - sk-***\nAuthentication is checked when you send a request." if os.environ.get("FAKE_CODEX_AUTH") == "api"
          else "Logged in using ChatGPT", file=sys.stderr)
elif args[:2] == ["debug", "models"]:
    print(json.dumps({"models": [{"slug": "gpt-9-sol", "visibility": "list"}, {"slug": "gpt-8-luna", "visibility": "hide"},
                                 {"slug": "gpt-9-luna", "visibility": "list"}, {"slug": "gpt-8-luna", "visibility": "list"}]}))
elif args[:1] == ["exec"]:
    prompt = sys.stdin.read()
    with open(os.environ["FAKE_CODEX_LOG"], "a") as log:
        log.write(" ".join(args) + "\n" + prompt + "\n")
    if os.environ.get("OPENAI_API_KEY") or os.environ.get("CODEX_API_KEY"):
        sys.exit(3)
    for _ in range(200):
        if not os.environ.get("FAKE_GATE") or os.path.exists(os.environ["FAKE_GATE"]):
            break
        time.sleep(0.1)
    name = os.environ.get("FAKE_RETRY_NAME") or os.environ["FAKE_NAME"] if "付け直して" in prompt else os.environ["FAKE_NAME"]
    open(args[args.index("-o") + 1], "w").write(name + "\n")
else:
    sys.exit(1)
EOF
# Runs a command for at most 60s, so a hook that hangs fails its test.
cat > "$work/bin/bounded" <<'EOF'
#!/usr/bin/env python3
import subprocess, sys
try:
    sys.exit(subprocess.run(sys.argv[1:], timeout=60).returncode)
except subprocess.TimeoutExpired:
    print("timed out: " + " ".join(sys.argv[1:]), file=sys.stderr)
    sys.exit(124)
EOF
# Starts a command detached from this script's processes, as an agent in a
# herdr pane is, feeding it stdin.
cat > "$work/bin/detach" <<'EOF'
#!/usr/bin/env python3
import os, subprocess, sys
data = sys.stdin.buffer.read()
if os.fork():
    os.wait()
    sys.exit(0)
os.setsid()
child = subprocess.Popen(sys.argv[1:], stdin=subprocess.PIPE)
child.stdin.write(data)
child.stdin.close()
EOF
# Fake agent processes: python under an agent's or a runtime's name, running
# a script that runs the rest of its arguments, touches $DETACH_DONE when that
# returns, and then keeps running, as an agent does, until it is killed.
python_bin=$(python3 -c 'import os, sys; app = os.path.join(sys.base_prefix, "Resources/Python.app/Contents/MacOS/Python"); print(app if os.access(app, os.X_OK) else sys.executable)')
for name in claude codex node; do ln -s "$python_bin" "$work/agents/$name"; done
linger='subprocess.run(command)\nopen(os.environ["DETACH_DONE"], "a").close()\nwhile True:\n    time.sleep(3600)\n'
printf "import os, subprocess, sys, time\ncommand = sys.argv[1:]\n$linger" > "$work/agents/run.py"
cp "$work/agents/run.py" "$work/agents/codex.js"
printf "import os, subprocess, sys, time\ncommand = sys.argv[2:]\n$linger" > "$work/agents/npx-cli.js"
printf "import os, subprocess, sys, time\ncommand = sys.argv[sys.argv.index('--') + 1:]\n$linger" > "$work/agents/serve.py"
printf '"$@"\nexit $?\n' > "$work/agents/shell.sh"
# A long-running fake agent for one pane: it records its pid in $1.pid and
# runs each hook whose request file is named on the fifo $1 as its own child,
# the way an agent runs its hooks, touching the request's done file when that
# hook returns.
cat > "$work/agents/agent.py" <<'EOF'
import json, os, subprocess, sys, threading
fifo = sys.argv[1]
open(fifo + ".pid", "w").write(str(os.getpid()))
def handle(req):
    subprocess.run(req["argv"], input=req["stdin"].encode(), env=req["env"])
    open(req["done"], "w").close()
while True:
    with open(fifo) as requests:
        for line in requests:
            threading.Thread(target=handle, args=(json.load(open(line.strip())),)).start()
EOF
# ps, and on Linux each read of a process's /proc stat, takes half a second
# while $FAKE_PS_SLOW is set.
printf '#!/bin/sh\n[ -n "${FAKE_PS_SLOW:-}" ] && sleep 0.5\nexec /bin/ps "$@"\n' > "$work/bin/ps"
mkdir -p "$work/py"
cat > "$work/py/sitecustomize.py" <<'EOF'
import io, os, re, time
if os.environ.get("FAKE_PS_SLOW"):
    real_open = io.open
    def slow_open(file, *args, **kwargs):
        if re.fullmatch(r"/proc/\d+/stat", str(file)):
            time.sleep(0.5)
        return real_open(file, *args, **kwargs)
    io.open = slow_open
EOF
chmod +x "$work/bin/herdr-server" "$work/bin/codex" "$work/bin/claude" "$work/bin/bounded" "$work/bin/detach" "$work/bin/ps"

export PYTHONPATH="$work/py" PATH="$work/bin:$PATH" XDG_STATE_HOME="$work/state" CODEX_HOME="$work/codex"
unset REX_BLOCK REX_BIN_DIR REX_SESSION REX_SERVER HERDR_PANE_ID OPENAI_API_KEY CODEX_API_KEY
unset FAKE_PS_SLOW FAKE_GATE FAKE_AUTH_GATE FAKE_AUTH_BREAK FAKE_AUTH FAKE_CODEX_AUTH FAKE_RETRY_NAME
# herdr removes these from every new pane.
unset CODEX_THREAD_ID CLAUDECODE CLAUDE_CODE_CHILD_SESSION CLAUDE_CODE_SESSION_ID CLAUDE_CODE_MESSAGING_TOKEN
export HERDR_ENV=1 HERDR_SOCKET_PATH="$work/herdr.sock" FAKE_HERDR="$work/herdr.json"
export FAKE_CLAUDE_LOG="$work/claude.log" FAKE_CODEX_LOG="$work/codex.log" FAKE_NAME="meeting-deck"
STATE_DIR="$XDG_STATE_HOME/agent-session-name"
A="$work/agents"

_check() {
  if [[ "$2" == "$3" ]]; then printf '  ✓ %s\n' "$1"; passes=$((passes+1))
  else printf '  ✗ %s: expected [%s], got [%s]\n' "$1" "$3" "$2"; fails=$((fails+1)); fi
}
_section() { printf '\n%s\n' "$1"; }
# Wait, at most $3 tenths of a second (default 200), until command $1 prints $2.
_until() { for _ in $(seq "${3:-200}"); do [[ "$(eval "$1" 2>/dev/null)" == "$2" ]] && return 0; sleep 0.1; done; return 1; }
_count() { local f n=0; for f in "$1"/*; do [[ -e "$f" || -L "$f" ]] && [[ "${f##*/}" =~ $2 ]] && n=$((n+1)); done; echo "$n"; }
# The same, failing the test when it never does.
_wait() { _until "$2" "$3" "${4:-200}" || _check "$1" "$(eval "$2" 2>/dev/null)" "$3"; }
_idle() { _wait "hooks finished" 'pgrep -f "^[^ ]*[Pp]ython[^ ]* $HOOK (start|stop|end|update) " >/dev/null && echo busy' ""; }

# herdr world: panes w1:p1 and w1:p2 on terminals t1 and t2, with no tokens.
# Kill every fake agent, as a crash would, and wait for their watchers.
_kill_agents() {
  pkill -9 -f "$A/" 2>/dev/null
  _wait "agents ended" 'pgrep -f "$A/" >/dev/null && echo busy' ""
  rm -f "$work"/fifo.*
}
_world() {
  _kill_agents
  printf '{"panes":{"w1:p1":{"terminal":"t1","seqs":{}},"w1:p2":{"terminal":"t2","seqs":{}}}}' > "$FAKE_HERDR"
  rm -rf "$XDG_STATE_HOME" "$FAKE_CLAUDE_LOG" "$FAKE_CODEX_LOG" "$FAKE_HERDR.log" "$FAKE_HERDR.slow" "$FAKE_HERDR.failget" "$FAKE_HERDR.respawn" "$FAKE_HERDR.handoff" "$work"/gate* "$work"/done.*
}
_herdr_set() { python3 -c 'import json,sys; p=sys.argv[1]; d=json.load(open(p)); exec(sys.argv[2]); json.dump(d,open(p,"w"))' "$FAKE_HERDR" "$1"; }
_display() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["panes"][sys.argv[2]].get("display", ""))' "$FAKE_HERDR" "${1:-w1:p1}"; }
_topic() { _display "$@" | sed 's/^[a-z]*: //'; }
_label() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["panes"][sys.argv[2]].get("label") or "")' "$FAKE_HERDR" w1:p1; }
_seen() { python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["panes"][sys.argv[2]]["seqs"].get("agent-session-name", ""))' "$FAKE_HERDR" "${1:-w1:p1}"; }
_calls() { if [[ -f "$FAKE_CLAUDE_LOG" ]]; then grep -c '^-p ' "$FAKE_CLAUDE_LOG" || true; else echo 0; fi; }
_now() { python3 -c 'import time; print(time.time_ns() // 1000)'; }
_codex_calls() { if [[ -f "$FAKE_CODEX_LOG" ]]; then grep -c '^exec ' "$FAKE_CODEX_LOG" || true; else echo 0; fi; }
_world
for sock in herdr inner second; do "$work/bin/herdr-server" "$work/$sock.sock" & done
for sock in herdr inner second; do _until 'ls "$work/$sock.sock"' "$work/$sock.sock"; done

# A Claude transcript with $2 user prompts.
_transcript() {
  python3 - "$1" "$2" <<'EOF'
import json, sys
path, count = sys.argv[1], int(sys.argv[2])
dumps = lambda entry: json.dumps(entry, ensure_ascii=False, separators=(",", ":"))
with open(path, "a") as f:
    f.write(dumps({"type": "ai-title", "aiTitle": "最初の依頼の要約"}) + "\n")
    for i in range(count):
        f.write(dumps({"type": "user", "message": {"content": f"依頼{i}"}}) + "\n")
        f.write(dumps({"type": "assistant", "message": {"content": [{"type": "text", "text": "返答"}]}}) + "\n")
EOF
}
# A title Claude writes into the transcript, as after a /rename.
_echo() { printf '{"type":"custom-title","customTitle":"%s"}\n{"type":"agent-name","agentName":"%s"}\n' "$2" "$2" >> "$1"; }
_input() {  # session transcript [last reply]
  printf '{"session_id":"%s","transcript_path":"%s","cwd":"/x/desk","last_assistant_message":"%s"}' "$1" "$2" "${3:-}"
}
# The update a hook starts, run in the foreground: agent session transcript
# pane [last reply [seq [socket]]].
_update() {
  python3 -c 'import json,sys; h=json.loads(sys.argv[1]); h["herdr"]={"pane":sys.argv[2],"socket":sys.argv[4],"seq":int(sys.argv[3]),"agent":sys.argv[5]}; print(json.dumps(h))' \
    "$(_input "$2" "$3" "${5:-}")" "$4" "${6:-$(_now)}" "${7:-$HERDR_SOCKET_PATH}" "$1" | bounded python3 "$HOOK" update "$1"
}
# A hook fired by an agent in a herdr pane: mode agent session transcript pane
# [last reply], run under the agent processes in $CHAIN (default: the agent).
_fire() {
  local flag fifo="$work/fifo.$5"
  flag="$(mktemp "$work/done.XXXXXX")"; rm -f "$flag"
  if [[ -n "${CHAIN:-}" ]]; then
    _input "$3" "$4" "${6:-}" | DETACH_DONE="$flag" HERDR_PANE_ID="$5" bounded detach $CHAIN python3 "$HOOK" "$1" "$2"
  else
    if [[ "$(cat "$fifo.kind" 2>/dev/null)" != "$2" ]] || ! kill -0 "$(cat "$fifo.pid" 2>/dev/null)" 2>/dev/null; then
      [[ -f "$fifo.pid" ]] && kill -9 "$(cat "$fifo.pid")" 2>/dev/null
      rm -f "$fifo" "$fifo.pid"; mkfifo "$fifo"; echo "$2" > "$fifo.kind"
      detach "$A/$2" "$A/agent.py" "$fifo" </dev/null
      _wait "the agent started" 'ls "$fifo.pid"' "$fifo.pid"
    fi
    HERDR_PANE_ID="$5" python3 -c 'import json, os, sys; json.dump({"argv": sys.argv[1:5], "stdin": sys.argv[5], "done": sys.argv[6], "env": dict(os.environ)}, open(sys.argv[6] + ".req", "w"))' \
      python3 "$HOOK" "$1" "$2" "$(_input "$3" "$4" "${6:-}")" "$flag"
    echo "$flag.req" > "$fifo"
  fi
  _wait "the hook returned" 'ls "$flag"' "$flag"
}
_agent() { cat "$work/fifo.${1:-w1:p1}.pid"; }

_state() { python3 -c 'import json,os,sys; p=sys.argv[1]; print((json.load(open(p)) if os.path.exists(p) else {}).get(sys.argv[2], ""))' "$STATE_DIR/sessions/$1.json" "$2"; }
_oldstate() { mkdir -p "$STATE_DIR/sessions"; printf '%s' "$2" > "$STATE_DIR/sessions/$1.json"; }
_age() { python3 -c 'import os,sys,time; t=time.time()-float(sys.argv[1]); [os.utime(p,(t,t)) for p in sys.argv[2:]]' "$@"; }
t="$work/a.jsonl"; tb="$work/b.jsonl"

_section "shows the topic in the pane once the turn ends"
_world; rm -f "$t"; _transcript "$t" 1
_update claude sa "$t" w1:p1
_check "generated name" "$(_topic)" "meeting-deck"
_check "one generation" "$(_calls)" "1"
_check "not in the other pane" "$(_topic w1:p2)" ""
_check "as the agent's display name, tied to the agent" "$(_display),$(_label)" "claude: meeting-deck,claude"
_check "nothing but pane lookups and metadata reports" "$(awk '{print $2}' "$FAKE_HERDR.log" | sort -u | tr '\n' ,)" "pane.get,pane.report_metadata,"

_section "names from the Stop hook, in the background"
_world; rm -f "$t"; _transcript "$t" 1
SECONDS=0; FAKE_GATE="$work/gate" _fire stop claude sa "$t" w1:p1; took=$SECONDS
_check "returns before the name is made" "$(( took < 10 ))" "1"
_check "not named yet" "$(_topic)" ""
touch "$work/gate"; _wait "named once the update ends" _topic meeting-deck; _idle

_section "shows nothing it could not generate"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_AUTH=api_key _update claude sa "$t" w1:p1
_check "no fallback when generation is unavailable" "$(_topic)" ""
_world; rm -f "$t"; _transcript "$t" 1
FAKE_NAME="one-two-three-four-five" _update claude sa "$t" w1:p1
_check "three tries" "$(_calls)" "3"
_check "no fallback when generation fails" "$(_topic)" ""
FAKE_NAME="one-two-three-four-five" _update claude sa "$t" w1:p1
_check "not retried without a new prompt" "$(_calls)" "3"

_section "asks again after each turn with a new prompt, keeping the current name in view"
_world; rm -f "$t"; _transcript "$t" 1
_update claude sa "$t" w1:p1
_update claude sa "$t" w1:p1
_check "not without a new prompt" "$(_calls)" "1"
_transcript "$t" 1; _update claude sa "$t" w1:p1
_check "after a new prompt" "$(_calls)" "2"
_check "current name sent" "$(grep -c '今の名前: meeting-deck' "$FAKE_CLAUDE_LOG")" "1"
_transcript "$t" 1; FAKE_NAME="minutes-cleanup" _update claude sa "$t" w1:p1
_check "follows a new topic" "$(_topic)" "minutes-cleanup"

_section "sends back a name not in Rex's form"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_NAME="資料確認" FAKE_RETRY_NAME="Meeting-Deck" _update claude sa "$t" w1:p1
_check "retried, then lowercased" "$(_topic)" "meeting-deck"

_section "names from the reply the Stop hook passes and the agent's own title"
_world; rm -f "$t"; _transcript "$t" 1
_update claude sa "$t" w1:p1 "HashPortの商談状況をまとめました"
_check "first reply sent" "$(grep -A1 'AIの最初の返答' "$FAKE_CLAUDE_LOG" | grep -c 'HashPortの商談状況をまとめました')" "1"
_check "own title sent" "$(grep -c 'AIが会話の最初に付けた題.*最初の依頼の要約' "$FAKE_CLAUDE_LOG")" "1"

_section "uses only the subscription login"
_world; rm -f "$t"; _transcript "$t" 1
ANTHROPIC_API_KEY=sk-test _update claude sa "$t" w1:p1
_check "API key not passed on" "$(_topic)" "meeting-deck"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_AUTH=api_key _update claude sa "$t" w1:p1
_check "no generation without it" "$(_calls)" "0"

_section "does not follow the agent's own title"
_world; rm -f "$t"; _transcript "$t" 1; _echo "$t" "自分で付けた"
_update claude sa "$t" w1:p1
_check "named from the conversation after a /rename" "$(_topic)" "meeting-deck"
_transcript "$t" 1; _echo "$t" "自分で付けた"; FAKE_NAME="minutes-cleanup" _update claude sa "$t" w1:p1
_check "and follows the topic" "$(_topic)" "minutes-cleanup"

_section "starts each conversation with its own topic"
_world; rm -f "$t"; _transcript "$t" 1; _update claude sa "$t" w1:p1
rm -f "$tb"; _fire start claude sb "$tb" w1:p1; _idle
_check "the conversation /clear starts clears the old topic" "$(_topic)" ""
_check "without asking for a name" "$(_calls)" "1"
_transcript "$tb" 1; FAKE_NAME="minutes-cleanup" _update claude sb "$tb" w1:p1
_check "and shows its own once named" "$(_topic)" "minutes-cleanup"
_fire start claude sa "$t" w1:p1; _idle
_check "a resumed conversation shows its name at once" "$(_topic)" "meeting-deck"
_check "again without asking" "$(_calls)" "2"
_herdr_set 'd["panes"]["w1:p2"]["display"]="claude: left-behind"'
_fire start codex sx "$work/none.jsonl" w1:p2; _idle
_check "a new agent clears the topic of the one before" "$(_topic w1:p2)" ""

_section "shows what it has before it asks, even when asking fails"
_world; rm -f "$t"; _transcript "$t" 1; _update claude sa "$t" w1:p1
_herdr_set 'd["panes"]["w1:p1"]["display"]="claude: left-behind"'
_transcript "$t" 1
FAKE_GATE="$work/gate" FAKE_NAME="minutes-cleanup" _fire start claude sa "$t" w1:p1
_wait "a resumed conversation shows its name while a new one is made" _topic meeting-deck
touch "$work/gate"; _wait "then the new name" _topic minutes-cleanup; _idle
_world; rm -f "$t"; _transcript "$t" 1; touch "$work/break"
_herdr_set 'd["panes"]["w1:p1"]["display"]="claude: left-behind"'
FAKE_AUTH_BREAK="$work/break" _fire start claude sa "$t" w1:p1; _idle
_check "the topic of the agent before is cleared" "$(_topic)" ""
_update claude sa "$t" w1:p1
_check "and a failed call is tried again on the next hook" "$(_topic)" "meeting-deck"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_AUTH=api_key _update claude sa "$t" w1:p1; _update claude sa "$t" w1:p1
_check "but not a missing login" "$(grep -c '^auth' "$FAKE_CLAUDE_LOG")" "1"
_world; rm -f "$t"; _transcript "$t" 1; _update claude sa "$t" w1:p1; _transcript "$t" 1
_herdr_set 'd["panes"]["w1:p2"]["display"]="claude: left-behind"'
FAKE_GATE="$work/gate" _update claude sa "$t" w1:p1 & first=$!
_wait "the pass asks" _calls 2
_fire start claude sa "$t" w1:p2
_check "a start shows the name before it returns, even while a pass is asking" "$(_topic w1:p2)" "meeting-deck"
touch "$work/gate"; wait "$first"; _idle
chmod 000 "$t"; _herdr_set 'd["panes"]["w1:p1"]["display"]="claude: left-behind"'
_update claude sa "$t" w1:p1; chmod 644 "$t"
_check "a pass that fails still shows the name" "$(_topic)" "meeting-deck"
_world; rm -f "$t"; _transcript "$t" 1; chmod 000 "$t"
_herdr_set 'd["panes"]["w1:p1"]["display"]="claude: left-behind"'
_fire start claude sa "$t" w1:p1; _idle; chmod 644 "$t"
_check "and a start whose pass fails still clears" "$(_topic)" ""
_world; rm -f "$t"; _transcript "$t" 1; touch "$FAKE_HERDR.failget"
_fire stop claude sa "$t" w1:p1; _idle
_check "a pane lookup that fails when the hook fires is made again" "$(_topic)" "meeting-deck"
_world; rm -f "$t"; _transcript "$t" 1; touch "$FAKE_HERDR.slow"
SECONDS=0; _fire start claude sa "$t" w1:p1; took=$SECONDS; rm -f "$FAKE_HERDR.slow"; _idle
_check "a herdr that answers slowly holds a start for at most its limit" "$(( took < 6 ))" "1"

_section "reads past transcript lines it does not understand"
_world; rm -f "$t"; printf '%s\n' '{"type":"user","message":"oops"}' '["x"]' '{"type":"assistant","message":{"content":[1]}}' > "$t"
printf '%s\n' '{"type":"response_item","payload":"oops"}' '{"type":"response_item","payload":{"type":"message","role":"user","content":["x"]}}' >> "$t"
_transcript "$t" 1; _update claude sa "$t" w1:p1
_check "claude" "$(_topic)" "meeting-deck"
_world; _update codex sa "$t" w1:p1
_check "codex" "$(_state sa offset)" "$(wc -c < "$t" | tr -d ' ')"

_section "keeps the newer topic over a late report from before"
_world; rm -f "$t" "$tb"; _transcript "$t" 1
early=$(_now)
FAKE_GATE="$work/gate" FAKE_NAME="old-topic" _update claude sa "$t" w1:p1 "" "$early" & first=$!
_wait "the first update asks" _calls 1
_fire start claude sb "$tb" w1:p1; _idle
touch "$work/gate"; wait "$first"
_check "the late report dropped" "$(_topic)" ""
_transcript "$tb" 1; FAKE_NAME="new-topic" _update claude sb "$tb" w1:p1
_check "the later conversation's name" "$(_topic)" "new-topic"
_world; rm -f "$t"; _transcript "$t" 1
_fire stop claude sa "$t" w1:p1; _idle
rm -rf "$STATE_DIR"; _transcript "$t" 1
FAKE_NAME="minutes-cleanup" _fire stop claude sa "$t" w1:p1; _idle
_check "reports go on after the state is lost" "$(_topic)" "minutes-cleanup"
_world; rm -f "$t" "$tb"; _transcript "$t" 1
FAKE_PS_SLOW=1 _fire stop claude sa "$t" w1:p1 & first=$!
_wait "the Stop is looking at its processes" 'pgrep -f "^[^ ]*[Pp]ython[^ ]* $HOOK stop " >/dev/null && echo yes' yes
_fire start claude sb "$tb" w1:p1; wait "$first"; _idle
_check "a hook is ordered by when it fired" "$(_topic)" ""

_section "reports only to the pane its hook fired in, while it holds the same terminal"
_world; rm -f "$t" "$tb"; _transcript "$t" 1; _transcript "$tb" 1
_update claude sa "$t" w1:p1
FAKE_NAME="other-deck" _update claude sb "$tb" w1:p2
_check "each pane its own topic" "$(_topic),$(_topic w1:p2)" "meeting-deck,other-deck"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_GATE="$work/gate" _update claude sa "$t" w1:p1 & first=$!
_wait "the update asks" _calls 1
_herdr_set 'd["panes"]["w1:p1"]["terminal"]="t9"'
touch "$work/gate"; wait "$first"
_check "nothing for a pane whose terminal changed" "$(_topic)" ""
_world; rm -f "$t"; _transcript "$t" 1
HERDR_SOCKET_PATH="$work/inner.sock" _fire stop claude sa "$t" w1:p1; _idle
_check "through the herdr the hook fired in" "$(grep -c "^$work/inner.sock pane.report_metadata" "$FAKE_HERDR.log"),$(grep -c "pane.report_metadata" "$FAKE_HERDR.log")" "2,2"
_check "named there" "$(_topic)" "meeting-deck"

_section "runs once more for hooks that come while it names, for each of their panes"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_GATE="$work/gate" _update claude sa "$t" w1:p1 & first=$!
_wait "the update asks" _calls 1
_transcript "$t" 1
late=$(_now); _update claude sa "$t" w1:p2 "" "$late" "$work/second.sock"
_update claude sa "$t" w1:p2 "" "$((late - 5))" "$work/second.sock"
_check "the later hooks leave it to the running update" "$(_calls)" "1"
touch "$work/gate"; wait "$first"
_check "named again for the later prompt" "$(_calls)" "2"
_check "every prompt read" "$(_state sa named_at)" "2"
_check "the first pane named" "$(_topic)" "meeting-deck"
_check "the second pane named" "$(_topic w1:p2)" "meeting-deck"
_check "with the newest hook for that pane" "$(_seen w1:p2),$(grep -c "pane.report_metadata w1:p2" "$FAKE_HERDR.log"),$(grep -c "^$work/second.sock pane.report_metadata w1:p2" "$FAKE_HERDR.log")" "$late,2,2"
_check "nothing left queued" "$(_count "$STATE_DIR/sessions" '^sa\.again$')" "0"
_update claude sa "$t" w1:p1; _transcript "$t" 1; _update claude sa "$t" w1:p1
_check "the session free again" "$(_calls)" "3"

_section "runs a queued hook even when the running pass fails"
_check "a pass that raises" "$(bounded python3 - "$HOOK" "$work/unit" <<'EOF'
import importlib.util, json, sys
from pathlib import Path
spec = importlib.util.spec_from_file_location("hook", sys.argv[1])
hook = importlib.util.module_from_spec(spec); spec.loader.exec_module(hook)
hook.STATE = Path(sys.argv[2])
passes = []
def refresh(agent, hooks, session):
    passes.append([h["herdr"]["pane"] for h in hooks])
    if len(passes) == 1:
        later = {"session_id": "su", "herdr": {"pane": "w1:p2", "socket": "s", "seq": 9, "agent": "claude"}}
        hook.save(hook.STATE / "sessions" / "su.again", hook.queued(hook.STATE / "sessions" / "su.again", later))
        raise RuntimeError("pass failed")
hook.refresh = refresh
hook.update("claude", {"session_id": "su", "herdr": {"pane": "w1:p1", "socket": "s", "seq": 5, "agent": "claude"}}, "su")
print(json.dumps(passes))
EOF
)" '[["w1:p1"], ["w1:p2"]]'

_world; rm -f "$t"; _transcript "$t" 1; touch "$work/break"
FAKE_AUTH_GATE="$work/gate" FAKE_AUTH_BREAK="$work/break" _update claude sa "$t" w1:p1 & first=$!
_wait "the update checks the login" 'grep -c "^auth" "$FAKE_CLAUDE_LOG"' 1
_transcript "$t" 1; _update claude sa "$t" w1:p1
touch "$work/gate"; wait "$first"
_check "named by the queued hook" "$(_topic)" "meeting-deck"

_section "keeps the hooks an update that died left queued, but not their replies"
_world; rm -f "$t"; _transcript "$t" 1; mkdir -p "$STATE_DIR/sessions"
python3 -c 'import json,sys; h=json.loads(sys.argv[1]); h["herdr"]={"pane":"w1:p2","socket":sys.argv[2],"seq":5,"terminal":"t2","agent":"claude"}; print(json.dumps([h]))' \
  "$(_input sa "$t" "古い返答")" "$HERDR_SOCKET_PATH" > "$STATE_DIR/sessions/sa.again"
_update claude sa "$t" w1:p1
_check "one generation" "$(_calls)" "1"
_check "its pane named" "$(_topic w1:p2)" "meeting-deck"
_check "its reply not used" "$(_state sa reply)" "返答"

_section "takes over from an update that died, with the hooks it had"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_AUTH_GATE="$work/gate" _update claude sa "$t" w1:p2 & first=$!
_wait "the update checks the login" 'grep -c "^auth" "$FAKE_CLAUDE_LOG"' 1
pkill -9 -f "$HOOK update"; pkill -f "$work/bin/claude"; wait "$first" 2>/dev/null
_update claude sa "$t" w1:p1
_check "named" "$(_topic)" "meeting-deck"
_check "and the pane of the hook it had" "$(_topic w1:p2)" "meeting-deck"

_section "skips queued hooks it cannot read"
_world; rm -f "$t"; _transcript "$t" 1; mkdir -p "$STATE_DIR/sessions"
printf '[{"herdr":{"pane":["w1:p2"],"socket":"s","seq":5}},{"herdr":{"pane":"w1:p2","socket":"s","seq":"5"}},{"session_id":"sa"},3]' > "$STATE_DIR/sessions/sa.again"
_update claude sa "$t" w1:p1
_check "named" "$(_topic)" "meeting-deck"
_check "nothing left queued" "$(_count "$STATE_DIR/sessions" '^sa\.again$')" "0"

_section "names again after the transcript shrank"
_world; rm -f "$t"; _transcript "$t" 5; _update claude sa "$t" w1:p1
rm -f "$t"; _transcript "$t" 1; FAKE_NAME="minutes-cleanup" _update claude sa "$t" w1:p1
_check "generated for the new transcript" "$(_topic)" "minutes-cleanup"

_section "names Codex sessions with Codex, using the thread name only as context"
_world; mkdir -p "$CODEX_HOME"; tc="$work/c.jsonl"
printf '%s\n' '"sc"' '{"id":"sc","thread_name":"スレッドの名前"}' > "$CODEX_HOME/session_index.jsonl"
printf '%s\n' '{"type":"response_item","payload":{"type":"message","role":"user","content":[{"type":"input_text","text":"# AGENTS.md instructions"}]}}' \
  '{"type":"response_item","payload":{"type":"message","role":"user","content":[{"type":"input_text","text":"依頼"}]}}' > "$tc"
_fire stop codex sc "$tc" w1:p1; _idle
_check "codex topic" "$(_display),$(_label)" "codex: meeting-deck,codex"
_check "codex prompts counted" "$(_state sc prompts)" "1"
_check "thread name sent" "$(grep -c 'AIが会話の最初に付けた題.*スレッドの名前' "$FAKE_CODEX_LOG")" "1"
_check "asked Codex, not Claude" "$(_codex_calls),$(_calls)" "1,0"
_check "with its newest listed fast model" "$(grep -c -- '-m gpt-9-luna' "$FAKE_CODEX_LOG")" "1"
_check "with no hooks and no saved session" "$(grep -c -- '--ephemeral .*--disable hooks' "$FAKE_CODEX_LOG")" "1"
_world; rm -f "$t"; _transcript "$t" 1; _update claude sa "$t" w1:p1
_check "and Claude sessions with Claude" "$(_codex_calls),$(_calls)" "0,1"
_world; OPENAI_API_KEY=sk-test CODEX_API_KEY=sk-test _update codex sc "$tc" w1:p1
_check "API keys not passed on" "$(_topic)" "meeting-deck"
_world; FAKE_CODEX_AUTH=api _update codex sc "$tc" w1:p1
_check "no generation without the ChatGPT login" "$(_codex_calls)" "0"
_check "thread name never shown" "$(_topic)" ""
_world; FAKE_NAME="資料確認" FAKE_RETRY_NAME="Meeting-Deck" _update codex sc "$tc" w1:p1
_check "retried, then lowercased" "$(_topic),$(_codex_calls)" "meeting-deck,2"

_section "leaves agents another agent started alone"
_world; rm -f "$t"; _transcript "$t" 1
CHAIN="$A/claude $A/run.py bash $A/shell.sh $A/claude $A/run.py" _fire stop claude sa "$t" w1:p1; _idle
CHAIN="$A/codex $A/run.py bash $A/shell.sh $A/claude $A/run.py" _fire start claude sa "$t" w1:p1; _idle
_check "no herdr call" "$(cat "$FAKE_HERDR.log" 2>/dev/null)" ""
_check "no state" "$(_count "$STATE_DIR/sessions" '^sa')" "0"
CHAIN="$A/codex $A/run.py $A/claude $A/run.py" _fire stop claude sa "$t" w1:p1; _idle
_check "even one whose shell handed its process over" "$(cat "$FAKE_HERDR.log" 2>/dev/null)" ""
CODEX_THREAD_ID=sx _fire stop claude sa "$t" w1:p1; _idle
CODEX_THREAD_ID=sx _fire stop codex sn "$tc" w1:p1; _idle
CLAUDE_CODE_SESSION_ID=sx _fire stop codex sn "$tc" w1:p1; _idle
_check "or one the variables of an outer agent tell apart" "$(cat "$FAKE_HERDR.log" 2>/dev/null)" ""
CHAIN="$A/node $A/codex.js $A/codex $A/run.py" _fire stop codex sn "$tc" w1:p1; _idle
_check "but counts an agent and its own launcher once" "$(_topic)" "meeting-deck"
_world
CHAIN="$A/node $A/npx-cli.js @openai/codex bash $A/shell.sh $A/node $A/codex.js $A/codex $A/run.py" _fire stop codex sn "$tc" w1:p1; _idle
_check "and a package runner as no agent" "$(_topic)" "meeting-deck"
_world
CHAIN="$A/node $A/npx-cli.js /opt/lib/node_modules/@anthropic-ai/claude-code/cli.js bash $A/shell.sh $A/codex $A/run.py" _fire stop codex sn "$tc" w1:p1; _idle
_check "nor a node process that only mentions an agent's package" "$(_topic)" "meeting-deck"
_world; CODEX_THREAD_ID=sn _fire stop codex sn "$tc" w1:p1; _idle
_check "nor the variable a Codex sets for its own hooks" "$(_topic)" "meeting-deck"
_world
CHAIN="$A/codex $A/serve.py app-server --listen unix:// --managed-daemon --" _fire stop codex sn "$tc" w1:p1; _idle
_check "and skips Codex sessions its shared app server hosts" "$(cat "$FAKE_HERDR.log" 2>/dev/null)" ""

_section "does nothing outside herdr"
_world; rm -f "$t"; _transcript "$t" 1
HERDR_ENV='' _fire stop claude sa "$t" w1:p1
HERDR_ENV='' _fire start claude sa "$t" w1:p1; _idle
_check "no herdr call" "$(cat "$FAKE_HERDR.log" 2>/dev/null)" ""
_check "no generation" "$(_calls)" "0"
_check "no state" "$(_count "$STATE_DIR/sessions" '^sa')" "0"

_section "leaves Rex sessions to Rex, and names herdr inside Rex"
_world; rm -f "$t"; _transcript "$t" 1
REX_BLOCK=block:x HERDR_ENV='' _fire stop claude sr "$t" w1:p1; _idle
_check "no herdr call" "$(cat "$FAKE_HERDR.log" 2>/dev/null)" ""
REX_BLOCK=block:x _fire stop claude sr "$t" w1:p1; _idle
_check "herdr topic" "$(_topic)" "meeting-deck"

_section "leaves a pane to the agent running in it"
_world; rm -f "$t"; _transcript "$t" 1
_fire stop claude sa "$t" w1:p1; _idle
FAKE_NAME="other-deck" CHAIN="$A/claude $A/run.py" _fire stop claude sb "$t" w1:p1; _idle
_check "a second agent in the pane, as one detached from it, is skipped" "$(_topic),$(grep -c 'other-deck' "$FAKE_HERDR.log")" "meeting-deck,0"
kill -STOP "$(_agent)"
FAKE_NAME="other-deck" CHAIN="$A/claude $A/run.py" _fire stop claude sc "$t" w1:p1; _idle
_check "but not while the pane's agent is suspended" "$(_topic)" "other-deck"
kill -CONT "$(_agent)"; _kill_agents
_fire stop claude sa "$t" w1:p1; _idle
_check "and the pane is taken back once the agent there has exited" "$(_topic)" "meeting-deck"
_world; rm -f "$t"; _transcript "$t" 1; sleep 600 & sleeper=$!; mkdir -p "$STATE_DIR/panes"
printf '{"pid": %s, "start": "long ago", "session": "sx", "agent": "claude"}' "$sleeper" \
  > "$STATE_DIR/panes/$(printf '%s' "$HERDR_SOCKET_PATH" | python3 -c 'import hashlib,sys; print(hashlib.sha256(sys.stdin.read().encode()).hexdigest()[:16])')-w1:p1.json"
_fire stop claude sa "$t" w1:p1; _idle
_check "a process that took the pid of the pane's agent does not hold the pane" "$(_topic)" "meeting-deck"
kill "$sleeper"; wait "$sleeper" 2>/dev/null
_check "a running process is told from one that took its pid, in any locale" "$(bounded python3 - "$HOOK" <<'EOF'
import importlib.util, os, sys
spec = importlib.util.spec_from_file_location("hook", sys.argv[1])
hook = importlib.util.module_from_spec(spec); spec.loader.exec_module(hook)
start = hook.process(os.getpid())[3]
os.environ.update(TZ="Asia/Tokyo", LC_ALL="ja_JP.UTF-8", LANG="ja_JP.UTF-8")
print(hook.running(os.getpid(), start), hook.running(os.getpid(), start + "x"))
EOF
)" "True False"

_section "shows the names again when herdr restores its panes"
_world; rm -f "$t"; _transcript "$t" 1
_fire stop claude sa "$t" w1:p1; _idle
FAKE_NAME="other-deck" _fire stop codex sb "$tc" w1:p2; _idle
_herdr_set 'd["panes"]["w1:p1"]["terminal"]="t8"; d["panes"]["w1:p2"]["terminal"]="t9"; [(p.pop("display", None), p.update(seqs={})) for p in d["panes"].values()]; d["panes"]["w1:p1"]["shell"]='"$(_agent)"'; d["panes"]["w1:p2"]["shell"]='"$(_agent w1:p2)"
kill -9 "$(_agent w1:p2)"; _wait "the codex agent ended" 'kill -0 '"$(_agent w1:p2)"' 2>/dev/null && echo alive' ""
HERDR_SOCKET_PATH="$work/inner.sock" bounded python3 "$HOOK" restore
_check "not for another herdr" "$(_topic),$(grep -c "^$work/inner.sock " "$FAKE_HERDR.log")" ",0"
bounded python3 "$HOOK" restore
_check "for each agent that still runs" "$(_display)" "claude: meeting-deck"
_check "but not for one that has exited" "$(_display w1:p2)" ""
_update claude sa "$t" w1:p1
_herdr_set 'd["panes"]["w1:p1"].update(terminal="t7", shell=1, seqs={}); d["panes"]["w1:p1"].pop("display", None)'
bounded python3 "$HOOK" restore
_check "nor for one whose pane's shell does not run it" "$(_display)" ""
_check "and drops the record of the pane whose agent has exited" "$(_count "$STATE_DIR/panes" 'w1:p2.json$')" "0"

_section "clears a report that reached a terminal started in the pane just before it"
_world; rm -f "$t"; _transcript "$t" 1; touch "$FAKE_HERDR.respawn"
_update claude sa "$t" w1:p1
_check "cleared" "$(_topic),$(grep -c 'pane.report_metadata w1:p1 .* clear$' "$FAKE_HERDR.log")" ",2"
_update claude sa "$t" w1:p1; touch "$FAKE_HERDR.respawn"; _update claude sa "$t" w1:p1
_check "even when it was the last report of its hook" "$(_topic)" ""

_section "follows the pane to the terminal a live handoff gives it"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_GATE="$work/gate" _fire stop claude sa "$t" w1:p1
_wait "the update asks" _calls 1
_herdr_set 'd["panes"]["w1:p1"].update(terminal="t8", shell='"$(_agent)"', seqs={}); d["panes"]["w1:p1"].pop("display", None)'
bounded python3 "$HOOK" restore
touch "$work/gate"; _idle
_check "the name made meanwhile is shown there" "$(_display)" "claude: meeting-deck"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_GATE="$work/gate" _fire stop claude sa "$t" w1:p1
_wait "the update asks" _calls 1
_herdr_set 'd["panes"]["w1:p1"].update(terminal="t8", shell=1, seqs={}); d["panes"]["w1:p1"].pop("display", None)'
touch "$work/gate"; _idle
_check "but not to a terminal whose shell does not run the agent" "$(_display)" ""
_world; rm -f "$t" "$tb"; _transcript "$t" 1
FAKE_GATE="$work/gate" _fire stop claude sa "$t" w1:p1
_wait "the update asks" _calls 1
FAKE_NAME="other-deck" _fire start claude sb "$tb" w1:p1
_herdr_set 'd["panes"]["w1:p1"].update(terminal="t8", shell='"$(_agent)"', seqs={}); d["panes"]["w1:p1"].pop("display", None)'
touch "$work/gate"; _idle
_check "nor once a later session holds the pane" "$(_display)" ""
_world; rm -f "$t"; _transcript "$t" 1
_fire start claude sa "$t" w1:p1; _idle; _transcript "$t" 1
_herdr_set 'd["panes"]["w1:p1"]["shell"]='"$(_agent)"; touch "$FAKE_HERDR.handoff"
_fire stop claude sa "$t" w1:p1; _idle
_check "even when the handoff comes just as a report is taken" "$(_display)" "claude: meeting-deck"

_section "shows the name once herdr has detected the agent"
_world; rm -f "$t"; _transcript "$t" 1
_herdr_set 'd["panes"]["w1:p1"].update(agent=None, blocked=True)'
_fire stop claude sa "$t" w1:p1
_wait "the update reported" 'grep -c "report_metadata w1:p1 .* claude: meeting-deck$" "$FAKE_HERDR.log"' 1
_herdr_set 'd["panes"]["w1:p1"].update(agent="claude", blocked=False)'
_idle
_check "after herdr dropped it while the agent before had just exited" "$(_display)" "claude: meeting-deck"

_section "names the session of an agent in an agent-sandbox container"
_world; rm -f "$t"
home="$work/home"; proj="$home/.claude/projects/-x-desk"; box="$STATE_DIR/sandbox-desk"
rm -rf "$home"; mkdir -p "$proj"; ts="$proj/sa.jsonl"; _transcript "$ts" 1
_box() { rm -rf "$box"; mkdir -p "$box"; HERDR_ENV='' AGENT_SANDBOX=1 AGENT_SESSION_NAME_DIR="$box" _fire stop claude sa "${1:-$ts}" w1:p1; _idle; }
_box
_check "the container's hook leaves the agent and transcript in the hand-off folder" "$(python3 -c 'import json,sys; d=json.load(open(sys.argv[1])); print(d["agent"], d["transcript"] == sys.argv[2])' "$box/handoff.json" "$ts")" "claude True"
rm -f "$box/handoff.json"
HERDR_ENV='' AGENT_SANDBOX=1 AGENT_SESSION_NAME_DIR="$box" CHAIN="$A/claude $A/run.py $A/claude $A/run.py" _fire stop claude sb "$ts" w1:p1; _idle
_check "but not a nested agent's" "$(ls "$box")" ""
sleep 600 & docker=$!
_procs() {
  python3 - "$FAKE_HERDR" "$docker" "$@" <<'EOF'
import json, sys
path, pid, mounts = sys.argv[1], int(sys.argv[2]), sys.argv[3:]
d = json.load(open(path))
argv = ["docker", "run", "--rm", "-it"] + [a for m in mounts for a in ("-v", m)] + ["agent-sandbox:latest", "claude"]
d["panes"]["w1:p1"].update(shell=pid, procs=[{"pid": 1, "argv": ["-fish"]}, {"pid": pid, "argv": argv}])
json.dump(d, open(path, "w"))
EOF
}
_sandbox() { HOME="$home" HERDR_PANE_ID=w1:p1 bounded python3 "$HOOK" sandbox; _idle; }
_box; _procs "$box:/run/agent-session-name" "$proj:$proj"; _sandbox
_check "the host names it in the pane" "$(_display)" "claude: meeting-deck"
_check "under a session of its own, not the container's id" "$(_count "$STATE_DIR/sessions" '^sa\.')" "0"
_herdr_set 'd["panes"]["w1:p1"]["display"]="claude: left-behind"'; _sandbox
_check "and shows it again in place of a topic left from before" "$(_display)" "claude: meeting-deck"
_transcript "$ts" 1; FAKE_NAME="later-deck" _sandbox
_check "asks again no sooner than once a minute" "$(_topic)" "meeting-deck"
python3 -c 'import glob,json,sys; [json.dump({**json.load(open(p)), "named_time": 0}, open(p+".t","w")) or __import__("os").replace(p+".t", p) for p in glob.glob(sys.argv[1] + "/sandbox-*.json")]' "$STATE_DIR/sessions"
FAKE_NAME="later-deck" _sandbox
_check "and then names the newer topic" "$(_topic)" "later-deck"
tb2="$proj/sb.jsonl"; _transcript "$tb2" 1; _box "$tb2"; FAKE_NAME="fresh-deck" _sandbox
_check "a new conversation in the container drops the topic before it" "$(_display)" ""
_box; _transcript "$ts" 1; FAKE_NAME="fresh-deck" _sandbox
_check "and switching back and forth asks no sooner either" "$(_display)" ""
python3 -c 'import glob,json,sys; [json.dump({**json.load(open(p)), "named_time": 0}, open(p+".t","w")) or __import__("os").replace(p+".t", p) for p in glob.glob(sys.argv[1] + "/sandbox-*.json")]' "$STATE_DIR/sessions"
_box "$tb2"; FAKE_NAME="fresh-deck" _sandbox
_check "but names the new conversation once a minute has passed" "$(_topic)" "fresh-deck"
_world; _box; _procs "$box:/run/agent-session-name"; _sandbox
_check "not from a transcript the container does not mount from the host" "$(_display)" ""
_world; mkdir -p "$work/repo"; cp "$ts" "$work/repo/sa.jsonl"; _box "$work/repo/sa.jsonl"
_procs "$box:/run/agent-session-name" "$proj:$proj" "$work/repo:$work/repo"; _sandbox
_check "nor from a folder it mounts that holds no sessions" "$(_display)" ""
_world; mkdir -p "$work/elsewhere/sandbox-desk"; _box; cp "$box/handoff.json" "$work/elsewhere/sandbox-desk/"
_procs "$work/elsewhere/sandbox-desk:/run/agent-session-name" "$proj:$proj"; _sandbox
_check "nor from a hand-off folder agent-sandbox did not make" "$(_display)" ""
_world; _box; mv "$box/handoff.json" "$box/real.json"; ln -s real.json "$box/handoff.json"
_procs "$box:/run/agent-session-name" "$proj:$proj"; _sandbox
_check "nor through a link in place of the hand-off" "$(_display)" ""
_world; mkdir -p "$home/.claude/projects/-x-first"; _box
_procs "$box:/run/agent-session-name" "$home/.claude/projects/-x-first:$home/.claude/projects/-x-first" "$proj:$proj"; _sandbox
_check "from the second of two session folders it mounts" "$(_display)" "claude: meeting-deck"
_world; _box; cp "$box/handoff.json" "$work/handoff.json"; rm "$box/handoff.json"; mkfifo "$box/handoff.json"
python3 -c 'import os, sys, time; fd = os.open(sys.argv[1], os.O_RDWR); os.write(fd, open(sys.argv[2], "rb").read()); open(sys.argv[3], "w").close(); time.sleep(60)' "$box/handoff.json" "$work/handoff.json" "$work/written" & writer=$!
_wait "the hand-off is in the FIFO" 'ls "$work/written"' "$work/written"; rm -f "$work/written"
_procs "$box:/run/agent-session-name" "$proj:$proj"; _sandbox
_check "nor from a FIFO something writes the hand-off into" "$(_display)" ""
kill "$writer" 2>/dev/null; wait "$writer" 2>/dev/null
_world; _box; rm "$box/handoff.json"; mkfifo "$box/handoff.json"
_procs "$box:/run/agent-session-name" "$proj:$proj"; SECONDS=0; _sandbox
_check "nor waits on a FIFO in place of the hand-off" "$(_display),$(( SECONDS < 10 ))" ",1"
_world; other="$home/.claude/projects/-x-other"; mkdir -p "$other/sub" "$proj/sub"
printf '%s\n' '{"type":"user","message":{"content":"secret other prompt"}}' > "$other/sub/x.jsonl"
_transcript "$proj/sub/x.jsonl" 1
_swapped() {
  rm -rf "$proj/sub"; ln -s "$other/sub" "$proj/sub"
  python3 -c 'import json,sys; print(json.dumps({"session_id": sys.argv[4], "transcript_path": sys.argv[1], "herdr": {"pane": "w1:p1", "socket": sys.argv[3], "seq": 1, "agent": "claude"}}))' "$proj/sub/x.jsonl" "$1" "$HERDR_SOCKET_PATH" "$2" | HOME="$home" bounded python3 "$HOOK" update claude
  rm -f "$proj/sub"; mkdir -p "$proj/sub"; _transcript "$proj/sub/x.jsonl" 1
}
_swapped "$proj" sandbox-swapped
_check "nor reads a transcript whose folder was swapped for a link after it was taken" "$(grep -l 'secret other prompt' "$STATE_DIR"/sessions/*.json "$FAKE_CLAUDE_LOG" 2>/dev/null | wc -l | tr -d ' ')" "0"
_swapped "" host-swapped
_check "nor, for a session on the host, one in a session folder a sandbox can write in" "$(grep -l 'secret other prompt' "$STATE_DIR"/sessions/*.json "$FAKE_CLAUDE_LOG" 2>/dev/null | wc -l | tr -d ' ')" "0"
rm -rf "$proj/sub"
_world; ln -sfn "$home" "$work/homelink"; lproj="$work/homelink/.claude/projects/-x-desk"; mkdir -p "$proj/sub"; _transcript "$proj/sub/x.jsonl" 1
_box "$lproj/sub/x.jsonl"; _procs "$box:/run/agent-session-name" "$lproj:$lproj"; _sandbox
_check "with the home spelled through a link, it still names the session" "$(_topic)" "meeting-deck"
rm -rf "$proj/sub"; ln -s "$other/sub" "$proj/sub"; printf '%s\n' '{"type":"user","message":{"content":"secret other prompt"}}' >> "$other/sub/x.jsonl"
python3 -c 'import glob,json,sys; [json.dump({**json.load(open(p)), "named_time": 0}, open(p+".t","w")) or __import__("os").replace(p+".t", p) for p in glob.glob(sys.argv[1] + "/sandbox-*.json")]' "$STATE_DIR/sessions"
python3 -c 'import glob,json,sys; q=glob.glob(sys.argv[1] + "/sandbox-*.json")[0][:-5]; h={"session_id": q.rsplit("/",1)[1], "transcript_path": sys.argv[2], "transcript_root": sys.argv[3], "herdr": {"pane": "w1:p1", "socket": sys.argv[4], "seq": 1, "agent": "claude"}}; print(json.dumps(h))' "$STATE_DIR/sessions" "$lproj/sub/x.jsonl" "$lproj" "$HERDR_SOCKET_PATH" | HOME="$home" bounded python3 "$HOOK" update claude
_check "and reads it later without links all the same" "$(grep -l 'secret other prompt' "$STATE_DIR"/sessions/*.json "$FAKE_CLAUDE_LOG" 2>/dev/null | wc -l | tr -d ' ')" "0"
rm -rf "$proj/sub" "$work/homelink"
_world; _box; _procs "$box:/run/agent-session-name" "$proj:$proj"; _sandbox
rm "$ts"; mkfifo "$ts"
python3 -c 'import glob,json,sys; [json.dump({**json.load(open(p)), "named_time": 0}, open(p+".t","w")) or __import__("os").replace(p+".t", p) for p in glob.glob(sys.argv[1] + "/sandbox-*.json")]' "$STATE_DIR/sessions"
SECONDS=0; _sandbox
_check "nor waits on a FIFO in place of the transcript" "$(( SECONDS < 10 ))" "1"
rm -f "$ts"; _transcript "$ts" 1
_world; _procs "$box:/run/agent-session-name" "$proj:$proj"; _herdr_set 'd["panes"]["w1:p1"]["procs"][1]["argv"][0]="podman"'; _box; _sandbox
_check "nor in a pane that runs no docker" "$(_display)" ""
kill "$docker"; wait "$docker" 2>/dev/null

_section "reads transcripts in bounded steps"
_world; rm -f "$t"; _transcript "$t" 1
python3 -c 'import sys; open(sys.argv[1], "a").write("{\"type\":\"user\",\"message\":" + "[" * 100000 + "]" * 100000 + "}\n")' "$t"
printf '%s\n' '{"type":"user","message":{"content":"深い行のあと"}}' >> "$t"
_update claude sa "$t" w1:p1
_check "past a line nested too deep to parse" "$(_state sa prompts)" "2"
_check "and never opens a device in place of a transcript" "$(bounded python3 - "$HOOK" <<'EOF'
import importlib.util, sys
spec = importlib.util.spec_from_file_location("hook", sys.argv[1])
hook = importlib.util.module_from_spec(spec); spec.loader.exec_module(hook)
for args in (("/dev/null",), ("/dev/null", "/dev")):
    try:
        hook.open_regular(*args)
        print("opened")
    except OSError:
        print("refused")
EOF
)" "refused
refused"
_world; rm -f "$t"; _transcript "$t" 1
python3 -c 'import sys; open(sys.argv[1], "ab").write(b"x" * (17 << 20) + b"\n")' "$t"
printf '%s\n' '{"type":"user","message":{"content":"依頼のあと"}}' >> "$t"
_update claude sa "$t" w1:p1
_check "skipping a line too long to read whole" "$(_state sa prompts)" "2"
_world; rm -f "$t"; python3 -c 'import sys; f=open(sys.argv[1], "wb"); f.truncate(80 << 20)' "$t"
_update claude sa "$t" w1:p1
_check "and at most a bounded amount each pass" "$(_state sa offset)" "$(( 64 << 20 ))"
printf '%s\n' '{"type":"user","message":{"content":"長い行の末尾"}}' '{"type":"user","message":{"content":"長い行のあと"}}' >> "$t"
_update claude sa "$t" w1:p1
_check "taking the end of a line skipped across passes for no line of its own" "$(_state sa prompts)" "1"
rm -f "$t"

_section "orders the reports of one hook before every later hook's"
_world; rm -f "$t"; _transcript "$t" 1; mkdir -p "$STATE_DIR"
python3 -c 'import time; print(time.time_ns() // 1000 + 10**12)' > "$STATE_DIR/seq"
_fire stop claude sa "$t" w1:p1; _idle; _fire stop claude sa "$t" w1:p1; _idle
_check "with room for a correction between them" "$(awk '$2 == "pane.report_metadata" {print $4}' "$FAKE_HERDR.log" | python3 -c '
import sys
seqs = [int(x) for x in sys.stdin.read().split()]
print(seqs[-1] - 1 - seqs[1] >= 2)')" "True"

_section "sends nothing once the agent that fired the hook has exited"
_world; rm -f "$t"; _transcript "$t" 1
FAKE_GATE="$work/gate" _fire stop claude sa "$t" w1:p1
_wait "the update asks" _calls 1
_kill_agents; touch "$work/gate"; _idle
_check "the name it made is not shown" "$(grep -c 'pane.report_metadata .*meeting-deck' "$FAKE_HERDR.log")" "0"
_check "but kept for a resume" "$(_state sa name)" "meeting-deck"
_world
CHAIN="$A/node $A/codex.js $A/codex $A/run.py" FAKE_GATE="$work/gate" _fire stop codex sn "$tc" w1:p1
_wait "the update asks" _codex_calls 1
pkill -9 -f "^$A/codex $A/run.py python3 $HOOK stop codex" 2>/dev/null; touch "$work/gate"; _idle
_check "the agent itself, not a launcher that outlives it" "$(grep -c 'pane.report_metadata .*meeting-deck' "$FAKE_HERDR.log")" "0"

_section "takes only session ids that are file names"
_world; rm -f "$t"; _transcript "$t" 1
_fire stop claude "../escape" "$t" w1:p1; _idle
_check "no herdr call" "$(cat "$FAKE_HERDR.log" 2>/dev/null)" ""
_check "no state" "$(_count "$XDG_STATE_HOME" escape)" "0"

_section "drops state an older version kept"
for old in '{"name":"budget-review","applied":"budget-review","custom":"budget-review","named_at":1,"offset":0}' \
           '{"version":3,"name":"budget-review","custom":"budget-review","named_at":1,"offset":0}' \
           '{"name":"最初の依頼の要約","named_at":1,"offset":0}' '["not","a","state"]'; do
  _world; rm -f "$t"; _transcript "$t" 1; _oldstate so "$old"
  _update claude so "$t" w1:p1
  _check "named from the conversation: $old" "$(_topic)" "meeting-deck"
  _check "its name not offered as the current one" "$(grep -c '今の名前' "$FAKE_CLAUDE_LOG")" "0"
done

_section "holds a lock even when the file is removed while waiting for it"
_check "no second holder" "$(bounded python3 - "$HOOK" "$work/lockpath" <<'EOF'
import importlib.util, os, sys, threading, time
from pathlib import Path
spec = importlib.util.spec_from_file_location("hook", sys.argv[1])
hook = importlib.util.module_from_spec(spec); spec.loader.exec_module(hook)
base = Path(sys.argv[2])
first = hook.Lock(base); first.acquire()
second = hook.Lock(base)
waiter = threading.Thread(target=second.acquire); waiter.start()
time.sleep(0.3)
os.unlink(first.path); first.release(); waiter.join(10)
print(hook.Lock(base).acquire(wait=False))
EOF
)" "False"

_section "drops what is no longer needed"
_world; rm -f "$t"; _transcript "$t" 1; S="$STATE_DIR/sessions"; mkdir -p "$S"
for f in gone.json gone.again gone.queue.flock gone.run.flock; do : > "$S/$f"; done
_age 3456000 "$S"/gone.*
: > "$S/live.json"; : > "$S/live.run.flock"; _age 3456000 "$S/live.run.flock"
: > "$S/held.json"; : > "$S/held.run.flock"; _age 3456000 "$S/held.json" "$S/held.run.flock"
python3 -c 'import fcntl,sys,time; h=open(sys.argv[1],"a"); fcntl.flock(h,fcntl.LOCK_EX); open(sys.argv[2],"w").close(); time.sleep(30)' \
  "$S/held.run.flock" "$work/held" & holder=$!
_wait "the lock is held" 'ls "$work/held"' "$work/held"
: > "$S/live.jsonab12cd"; _age 7200 "$S/live.jsonab12cd"; : > "$S/new.jsonab12cd"
for f in workspaces-4-0123456789abcdef.json workspaces-4-0123456789abcdef.json.flock stamp stamp.flock; do
  : > "$STATE_DIR/$f"; _age 7200 "$STATE_DIR/$f"
done
mkdir -p "$STATE_DIR/watch"; : > "$STATE_DIR/watch/x-w1:p1-1.flock"; _age 7200 "$STATE_DIR/watch/x-w1:p1-1.flock"
P="$STATE_DIR/panes"; mkdir -p "$P"; : > "$P/0123456789abcdef-w1:p1.jsonab12cd"; _age 7200 "$P/0123456789abcdef-w1:p1.jsonab12cd"
: > "$P/0123456789abcdef-w1:p2.jsonab12cd"
mkdir -p "$STATE_DIR/sandbox-old" "$STATE_DIR/sandbox-live"; ln -s "$work" "$STATE_DIR/sandbox-old/link"
: > "$STATE_DIR/sandbox-old/handoff.json"; _age 3456000 "$STATE_DIR/sandbox-old"
_update claude sa "$t" w1:p1
_check "old session state" "$(_count "$S" '^gone')" "0"
_check "but not a live session's" "$(_count "$S" '^live\.')" "2"
_check "nor one whose update still runs" "$(_count "$S" '^held\.(json|run\.flock)$')" "2"
_check "stray files" "$(_count "$S" '^live.jsonab12cd$')" "0"
_check "but not one being written" "$(_count "$S" '^new.jsonab12cd$')" "1"
_check "a pane record's stray files" "$(ls "$P" | tr '\n' ,)" "0123456789abcdef-w1:p2.jsonab12cd,"
_check "a hand-off folder its run left behind long ago, without following its links" "$(_count "$STATE_DIR" '^sandbox-old$'),$(ls -d "$work" >/dev/null && echo kept)" "0,kept"
_check "but not one a run may still use" "$(_count "$STATE_DIR" '^sandbox-live$')" "1"
rm -rf "$STATE_DIR/sandbox-live"
_check "what older versions kept" "$(ls "$STATE_DIR" | tr '\n' ,)" "panes,sessions,"
kill "$holder" 2>/dev/null; wait "$holder" 2>/dev/null

printf '\n%d passed, %d failed\n' "$passes" "$fails"
[[ $fails -eq 0 ]]
