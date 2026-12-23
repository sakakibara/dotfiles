#!/usr/bin/env bash
set -uo pipefail
REPO_DIR=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPTS="$REPO_DIR/src/.config/aerospace/scripts"

if [[ "$(uname -s)" != Darwin ]]; then
  printf 'skip: the AeroSpace scripts run only on macOS (they need /usr/bin/lockf)\n'
  exit 0
fi

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

passes=0; fails=0
_ok()      { printf '  ok %s\n' "$1"; passes=$((passes+1)); }
_fail()    { printf '  FAIL %s\n      %s\n' "$1" "$2"; fails=$((fails+1)); }
_check()   { if [[ "$2" == "$3" ]]; then _ok "$1"; else _fail "$1" "expected: $2, got: $3"; fi; }
_match()   { if [[ "$3" == *"$2"* ]]; then _ok "$1"; else _fail "$1" "expected to contain: $2, got: $3"; fi; }
_section() { printf '\n%s\n' "$1"; }

stub="$work/stub"
mkdir -p "$stub" "$work/tmp" "$work/brew/bin"
cat > "$stub/aerospace" <<'STUB'
#!/usr/bin/env python3
import json, os, re, subprocess, sys

STATE = os.environ["AEROSPACE_STUB_STATE"]


def load():
    with open(STATE) as f:
        return json.load(f)


def save(s):
    with open(STATE + ".tmp", "w") as f:
        json.dump(s, f, indent=1, sort_keys=True)
    os.replace(STATE + ".tmp", STATE)


def mon(s, mid):
    return next((m for m in s["monitors"] if m["id"] == mid), None)


def ws_mon(s, w):
    return s["workspaces"][w]["monitor"]


def is_visible(s, w):
    return any(m["visible"] == w for m in s["monitors"])


def wins(s, w):
    return sorted(int(i) for i, x in s["windows"].items() if x["workspace"] == w)


def focused_mon(s):
    return ws_mon(s, s["focus"]["workspace"])


def ensure(s, w):
    if w not in s["workspaces"]:
        s["workspaces"][w] = {"monitor": focused_mon(s)}


def show(s, m, w):
    if m["visible"] != w:
        m["prev"] = m["visible"]
        m["visible"] = w
    s["workspaces"][w]["monitor"] = m["id"]


def focus_ws(s, w):
    ws = wins(s, w)
    mru = s["workspaces"][w].get("mru")
    s["focus"] = {"window": mru if mru in ws else (ws[0] if ws else None), "workspace": w}
    show(s, mon(s, ws_mon(s, w)), w)


def stand_in(s, m):
    p = m.get("prev")
    if p in s["workspaces"] and not is_visible(s, p) and ws_mon(s, p) == m["id"]:
        return p
    for w in sorted(s["workspaces"]):
        if not is_visible(s, w) and ws_mon(s, w) == m["id"]:
            return w
    n = 1
    while str(n) in s["workspaces"] or str(n) in s["persistent"]:
        n += 1
    s["workspaces"][str(n)] = {"monitor": m["id"]}
    return str(n)


def gc(s):
    for w in list(s["workspaces"]):
        if not is_visible(s, w) and not wins(s, w) and w not in s["persistent"]:
            del s["workspaces"][w]


def expand(s, fmt, obj):
    def var(name):
        if obj[0] == "monitor":
            m = mon(s, obj[1])
            return {"monitor-id": m["id"], "monitor-name": m["name"]}[name]
        if obj[0] == "window":
            x = s["windows"][str(obj[1])]
            w = x["workspace"]
            if name == "window-id":
                return obj[1]
            if name == "app-name":
                return x["app"]
            if name == "window-title":
                return x["title"]
        else:
            w = obj[1]
        m = mon(s, ws_mon(s, w))
        return {"workspace": w, "workspace-is-visible": is_visible(s, w),
                "workspace-is-focused": w == s["focus"]["workspace"],
                "monitor-id": m["id"], "monitor-name": m["name"]}[name]
    return var


def render(s, objs, fmt, as_json):
    names = re.findall(r"%\{([a-z-]+)\}", fmt)
    if as_json:
        rows = [{n: expand(s, fmt, o)(n) for n in names} for o in objs]
        if not rows:
            return "[\n\n]"
        return json.dumps(rows, indent=2, separators=(",", " : "), sort_keys=True, ensure_ascii=False)
    out = []
    for o in objs:
        v = expand(s, fmt, o)
        out.append(re.sub(r"%\{([a-z-]+)\}", lambda m: str(v(m.group(1))).lower() if isinstance(v(m.group(1)), bool) else str(v(m.group(1))), fmt))
    return "\n".join(out)


def failing(s, a):
    line = " ".join(a)
    for f in s.get("fail", []):
        pat, _, at = f.partition("@")
        if (line == pat or line.startswith(pat + " ")) and (not at or int(at) == focused_mon(s)):
            return True
    return False


def matches(line, pats):
    return any(line == p or line.startswith(p + " ") for p in pats)


def run(s, a):
    line = " ".join(a)
    if failing(s, a):
        return 1, ""
    for pat, text in s.get("reply", {}).items():
        if matches(line, [pat]):
            return 0, text
    rc, out = command(s, a)
    return (1 if matches(line, s.get("broken", [])) else rc), out


def command(s, a):
    cmd, args = a[0], a[1:]
    fmt = args[args.index("--format") + 1] if "--format" in args else ""
    if cmd == "eval":
        return run_eval(s, args[0])
    if cmd == "list-workspaces":
        if "--focused" in args:
            objs = [s["focus"]["workspace"]]
        elif "--all" in args:
            objs = sorted(s["workspaces"])
        else:
            m = args[args.index("--monitor") + 1]
            mid = {"focused": focused_mon(s), "mouse": s.get("mouse_monitor", 1)}.get(m) or int(m)
            objs = [w for w in sorted(s["workspaces"]) if ws_mon(s, w) == mid and ("--visible" not in args or is_visible(s, w))]
        return 0, render(s, [("workspace", w) for w in objs], fmt, False)
    if cmd == "list-windows":
        if "--focused" in args:
            if os.environ.get("STUB_KEYS_LOCK"):
                held = subprocess.call(["/usr/bin/lockf", "-k", "-s", "-t", "0", os.environ["STUB_KEYS_LOCK"], "true"])
                log("keys lock " + ("held" if held else "free"), "  ")
            if s["focus"]["window"] is None:
                return 1, ""
            objs = [s["focus"]["window"]]
        else:
            objs = sorted(int(i) for i in s["windows"])
        return 0, render(s, [("window", i) for i in objs], fmt, "--json" in args)
    if cmd == "true":
        return 0, ""
    if cmd == "list-monitors":
        objs = [focused_mon(s)] if "--focused" in args else [m["id"] for m in s["monitors"]]
        return 0, render(s, [("monitor", i) for i in objs], fmt, False)
    if cmd == "focus-monitor":
        if not args[0].isdigit():
            return 1, ""
        m = mon(s, int(args[0]))
        if m is None:
            return 1, ""
        focus_ws(s, m["visible"])
        return 0, ""
    if cmd == "focus":
        i = args[args.index("--window-id") + 1]
        if i not in s["windows"]:
            return 1, ""
        w = s["windows"][i]["workspace"]
        show(s, mon(s, ws_mon(s, w)), w)
        s["focus"] = {"window": int(i), "workspace": w}
        s["workspaces"][w]["mru"] = int(i)
        return 0, ""
    if cmd == "summon-workspace":
        w = args[-1]
        ensure(s, w)
        m = mon(s, focused_mon(s))
        if m["visible"] == w:
            return (1 if "--fail-if-noop" in args else 0), ""
        prev = next((x for x in s["monitors"] if x["visible"] == w), None)
        show(s, m, w)
        if prev is not None:
            show(s, prev, stand_in(s, prev))
        focus_ws(s, w)
        return 0, ""
    if cmd == "move-node-to-workspace":
        i = args[args.index("--window-id") + 1]
        if i not in s["windows"]:
            return 1, ""
        ensure(s, args[-1])
        s["windows"][i]["workspace"] = args[-1]
        return 0, ""
    if cmd == "move-mouse":
        if args[0] == "window-force-center":
            if s["focus"]["window"] is None:
                return 1, ""
            s["mouse"] = "window %d" % s["focus"]["window"]
        else:
            s["mouse"] = "monitor %d" % focused_mon(s)
        return 0, ""
    return 2, ""


def tokens(expr):
    words = re.findall(r"'[^']*'|&&|\|\||[();]|[^\s();&|']+", expr)
    return [w[1:-1] if w.startswith("'") else w for w in words]


def run_eval(s, expr):
    t = tokens(expr)
    pos = [0]
    outs = []

    def peek():
        return t[pos[0]] if pos[0] < len(t) else None

    def seq():
        parts = [orr()]
        while peek() == ";":
            pos[0] += 1
            parts.append(orr())
        return ("seq", parts)

    def orr():
        parts = [andd()]
        while peek() == "||":
            pos[0] += 1
            parts.append(andd())
        return ("or", parts)

    def andd():
        parts = [atom()]
        while peek() == "&&":
            pos[0] += 1
            parts.append(atom())
        return ("and", parts)

    def atom():
        if peek() == "(":
            pos[0] += 1
            node = seq()
            pos[0] += 1
            return node
        words = []
        while peek() not in (None, "&&", "||", ";", "(", ")"):
            words.append(peek())
            pos[0] += 1
        return ("cmd", words)

    def ev(node):
        kind, body = node
        if kind == "cmd":
            log(" ".join(body), "  ")
            rc, o = run(s, body)
            if o:
                outs.append(o)
            gc(s)
            return rc
        rc = 0
        for child in body:
            rc = ev(child)
            if kind == "and" and rc != 0 or kind == "or" and rc == 0:
                break
        return rc

    rc = ev(seq())
    return rc, "\n".join(outs)


def log(line, prefix=""):
    with open(os.environ["STUB_LOG"], "a") as f:
        f.write(prefix + line + "\n")


s = load()
log(" ".join(sys.argv[1:]))
rc, out = run(s, sys.argv[1:])
gc(s)
save(s)
if out:
    print(out)
sys.exit(rc)
STUB
chmod +x "$stub/aerospace"

state="$work/state.json"
log="$work/log"
keys_lock="$work/tmp/aerospace-keys.lock"
hist="$work/tmp/aerospace-keys/focus"
prev_file="$work/tmp/aerospace-keys/previous"

world() {
  rm -rf "$work/tmp/aerospace-keys"
  mkdir -p "$work/tmp"
  python3 -I - "$state" <<'PY'
import json, sys
s = {
    "monitors": [{"id": 1, "name": "PHL 242E2F", "visible": "2"}, {"id": 2, "name": "DELL S2722QC", "visible": "1"}],
    "workspaces": {str(n): {"monitor": 2} for n in range(1, 11)},
    "persistent": [str(n) for n in range(1, 11)],
    "windows": {
        "101": {"app": "Ghostty", "title": "shell", "workspace": "1"},
        "102": {"app": "Zen", "title": "docs", "workspace": "1"},
        "201": {"app": "Slack", "title": "chat", "workspace": "2"},
        "202": {"app": "Mail", "title": "private", "workspace": "2"},
        "301": {"app": "Mail", "title": "inbox", "workspace": "3"},
        "501": {"app": "Notes", "title": "todo", "workspace": "5"},
    },
    "focus": {"window": 101, "workspace": "1"},
    "mouse": None,
    "fail": [],
}
for w in ("2", "5"):
    s["workspaces"][w]["monitor"] = 1
s["workspaces"]["1"]["mru"] = 101
json.dump(s, open(sys.argv[1], "w"))
PY
}

poke() { python3 -I -c 'import json,sys; s=json.load(open(sys.argv[1])); exec(sys.argv[2]); json.dump(s, open(sys.argv[1], "w"))' "$state" "$1"; }
q() { python3 -I -c 'import json,sys; s=json.load(open(sys.argv[1])); print(eval(sys.argv[2]))' "$state" "$1"; }
screens() { q '" ".join("%d:%s" % (m["id"], m["visible"]) for m in s["monitors"])'; }
focus_now() { q '"%s@%s" % (s["focus"]["window"], s["focus"]["workspace"])'; }
history() { head -2 "$hist" 2>/dev/null | tr '\n' ' ' | sed 's/ *$//'; }
mons() { sed -n 3,4p "$hist" 2>/dev/null | tr '\n' ';'; }
shown() { q '" ".join("%d:%s" % (m["id"], ",".join(sorted(i for i, w in s["windows"].items() if w["workspace"] == m["visible"]))) for m in s["monitors"])'; }
three_empty() { poke 's["monitors"].append({"id": 3, "name": "LG 27UL850", "visible": "6"}); s["workspaces"]["6"]["monitor"] = 3'; }
three() { poke 's["monitors"].append({"id": 3, "name": "LG 27UL850", "visible": "6"}); s["workspaces"]["6"]["monitor"] = 3; s["windows"]["601"] = {"app": "Figma", "title": "board", "workspace": "6"}'; }
records() { sort "$prev_file" 2>/dev/null | tr '\n' ';'; }
changes() { grep -v -E '^ *(list-|keys lock |eval list-|true$)' "$log" | sed 's/^ *//' | tr '\n' ';'; }

run_script() {
  local name="$1"; shift
  : > "$log"
  out=$(env TMPDIR="$work/tmp" STUB_LOG="$log" AEROSPACE_STUB_STATE="$state" STUB_KEYS_LOCK="$keys_lock" DOTFILES_BREW_PREFIXES="$work/brew" PATH="$stub:/usr/bin:/bin" /bin/bash "$SCRIPTS/$name" "$@" 2>&1 </dev/null); rc=$?
}

run_bare() {
  local name="$1"; shift
  : > "$log"
  out=$(env -i HOME="$HOME" TMPDIR="$work/tmp" STUB_LOG="$log" AEROSPACE_STUB_STATE="$state" STUB_KEYS_LOCK="$keys_lock" DOTFILES_BREW_PREFIXES="$work/brew" /bin/bash "$SCRIPTS/$name" "$@" 2>&1 </dev/null); rc=$?
}

run_alfred() {
  local name="$1"; shift
  : > "$log"
  out=$(env TMPDIR="$work/tmp" STUB_LOG="$log" AEROSPACE_STUB_STATE="$state" STUB_KEYS_LOCK="$keys_lock" DOTFILES_BREW_PREFIXES="$work/brew" PATH=/usr/bin:/bin:/usr/sbin:/sbin /bin/bash "$SCRIPTS/$name" "$@" 2>&1 </dev/null); rc=$?
}

hold_lock() {
  /usr/bin/lockf -k "$1" /bin/sh -c "sleep $2; echo released >> '$log'" &
  holder=$!
  sleep 0.2
}

_section "show-workspace: a hidden workspace comes to the focused screen"
world
run_script show-workspace 3
_check "exits 0" "0" "$rc"
_check "screen 2 shows 3, screen 1 is unchanged" "1:2 2:3" "$(screens)"
_check "screen 1 keeps its windows" "1:201,202 2:301" "$(shown)"
_check "the focus is on 3" "301@3" "$(focus_now)"
_check "the summon starts on the focused screen" "eval focus-monitor 2 && summon-workspace --fail-if-noop 3" "$(grep '^eval focus' "$log")"
_check "the pointer is re-centred on the window" "window 301" "$(q 's["mouse"]')"
_check "this screen's previous workspace is recorded" "DELL S2722QC|1;" "$(records)"
_check "the history holds the windows before and after" "301 101" "$(history)"

_section "show-workspace: a hidden workspace of the other screen comes here"
world
run_script show-workspace 5
_check "screen 2 shows 5, screen 1 still shows 2" "1:2 2:5" "$(screens)"

_section "show-workspace: a workspace showing on another screen gets the focus there"
world
run_script show-workspace 2
_check "no screen changes" "1:2 2:1" "$(screens)"
_check "every screen keeps its windows" "1:201,202 2:101,102" "$(shown)"
_check "the focus moves to screen 1" "201@2" "$(focus_now)"
_check "no summon is sent" "focus-monitor 1;eval move-mouse window-force-center || move-mouse monitor-force-center;move-mouse window-force-center;" "$(changes)"
_check "nothing is recorded for G" "" "$(records)"

_section "show-workspace: the workspace already here"
world
run_script show-workspace 1
_check "exits 0" "0" "$rc"
_check "nothing changes" "" "$(changes)"

_section "show-workspace: 1 never matches 10"
world
poke 's["monitors"][0]["visible"]="10"; s["workspaces"]["10"]["monitor"]=1; s["monitors"][1]["visible"]="3"; s["focus"]={"window":301,"workspace":"3"}'
run_script show-workspace 1
_check "1 comes here and 10 stays on screen 1" "1:10 2:1" "$(screens)"

_section "show-workspace: a refused summon"
world
poke 's["fail"]=["summon-workspace --fail-if-noop 3"]'
run_script show-workspace 3
_check "exits 0" "0" "$rc"
_check "no screen changes" "1:2 2:1" "$(screens)"
_check "the pointer is not moved" "None" "$(q 's["mouse"]')"
_check "nothing is recorded" "" "$(records)"

_section "show-workspace: a failing read"
world
poke 's["fail"]=["list-workspaces --all"]'
run_script show-workspace 3
_check "nothing changes" "" "$(changes)"
world
poke 's["fail"]=["list-workspaces --focused"]'
run_script show-workspace 3
_check "nothing changes when the focused read fails" "" "$(changes)"

_section "show-workspace --back"
world
run_script show-workspace 3
run_script show-workspace --back
_check "the previous workspace comes back" "1:2 2:1" "$(screens)"
_check "the record now names 3" "DELL S2722QC|3;" "$(records)"
world
run_script show-workspace --back
_check "without a record nothing changes" "" "$(changes)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf 'PHL 242E2F|3\n' > "$prev_file"
run_script show-workspace --back
_check "a record for another screen does nothing here" "" "$(changes)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf 'DELL S2722QC|11\n' > "$prev_file"
run_script show-workspace --back
_check "a workspace that no longer exists is not created" "" "$(changes)"
_check "the workspace list is unchanged" "False" "$(q '"11" in s["workspaces"]')"
world
mkdir -p "$work/tmp/aerospace-keys"; printf 'DELL S2722QC|2\n' > "$prev_file"
run_script show-workspace --back
_check "a workspace showing on another screen is left there" "1:2 2:1" "$(screens)"
_check "and the focus stays" "101@1" "$(focus_now)"

_section "show-workspace: bad arguments"
for args in "" "0" "11" "01" "abc" "--back x" "3 4"; do
  world
  # shellcheck disable=SC2086
  run_script show-workspace $args
  _check "'$args' does nothing" "0:" "$rc:$(cat "$log")"
done

_section "show-workspace: presses wait on the lock"
world
hold_lock "$keys_lock" 1
run_script show-workspace 3
wait "$holder"
_check "the press ran after the lock was released" "released" "$(head -1 "$log")"
_check "and brought 3 here" "1:2 2:3" "$(screens)"
world
hold_lock "$keys_lock" 3
run_script show-workspace 3
wait "$holder"
_check "a press waiting more than 2 s is dropped" "1:2 2:1" "$(screens)"

_section "swap-screens"
world
poke 's["focus"]={"window":201,"workspace":"2"}'; run_script focus-history
poke 's["focus"]={"window":101,"workspace":"1"}'; run_script focus-history
poke 's["focus"]={"window":102,"workspace":"1"}'; run_script focus-history
run_script swap-screens
_check "exits 0" "0" "$rc"
_check "after a focus change within this screen it still trades with the screen focused before" "1:1 2:2" "$(screens)"
_check "each screen shows the other's windows" "1:101,102 2:201,202" "$(shown)"
_check "the focus stays on this screen" "2" "$(q 'next(m["id"] for m in s["monitors"] if m["visible"] == s["focus"]["workspace"])')"
_check "both G records are updated" "DELL S2722QC|1;PHL 242E2F|2;" "$(records)"
_check "the pointer is re-centred" "window 201" "$(q 's["mouse"]')"
_check "the trade is one request with a rollback" "eval focus-monitor 2 && summon-workspace --fail-if-noop 2 && (focus-monitor 1 && summon-workspace 1 && focus-monitor 2 || focus-monitor 2 && summon-workspace 1 && focus-monitor 1 && summon-workspace 2 && focus-monitor 2)" "$(grep '^eval focus' "$log")"
world
run_script swap-screens
_check "with no record and two screens it trades with the other one" "1:1 2:2" "$(screens)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n\n2|DELL S2722QC\n1|OLD NAME\n' > "$hist"
run_script swap-screens
_check "a record that no longer matches a screen falls back to the other of two" "1:1 2:2" "$(screens)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '102\n101\n2|DELL S2722QC\n2|DELL S2722QC\n' > "$hist"
run_script swap-screens
_check "a partner on the same screen does nothing" "" "$(changes)"
world
poke 's["monitors"]=[m for m in s["monitors"] if m["id"] == 2]; [w.update(monitor=2) for w in s["workspaces"].values()]'
run_script swap-screens
_check "one screen does nothing" "" "$(changes)"
world
three
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n601\n2|DELL S2722QC\n3|LG 27UL850\n' > "$hist"
run_script swap-screens
_check "three screens with a record trade with the recorded one" "1:2 2:6 3:1" "$(screens)"
world
three
run_script swap-screens
_check "three screens without a record do nothing" "" "$(changes)"
world
three_empty
poke 's["focus"]={"window":201,"workspace":"2"}'; run_script focus-history
poke 's["focus"]={"window":101,"workspace":"1"}'; run_script focus-history
poke 's["focus"]={"window":None,"workspace":"6"}'; run_script focus-history
poke 's["focus"]={"window":101,"workspace":"1"}'; run_script focus-history
run_script swap-screens
_check "after an empty screen was focused, Cmd+G trades with that screen" "1:2 2:6 3:1" "$(screens)"
world
three_empty
poke 's["focus"]={"window":201,"workspace":"2"}'; run_script focus-history
poke 's["focus"]={"window":101,"workspace":"1"}'; run_script focus-history
poke 's["focus"]={"window":None,"workspace":"6"}'
run_script swap-screens
_check "Cmd+G on an empty screen trades with the screen focused before it" "1:2 2:6 3:1" "$(screens)"
world
three_empty
poke 's["focus"]={"window":None,"workspace":"6"}; s["fail"]=["eval list-monitors"]'
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n2|DELL S2722QC\n1|PHL 242E2F\n' > "$hist"
run_script swap-screens
_check "when this screen cannot be recorded, Cmd+G trades with the last recorded screen" "1:2 2:6 3:1" "$(screens)"
world
three
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n\n2|DELL S2722QC\n3|PHL 242E2F\n' > "$hist"
run_script swap-screens
_check "three screens with a stale record do nothing" "" "$(changes)"
world
poke 's["fail"]=["summon-workspace --fail-if-noop 2"]'
run_script swap-screens
_check "a refused first summon changes nothing" "1:2 2:1" "$(screens)"
_check "and records nothing" "" "$(records)"
world
poke 's["fail"]=["summon-workspace 1@1"]'
run_script swap-screens
_check "a refused second summon is rolled back" "1:2 2:1" "$(screens)"
_check "and every screen has its windows back" "1:201,202 2:101,102" "$(shown)"
_check "the focus is back on this screen" "101@1" "$(focus_now)"
_check "the rollback ran" "  summon-workspace 2" "$(grep '^  summon-workspace 2$' "$log")"
_check "no G record is written after a rollback" "" "$(records)"
_check "the pointer is not moved after a rollback" "None" "$(q 's["mouse"]')"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
poke 's["fail"]=["list-monitors"]'
run_script swap-screens
_check "a failing read changes nothing" "" "$(changes)"
world
run_script swap-screens now
_check "an argument does nothing" "0:" "$rc:$(cat "$log")"

_section "previous-window"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
run_script previous-window
_check "the previous window gets the focus" "201@2" "$(focus_now)"
_check "no screen changes" "1:2 2:1" "$(screens)"
_check "every screen keeps its windows" "1:201,202 2:101,102" "$(shown)"
_check "the pointer is re-centred" "window 201" "$(q 's["mouse"]')"
_check "the history flips" "201 101" "$(history)"
run_script previous-window
_check "pressed again it flips back" "101@1" "$(focus_now)"
_check "the history flips back" "101 201" "$(history)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n999\n' > "$hist"
run_script previous-window
_check "a closed previous window does nothing" "101@1" "$(focus_now)"
_check "and the pointer stays" "None" "$(q 's["mouse"]')"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n301\n' > "$hist"
run_script previous-window
_check "a window on a hidden workspace is shown on its own screen" "1:2 2:3" "$(screens)"
_check "and focused" "301@3" "$(focus_now)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '201\n501\n' > "$hist"
run_script previous-window
_check "a focus the callback has not recorded yet goes back to the recorded window" "201@2" "$(focus_now)"
_check "and the history holds both" "201 101" "$(history)"
world
poke 's["monitors"][1]["visible"]="4"; s["focus"]={"window":None,"workspace":"4"}'
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
run_script previous-window
_check "from an empty workspace the last window gets the focus" "101@1" "$(focus_now)"
world
run_script previous-window
_check "with no history nothing changes" "" "$(changes)"
world
run_script previous-window 101
_check "an argument does nothing" "0:" "$rc:$(cat "$log")"

_section "focus-history"
world
run_script focus-history
_check "the first focus is recorded" "101" "$(history)"
_check "with its screen" "2|DELL S2722QC;;" "$(mons)"
_check "the focused window is read under the keys lock" "1" "$(grep -c '^  keys lock held$' "$log")"
poke 's["focus"]={"window":201,"workspace":"2"}'
run_script focus-history
_check "a change is recorded with the window before it" "201 101" "$(history)"
_check "a change of screen is recorded with the screen before it" "1|PHL 242E2F;2|DELL S2722QC;" "$(mons)"
poke 's["focus"]={"window":202,"workspace":"2"}'
run_script focus-history
_check "a change within the screen keeps the screen before it" "1|PHL 242E2F;2|DELL S2722QC;" "$(mons)"
run_script focus-history
_check "the same window again changes nothing" "202 201" "$(history)"
_check "no temporary file is left" "focus focus.lock" "$(ls "$work/tmp/aerospace-keys" | tr '\n' ' ' | sed 's/ $//')"
world
three_empty
run_script focus-history
poke 's["focus"]={"window":None,"workspace":"6"}'
run_script focus-history
_check "a focus on an empty workspace of another screen records that screen" "3|LG 27UL850;2|DELL S2722QC;" "$(mons)"
_check "and keeps the window history" "101" "$(history)"
world
poke 's["focus"]={"window":201,"workspace":"2"}'
: > "$log"
out=$(env TMPDIR="$work/tmp" STUB_LOG="$log" AEROSPACE_STUB_STATE="$state" DOTFILES_BREW_PREFIXES="$work/brew" PATH="$stub:/usr/bin:/bin" AEROSPACE_WINDOW_ID=101 /bin/bash "$SCRIPTS/focus-history" 2>&1)
_check "a late callback records the live window, not its own" "201" "$(history)"
world
hold_lock "$keys_lock" 1
run_script focus-history
_check "the callback skips while the keys lock is held" "" "$(history)"
_check "without waiting for it" "0" "$(grep -c released "$log")"
wait "$holder"
run_script focus-history
_check "it records once the lock is free" "101" "$(history)"
world
poke 's["monitors"][1]["visible"]="4"; s["focus"]={"window":None,"workspace":"4"}'
run_script focus-history
_check "an empty workspace records nothing" "" "$(history)"
world
poke 's["fail"]=["list-windows --focused"]'
run_script focus-history
_check "a failing read records nothing" "" "$(history)"
world
run_script focus-history x
_check "an argument does nothing" "0:" "$rc:$(cat "$log")"

_section "window-picker list"
world
poke 's["windows"]["102"]["title"]="say \"hi\" \\\\ path\nnext\tline \u65e5\u672c \U0001f600"; s["windows"]["102"]["app"]="Zen \"Beta\""'
run_script window-picker list
_check "exits 0" "0" "$rc"
check=$(printf '%s' "$out" | python3 -I -c '
import json, sys
s = json.load(open(sys.argv[1]))
items = json.load(sys.stdin)["items"]
want = []
for i in sorted(s["windows"], key=int):
    w = s["windows"][i]
    m = next(m for m in s["monitors"] if m["id"] == s["workspaces"][w["workspace"]]["monitor"])
    sub = "%s - workspace %s - %s" % (w["title"], w["workspace"], m["name"])
    want.append({"title": w["app"], "subtitle": sub, "arg": i, "match": "%s %s %s %s" % (w["app"], w["title"], w["workspace"], m["name"])})
print("same" if items == want else "differs: %r" % items)
' "$state" 2>&1)
_check "every window is listed with its text intact" "same" "$check"
world
poke 's["windows"]={}; s["focus"]["window"]=None'
run_script window-picker list
_check "no windows gives an empty list" '{"items":[]}' "$out"
world
poke 's["fail"]=["list-windows --all"]'
run_script window-picker list
_check "a failing read gives an empty list" '{"items":[]}' "$out"

_section "window-picker here and there"
world
run_script window-picker here 301
_check "here brings a window on a hidden workspace to the focused workspace" "1" "$(q 's["windows"]["301"]["workspace"]')"
_check "and focuses it" "301@1" "$(focus_now)"
_check "no other screen changes" "1:201,202 2:101,102,301" "$(shown)"
_check "the pointer is re-centred" "window 301" "$(q 's["mouse"]')"
_check "the move starts on the focused screen" "eval focus-monitor 2 && move-node-to-workspace --window-id 301 1 && focus --window-id 301" "$(grep '^eval focus' "$log")"
_check "the history holds both windows" "301 101" "$(history)"
world
run_script window-picker here 201
_check "here focuses a window showing on another screen where it is" "201@2" "$(focus_now)"
_check "so that screen keeps its windows" "1:201,202 2:101,102" "$(shown)"
_check "and nothing is moved" "0" "$(grep -c move-node "$log")"
world
run_script window-picker here 102
_check "here focuses a window on this screen's workspace where it is" "102@1" "$(focus_now)"
_check "without a move" "0" "$(grep -c move-node "$log")"
world
run_script window-picker there 301
_check "there shows the window's workspace on its own screen" "1:2 2:3" "$(screens)"
_check "and focuses it" "301@3" "$(focus_now)"
world
run_script window-picker here 999
_check "here with a closed window changes nothing" "1:2 2:1 101@1 None" "$(screens) $(focus_now) $(q 's["mouse"]')"
run_script window-picker there 999
_check "there with a closed window changes nothing" "1:2 2:1 101@1 None" "$(screens) $(focus_now) $(q 's["mouse"]')"
world
poke 's["fail"]=["list-workspaces --focused"]'
run_script window-picker here 301
_check "here with a failing focused read changes nothing" "" "$(changes)"
world
poke 's["fail"]=["list-windows --all"]'
run_script window-picker here 301
_check "here with a failing window read changes nothing" "" "$(changes)"
world
poke 's["fail"]=["move-node-to-workspace"]'
run_script window-picker here 301
_check "here with a failed move moves no pointer and focuses nothing" "None 101@1" "$(q 's["mouse"]') $(focus_now)"
for args in "" "here" "here abc" "here 2x" "there 1 2" "list x" "nope 1"; do
  world
  # shellcheck disable=SC2086
  run_script window-picker $args
  _check "'$args' does nothing" "0:" "$rc:$(cat "$log")"
done

_section "every script finds aerospace under Alfred's PATH"
cp "$stub/aerospace" "$work/brew/bin/aerospace"
world
run_alfred window-picker list
_check "window-picker list" "6" "$(printf '%s' "$out" | python3 -I -c 'import json, sys; print(len(json.load(sys.stdin)["items"]))' 2>&1)"
world
run_alfred window-picker here 301
_check "window-picker here" "301@1" "$(focus_now)"
world
run_alfred window-picker there 301
_check "window-picker there" "301@3" "$(focus_now)"
world
run_alfred show-workspace 3
_check "show-workspace" "1:2 2:3" "$(screens)"
world
run_alfred swap-screens
_check "swap-screens" "1:1 2:2" "$(screens)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
run_alfred previous-window
_check "previous-window" "201@2" "$(focus_now)"
world
run_alfred focus-history
_check "focus-history" "101" "$(history)"
rm "$work/brew/bin/aerospace"

_section "every script finds aerospace without an exported PATH"
cp "$stub/aerospace" "$work/brew/bin/aerospace"
world
run_bare focus-history
_check "focus-history" "101" "$(history)"
world
run_bare show-workspace 3
_check "show-workspace" "1:2 2:3 301 101" "$(screens) $(history)"
world
run_bare window-picker there 301
_check "window-picker there" "301@3 301 101" "$(focus_now) $(history)"
world
run_bare swap-screens
_check "swap-screens" "1:1 2:2" "$(screens)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
run_bare previous-window
_check "previous-window" "201@2" "$(focus_now)"
rm "$work/brew/bin/aerospace"

_section "every read and field is checked"
nothing() { _check "$1" "" "$(changes)"; }
for script in show-workspace swap-screens; do
  for reply in '2|1|DELL S2722QC
1|2|PHL 242E2F' 'x|1|DELL S2722QC' '2|1;x|DELL S2722QC' '2|1'; do
    world
    mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n1|PHL 242E2F\n\n' > "$hist"
    poke "s['fail']=['eval list-monitors']; s['reply']={'list-workspaces --focused': $(python3 -I -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$reply")}"
    if [[ $script == show-workspace ]]; then run_script "$script" 3; else run_script "$script"; fi
    nothing "$script: a focused read of '${reply//$'\n'/\\n}' does nothing"
  done
  world
  mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n1|PHL 242E2F\n\n' > "$hist"
  poke 's["fail"]=["eval list-monitors"]'
  if [[ $script == show-workspace ]]; then run_script "$script" 3; else run_script "$script"; fi
  _check "$script: with a valid focused read the same setup does change the screens" "yes" "$(q '"yes" if [m["visible"] for m in s["monitors"]] != ["2", "1"] else "no"')"
  world
  mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
  poke 's["broken"]=["list-workspaces --focused"]'
  if [[ $script == show-workspace ]]; then run_script "$script" 3; else run_script "$script"; fi
  nothing "$script: a focused read that exits non-zero does nothing"
done
world
poke 's["broken"]=["list-workspaces --all"]'
run_script show-workspace 3
nothing "show-workspace: a workspace read that exits non-zero does nothing"
world
poke 's["reply"]={"list-workspaces --all": "1|true|2\n2|true|x\n3|false|2"}'
run_script show-workspace 2
nothing "show-workspace: a monitor id that is not a number does nothing"
world
poke 's["reply"]={"list-workspaces --all": "1|true|2\n2|true|1\n3|maybe|2"}'
run_script show-workspace 3
nothing "show-workspace: a visibility that is neither true nor false does nothing"
world
poke 's["workspaces"]["x;close"]={"monitor": 2}; s["windows"]["601"]={"app":"A","title":"t","workspace":"x;close"}'
mkdir -p "$work/tmp/aerospace-keys"; printf 'DELL S2722QC|x;close\n' > "$prev_file"
run_script show-workspace --back
nothing "show-workspace: a recorded name AeroSpace would read as commands does nothing"
world
poke 's["fail"]=["focus-monitor 1"]'
run_script show-workspace 2
_check "show-workspace: a failed focus moves no pointer" "None" "$(q 's["mouse"]')"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
poke 's["broken"]=["list-monitors"]'
run_script swap-screens
nothing "swap-screens: a monitor read that exits non-zero does nothing"
world
poke 's["reply"]={"list-monitors": "1\n2|DELL S2722QC"}'
run_script swap-screens
nothing "swap-screens: a partner screen without a name does nothing"
world
poke 's["reply"]={"list-monitors": "mouse|PHL 242E2F\n2|DELL S2722QC"}'
run_script swap-screens
nothing "swap-screens: a partner monitor id that is not a number does nothing"
for reply in '2;x' '1' '2
5'; do
  world
  mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
  poke "s['reply']={'list-workspaces --monitor 1': $(python3 -I -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$reply")}"
  run_script swap-screens
  nothing "swap-screens: a partner workspace read of '${reply//$'\n'/\\n}' does nothing"
done
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
poke 's["broken"]=["list-workspaces --monitor 1"]'
run_script swap-screens
nothing "swap-screens: a partner workspace read that exits non-zero does nothing"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
poke 's["fail"]=["summon-workspace 1@1", "summon-workspace 1@2"]'
run_script swap-screens
_check "swap-screens: a failed rollback records nothing" "" "$(records)"
_check "swap-screens: and moves no pointer" "None" "$(q 's["mouse"]')"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
poke 's["broken"]=["list-workspaces --monitor 2"]'
run_script swap-screens
_check "swap-screens: a check read that exits non-zero records nothing" "" "$(records)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\nabc\n' > "$hist"
run_script previous-window
nothing "previous-window: a history entry that is not a window id does nothing"
world
poke 's["broken"]=["eval list-monitors"]'
run_script focus-history
_check "focus-history: a read that exits non-zero records nothing" "|" "$(history)|$(mons)"
world
for reply in 'x|DELL S2722QC
101' '2
101' '2|
101' '2|DELL S2722QC
abc' '2|DELL S2722QC
101
102'; do
  world
  poke "s['reply']={'eval list-monitors': $(python3 -I -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$reply")}"
  run_script focus-history
  _check "focus-history: a read of '${reply//$'\n'/\\n}' records nothing" "|" "$(history)|$(mons)"
done
world
poke 's["reply"]={"list-windows --all": "[\n  {\n    \"app-name\" : \"A\",\n    \"monitor-name\" : \"M\",\n    \"window-title\" : \"t\",\n    \"workspace\" : \"1\"\n  },\n  {\n    \"app-name\" : 7,\n    \"monitor-name\" : \"M\",\n    \"window-id\" : 8,\n    \"window-title\" : \"t\",\n    \"workspace\" : \"1\"\n  },\n  {\n    \"app-name\" : \"C\",\n    \"monitor-name\" : \"M\",\n    \"window-id\" : \"9x\",\n    \"window-title\" : \"t\",\n    \"workspace\" : \"1\"\n  },\n  {\n    \"app-name\" : \"B\",\n    \"monitor-name\" : \"M\",\n    \"window-id\" : 9,\n    \"window-title\" : \"t\",\n    \"workspace\" : \"1\"\n  }\n]"}'
run_script window-picker list
_check "window-picker: an object without an id or with a non-string field is left out" '{"items":[{"title":"B","subtitle":"t - workspace 1 - M","arg":"9","match":"B t 1 M"}]}' "$out"
for reply in '2|1
1|2' 'x|1' '2|1;x'; do
  world
  poke "s['reply']={'list-workspaces --focused': $(python3 -I -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$reply")}"
  run_script window-picker here 301
  nothing "window-picker: a focused read of '${reply//$'\n'/\\n}' does nothing"
done
world
poke 's["broken"]=["list-workspaces --focused"]'
run_script window-picker here 301
nothing "window-picker: a focused read that exits non-zero does nothing"
world
poke 's["broken"]=["list-windows --all"]'
run_script window-picker here 301
nothing "window-picker: a window read that exits non-zero does nothing"
world
poke 's["reply"]={"list-windows --all": "301|maybe"}'
run_script window-picker here 301
nothing "window-picker: a visibility that is neither true nor false does nothing"

_section "every key script and the callback wait on their lock"
for script in "swap-screens" "previous-window" "window-picker there 201" "window-picker here 201"; do
  world
  mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
  hold_lock "$keys_lock" 1
  # shellcheck disable=SC2086
  run_script $script
  wait "$holder"
  _check "$script runs after the keys lock is released" "released" "$(head -1 "$log")"
done
world
mkdir -p "$work/tmp/aerospace-keys"
hold_lock "$work/tmp/aerospace-keys/focus.lock" 1
run_script focus-history
wait "$holder"
_check "focus-history waits on the history lock" "released" "$(head -1 "$log")"
_check "and then records" "101" "$(history)"

printf '\n%d passed, %d failed\n' "$passes" "$fails"
exit "$((fails > 0 ? 1 : 0))"
