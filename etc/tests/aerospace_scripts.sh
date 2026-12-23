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
    while str(n) in s["persistent"] or str(n) in s["workspaces"] and (wins(s, str(n)) or is_visible(s, str(n))):
        n += 1
    s["workspaces"][str(n)] = {"monitor": m["id"]}
    return str(n)


def gc(s):
    for w in list(s["workspaces"]):
        if not is_visible(s, w) and not wins(s, w) and w not in s["persistent"] and w != s["focus"]["workspace"]:
            del s["workspaces"][w]


def lay_out(s):
    for m in s["monitors"]:
        for i in wins(s, m["visible"]):
            s.setdefault("laid", {})[str(i)] = m["id"]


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
            if name == "app-bundle-path":
                return x.get("path", "/Applications/%s.app" % x["app"])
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
    before = dict(s["focus"])
    rc, out = command(s, a)
    w = s["focus"]["window"]
    if a[0] != "eval" and s["focus"] != before and w is not None:
        s["pointer"] = s.get("laid", {}).get(str(w), ws_mon(s, s["windows"][str(w)]["workspace"]))
    return (1 if matches(line, s.get("broken", [])) else rc), out


def command(s, a):
    cmd, args = a[0], a[1:]
    fmt = args[args.index("--format") + 1] if "--format" in args else ""
    if cmd == "eval":
        return run_eval(s, args[0])
    if cmd == "list-workspaces":
        if "--focused" in args:
            objs = [s["focus"]["workspace"]]
        elif "--all" in args or args[args.index("--monitor") + 1] == "all":
            objs = sorted(w for w in s["workspaces"] if "--visible" not in args or is_visible(s, w))
        elif False:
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
            objs = sorted((int(i) for i in s["windows"]), key=lambda i: (s["windows"][str(i)]["app"], s["windows"][str(i)]["title"]))
        return 0, render(s, [("window", i) for i in objs], fmt, "--json" in args)
    if cmd == "true":
        return 0, ""
    if cmd == "workspace":
        w = args[-1]
        ensure(s, w)
        if s["focus"]["workspace"] == w:
            return 0, ""
        focus_ws(s, w)
        return 0, ""
    if cmd == "echo":
        return 0, "\n".join(args[args.index("--") + 1:])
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
            i = s["focus"]["window"]
            s["mouse"] = "window %d" % i
            s["pointer"] = s.get("laid", {}).get(str(i), ws_mon(s, s["windows"][str(i)]["workspace"]))
        else:
            s["mouse"] = "monitor %d" % focused_mon(s)
            s["pointer"] = focused_mon(s)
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
s["calls"] = s.get("calls", 0) + 1
log(" ".join(sys.argv[1:]))
if os.environ.get("STUB_SLOW") and " ".join(sys.argv[1:]).startswith(os.environ["STUB_SLOW"]):
    import time
    time.sleep(1)
rc, out = run(s, sys.argv[1:])
gc(s)
lay_out(s)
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
    "persistent": [],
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
s["laid"] = {i: s["workspaces"][w["workspace"]]["monitor"] for i, w in s["windows"].items()}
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
eleven() { poke 's["workspaces"]["11"] = {"monitor": 1}; s["windows"]["701"] = {"app": "Zed", "title": "a", "workspace": "11", "path": "/Applications/Zed.app"}; s["windows"]["702"] = {"app": "Arc", "title": "b", "workspace": "11"}; s["windows"]["703"] = {"app": "Zed", "title": "c", "workspace": "11", "path": "/Applications/Zed Preview.app"}'; }
records() { sort "$prev_file" 2>/dev/null | tr '\n' ';'; }
pointer() { q 's.get("pointer")'; }
counted() { poke 's["calls"] = 0'; run_script "$@"; }
bound() { _check "$1 uses at most $2 aerospace calls" "yes" "$(q '"yes" if s.get("calls", 0) <= '"$2"' else "no, %d" % s["calls"]')"; }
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
_match "the summon starts on the focused screen" "eval focus-monitor 2 && summon-workspace --fail-if-noop 3 && echo -- 'C|ok'; " "$(grep '^eval focus' "$log")"
_check "the pointer is re-centred on the window, on this screen" "window 301 on 2" "$(q 's["mouse"]') on $(pointer)"
_check "this screen's previous workspace is recorded" "DELL S2722QC|1;" "$(records)"
_check "the history holds the windows before and after" "301 101" "$(history)"

_section "show-workspace: a hidden workspace of the other screen comes here"
world
run_script show-workspace 5
_check "screen 2 shows 5, screen 1 still shows 2" "1:2 2:5" "$(screens)"
_check "the pointer lands on the window on this screen, not where it was last laid out" "window 501 on 2" "$(q 's["mouse"]') on $(pointer)"

_section "show-workspace: a missing workspace is created on this screen"
world
run_script show-workspace 4
_check "screen 2 shows the new 4, screen 1 is unchanged" "1:2 2:4" "$(screens)"
_check "every other screen keeps its windows" "1:201,202 2:" "$(shown)"
_check "this screen's previous workspace is recorded" "DELL S2722QC|1;" "$(records)"

_section "show-workspace: a workspace showing on another screen gets the focus there"
world
run_script show-workspace 2
_check "no screen changes" "1:2 2:1" "$(screens)"
_check "every screen keeps its windows" "1:201,202 2:101,102" "$(shown)"
_check "the focus moves to screen 1" "201@2" "$(focus_now)"
_check "no summon is sent" "0" "$(grep -c summon-workspace "$log")"
_check "the pointer is re-centred on that screen" "1" "$(pointer)"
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
_check "the pointer is re-centred on the window, on this screen" "window 201 on 2" "$(q 's["mouse"]') on $(pointer)"
_match "the trade is one request with a rollback" "eval focus-monitor 2 && summon-workspace --fail-if-noop 2 && (focus-monitor 1 && summon-workspace 1 && focus-monitor 2 && echo -- 'C|ok' || focus-monitor 2 && summon-workspace 1 && focus-monitor 1 && summon-workspace 2 && focus-monitor 2); " "$(grep '^eval focus' "$log")"
world
run_script swap-screens
_check "with no record and two screens it trades with the other one" "1:1 2:2" "$(screens)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf 'DELL S2722QC|5\nPHL 242E2F|7\nLG 27UL850|9\n' > "$prev_file"
run_script swap-screens
_check "the trade replaces both screens' G records and keeps the others" "DELL S2722QC|1;LG 27UL850|9;PHL 242E2F|2;" "$(records)"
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
poke 's["focus"]={"window":None,"workspace":"6"}; s["reply"]={"list-windows --focused": "N|abc"}'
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
_check "the pointer is re-centred on the window" "window 201 on 1" "$(q 's["mouse"]') on $(pointer)"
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
_check "a window on a hidden workspace of this screen is brought here" "1:2 2:3" "$(screens)"
_check "and focused" "301@3" "$(focus_now)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n501\n' > "$hist"
run_script previous-window
_check "a window on a hidden workspace of the other screen is brought here, the other screen keeps its windows" "1:201,202 2:501" "$(shown)"
_check "and focused" "501@5" "$(focus_now)"
_check "and this screen's previous workspace is recorded for G" "DELL S2722QC|1;" "$(records)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n501\n' > "$hist"
run_script previous-window
run_script previous-window
_check "pressed again, the round trip restores what each screen showed" "1:201,202 2:101,102" "$(shown)"
_check "and the window that had the focus" "101@1" "$(focus_now)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n202\n' > "$hist"
run_script previous-window
_check "a window showing on another screen gets the focus there, nothing moves" "202@2 1:201,202 2:101,102" "$(focus_now) $(shown)"
for reply in 'W|501|5|maybe' 'W|501|a;b|false'; do
  world
  mkdir -p "$work/tmp/aerospace-keys"; printf '101\n501\n' > "$hist"
  poke "s['reply']={'list-windows --all': '$reply'}"
  run_script previous-window
  _check "previous-window with a window line '$reply' does nothing" "" "$(changes)"
done
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n501\n' > "$hist"
poke 's["fail"] = ["summon-workspace --fail-if-noop 5"]'
run_script previous-window
_check "a refused summon of the previous window's workspace records nothing for G" "" "$(records)"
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
_check "no temporary file is left" "focus" "$(ls "$work/tmp/aerospace-keys" | tr '\n' ' ' | sed 's/ $//')"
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
for i in sorted(s["windows"], key=lambda i: (s["windows"][i]["app"], s["windows"][i]["title"])):
    w = s["windows"][i]
    m = next(m for m in s["monitors"] if m["id"] == s["workspaces"][w["workspace"]]["monitor"])
    sub = "%s - workspace %s - %s" % (w["title"], w["workspace"], m["name"])
    item = {"title": w["app"], "subtitle": sub, "arg": i, "match": "%s %s %s %s" % (w["app"], w["title"], w["workspace"], m["name"])}
    path = w.get("path", "/Applications/%s.app" % w["app"])
    if path and path != "NULL-APP-BUNDLE-PATH":
        item["icon"] = {"type": "fileicon", "path": path}
    want.append(item)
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
_check "the pointer is re-centred on the window, on this screen" "window 301 on 2" "$(q 's["mouse"]') on $(pointer)"
_match "the move starts on the focused screen" "eval focus-monitor 2 && move-node-to-workspace --window-id 301 1 && focus --window-id 301 && echo -- 'C|ok'; " "$(grep '^eval focus' "$log")"
_check "the history holds both windows" "301 101" "$(history)"
world
run_script window-picker here 501
_check "a window last laid out on the other screen is brought here with the pointer" "window 501 on 2 1" "$(q 's["mouse"]') on $(pointer) $(q 's["windows"]["501"]["workspace"]')"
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
  for reply in 'F|2|1|DELL S2722QC
F|1|2|PHL 242E2F' 'F|x|1|DELL S2722QC' 'F|2|1;x|DELL S2722QC' 'F|2|1'; do
    world
    mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n1|PHL 242E2F\n\n' > "$hist"
    poke "s['fail']=['list-windows --focused']; s['reply']={'list-workspaces --focused': $(python3 -I -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$reply")}"
    if [[ $script == show-workspace ]]; then run_script "$script" 3; else run_script "$script"; fi
    nothing "$script: a focused read of '${reply//$'\n'/\\n}' does nothing"
  done
  world
  mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n1|PHL 242E2F\n\n' > "$hist"
  poke 's["fail"]=["list-windows --focused"]'
  if [[ $script == show-workspace ]]; then run_script "$script" 3; else run_script "$script"; fi
  _check "$script: with a valid focused read the same setup does change the screens" "yes" "$(q '"yes" if [m["visible"] for m in s["monitors"]] != ["2", "1"] else "no"')"
  world
  mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
  poke 's["fail"]=["list-workspaces --focused"]'
  if [[ $script == show-workspace ]]; then run_script "$script" 3; else run_script "$script"; fi
  nothing "$script: a failed focused read does nothing"
done
world
poke 's["fail"]=["list-workspaces --all"]'
run_script show-workspace 3
nothing "show-workspace: a failed workspace read does nothing"
world
poke 's["fail"]=["list-workspaces --all"]'
run_script show-workspace 4
nothing "show-workspace: a failed workspace read does not create a workspace"
world
poke 's["reply"]={"list-workspaces --all": "W|1|true|2\nW|2|true|x\nW|3|false|2"}'
run_script show-workspace 2
nothing "show-workspace: a monitor id that is not a number does nothing"
world
poke 's["reply"]={"list-workspaces --all": "W|1|true|2\nW|2|true|1\nW|3|maybe|2"}'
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
poke 's["fail"]=["list-monitors"]'
run_script swap-screens
nothing "swap-screens: a failed monitor read does nothing"
world
poke 's["reply"]={"list-monitors": "M|1\nM|2|DELL S2722QC"}'
run_script swap-screens
nothing "swap-screens: a partner screen without a name does nothing"
world
poke 's["reply"]={"list-monitors": "M|mouse|PHL 242E2F\nM|2|DELL S2722QC"}'
run_script swap-screens
nothing "swap-screens: a partner monitor id that is not a number does nothing"
for reply in 'V|1|2;x
V|2|1' 'V|1|1
V|2|1' 'V|1|2
V|1|5
V|2|1'; do
  world
  mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
  poke "s['reply']={'list-workspaces --monitor all': $(python3 -I -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$reply")}"
  run_script swap-screens
  nothing "swap-screens: a partner workspace read of '${reply//$'\n'/\\n}' does nothing"
done
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
poke 's["fail"]=["list-workspaces --monitor all"]'
run_script swap-screens
nothing "swap-screens: a failed partner workspace read does nothing"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
poke 's["fail"]=["summon-workspace 1@1", "summon-workspace 1@2"]'
run_script swap-screens
_check "swap-screens: a failed rollback records nothing" "" "$(records)"
_check "swap-screens: and moves no pointer" "None" "$(q 's["mouse"]')"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
poke 's["fail"]=["list-workspaces --monitor 2"]'
run_script swap-screens
_check "swap-screens: a failed check read records nothing" "" "$(records)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\nabc\n' > "$hist"
run_script previous-window
nothing "previous-window: a history entry that is not a window id does nothing"
world
poke 's["broken"]=["eval list-monitors"]'
run_script focus-history
_check "focus-history: a read that exits non-zero records nothing" "|" "$(history)|$(mons)"
world
for reply in 'M|2|DELL S2722QC
M|1|PHL 242E2F
N|101' 'M|x|DELL S2722QC
N|101' 'M|2
N|101' 'M|2|
N|101' 'M|2|DELL S2722QC
N|abc' 'M|2|DELL S2722QC
N|101
N|102'; do
  world
  poke "s['reply']={'eval list-monitors': $(python3 -I -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$reply")}"
  run_script focus-history
  _check "focus-history: a read of '${reply//$'\n'/\\n}' records nothing" "|" "$(history)|$(mons)"
done
world
poke 's["reply"]={"list-windows --all": "[\n  {\n    \"app-name\" : \"A\",\n    \"monitor-name\" : \"M\",\n    \"window-title\" : \"t\",\n    \"workspace\" : \"1\"\n  },\n  {\n    \"app-name\" : 7,\n    \"monitor-name\" : \"M\",\n    \"window-id\" : 8,\n    \"window-title\" : \"t\",\n    \"workspace\" : \"1\"\n  },\n  {\n    \"app-name\" : \"C\",\n    \"monitor-name\" : \"M\",\n    \"window-id\" : \"9x\",\n    \"window-title\" : \"t\",\n    \"workspace\" : \"1\"\n  },\n  {\n    \"app-name\" : \"B\",\n    \"monitor-name\" : \"M\",\n    \"window-id\" : 9,\n    \"window-title\" : \"t\",\n    \"workspace\" : \"1\"\n  }\n]"}'
run_script window-picker list
_check "window-picker: an object without an id or with a non-string field is left out" '{"items":[{"title":"B","subtitle":"t - workspace 1 - M","arg":"9","match":"B t 1 M"}]}' "$out"
for reply in 'F|2|1|DELL S2722QC
F|1|2|PHL 242E2F' 'F|x|1|DELL S2722QC' 'F|2|1;x|DELL S2722QC'; do
  world
  poke "s['reply']={'list-workspaces --focused': $(python3 -I -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$reply")}"
  run_script window-picker here 301
  nothing "window-picker: a focused read of '${reply//$'\n'/\\n}' does nothing"
done
world
poke 's["fail"]=["list-workspaces --focused"]'
run_script window-picker here 301
nothing "window-picker: a failed focused read does nothing"
world
poke 's["fail"]=["list-windows --all"]'
run_script window-picker here 301
nothing "window-picker: a failed window read does nothing"
world
poke 's["reply"]={"list-windows --all": "W|301|maybe"}'
run_script window-picker here 301
nothing "window-picker: a visibility that is neither true nor false does nothing"

_section "focus changes make at most two aerospace calls, changes that bring windows from elsewhere three, list and the callback one"
world
counted show-workspace 3; bound "show-workspace on a hidden workspace" 3
world
counted show-workspace 2; bound "show-workspace on a workspace showing elsewhere" 2
world
counted show-workspace 1; bound "show-workspace on the workspace already here" 2
world
counted show-workspace 4; bound "show-workspace on a missing workspace" 3
world
run_script show-workspace 3
counted show-workspace --back; bound "show-workspace --back with a record" 3
_check "and it brought the recorded workspace back" "1:2 2:1" "$(screens)"
world
counted swap-screens; bound "swap-screens with a partner" 3
_check "and it traded" "1:1 2:2" "$(screens)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n201\n' > "$hist"
counted previous-window; bound "previous-window" 2
counted previous-window; bound "previous-window flipping back" 2
_check "and it flipped back" "101@1" "$(focus_now)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n301\n' > "$hist"
counted previous-window; bound "previous-window to a window on a hidden workspace" 3
_check "and the pointer is on that window" "window 301 on 2" "$(q 's["mouse"]') on $(pointer)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n202\n' > "$hist"
counted previous-window; bound "previous-window to a window showing on another screen" 2
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n301\n' > "$hist"
poke 's["laid"]["301"] = 1'
run_script previous-window
_check "previous-window re-centres after the layout when the window's last rect is stale" "window 301 on 2" "$(q 's["mouse"]') on $(pointer)"
world
mkdir -p "$work/tmp/aerospace-keys"; printf '101\n301\n' > "$hist"
poke 's["fail"] = ["focus --window-id 301"]'
run_script previous-window
_check "a failed focus on a hidden window moves no pointer" "None" "$(q 's["mouse"]')"
world
poke 's["laid"]["301"] = 1'
run_script window-picker there 301
_check "window-picker there re-centres after the layout when the window's last rect is stale" "window 301 on 2" "$(q 's["mouse"]') on $(pointer)"
world
eleven
poke 's["laid"]["701"] = 2'
run_script window-picker there ws:11
_check "window-picker there on a workspace item re-centres after the layout" "window 701 on 1" "$(q 's["mouse"]') on $(pointer)"
world
counted window-picker here 301; bound "window-picker here on a hidden workspace" 3
world
counted window-picker here 201; bound "window-picker here on a showing workspace" 2
world
counted window-picker there 301; bound "window-picker there on a hidden workspace" 3
world
counted window-picker there 201; bound "window-picker there on a showing workspace" 2
world
counted window-picker list; bound "window-picker list" 1
world
counted focus-history; bound "focus-history" 1

_section "window-picker list shows app icons"
world
poke 's["windows"]["101"]["path"] = "/Applications/Odd \"Q\" \\\\ \u65e5.app"; s["windows"]["102"]["path"] = ""; s["windows"]["201"]["path"] = "NULL-APP-BUNDLE-PATH"'
run_script window-picker list
icons=$(printf '%s' "$out" | python3 -I -c '
import json, sys
items = {i["arg"]: i for i in json.load(sys.stdin)["items"]}
s = json.load(open(sys.argv[1]))
ok = items["101"].get("icon") == {"type": "fileicon", "path": s["windows"]["101"]["path"]}
ok = ok and "icon" not in items["102"] and "icon" not in items["201"]
ok = ok and items["301"].get("icon") == {"type": "fileicon", "path": "/Applications/Mail.app"}
print("ok" if ok else "differs: %r" % items)
' "$state" 2>&1)
_check "each item has its app's icon, escaped, and none without a bundle path" "ok" "$icons"

_section "window-picker lists workspaces without a number key"
world
eleven
poke 's["workspaces"]["a;b"] = {"monitor": 1}; s["windows"]["801"] = {"app": "Bad", "title": "x", "workspace": "a;b"}; s["workspaces"]["_x"] = {"monitor": 1}; s["windows"]["802"] = {"app": "Bad", "title": "y", "workspace": "_x"}'
run_script window-picker list
listed=$(printf '%s' "$out" | python3 -I -c '
import json, sys
items = json.load(sys.stdin)["items"]
ws = [i for i in items if i["arg"].startswith("ws:")]
want = [{"title": "Workspace 11", "subtitle": "Arc, Zed", "arg": "ws:11", "match": "Workspace 11 Arc Zed", "icon": {"type": "fileicon", "path": "/Applications/Arc.app"}}]
print("ok" if ws == want and len(items) - len(ws) == 11 else "differs: %r" % ws)
' 2>&1)
_check "one item for workspace 11 with its apps and its first window's icon, none for 1-10 or a name with other characters" "ok" "$listed"
world
eleven
counted window-picker here ws:11
_check "here on a hidden workspace brings it to this screen" "1:2 2:11" "$(screens)"
_check "and records this screen's previous workspace" "DELL S2722QC|1;" "$(records)"
_check "and puts the pointer on its window here" "window 701 on 2" "$(q 's["mouse"]') on $(pointer)"
bound "window-picker here on a hidden workspace item" 3
world
eleven
poke 's["monitors"][0]["visible"] = "11"'
counted window-picker here ws:11
_check "here on a workspace showing on another screen focuses it there" "1:11 2:1 1" "$(screens) $(q 'next(m["id"] for m in s["monitors"] if m["visible"] == s["focus"]["workspace"])')"
_check "without a summon" "0" "$(grep -c summon-workspace "$log")"
bound "window-picker here on a showing workspace item" 2
world
eleven
poke 's["monitors"][1]["visible"] = "11"; s["focus"] = {"window": 701, "workspace": "11"}'
run_script window-picker here ws:11
_check "here on the workspace already here does nothing" "" "$(changes)"
world
eleven
run_script window-picker there ws:11
_match "there on a hidden workspace item shows it with workspace N" "eval workspace 11 && " "$(grep '^eval workspace' "$log")"
world
eleven
counted window-picker there ws:11
_check "there on a hidden workspace shows it on its own screen" "1:11 2:1" "$(screens)"
_check "and focuses it" "11" "$(q 's["focus"]["workspace"]')"
bound "window-picker there on a hidden workspace item" 3
world
eleven
poke 's["monitors"][0]["visible"] = "11"'
run_script window-picker there ws:11
_check "there on a workspace showing on another screen focuses it there" "1:11 2:1 11" "$(screens) $(q 's["focus"]["workspace"]')"
world
run_script window-picker here ws:12
_check "a workspace that does not exist is not created" "False" "$(q '"12" in s["workspaces"]')"
_check "and nothing changes" "" "$(changes)"
for args in "here ws:" "here ws:3" "here ws:10" "there ws:a;b" "here ws:11 x" "there ws:-x"; do
  world
  # shellcheck disable=SC2086
  run_script window-picker $args
  _check "'$args' does nothing" "0:" "$rc:$(cat "$log")"
done
world
eleven
poke 's["reply"]={"list-workspaces --all": "S|11|maybe|1"}'
run_script window-picker here ws:11
_check "a workspace visibility that is neither true nor false does nothing" "" "$(changes)"
world
eleven
poke 's["fail"]=["list-workspaces --all"]'
run_script window-picker here ws:11
_check "a failed workspace read does nothing" "" "$(changes)"
world
eleven
poke 's["reply"]={"list-workspaces --all": "S|11|true|x"}'
run_script window-picker here ws:11
_check "a workspace monitor id that is not a number does nothing" "" "$(changes)"
world
eleven
poke 's["fail"]=["summon-workspace --fail-if-noop 11"]'
run_script window-picker here ws:11
_check "a refused summon of a workspace item records nothing" "" "$(records)"

_section "the Alfred workflow opens on both hotkeys"
plist="$REPO_DIR/src/Library/Application Support/Alfred/Alfred.alfredpreferences/workflows/user.workflow.A8F3855A-740A-48E4-B799-F50CFC861561/info.plist"
tail -n +2 "$plist" > "$work/info.plist"
_check "the workflow plist is valid" "0" "$(/usr/bin/plutil -lint -s "$work/info.plist" >/dev/null 2>&1; echo $?)"
wiring=$(/usr/bin/plutil -convert json -o - "$work/info.plist" | python3 -I -c '
import json, sys
d = json.load(sys.stdin)
objs = {o["uid"]: o for o in d["objects"]}
keys = sorted((o["config"]["hotkey"], o["config"]["hotmod"], o["config"]["hotstring"], [c["destinationuid"] for c in d["connections"].get(u, [])]) for u, o in objs.items() if o["type"] == "alfred.workflow.trigger.hotkey")
filters = [u for u, o in objs.items() if o["type"] == "alfred.workflow.input.scriptfilter"]
print(len(filters) == 1 and keys == [(44, 917504, "/", filters), (79, 8388608, "F18", filters)])
')
_check "Ctrl+Opt+Shift+/ and F18 both open the one window list" "True" "$wiring"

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
: > "$log"
env TMPDIR="$work/tmp" STUB_LOG="$log" AEROSPACE_STUB_STATE="$state" STUB_KEYS_LOCK="$keys_lock" DOTFILES_BREW_PREFIXES="$work/brew" STUB_SLOW="eval focus-monitor" PATH="$stub:/usr/bin:/bin" /bin/bash "$SCRIPTS/show-workspace" 3 </dev/null >/dev/null 2>&1 &
runner=$!
sleep 0.5
env TMPDIR="$work/tmp" STUB_LOG="$log" AEROSPACE_STUB_STATE="$state" STUB_KEYS_LOCK="$keys_lock" DOTFILES_BREW_PREFIXES="$work/brew" PATH="$stub:/usr/bin:/bin" /bin/bash "$SCRIPTS/focus-history" </dev/null >/dev/null 2>&1
echo "callback done" >> "$log"
wait "$runner"
_check "a callback during a key script exits at once, before the key script ends" "callback done" "$(grep -v '^ ' "$log" | sed -n 3p)"
_check "and makes no aerospace call of its own" "0" "$(grep -c '^eval list-monitors' "$log")"

printf '\n%d passed, %d failed\n' "$passes" "$fails"
exit "$((fails > 0 ? 1 : 0))"
