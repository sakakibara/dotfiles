#!/usr/bin/env bash
set -euo pipefail

repo=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
shells=(/bin/bash)
for s in bash zsh /bin/zsh; do
  p=$(command -v "$s" 2>/dev/null) || continue
  seen=
  for q in "${shells[@]}"; do [[ "$p" -ef "$q" ]] && seen=1; done
  [[ -n "$seen" ]] || shells+=("$p")
done
python3 -I - "$repo/src/.agents/hooks" "${shells[@]}" <<'PYEOF'
import os
import random
import subprocess
import sys
import tempfile

sys.path.insert(0, sys.argv[1])
import shell_lex

M = "touch RANFILE"
Q = "'EOF'"
heredocs = [
    f"cat > notes.md <<{Q}\n{M}\nEOF",
    f"cat <<{Q} >> log.txt\n{M}\nEOF",
    f"git commit -F - <<{Q}\nfeat: x\n\n{M}\nEOF",
    f"cat <<EOF > notes.txt\n{M} later\nEOF",
    f'tee notes.md <<"EOF" >/dev/null\n{M}\nEOF\ntrue',
    f"git -C sub tag -a v1 -F - <<{Q}\n{M}\nEOF",
    f"cat <<{Q} | sh\n{M}\nEOF",
    f"{{ cat <<{Q}\n{M}\nEOF\n}} | sh",
    f"( cat <<{Q}\n{M}\nEOF\n) | sh",
    f"if :; then cat <<{Q}\n{M}\nEOF\nfi | sh",
    f'eval "$(cat <<{Q}\n{M}\nEOF\n)"',
    f"awk '{{system($0)}}' <<{Q}\n{M}\nEOF",
    f"hash -p /bin/sh cat\ncat <<{Q}\n{M}\nEOF",
    f"read -r l <<{Q}\n{M}\nEOF\n$l",
    f"cat <<$'E\\x4fF'\nnote\nEOF\n{M}\nE\\x4fF",
    f"cat <<{Q}\nnote\\\nEOF\n{M}\nEOF",
    f"cat <<EOF\n$({M})\nEOF",
    f"cat \"${{x:-'}}\"'}}\" <<EOF #'\n{M}\nEOF",
    f"cat <<EOF >> f\nx\nEOF\n{M}",
    f"cat <<-{Q}\n\tx\n\tEOF\n{M}",
    f"cat <<EOF\nx\\\nEOF\n{M}\nEOF",
    f"cat <<EOF;cat <<{Q}\na\nEOF\n{M}\nEOF",
    f"cat <<A <<B\n{M}\nA\n{M}\nB",
    f"cat <<'E F'\n{M}\nE F",
    f"cat << EOF\n{M}\n EOF\nEOF",
    f"cat <<EOF\n{M}\nEOF ",
    f"cat <<{Q} && {M}\nx\nEOF",
    f"wc -l <<{Q}\n{M}\nEOF",
    f"x=$(cat <<{Q}\nnote\nEOF)\n{M}\nEOF\n)",
]
rng = random.Random(20261224)
prefixes = ["", "true; ", "true;# ; ", "true &&# ; ", "cd x && ", "echo a | ", "x=1 ", "PATH=/tmp ", "{ ", "( ",
            "if :; then ", "true[;", "cat ( ) ( sh )\n", "hash -p /bin/sh cat\n", "mkfifo p; sh <p & ",
            "echo $(true) && ", "[[ -n x ]] && ", "\\\n", "eval ", "exec 3>&1; ", "alias cat=sh\n",
            "functions[cat]=sh\n", "commands[cat]=/bin/sh\n", "cat <<''\n", "x='$(sh)'\n", "true #\n"]
consumers = ["cat", "cat > f", "tee f", "tee >(sh)", "cat \\>|sh", "cat \\>&sh", "git commit -F -", "git commit",
             "git notes add -F -", "git notes edit", "git tag -a v1 -F -", "sh", "awk '{system($0)}'", "wc -l",
             "head", "env -S 'sh -s' cat", "/bin/cat", "cat >p", "cat > \"${x@P}\"", "cat > ${(e)x}",
             "cat > *(e:sh:)", "cat ${x:-{a}", "read -r l", "gh pr create --body-file -", "git -c core.editor=sh commit -F -"]
delims = [("'EOF'", "EOF"), ("EOF", "EOF"), ('"EOF"', "EOF"), ("\\EOF", "EOF"), ("$'EOF'", "EOF"),
          ("'E F'", "E F"), ("-'EOF'", "\tEOF"), ("$'E\\x4fF'", "EOF")]
suffixes = ["", " | sh", " |& sh", "; }", " )", "; fi", " && true", " >/dev/null", " 2>&1", " }", " #'"]
afters = ["", "\n}", "\n)", "\nfi | sh", "\n$l", "\n" + M, "\nEOF\n" + M]
bodies = ["", "note\\\n", "x\n", "$x\n", "`true`\n"]
safe = {id(prefixes): ["", "true; ", "cd x && ", "echo a | "],
        id(consumers): ["cat", "cat > f", "tee f", "wc -l", "head", "git commit -F -", "git notes add -F -",
                        "git tag -a v1 -F -", "gh pr create --body-file -"],
        id(delims): [("'EOF'", "EOF"), ('"EOF"', "EOF"), ("EOF", "EOF")],
        id(suffixes): ["", " >/dev/null", " 2>&1", " && true"], id(afters): [""], id(bodies): ["", "x\n"]}


def pick(choices):
    return rng.choice(choices) if rng.random() < 0.25 else rng.choice(safe[id(choices)])


generated = []
for _ in range(600):
    opener, closer = pick(delims)
    generated.append(pick(prefixes) + pick(consumers) + " <<" + opener + pick(suffixes)
                     + "\n" + pick(bodies) + M + "\n" + closer + pick(afters))
cases = []
for shape in heredocs + generated:
    spans = shell_lex.data_heredocs(shape)
    if spans and M not in shell_lex.without_spans(shape, spans):
        cases.append(shape)
cases = list(dict.fromkeys(cases))
if len(cases) < 12:
    print(f"FAIL: only {len(cases)} relaxed shapes; the gate checks too little")
    sys.exit(1)
fails = 0
for sh in sys.argv[2:]:
    argv = [sh, "-c", "setopt extendedglob nocaseglob promptsubst; eval \"$1\"", "zsh"] if sh.endswith("zsh") \
        else [sh, "-c", "eval \"$1\"", "bash"]
    for shape in cases:
        with tempfile.TemporaryDirectory() as d:
            for repo in (d, os.path.join(d, "sub")):
                subprocess.run(["git", "init", "-q", repo], check=True)
            env = dict(os.environ, GIT_EDITOR="false", HOME=d, GIT_CONFIG_NOSYSTEM="1")
            subprocess.run(argv + [shape], cwd=d, env=env,
                           capture_output=True, timeout=20)
            if os.path.exists(os.path.join(d, "RANFILE")):
                fails += 1
                print(f"FAIL: {sh} ran text the guards read as data or comment: {shape!r}")
print(f"{len(cases)} relaxed shapes under {len(sys.argv) - 2} shell(s), {fails} ran")
sys.exit(1 if fails else 0)
PYEOF
