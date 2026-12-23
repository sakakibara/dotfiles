#!/usr/bin/env bash
# Run with: bash etc/tests/stage_guard.sh   (from the repo root)
#
# The git staging tripwire: every command shape it must refuse, every shape
# it must let through, and the classes it cannot see (listed so nobody reads
# the hook as a security boundary).

set -uo pipefail

REPO_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
GUARD="$REPO_DIR/src/.agents/hooks/git-stage-guard.py"
fails=0; passes=0

_run() { python3 -c 'import json,sys; print(json.dumps({"tool_input": {"command": sys.argv[1]}}))' "$1" | python3 "$GUARD" 2>/dev/null; }
_blocked() {
  _run "$1"; local rc=$?
  if [[ $rc -eq 2 ]]; then printf '  ✓ blocks: %s\n' "$1"; passes=$((passes+1)); else printf '  ✗ should block (rc=%d): %s\n' "$rc" "$1"; fails=$((fails+1)); fi
}
_allowed() {
  _run "$1"; local rc=$?
  if [[ $rc -eq 0 ]]; then printf '  ✓ allows: %s\n' "$1"; passes=$((passes+1)); else printf '  ✗ should allow (rc=%d): %s\n' "$rc" "$1"; fails=$((fails+1)); fi
}
_section() { printf '\n%s\n' "$1"; }

_section "blanket flags, alone and in clusters"
for c in 'git add -A' 'git add --all' 'git add -u' 'git add --update' 'git add -Av' 'git add -vA' 'git add -Au .' \
         'git add --pathspec-from-file=-' 'git add --pathspec-from-file list'; do _blocked "$c"; done

_section "blanket pathspecs, quoted and not"
for c in 'git add .' 'git add ./' 'git add -- .' 'git add "."' "git add '*'" 'git add ./*' 'git add ../' 'git add :/' \
         'git add ":(glob)**"' 'git add $PWD' 'git add ~+' 'git add -v .'; do _blocked "$c"; done

_section "wrappers, shell keywords and git's own options are stripped"
for c in 'FOO=1 git add -A' 'env git add .' 'command git add .' 'sudo git add .' '\git add .' '/usr/bin/git add .' \
         'nohup git add -A' 'git -C sub add .' 'git -c core.hooksPath=x add .' 'git --git-dir=.git add .'; do _blocked "$c"; done

_section "stage is the same verb as add"
for c in 'git stage -A' 'git stage .' 'git stage --all' 'git stage .env'; do _blocked "$c"; done

_section "a long option is matched by the prefix git resolves"
for c in 'git add --al' 'git add --upd' 'git add --pathspec-from-fi list' 'git commit --incl -m x'; do _blocked "$c"; done

_section "later segments are checked too"
for c in 'echo ok && git add .' 'cd sub; git add -A' 'git status | cat; git add -u' $'git status\ngit add .' \
         'if true; then git add -A; fi' 'for f in a; do git add -A; done'; do _blocked "$c"; done

_section "commit -a and stash"
for c in 'git commit -a -m x' 'git commit -am x' 'git commit --all -m x' 'git commit -anm x' 'git stash' 'git stash push' 'git stash save wip'; do _blocked "$c"; done

_section ".env files"
for c in 'git add .env' 'git add .env.local' 'git add config/.env' 'git add src/a.py .env.production'; do _blocked "$c"; done

_section "explicit paths and look-alikes pass"
for c in 'git add path-A' 'git add foo-u' 'git add config.environment.json' 'git add src/.envrc.example' \
         'git add -p src/a.py' 'git add src/a.py src/b.py' 'git add -- src/a.py' 'git add ./src/a.py' \
         'git commit -m x' 'git commit -nm x' 'git commit --amend --no-edit' 'git stash push -- src/a.py' 'git stash list' 'git stash pop' \
         'git stash --help' 'git stash -h' 'git status' 'echo "git add ."' 'git log --all' 'git diff -u' \
         'git add --dry-run src/a.py' 'git stage src/a.py'; do _allowed "$c"; done

# Not covered, by design: sh -c and other interpreters, xargs, git aliases,
# and any wrapper process (ssh, docker, python) given the command as an
# argument. The tripwire reads text; those hide the text.
_section "documented gaps stay documented"
# Asserted as ALLOWED on purpose: if the guard ever starts catching these,
# the docstring's list of gaps is stale and this is where it shows.
for c in 'sh -c "git add -A"' 'eval "git add ."' 'git ls-files -o | xargs git add'; do _allowed "$c"; done


_section "separators, wrappers and their own options"
_blocked 'true & git add -A'
_blocked '(git add -A)'
_blocked 'eval git add -A'
_blocked 'timeout 5 git add -A'
_blocked 'nice -n 5 git add -A'
_blocked 'env -i git add -A'
_blocked 'sudo -u sho git add -A'
_blocked 'command -p git add -A'
_blocked 'stdbuf -o0 git add -A'
_blocked 'setsid git add -A'
_blocked 'doas git add -A'
_blocked 'script -q /dev/null git add -A'
_blocked 'sudo -u sho -g wheel git add -A'
_blocked 'sudo -g wheel -u sho git add -A'
_blocked 'env -u FOO -u BAR git add -A'
_blocked 'sudo -u sho -- git add -A'

_section "pathspecs that name the whole tree"
_blocked 'git add ./.'
_blocked 'git add ../..'
_blocked 'git add $PWD/'
_blocked 'git add ${PWD}/'
_blocked 'git add '\''**'\'''
_blocked 'git add '\''*.*'\'''
_blocked 'git add '\'':/*'\'''
_blocked 'git add :'
_blocked 'git add '\'':!zzz'\'''
_blocked 'git add .ENV'

_section "commit --include stages beyond the index, like -a"
_blocked 'git commit -i . -m wip'

_section "conventionally committed env templates are not secrets"
_allowed 'git add .env.example'
_allowed 'git add .env.sample'
_allowed 'git add .env.template'
_allowed 'git add docs/.env.example'
_allowed 'git add apps/web/.env.local.example'

# a redirection may lead the command
_blocked '>/dev/null git add -A'
_blocked '2>/dev/null git add -A'
_blocked '> /dev/null git stash'
_blocked '</dev/null git commit -a -m x'
# or be glued to the last word
_blocked 'git add -A>/dev/null'
_blocked 'git add .>/dev/null'
_blocked 'git add -A 2>/dev/null'
# the whole tree by other spellings
_blocked 'git add .envrc'
_blocked 'git add -i'
_blocked 'git add -p'
_blocked "git add $PWD"
_blocked "git add $PWD/"
_blocked 'git rm -r --cached .'
_blocked "git add ':(top)'"
_blocked "git add ':(glob)**'"
_blocked 'git add ../..'
# explicit paths in unusual spellings stay allowed
_allowed 'git add ../lib/util.py'
_allowed "git add ':(glob)src/**/*.py'"
_allowed "git add ':(literal)src/a[1].py'"
_allowed "git add ':(top)src/a.py'"
_allowed "git add $PWD/README.md"
_allowed 'git add -nA'
_allowed 'git add my.env.md'
_allowed 'git add -p src/a.py'
_allowed 'git rm --cached README.md'
# grouping and case labels
_blocked '(cd repo && git add -A)'
_blocked '(cd repo && git add .)'
_blocked '( ( git add -A ) )'
_blocked 'all) git add -A ;;'
_blocked 'case "$1" in
  all) git add -A ;;
esac'
_blocked 'git commit -p'
_blocked 'git stash push -p'
_blocked 'git stash push .'
_blocked 'git stash push --'
_blocked 'case "$1" in all) git add -A ;; esac'
_blocked 'case $x in all) git add . ;; esac'
# the letters after a value-taking short option are its value, not flags
for c in 'git commit -unormal -m x' 'git commit -uno -m x' 'git commit -Sabc -m x' 'git commit -Fpatch' 'git commit -ttpl -m x'; do _allowed "$c"; done
for c in 'git commit -uno -am x' 'git commit -na -m x' 'git commit -mfoo -a'; do _blocked "$c"; done
# -n is --no-verify on commit, not a dry run; a removal over a blanket pathspec
# is blocked with or without --cached; a wrapper's flag consumes a value only
# where that wrapper defines one
for c in 'git commit -n -a -m x' 'git commit -n --all -m x' 'sudo -n git add -A' 'git rm -r .' 'git rm -rf .' 'git rm -r --cached .'; do _blocked "$c"; done
for c in 'git commit -n -m x' 'git add --dry-ru -A' 'git add --dry -A' 'git rm -r src/old' 'nice -n 5 git add src/a.py'; do _allowed "$c"; done
_allowed 'git stash push src/a.py'
_allowed 'git stash push -m wip src/a.py'
_allowed 'git commit -m "-am is a message, not flags"'
_allowed 'git commit -m "(parenthesised)"'

_section "a quoted argument of a git or gh command that never runs it is one word"
_allowed "git commit -m 'docs: never stage blindly; git add . is refused'"
_allowed "gh pr create --body 'run tests | git add -A is banned'"
_allowed 'git commit -m "line one
git add -A is refused"'
_allowed "git stash push -m 'wip; git add .' -- file"
_allowed "git -C repo tag -a v1 -m \"a; git add -A\""
_allowed $'git commit -m \'it\'"\'"\'s; git add -A\''
_allowed "git stash push -m 'wip' src/a.py"
_allowed "git commit -m 'Fix the parser' -- src/a.py"
_allowed "git commit -m 'Fix the parser' src/a.py"
_allowed $'git commit -m "$(cat <<\'EOF\'\nRefuse blanket staging\n\ngit add -A is refused; name the paths\nEOF\n)"'
_allowed "git stash push -- 'src/a.py'"
_allowed "git commit -m 'fix the function; git add . is refused'"

_section "and only that: quotes elsewhere, or after a comment, heredoc or substitution, split as before"
for c in "git commit -m 'x' && git add ." "git commit -m \"it's\"; git add -A" \
         "echo 'a; git commit -m 'b; git add -A; c'" \
         "git commit -m 'a; git add -A ' | sh" "git commit -m 'a; git add -A ' 2>&1 | sh" \
         "git commit -m 'a; git add -A ' > >(sh)" "git log --format='x; git add -A ' | sh" \
         "git -c alias.x='!sh' commit -m 'a; git add -A '" "bash -c 'true; git add -A '" \
         $'# it\'s\ngit commit -m \'a; git add -A \'' \
         $'cat <<EOF\ndon\'t\nEOF\ngit commit -m \'a; git add -A \'' \
         $'git commit -m "$(date)"; git commit -m \'a; git add -A \'' \
         $'true # don\'t\ngit add -A # \'' $'echo "$(true; git add -A )"' \
         'git commit -m "$(date)" -a' $'git status $[1<<2]\ngit add -A' \
         $'git -c alias.x=\'!sh\' x <<EOF\ngit add -A\nEOF' \
         $'git commit -m "$(cat <<\'EOF\'\nAdd the thing\nEOF\n)" -a' $'git commit -m "$(cat <<\'EOF\'\nAdd the thing\nEOF\n)" --all' $'git commit -m "$(cat <<\'EOF\'\nAdd the thing\nEOF\n)" -- .' $'git commit -m "$(cat <<\'EOF\'\nAdd the thing\nEOF\n)" :/' "git commit -m 'Rename \`foo\`; update callers' -a" "git commit -m 'Fix #12; tidy' -a" 'git commit -m "Tidy" -m "Refs #3; see it" -a' 'git commit --author="A <a@x>" -m "a; b" -a' "git commit -m 'Fix the parser' ." "git commit -m 'Fix the parser' -- ." "git commit -m 'Fix the parser' :/" "git stash push -m -m '.'" "git commit -m 'Add the thing' -m -m '-a'" "git commit -t -m '-a'" "git commit -C -m '-a'" "git -c core.pager=cat commit -m 'a; git add -A '" "git commit -m 'x; git add -A ' >f" "git commit -m 'fix the thing' -a" "git commit -m \"x\" --all" "git -C repo commit -m 'x' -a" \
         "git commit -F 'msg.txt' -a" "git commit -m 'x' -i .env" "git commit \"-a\" -m x" "git commit '-am' msg" \
         "git commit -m 'a' -m \"\$(date; git add -A )\"" "git commit -m 'a;b' \$(true; git add -A )" \
         $'git commit -m "${x:-"\'"}" ; git add -A ; echo \'\'' \
         "git log -1 \${a['\$(true; git add -A >&2)']}" "git commit -F =(sh -c 'true; git add -A ')" \
         "exec > >(sh); git commit -m 'x; git add -A '" "git grep -O'true; git add -A; true' -e foo" \
         "git() { sh -c \"\$*\"; }; git commit -m 'x; git add -A '"; do _blocked "$c"; done

_section "a heredoc message is one word only where every shell reads it as one"
for c in $'git commit -m "$(cat <<\'EOF\'\nfirst\nEOF)"\ngit add -A\ngit commit -m "$(cat <<\'EOF\'\nsecond\nEOF\n)"' \
         $'git commit -m "$(cat <<\'EOF\'\nfirst\nEOF)" && git add -A && git commit -m "$(cat <<\'EOF\'\nsecond\nEOF\n)"' \
         $'sh -c -m "$(cat <<\'EOF\'\ngit add -A\nEOF\n)"' $'bash -c -m "$(cat <<\'EOF\'\ngit add -A\nEOF\n)"' \
         $'git commit -m "$(cat <<\'EOF\'\nChanges:\n1) quote the "name\ngit add -A\nEOF\n)"' \
         $'git commit -m "$(cat <<EOF\n$(true)\ngit add -A\nEOF\n)"' \
         $'echo $$\'\\\' x \'; git commit -m \'; git add -A; echo \'\'' \
         'git commit --message= "-a"' "git commit -m x -- -m '.'" "git commit -- -m '.'" \
         $'git commit -m "$(cat <<\'EOF\'\nmsg\\\nEOF\ngit add -A\nEOF\n)"' \
         $'git status # trailing \\\ngit add -A' \
         $'# stage everything \\\ngit add -A' \
         $'git status # C:\\\ngit add .' \
         $'echo done \\\\\ngit add -A' \
         $'git \\\n  add -A' \
         $'echo a\\ #x; git add \\\n  -A\n' \
         $'cat <<EOF > notes.txt\ndon\'t\nEOF\ngit add \\\n  -A\n' \
         $'(true)#c c \\\ngit add -A\n' \
         $'# see $(x) \\\ngit add -A\n' \
         $'echo "${x:-"don\'t"}"; git add \\\n  -A\n' \
         $'echo a\\;#x; git add \\\n  -A\n' \
         $'git commit -F - <<\'EOF\'\nfix: don\'t crash\nEOF\ngit add \\\n  -A\n'; do _blocked "$c"; done
for c in "git commit --fixup ':/'" "git commit --author '/' -m x" "git commit --date . -m x" \
         "git commit --message='Fix it; git add -A is refused'" \
         "gh api repos/o/r/issues -f body='git add -A; done'" \
         'git commit -m "Allow . in names; add tests" 2>&1 | tail -3' \
         'git commit -m "Strip leading / ; normalize" 2>&1 | tail -3' \
         'cd "$(git rev-parse --show-toplevel)" && git commit -m "Treat * as literal; escape globs"' \
         $'git status # check\ngit commit -m "Treat * as glob; add test"' \
         $'echo a\\ #x \\\ngit add -A'; do _allowed "$c"; done

_section "a staging flag after a quoted operator is seen whatever else the command holds"
for c in 'git commit -m "Fix x; add y" -a # note' 'git commit -m "a | b" --all # c' \
         'git commit -m "x && y" -i $(true)' 'git commit -m "$(cat <<'"'"'EOF'"'"'
Fix x; add y
EOF
)" -a # note' \
         'echo $(git add -A)' 'echo "$(git add .)"' 'cat <(git add -A)' 'x=`git add -A`' \
         $'cat <<EOF\n$(git add -A)\nEOF' $'cat <<EOF\n`git add .`\nEOF' \
         $'bash <<\'EOF\'\ngit add -A\nEOF' $'ssh host <<\'EOF\'\ngit add .\nEOF'; do _blocked "$c"; done

_section "a heredoc body that is only data is not read as commands"
for c in $'cat > notes.md <<\'EOF\'\ngit add .\nEOF' $'cat <<\'EOF\' >> log.txt\ngit add -A\nEOF' \
         $'git commit -F - <<\'EOF\'\nfeat: x\n\ngit add . is refused\nEOF' \
         $'cat <<EOF > notes.txt\nrun git add -A later\nEOF' \
         $'gh pr create --title t --body-file - <<\'EOF\'\nNever run git add -A\nEOF' \
         $'tee notes.md <<"EOF" >/dev/null\ngit add -A\nEOF\ngit status' \
         $'git -C sub tag -a v1 -F - <<\'EOF\'\ngit add -A\nEOF'; do _allowed "$c"; done

_section "a heredoc body anything may run stays read as commands"
for c in $'cat <<\'EOF\' | sh\ngit add -A\nEOF' $'{ cat <<\'EOF\'\ngit add -A\nEOF\n} | sh' \
         $'( cat <<\'EOF\'\ngit add -A\nEOF\n) | sh' $'if :; then cat <<\'EOF\'\ngit add -A\nEOF\nfi | sh' \
         $'eval "$(cat <<\'EOF\'\ngit add -A\nEOF\n)"' $'$(cat <<\'EOF\'\ngit add -A\nEOF\n)' \
         $'awk \'{system($0)}\' <<\'EOF\'\ngit add -A\nEOF' $'env -S \'sh -s\' cat <<\'EOF\'\ngit add -A\nEOF' \
         $'GIT_EDITOR=sh git commit -e -F - <<\'EOF\'\ngit add -A\nEOF' \
         $'git -c core.editor=sh commit -F - <<\'EOF\'\ngit add -A\nEOF' \
         $'git commit --edit -F - <<\'EOF\'\ngit add -A\nEOF' \
         $'hash -p /bin/sh cat\ncat <<\'EOF\'\ngit add -A\nEOF' $'functions[tee]=sh\ntee <<\'EOF\'\ngit add -A\nEOF' \
         $'PATH=/tmp cat <<\'EOF\'\ngit add -A\nEOF' $'read -r l <<\'EOF\'\ngit add -A\nEOF\n$l' \
         $'f() { sh; }; f <<\'EOF\'\ngit add -A\nEOF' $'sh < <(cat <<\'EOF\'\ngit add -A\nEOF\n)' \
         $'cat <<$\'E\\x4fF\'\nnote\nEOF\ngit add -A\nE\\x4fF' \
         $'cat <<\'EOF\'\nnote\\\nEOF\ngit add -A\nEOF' \
         $'cat <<EOF\n$(true; git add -A )\nEOF' $'cat "${x:-\'}"\'}" <<EOF #\'\ngit add -A\nEOF' \
         $'cat <<EOF >> f\nx\nEOF\ngit add -A' $'[[ -n x ]] && cat <<\'EOF\'\ngit add -A\nEOF' \
         $'/bin/cat <<\'EOF\'\ngit add -A\nEOF'; do _blocked "$c"; done

_section "a body is data only in a plain command that nothing else can rebind or reroute"
for c in $'true;# ; cat <<\'EOF\'\ngit add -A\nEOF' $'true &&# ; cat <<\'EOF\'\ngit add -A\nEOF' \
         $'cat \\>|sh <<\'EOF\'\ngit add -A\nEOF' $'cat \\>&sh <<\'EOF\'\ngit add -A\nEOF' \
         $'cat <<\'\'\ncat <<\'EOF\'\n\ngit add -A\nEOF' $'cat ${x:-{a} <<\'EOF\' }\ngit add -A\nEOF' \
         $'true[;cat <<\'EOF\' ]\ngit add -A\nEOF' $'cat ( ) ( sh )\ncat <<\'EOF\'\ngit add -A\nEOF' \
         $'commands[cat]=/bin/sh\ncat <<\'EOF\'\ngit add -A\nEOF' $'BASH_CMDS[cat]=/bin/sh\ncat <<\'EOF\'\ngit add -A\nEOF' \
         $'x=\'$(sh)\'\ncat <<\'EOF\' > "${x@P}"\ngit add -A\nEOF' $'x=\'$(sh)\'\ncat <<\'EOF\' > ${(e)x}\ngit add -A\nEOF' \
         $'cat <<\'EOF\' > *(e:sh:)\ngit add -A\nEOF' $'mkfifo p; sh <p & cat <<\'EOF\' >p\ngit add -A\nEOF' \
         $'git commit <<\'EOF\'\ngit add -A\nEOF' $'git notes edit <<\'EOF\'\ngit add -A\nEOF' \
         $'cat <<\'EOF\' |\nsh\ngit add -A\nEOF'; do _blocked "$c"; done
for c in $'git notes add -F - <<\'EOF\'\ngit add -A\nEOF' $'cd ~/repo && git commit -F - <<\'EOF\'\ngit add -A is refused\nEOF'; do
  _allowed "$c"; done

_section "the lexer stays bounded"
_bounded() {
  local rc=0
  printf '%s' "$1" | python3 -c 'import json, subprocess, sys; r = subprocess.run([sys.executable, sys.argv[1]], input=json.dumps({"tool_input": {"command": sys.stdin.read()}}), text=True, capture_output=True, timeout=10); sys.exit(r.returncode)' "$GUARD" 2>/dev/null || rc=$?
  if [[ $rc -eq 2 ]]; then printf '  ✓ blocks in time: %s\n' "$2"; passes=$((passes+1)); else printf '  ✗ should block in time (rc=%d): %s\n' "$rc" "$2"; fails=$((fails+1)); fi
}
_bounded "$(python3 -c 'print("echo " + "$(" * 400 + "true" + ")" * 400 + "; git add -A")')" "deep nesting"
_bounded "$(python3 -c 'print("".join("cat <<E%d\nx\nE%d\n" % (i, i) for i in range(2000)) + "git add -A")')" "many heredocs"
_bounded "$(python3 -c 'print("cat " + "<<A " * 3000 + "\n" + "x\nA\n" * 3000 + "git add -A")')" "many heredocs on one line"
_bounded "$(python3 -c 'print("git commit -m \"" + "x" * 400000 + "\" -a")')" "a long message"
_bounded "$(python3 -c 'print("echo " + ">|x" * 20000 + "; git add -A")')" "many redirections"

printf '\n%d passed, %d failed\n' "$passes" "$fails"
exit "$((fails > 0 ? 1 : 0))"
