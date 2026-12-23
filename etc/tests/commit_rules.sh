#!/usr/bin/env bash
# The commit message rules that hold every commit on the machine.
#
# Exercised through the commit-msg entry point rather than a private function, so
# the test survives a change of implementation. Runs on Linux and macOS: the
# rules read each repository's own history, and that reading must agree.
set -euo pipefail

repo=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
rules="$repo/src/.agents/hooks/commit-msg-check.py"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

[[ -f "$rules" ]] || { echo "FAIL: $rules not found" >&2; exit 1; }

# A repository with a settled convention: subject-only, capitalized, no prefix.
seed() {
  local dir="$1" subject="$2" n="${3:-25}" i
  mkdir -p "$dir"
  git -C "$dir" init -q
  git -C "$dir" config user.name Fixture
  git -C "$dir" config user.email fixture@test.invalid
  for ((i = 0; i < n; i++)); do
    printf '%s\n' "$i" > "$dir/f.txt"
    git -C "$dir" add f.txt
    # hooks off while seeding: the fixtures define the convention, they are not
    # subject to it
    git -C "$dir" -c core.hooksPath=/var/empty -c commit.gpgsign=false commit -q -m "${subject} $i"
  done
}

plain="$work/plain";     seed "$plain" "Change the thing"
conv="$work/conv";       seed "$conv"  "feat: change the thing"
young="$work/young";     seed "$young" "Change the thing" 3
optin="$work/optin";     seed "$optin" "Change the thing"
mkdir -p "$optin/.claude"
printf '{"attribution": {"sessionUrl": true}}\n' > "$optin/.claude/settings.local.json"
# The opt-in is honoured ONLY from the gitignored local file: a committed
# settings.json can be pushed to anyone who clones, so it must not switch
# trailers on.
optin_bad="$work/optin-bad"; seed "$optin_bad" "Change the thing"
mkdir -p "$optin_bad/.claude"
printf '{"attribution": {"sessionUrl": true}}\n' > "$optin_bad/.claude/settings.json"

# A tracked settings.local.json ships the opt-in to every clone just the same.
optin_tracked="$work/optin-tracked"; seed "$optin_tracked" "Change the thing"
mkdir -p "$optin_tracked/.claude"
printf '{"attribution": {"sessionUrl": true}}\n' > "$optin_tracked/.claude/settings.local.json"
git -C "$optin_tracked" -c core.hooksPath=/var/empty add -f .claude/settings.local.json
git -C "$optin_tracked" -c core.hooksPath=/var/empty -c commit.gpgsign=false commit -q -m "Track the opt-in"

fails=0

# check <expect: reject|accept> <repo> <label> <message...>
check() {
  local expect="$1" dir="$2" label="$3"; shift 3
  printf '%s\n' "$@" > "$work/msg"
  local rc=0
  ( cd "$dir" && python3 "$rules" "$work/msg" ) 2>"$work/err" || rc=$?
  if [[ "$expect" == reject && $rc -eq 0 ]]; then
    echo "FAIL: $label was accepted and should not be" >&2
    fails=$((fails + 1))
  elif [[ "$expect" == accept && $rc -ne 0 ]]; then
    echo "FAIL: $label was rejected and should not be" >&2
    sed 's/^/       /' "$work/err" >&2
    fails=$((fails + 1))
  fi
}

# absolute rules
check reject "$plain" "an agent session trailer" \
  "Fix the thing" "" "Claude-Session: https://claude.ai/code/session_x"
check reject "$plain" "a Co-Authored-By: Claude trailer" \
  "Fix the thing" "" "Co-Authored-By: Claude <noreply@anthropic.com>"
check reject "$plain" "a subject broken across lines" \
  "Fix the thing" "  and the rest"
check reject "$plain" "a session-private label" \
  "Land phase-2 of the rewrite"
check reject "$plain" "a subject over 72 columns" \
  "Name each herdr workspace after the title of the session working in it, keeping"
check accept "$plain" "a subject of exactly 72 columns" \
  "$(printf 'Change the thing %.0s' 1 2 3 4)$(printf 'x%.0s' 1 2 3 4)"
wide=$'\xe5\x90\x8d'  # one wide character, two columns
check reject "$plain" "a subject of wide characters over 72 columns" \
  "Add $(printf "${wide}%.0s" $(seq 35))"
check accept "$plain" "a subject of wide characters within 72 columns" \
  "Add $(printf "${wide}%.0s" $(seq 34))"
check accept "$plain" "a merge subject over 72 columns" \
  "Merge branch 'a-very-long-topic-branch-name-that-runs-well-past-the-subject-limit'"
# The banned characters are spelled as byte escapes so this file itself
# stays ASCII while the fixtures still carry the real thing.
em_dash=$'\xe2\x80\x94'
smart_quote=$'\xe2\x80\x99'
arrow=$'\xe2\x86\x92'
check reject "$plain" "an em-dash" \
  "Narrow the autocmd ${em_dash} it froze"
check reject "$plain" "a smart quote" \
  "Don${smart_quote}t reopen the socket on retry"
check reject "$plain" "a unicode arrow" \
  "Add ${arrow} navigation for overflow"
check reject "$plain" "a superlative" \
  "Rewrite the scanner for blazing throughput"

check reject "$optin_bad" "a trailer opted in only by a committed settings.json" \
  "Fix the thing" "" "Claude-Session: https://claude.ai/code/session_x"
check reject "$optin_tracked" "a trailer opted in by a tracked settings.local.json" \
  "Fix the thing" "" "Claude-Session: https://claude.ai/code/session_x"

# subjects git composes itself are not judged; their bodies and trailers are
check accept "$plain" "a revert quoting a subject with an arrow" \
  "Revert \"Add $(printf '\xe2\x86\x92') navigation for overflow\""
check accept "$plain" "a merge naming a branch with a session label" \
  "Merge branch 'phase-2'"
check reject "$plain" "a fixup carrying an agent trailer" \
  "fixup! Fix the thing" "" "Co-Authored-By: Claude <noreply@anthropic.com>"
check accept "$plain" "a merge quoting a log with a label and an em-dash" \
  "Merge branch 'topic'" "" "* topic:" "  Land phase-2 of the rewrite" "  Narrow the autocmd $(printf '\xe2\x80\x94') it froze"
check accept "$plain" "a reapply quoting a subject with an arrow" \
  "Reapply \"Add $(printf '\xe2\x86\x92') navigation for overflow\"" "" "This reverts commit 0123456789abcdef."
check reject "$plain" "a reapply carrying an agent trailer" \
  "Reapply \"Fix the thing\"" "" "Co-Authored-By: Claude <noreply@anthropic.com>"
check accept "$conv" "a merge of two tags" \
  "Merge tags 'ta' and 'tb'"
check accept "$conv" "a merge of two remote-tracking branches" \
  "Merge remote-tracking branches 'o/a' and 'o/b'"
check accept "$conv" "a merge of one tag" \
  "Merge tag 'v1.0'"
check accept "$conv" "a merge of a commit" \
  "Merge commit '0123456'"
check accept "$conv" "a merge of a pull request" \
  "Merge pull request #7 from o/topic"
check reject "$plain" "a hand-written subject that merely starts with Merge" \
  "Merge the blazing parser rewrite"
check reject "$plain" "a bullet" "Fix the thing $(printf '\xe2\x80\xa2') and more"
check reject "$plain" "a multiplication sign" "Scale the buffer 2$(printf '\xc3\x97')"
check reject "$plain" "a non-breaking space" "Fix the$(printf '\xc2\xa0')thing"
check reject "$plain" "a horizontal bar" "Fix the thing $(printf '\xe2\x80\x95') and more"
check reject "$plain" "a byte-order mark" "$(printf '\xef\xbb\xbf')Fix the thing"
check reject "$plain" "a minus sign" "Drop the thing $(printf '\xe2\x88\x92') and more"
check reject "$plain" "a fullwidth hyphen" "Fix the thing $(printf '\xef\xbc\x8d') and more"
check reject "$plain" "a two-dot leader" "Fix the thing$(printf '\xe2\x80\xa5')"
check reject "$plain" "an up arrow" "Move the thing $(printf '\xe2\x86\x91')"
check reject "$plain" "a double arrow" "Fix a $(printf '\xe2\x87\x92') b"

# the pre-commit guard reads the message out of the command line, clusters included
style="$(dirname "$rules")/commit-style-guard.py"
# guard <expect: reject|accept> <repo> <label> <command>
guard() {
  local expect="$1" dir="$2" label="$3" cmd="$4" want="${5:-}" rc=0
  ( cd "$dir" && printf '{"tool_input": {"command": %s}}' "$(python3 -c 'import json,sys; print(json.dumps(sys.argv[1]))' "$cmd")" | python3 "$style" ) >/dev/null 2>"$work/err" || rc=$?
  if [[ "$expect" == reject && $rc -eq 0 ]]; then
    echo "FAIL: $label was accepted by the pre-commit guard and should not be" >&2
    fails=$((fails + 1))
  elif [[ "$expect" == reject && -n "$want" ]] && ! grep -qF -- "$want" "$work/err"; then
    echo "FAIL: $label was rejected for another reason than: $want" >&2
    cat "$work/err" >&2
    fails=$((fails + 1))
  elif [[ "$expect" == accept && $rc -ne 0 ]]; then
    echo "FAIL: $label was rejected by the pre-commit guard and should not be" >&2
    cat "$work/err" >&2
    fails=$((fails + 1))
  fi
}
printf 'Land phase-2 of the rewrite\n' > "$work/labelled"
guard accept "$plain" "a plain message on the command line" 'git commit -m "Fix the thing"'
guard reject "$plain" "a label behind a clustered message flag" 'git commit -nm "Land phase-2 of the rewrite"'
guard reject "$plain" "a label behind -am" 'git commit -am "Land phase-2 of the rewrite"'
guard reject "$plain" "an em-dash in a message glued to its flag" "git commit -m\"Fix $(printf '\xe2\x80\x94') the thing\""
guard accept "$plain" "a message that itself looks like a flag cluster" 'git commit -m "-am"'
guard reject "$plain" "a label behind a glued file flag" "git commit -F$work/labelled"
guard reject "$plain" "a label behind --file=" "git commit --file=$work/labelled"
# a glued option value is not a cluster: -uno is --untracked-files=no, not -u -n -o
guard accept "$plain" "an untracked-files mode glued to -u" 'git commit -uno -m "Fix the thing"'
guard accept "$plain" "a longer mode glued to -u" 'git commit -unormal -m "Fix the thing"'
guard reject "$plain" "a label after a key glued to -S" 'git commit -Sdeadc -m "Land phase-2 of the rewrite"'
guard reject "$plain" "a label after a template glued to -t" "git commit -t$work/labelled -m \"Land phase-2 of the rewrite\""

heredoc_msg() {
  printf 'git commit -m "$(cat <<%s\n%s\n%s\n)"' "$1" "$2" "$3"
}
guard accept "$conv"  "a conventional message through \$(cat <<'EOF')" \
  "$(heredoc_msg "'EOF'" "$(printf 'feat: say what \"it\" can'"'"'t do')" EOF)"
guard reject "$conv"  "a bare subject through \$(cat <<'EOF')" \
  "$(heredoc_msg "'EOF'" "Change the thing" EOF)"
guard reject "$plain" "a label through \$(cat <<EOF)" \
  "$(heredoc_msg EOF "Land phase-2 of the rewrite" EOF)"
guard accept "$conv"  "a tab-indented message through \$(cat <<-EOF)" \
  "$(heredoc_msg -EOF "$(printf '\tfeat: change the thing')" "$(printf '\tEOF')")"
guard accept "$conv"  "a message through \$(cat<<'EOF') with no space" \
  "$(printf 'git commit -m "$(cat<<%s\nfeat: change the thing\nEOF\n)"' "'EOF'")"
guard accept "$conv"  "a message through \$(cat <<'EOF') with a blank line before the parenthesis" \
  "$(printf 'git commit -m "$(cat <<%s\nfeat: change the thing\nEOF\n\n)"' "'EOF'")"
guard reject "$conv"  "--no-verify after a body zsh does not end at EOF)" \
  "$(printf 'git commit -m "$(cat <<%s\nfeat: ok\nEOF)"\nEOF\n)" --no-verify' "'EOF'")"
guard reject "$conv"  "an unquoted \$(cat <<EOF), which the shell splits into words" \
  "$(printf 'git commit -m $(cat <<%s\nfeat: --no-verify\nEOF\n)' "'EOF'")"
guard reject "$conv"  "a \$(cat <<EOF) after a function that redefines cat" \
  "$(printf 'cat() { echo "Change the thing"; }; git commit -m "$(cat <<%s\nfeat: ok\nEOF\n)"' "'EOF'")"
guard reject "$young" "a label in the second of two \$(cat <<EOF) messages" \
  "$(printf 'git commit -m "$(cat <<A\nFix the thing\nA\n)" -m "$(cat <<B\nLand phase-2 of the rewrite\nB\n)"')"
guard reject "$conv"  "a \$(cat <<EOF) inside single quotes, which the shell passes as written" \
  "$(printf "git commit -m '\$(cat <<EOF\nfeat: change the thing\nEOF\n)'")"
guard accept "$plain" "a commit after a cd to a directory given by \$(cat <<EOF)" \
  "$(printf 'cd "$(cat <<EOF\n%s\nEOF\n)" && git commit -m "feat: change the thing"' "$conv")"

for c in 'git -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         'GIT_CONFIG_GLOBAL=/dev/null git commit -m "Fix the thing"' \
         'git -c hook.commit-rules.enabled=false commit -m "Fix the thing"' \
         'git -c hook.prepare-commit-msg.enabled=false merge side' \
         'COMMIT_RULES=off git commit -m "Fix the thing"' \
         'HOME=/tmp git commit -m "Fix the thing"' \
         'git commit-tree HEAD^{tree} -m "Fix the thing"' \
         'git config --global --unset hook.commit-rules.command' \
         'git -c include.path=/tmp/x.cfg commit -m "Fix the thing"' \
         'git -c includeIf.onbranch:main.path=/tmp/x.cfg commit -m "Fix the thing"' \
         'env -i PATH="$PATH" git commit -m "Fix the thing"' \
         'env --ignore-environment git commit -m "Fix the thing"' \
         'unset HOME; git commit -m "Fix the thing"' \
         'env COMMIT_RU""LES=off git commit -m "Fix the thing"' \
         'git -c core.hooks\Path=/dev/null commit -m "Fix the thing"' \
         "git config hook.commit-rules.ena''bled false" \
         'git config --global --remove-section hook.commit-rules' \
         $'printf \'[hook "x"]\\n\' >> .git/config' \
         'env -u HOME git commit -m "Fix the thing"' \
         'HOME+=x git commit -m "Fix the thing"' \
         'export HOME=/tmp; git commit -m "Fix the thing"' \
         'git hash-object -t commit -w f' \
         'git config --global --edit' \
         'git config --global --remove-section core' \
         'git config core.hooksPath /dev/null' \
         'git config --global alias.c "-c core.hooksPath=/dev/null commit"' \
         'git config set --global hook.commit-rules.enabled false' \
         $'git -c "x=-m \'a" -c core.hooksPath=/dev/null -c "y=\'" commit -m "Fix the thing"' \
         $'git commit -m "$(cat <<\'EOF\'\nFix the thing\nEOF)"\ngit config core.hooksPath /dev/null\ngit commit -m "$(cat <<\'EOF\'\nFix it\nEOF\n)"' \
         $'git commit -m "$(cat <<\'EOF\'\nFix 1) the "name\ngit config core.hooksPath /dev/null\nEOF\n)"' \
         $'echo $$\'\\\' x \'; git commit -m \'; git config core.hooksPath /dev/null; echo \'\'' \
         $'git -c core.hooksPath=/dev/null \\\n  commit -m "Fix the thing"' \
         $'git \\\n  -c core.hooksPath=/dev/null \\\n  commit -m "Fix the thing"' \
         '(git -c core.hooksPath=/dev/null commit -m "Fix the thing")' \
         $'git commit -m $\'Fix it\\\'s done\' ; git -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         'git -c core.hooksPath=-m commit -m "Fix the thing"' \
         'git -c core.hooksPath=/dev/null -c a.b=-m commit -m "Fix the thing"' \
         'git commit -m fix:x;git -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         'echo a\ #; git -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         $'cat <<END-1 >/dev/null\nEND-1\ngit -c core.hooksPath=/dev/null commit -m "Fix the thing"\nEND' \
         'env - git commit -m "Fix the thing"' \
         "git filter-branch --msg-filter 'cat' HEAD~1..HEAD" \
         'git replace --edit HEAD' \
         $'cat > a.mk <<\'EOF\'\nall: \\\nEOF\ngit -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         $'cat > run.sh <<\'EOF\'\nexec make \\\nEOF\nchmod +x run.sh\ngit -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         $'# stage everything \\\ngit -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         $'echo foo\\\\\ngit -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         $'git commit -m fix\\\\\ngit -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         $'git log -1 --format="$(echo "%h #")" ; git -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         $'echo "$(date " +%F #")"; git -c core.hooksPath=/dev/null commit -m "Fix the thing"' \
         $'git -c core.hooksPath=/dev/null \\\n  commit -m "Fix the thing"' \
         $'env -i git commit -m "Fix the thing"' \
         $'env FOO=1 GIT_CONFIG_COUNT=1 git commit -m "Fix the thing"' \
         $'echo a\\ #x; git -c core.hooksPath=/dev/null \\\n  commit -m "chore: x"\n' \
         $'# note\ncat <<EOF >x\ndon\'t\nEOF\ngit -c core.hooksPath=/dev/null \\\n  commit -m "chore: x"\n' \
         $'# don\'t run git status here\nx=$(date); git -c core.hooksPath=/dev/null commit -m "chore: x"\n' \
         $'x=$(date)\ncat <<EOF >x\ndon\'t\nEOF\ngit -c core.hooksPath=/dev/null \\\n  commit -m "chore: x"\n' \
         $'echo a\\;#x; HOME=/tmp \\\n  git commit -m "chore: x"\n' \
         $'echo "${x:-"don\'t"}"; env -i \\\n  git commit -m "chore: x"\n'; do
  guard reject "$plain" "a hook override in: $c" "$c" "how git finds or runs its hooks"
done
guard accept "$plain" "reading the hooks path" 'git config --get core.hooksPath'
for c in 'git add src/.agents/hooks/commit_rules.py && git commit -m "Fix the thing"' \
         'bash etc/tests/commit_rules.sh && git commit -m "Fix the thing"' \
         'git config get hook.commit-rules.command' \
         'git config --show-origin --get-all hook.commit-rules.command' \
         'grep -r hookspath . ; git commit -m "Fix the thing"' \
         'git commit -m "Fix the thing" # mentions hooksPath' \
         'HOME=/tmp/fake pytest && git commit -m "Fix the thing"' \
         'git commit -m Fix\ the\ hooksPath\ reader' \
         'cat ~/.config/git/config | grep hooksPath; git config --get core.hooksPath' \
         'git pull && rg -n GIT_CONFIG_GLOBAL src' \
         'git config core.hooksPath' \
         'git config --show-origin --global core.hooksPath' \
         'export PATH="$HOME/.local/bin:$PATH" && git commit -m "Fix the thing"' \
         'git commit -m "Fix the thing" -- src/hook.ts' \
         'git merge --no-ff feature/hook.cleanup' \
         "git commit -m 'Explain the hooks path' --trailer 'Refs: hook.x'" \
         "git commit -sm 'Fix the hooksPath doc'" \
         "git config user.name 'Core Team'" \
         'git config branch.x.description "include core fixes"' \
         'git config --global --remove-section color' \
         'PATH=/opt/homebrew/bin:$PATH git commit -m "Fix the thing"' \
         'git commit -m "Fix the thing" # a comment with a \\ backslash' \
         $'git config --global --list > ~/.gitconfig.bak' \
         $'git diff > /tmp/x.git/config.patch' \
         $'env FOO=1 git status' \
         $'git commit -m "Fix the thing" # a comment \\'; do
  guard accept "$plain" "no hook override in: $c" "$c"
done
guard accept "$plain" "a commit after setting another variable with env" 'env FOO=1 git commit -m "Fix the thing"'
guard accept "$plain" "a message that mentions the hooks path" 'git commit -m "Fix the core.hooksPath reader"'
guard accept "$plain" "a single-quoted message that shows a substitution" \
  "git commit -m 'Fix \$(git config core.hooksPath) quoting'"
guard accept "$young" "a heredoc message that mentions the hooks path" \
  $'git commit -m "$(cat <<\'EOF\'\nFix the thing\n\ngit config core.hooksPath is read, not set\nEOF\n)"'
guard accept "$young" "a heredoc message that mentions COMMIT_RULES" \
  $'git commit -F - <<\'EOF\'\nFix the thing\n\nCOMMIT_RULES and core.hooksPath are named here\nEOF'
for c in 'git commit --no-veri -m "Fix the thing"' 'git commit --no-verif -m "Fix the thing"' \
         "git -c alias.ci='commit --no-verify' ci -m 'Fix the thing'" \
         "git -calias.ci='commit -n' ci -m 'Fix the thing'" \
         $'bash <<\'EOF\'\ngit commit --no-verify -m "Fix the thing"\nEOF'; do
  guard reject "$plain" "a commit that skips its hooks in: $c" "$c" "--no-verify"
done
guard reject "$plain" "an alias read from the environment" 'git --config-env=alias.ci=CI ci -m "Fix the thing"' \
  "environment variable"
for c in $'V=\'commit --no-verify\' git --config-env alias.zq=V zq -m "Fix the thing"' \
         'git --config-env=ALIAS.zq=V zq -m "Fix the thing"' \
         $'GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=alias.zq GIT_CONFIG_VALUE_0=\'commit --no-verify\' git zq -m "Fix the thing"'; do
  guard reject "$plain" "an alias read from the environment in: $c" "$c" "environment variable"
done
for c in "git -c ALIAS.zq='commit --no-verify' zq -m 'Fix the thing'" \
         "git -c alias.zq='!git commit --no-verify' zq -m 'Fix the thing'" \
         "git -c alias.zq='commit --no-verify' zq -m 'Fix the thing'; git -c alias.zq=log status" \
         $'git commit --no-verify -m "Fix the thing" # it\'s fine' \
         $'bash<<\'EOF\'\ngit commit --no-verify -m "Fix the thing"\nEOF' \
         $'cat <<\'EOF\' | bash\ngit commit --no-verify -m "Fix the thing"\nEOF' \
         $'bash <<\'EOF\'\n# don\'t\ngit commit --no-verify -m "Fix the thing"\nEOF' \
         $'eval "$(cat <<\'EOF\'\ngit commit --no-verify -m "Fix the thing"\nEOF\n)"' \
         '(git commit --no-verify -m "Fix the thing")' '/usr/bin/git commit --no-verify -m "Fix the thing"' \
         'echo $(git commit --no-verify -m "Fix the thing")' 'git merge --no-verify -m "Fix the thing" side' \
         'git pull --no-veri origin main'; do
  guard reject "$plain" "a commit that skips its hooks in: $c" "$c" "--no-verify"
done
guard reject "$plain" "a commit whose arguments cannot be read" $'git commit -m "Fix the thing" \'unterminated' \
  "cannot be read"
guard accept "$plain" "a string that only mentions a commit, in quoting shlex cannot split" \
  $'echo $\'it\\\'s git commit time\''
guard reject "$plain" "a label behind a comment with an apostrophe" $'git commit -m "Land phase-2 of the rewrite" # it\'s done'
for c in $'true;#\'\ngit config core.hooksPath /dev/null #\'' \
         $'eval "$(cat <<\'EOF\'\ngit config core.hooksPath /dev/null\nEOF\n)"' \
         ': ${x:+{a} #}; git config core.hooksPath /dev/null'; do
  guard reject "$plain" "a hook override in: $c" "$c" "how git finds or runs its hooks"
done
for c in $': ${x:-$\'\\\'\'} \' } #\'; git commit --no-verify -m "Fix the thing"' \
         $'echo $$\'\\\' \' #\'; git commit --no-verify -m "Fix the thing"' \
         '(( 1 " )) #" )); git commit --no-verify -m "Fix the thing"' \
         $'cat >/dev/null <<"E\\\\F"\nE\\F\ngit commit --no-verify -m "Fix the thing"\nE\\\\F' \
         $'x=$(cat <<\'EOF\'\n) ; echo \' #\nEOF\n) #\' ; git commit --no-verify -m "Fix the thing"' \
         $'cat <<\'EOF\' > "$(sh)"\ngit commit --no-verify -m "Fix the thing"\nEOF' \
         "git -c alias.ci='commit --no-verify' -c alias.zq='!git ci' zq -m 'Fix the thing'" \
         "git -c alias.zq='!git c\"\"ommit -n' zq -m 'Fix the thing'" \
         "git -c alias.mm='merge --no-verify' mm side" "git -c alias.mm='merge' mm --no-verify side" \
         "git config alias.zq 'commit --no-verify' && git zq -m 'Fix the thing'" \
         "git --git-dir .git commit --no-verify -m 'Fix the thing'" "git --namespace x commit --no-verify -m 'Fix the thing'" \
         "x=\$(git commit --no-verify -m 'Fix the thing')" "echo \"\$(git commit --no-verify -m 'Fix the thing')\"" \
         "x=\`git commit --no-verify -m 'Fix the thing'\`" "echo <(git commit --no-verify -m 'Fix the thing')" \
         "true|(git commit --no-verify -m 'Fix the thing')" "g''it commit --no-verify -m 'Fix the thing'" \
         $'echo "<<EOF"\ngit commit --no-verify -m "Fix the thing"\nEOF'; do
  guard reject "$plain" "a commit that skips its hooks in: $c" "$c" "BLOCKED"
done
for c in "git --config-env 'alias.zq=V' zq -m 'Fix the thing'" 'git --config-env=al""ias.zq=V zq -m "Fix the thing"' \
         $'GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=al\'\'ias.zq GIT_CONFIG_VALUE_0=\'commit --no-verify\' git zq -m "Fix the thing"' \
         $'GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0=$\'alias.zq\' GIT_CONFIG_VALUE_0=\'commit --no-verify\' git zq -m "Fix the thing"'; do
  guard reject "$plain" "an alias read from the environment in: $c" "$c" "environment variable"
done
for c in "git -c alias.zq='-c core.hooksPath=/dev/null commit' zq -m 'Fix the thing'" \
         "git -c alias.zq='!git -c core.hooksPath=/dev/null commit' zq -m 'Fix the thing'" \
         'x=$(git config core.hooksPath /dev/null)' 'echo "$(git config core.hooksPath /dev/null)"' \
         $'cat <<\'EOF\' > "$(sh)"\ngit config core.hooksPath /dev/null\nEOF'; do
  guard reject "$plain" "a hook override in: $c" "$c" "how git finds or runs its hooks"
done
guard accept "$young" "a heredoc message beside a substitution" \
  $'git commit -F - <<\'EOF\'\nFix the thing\n\nHOME=/tmp git commit is refused\nEOF\ncd $(git rev-parse --show-toplevel)'
guard accept "$plain" "a notes heredoc that names a hook override" \
  $'git notes add -F - <<\'EOF\'\nHOME=/tmp git commit is refused\nEOF'
for c in '[[ x == (#i)X ]] ; git config core.hooksPath /tmp/h' '[[ x == @(a|#b) ]] ; git config core.hooksPath /tmp/h' \
         $'echo "${x:-\'}" #\'}"; git config core.hooksPath /tmp/h' 'x=$(echo a)#b; git config core.hooksPath /tmp/h' \
         $'bash <<\'EOF\'\ngit config core.hooksPath /dev/null\nEOF' \
         $'cat <<\'EOF\' | sh\ngit config core.hooksPath /dev/null\nEOF'; do
  guard reject "$plain" "a hook override in: $c" "$c" "how git finds or runs its hooks"
done
guard accept "$plain" "a comment that only names the hooks path" 'echo `date` # never set core.hooksPath'
for c in 'echo $(date) # git config core.hooksPath is refused' \
         $'x=$(date)\n# git config core.hooksPath is refused\ngit commit -m "Fix the thing"'; do
  guard reject "$plain" "a comment that names a hook override, read as code: $c" "$c" "how git finds or runs its hooks"
done
guard accept "$plain" "a heredoc into a file that names HOME" \
  $'cat > notes.md <<\'EOF\'\nexport HOME=/tmp\nEOF\ngit commit -m "Fix the thing"'
guard accept "$young" "a heredoc message that names a hook override" \
  $'git commit -F - <<\'EOF\'\nFix the thing\n\nHOME=/tmp git commit is refused\nEOF'

ehome="$work/enforce-home"
mkdir -p "$ehome/.agents"
ln -s "$repo/src/.agents/hooks" "$ehome/.agents/hooks"
awk '/^\[hook "commit-rules"\]/ { p = 1; print; next } /^\[/ { p = 0 } p' "$repo/src/.config/git/config" > "$work/hook.gitconfig"
grep -q 'event = prepare-commit-msg' "$work/hook.gitconfig" || { echo "FAIL: no commit-rules hook in the git config" >&2; fails=$((fails + 1)); }
printf '[user]\n\tname = Fixture\n\temail = fixture@test.invalid\n[commit]\n\tgpgsign = false\n' >> "$work/hook.gitconfig"
real_git=$(command -v git)
mkdir -p "$work/oldgit"
printf '#!/bin/sh\n[ "$1" = version ] && { echo "git version 2.43.0"; exit 0; }\nexec "%s" "$@"\n' "$real_git" > "$work/oldgit/git"
chmod +x "$work/oldgit/git"
rgit() { HOME="$ehome" GIT_CONFIG_GLOBAL="$work/hook.gitconfig" GIT_CONFIG_NOSYSTEM=1 git -c core.hooksPath="$repo/src/.config/git/hooks" "$@"; }
commits() {
  local expect="$1" label="$2" rc=0; shift 2
  rgit -C "$enf" "$@" >"$work/out" 2>&1 || rc=$?
  if [[ "$expect" == refused ]] && { [[ $rc -eq 0 ]] || ! grep -q "rejected" "$work/out"; }; then
    echo "FAIL: git made a commit it should refuse: $label" >&2
    cat "$work/out" >&2
    fails=$((fails + 1))
  elif [[ "$expect" == made && $rc -ne 0 ]]; then
    echo "FAIL: git refused a commit it should make: $label" >&2
    cat "$work/out" >&2
    fails=$((fails + 1))
  fi
}
enf="$work/enforce"; seed "$enf" "Change the thing"
change() { printf '%s\n' "$1" > "$enf/${2:-f}.txt"; rgit -C "$enf" add "${2:-f}.txt"; }
version=$(git version); version=${version#git version }
major=${version%%.*}; minor=${version#*.}; minor=${minor%%.*}

change a; commits refused "a label under --no-verify" commit -q --no-verify -m "Land phase-2 of the rewrite"
commits refused "a label under -n" commit -qnm "Land phase-2 of the rewrite"
if (( major > 2 || (major == 2 && minor >= 54) )); then
  commits refused "a label with core.hooksPath emptied" -c core.hooksPath=/dev/null commit -q --no-verify -m "Land phase-2 of the rewrite"
else
  echo "note: git $version has no configured hooks; the core.hooksPath case runs on 2.54 or later"
fi
COMMIT_RULES=off commits made "a label under COMMIT_RULES=off" commit -q --no-verify -m "Land phase-2 of the rewrite"
change b; commits made "a plain subject under --no-verify" commit -q --no-verify -m "Fix the thing"
commits made "an amend that keeps the message" commit -q --amend --no-edit
commits made "a rebase that replays a labelled message" rebase -q --force-rebase HEAD~2
rgit -C "$enf" switch -q -c side HEAD~2
change c side; COMMIT_RULES=off commits made "a labelled side commit" commit -q -m "Land phase-3 of the rewrite"
rgit -C "$enf" switch -q -
commits made "a cherry-pick -x that adds a body" cherry-pick -x side
commits refused "a labelled merge message under --no-verify" merge -q --no-ff --no-verify -m "Land phase-4 of the rewrite" side
rgit -C "$enf" merge --abort
printf 'Land phase-6 of the rewrite\n' > "$work/label.msg"
rgit -C "$enf" switch -q -c clash HEAD~1
change clash; COMMIT_RULES=off rgit -C "$enf" commit -q -m "Change the clashing line"
rgit -C "$enf" switch -q -
change main; rgit -C "$enf" commit -q -m "Change the main line"
rgit -C "$enf" cherry-pick clash >/dev/null 2>&1 || true
[[ -e "$enf/.git/CHERRY_PICK_HEAD" ]] || { echo "FAIL: the cherry-pick fixture did not stop" >&2; fails=$((fails + 1)); }
change resolved
commits refused "a new message while a cherry-pick stops" commit -q --no-verify -F "$work/label.msg"
rgit -C "$enf" cherry-pick --abort || true
rgit -C "$enf" revert --no-commit HEAD >/dev/null 2>&1
[[ -e "$enf/.git/REVERT_HEAD" ]] || { echo "FAIL: the revert fixture did not stop" >&2; fails=$((fails + 1)); }
commits refused "a new message after revert --no-commit" commit -q --no-verify -F "$work/label.msg"
rgit -C "$enf" revert --abort || true
commits refused "an amend from rebase --exec" rebase -q -x "git commit -q --amend --no-verify -F $work/label.msg" HEAD~1
rgit -C "$enf" rebase --abort 2>/dev/null || true
rgit -C "$enf" format-patch -q -1 -o "$work/patches" HEAD
sed 's/^Subject: .*/Subject: [PATCH] Land phase-7 of the rewrite/' "$work/patches/"*.patch > "$work/label.patch"
rgit -C "$enf" reset -q --hard HEAD~1
commits made "a contributor patch through git am, like a cherry-pick" am -q "$work/label.patch"
rgit -C "$enf" am --abort 2>/dev/null || true
enf="$work/workflows"; seed "$enf" "Change the thing"
printf '#!/bin/sh\nawk '"'"'NR == 2 { sub(/^pick/, "squash") } 1'"'"' "$1" > "$1.new" && mv "$1.new" "$1"\n' > "$work/squash-second"
printf '#!/bin/sh\nprintf "Add and extend the file\\n" > "$1"\n' > "$work/write-subject"
chmod +x "$work/squash-second" "$work/write-subject"
change one; rgit -C "$enf" commit -q -m "Add the file"
change two; rgit -C "$enf" commit -q -m "Extend the file"
GIT_SEQUENCE_EDITOR="$work/squash-second" GIT_EDITOR="$work/write-subject" \
  commits made "an interactive squash whose final message is edited" rebase -q -i HEAD~2
change three; rgit -C "$enf" commit -q -m "Extend the file again"
change four; rgit -C "$enf" commit -q -m "Extend the file once more"
GIT_SEQUENCE_EDITOR="$work/squash-second" GIT_EDITOR=true \
  commits made "an interactive squash that keeps the combined messages" rebase -q -i HEAD~2
base=$(rgit -C "$enf" symbolic-ref --short HEAD)
rgit -C "$enf" switch -q -c labelled
change labelled; COMMIT_RULES=off rgit -C "$enf" commit -q -m "Land phase-8 of the rewrite"
rgit -C "$enf" switch -q -
change upstream; rgit -C "$enf" commit -q -m "Change the upstream line"
rgit -C "$enf" switch -q labelled
rgit -C "$enf" rebase -q "$base" >/dev/null 2>&1 || true
[[ -e "$enf/.git/REBASE_HEAD" ]] || { echo "FAIL: the rebase fixture did not stop" >&2; fails=$((fails + 1)); }
change resolved
GIT_EDITOR=true commits made "rebase --continue on a replayed labelled commit" rebase --continue
rgit -C "$enf" switch -q -c applied HEAD~1
change applied side; rgit -C "$enf" commit -q -m "Add the side file"
rgit -C "$enf" switch -q labelled
commits made "an apply-backend rebase replaying a labelled commit" rebase -q --apply applied
rgit -C "$enf" switch -q "$base"
change diverged; rgit -C "$enf" commit -q -m "Change the main line again"
rgit -C "$enf" cherry-pick labelled >/dev/null 2>&1 || true
[[ -e "$enf/.git/CHERRY_PICK_HEAD" ]] || { echo "FAIL: the cherry-pick fixture did not stop" >&2; fails=$((fails + 1)); }
change resolved
GIT_EDITOR=true commits made "cherry-pick --continue on a labelled commit" cherry-pick --continue
rgit -C "$enf" switch -q -c parser HEAD~1
change parser parser; rgit -C "$enf" commit -q -m "Add the parser"
rgit -C "$enf" switch -q "$base"
commits made "a merge subject with the shortlog merge.log adds" -c merge.log=true merge -q --no-ff -m "Merge the parser work" parser
rgit -C "$enf" switch -q -c notes HEAD~1
change notes notes; rgit -C "$enf" commit -q -m "Add the notes"
rgit -C "$enf" switch -q "$base"
commits refused "a hand-written shortlog-shaped paragraph in a merge body" merge -q --no-ff --no-log -m "Merge the notes work" -m $'* Follow-up:\n  finish phase-9 of the rewrite' notes
rgit -C "$enf" merge --abort 2>/dev/null || true
change edited; GIT_EDITOR=true commits refused "an unchanged editor under --no-verify" commit -q --no-verify -e -m "Land phase-10 of the rewrite"
printf 'Land phase-5 of the rewrite\n' > "$work/label.msg"
dispatch() { ( cd "$enf" && HOME="$ehome" GIT_EDITOR=: PATH="$1" /bin/bash "$repo/src/.config/git/hooks/prepare-commit-msg" "$work/label.msg" message ) >/dev/null 2>&1; }
if dispatch "$work/oldgit:$PATH"; then
  echo "FAIL: the dispatcher let a label through on git without configured hooks" >&2
  fails=$((fails + 1))
fi
if (( major > 2 || (major == 2 && minor >= 54) )) && ! dispatch "$PATH"; then
  echo "FAIL: the dispatcher checked again where git runs configured hooks" >&2
  fails=$((fails + 1))
fi

guard accept "$young" "a heredoc message that mentions --no-verify" \
  $'git commit -F - <<\'EOF\'\nFix the thing\n\ngit commit --no-verify is refused here\nEOF'
guard accept "$plain" "a heredoc message after a comment line" \
  $'# note\ngit commit -F - <<\'EOF\'\nFix the thing\nEOF'

printf 'Land phase-2 of the rewrite\n' > "$plain/labelled-here"
git -C "$plain" config alias.save commit
guard_at() {
  local expect="$1" dir="$2" from="$3" label="$4" cmd="$5" rc=0
  ( cd "$from" && python3 -c 'import json,sys; print(json.dumps({"cwd": sys.argv[1], "tool_input": {"command": sys.argv[2]}}))' "$dir" "$cmd" | python3 "$style" ) >/dev/null 2>"$work/err" || rc=$?
  if [[ "$expect" == reject && $rc -eq 0 ]]; then
    echo "FAIL: $label was accepted by the pre-commit guard and should not be" >&2
    fails=$((fails + 1))
  elif [[ "$expect" == accept && $rc -ne 0 ]]; then
    echo "FAIL: $label was rejected by the pre-commit guard and should not be" >&2
    cat "$work/err" >&2
    fails=$((fails + 1))
  fi
}
guard_at reject "$plain" / "a label in a relative -F file in the session's directory" "git commit -F labelled-here"
guard_at reject "$work"  / "a label in a relative -F file after cd" "cd plain && git commit -F labelled-here"
guard_at reject "$work"  / "a label in a relative -F file under git -C" "git -C plain commit -F labelled-here"
guard_at reject "$work"  / "a label in a relative --file= under git -C" "git -C plain commit --file=labelled-here"
guard_at accept "$conv"  "$plain" "the convention of the session's directory, not the hook's" "git commit -m 'feat: change the thing'"
guard_at reject "$plain" "$conv"  "a commit alias of the session's repository" "git save -m 'Land phase-2 of the rewrite'"

# rules derived from the repository's own history
check reject "$plain" "a body where the repository writes subject-only" \
  "Fix the thing" "" "An explanatory body."
check reject "$plain" "a conventional prefix where the repository uses none" \
  "feat: change the thing"
check reject "$plain" "a trailing period" \
  "Fix the thing."
check reject "$conv"  "a bare subject where the repository uses prefixes" \
  "Change the thing"
# an attribution trailer is not a body: crediting a co-author must not depend on style
check reject "$plain" "a body ahead of a co-author trailer where the repository writes subject-only" \
  "Fix the thing" "" "An explanatory body." "" "Co-authored-by: A Person <a@example.test>"
check reject "$plain" "prose dressed as trailers where the repository writes subject-only" \
  "Fix the thing" "" "Co-authored-by: This rewrites the parser to avoid recursion <x>" "Signed-off-by: and also changes the default timeout <y>"
check reject "$plain" "a Codex co-author trailer" \
  "Fix the thing" "" "Co-authored-by: Codex <codex@openai.com>"
check reject "$plain" "a Copilot co-author trailer" \
  "Fix the thing" "" "Co-authored-by: Copilot <175728472+Copilot@users.noreply.github.com>"

# legitimate messages must pass - over-blocking is the worse failure
check accept "$plain" "a plain subject" \
  "Fix the thing properly"
check accept "$plain" "a co-author trailer where the repository writes subject-only" \
  "Fix the thing (#12)" "" "Co-authored-by: A Person <a@example.test>"
check accept "$plain" "a sign-off where the repository writes subject-only" \
  "Fix the thing" "" "Signed-off-by: A Person <a@example.test>"
check accept "$conv"  "a conventional subject in a conventional repository" \
  "feat: change the thing again"
check accept "$young" "anything in a repository with no settled convention" \
  "whatever: it is far too early"
check accept "$optin" "a session trailer where the repository opts in" \
  "Fix the thing" "" "Claude-Session: https://claude.ai/code/session_x"
check accept "$plain" "ASCII punctuation" \
  "Narrow the autocmd -- it froze, and cap output ... here"
check accept "$plain" "a literal use of robust" \
  "Make the parser robust to build hook failures"
check accept "$plain" "a subject in another script" \
  "Add 日本語 locale fixtures"
check accept "$plain" "an accented name" \
  "Credit Björn in the contributor list"

# messages git composes itself are never judged
check accept "$plain" "a merge commit" \
  "Merge branch 'side' into main"
check accept "$plain" "a revert commit" \
  "Revert \"Fix the thing\"" "" "This reverts commit 0123456789abcdef."
check accept "$plain" "an autosquash fixup" \
  "fixup! Fix the thing"

# an empty or comment-only message is git's own abort path, not a violation
check accept "$plain" "a comment-only message" \
  "# Please enter the commit message for your changes."
check accept "$plain" "a message below a scissors line" \
  "Fix the thing" "# ------------------------ >8 ------------------------" "diff --git a/x b/x"

# every entry of the punctuation table, not a hand-picked few
table=$(python3 -B -c "
import importlib.util, sys
spec = importlib.util.spec_from_file_location('r', sys.argv[1]); m = importlib.util.module_from_spec(spec); spec.loader.exec_module(m)
for ch in m.NON_ASCII_PUNCT: print('%04X' % ord(ch))" "$(dirname "$rules")/commit_rules.py")
[[ -n "$table" ]] || { echo "FAIL: the punctuation table is empty or unreadable" >&2; exit 1; }
while IFS= read -r cp; do
  check reject "$plain" "U+$cp in a subject" "Fix the thing $(python3 -c "import sys; sys.stdout.write(chr(int(sys.argv[1], 16)))" "$cp") and more"
done <<< "$table"

if (( fails )); then
  echo "$fails commit rule test(s) failed" >&2
  exit 1
fi
echo "commit rule tests passed"
