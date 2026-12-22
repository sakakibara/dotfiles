#!/usr/bin/env bash
set -euo pipefail

repo=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
guard="$repo/src/.agents/hooks/gh-text-guard.py"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

[[ -f "$guard" ]] || { echo "FAIL: $guard not found" >&2; exit 1; }

fails=0
run() {
  python3 -c 'import json,sys; print(json.dumps({"tool_input": {"command": sys.argv[1]}, "cwd": sys.argv[2]}))' "$1" "$work" |
    python3 "$guard" 2>"$work/err" && echo 0 || echo $?
}
expect() {
  local want="$1" cmd="$2" got
  got=$(run "$cmd")
  if [[ "$got" != "$want" ]]; then
    echo "FAIL: want $want, got $got: $cmd" >&2
    cat "$work/err" >&2
    fails=$((fails + 1))
  fi
}

printf 'One paragraph on one line.\n\n- an item on one line\n- another\n\n```\ncode that\nspans lines\n```\n\nFixes #3\nFixes #4\n' > "$work/good.md"
printf 'A paragraph wrapped at a\nfixed column.\n' > "$work/wrapped.md"
printf -- '- an item that is wrapped\n  onto a second line\n' > "$work/item.md"
printf '| a | b |\n| - | - |\n| 1 | 2 |\n\n> a quote\n> on two lines\n' > "$work/table.md"
printf -- '- run `holt keep --copy\n  <path>` first\n' > "$work/tag.md"
printf 'Install with `irm https://example.invalid/install.ps1\n| iex`.\n' > "$work/pipe.md"
printf 'Notes.\n\n[1.0.0]: https://example.invalid/a\n[0.9.0]: https://example.invalid/b\n' > "$work/refs.md"
printf '<details>\n<summary>Log</summary>\n\nText.\n</details>\n' > "$work/html.md"
printf 'One sentence per line.\nAnother one!\nA list follows:\nDone\n' > "$work/sentences.md"
printf '追加ありがとうございます\n確認しました\n直してください\n書かないでください。\n見出し：見ている人を確認する\n分かりません\n直してほしいです  \napprove します\n' > "$work/ja-sentences.md"
printf '同意していない人を入口の 1 か所でまとめて断っているので、後から\n足した API も漏れずに断られます\n' > "$work/ja-wrapped.md"
printf '通話の接続を 4428 で閉じて\n同意画面へ移します\n' > "$work/ja-te.md"

expect 0 "gh pr create --title t --body-file $work/good.md"
expect 0 "gh pr edit 7 -R o/r --body-file good.md"
expect 0 "cd $work && gh issue comment 3 -F table.md"
expect 0 "gh pr comment 7 --body-file $work/sentences.md"
expect 0 "gh pr review 7 --comment --body-file $work/ja-sentences.md"
expect 2 "gh pr review 7 --comment --body-file $work/ja-wrapped.md"
expect 2 "gh pr comment 7 --body-file $work/ja-te.md"
expect 2 "gh pr create --title t --body-file $work/wrapped.md"
expect 2 "gh pr edit 7 --body-file $work/item.md"
expect 2 "gh pr comment 7 --body-file=$work/wrapped.md"
expect 2 "gh pr review 7 --comment -F $work/wrapped.md"
expect 2 "gh issue create -t x -b \"\$(cat $work/good.md)\""
expect 2 "gh pr create --title t --body \"\$(sed 1,2d msg)\""
expect 2 "gh pr create --fill"
expect 2 "gh pr comment 7 --body-file -"
expect 0 "gh pr comment 7 --body 'one line'"
expect 2 "gh pr comment 7 --body 'two
lines'"
expect 2 "gh pr create --body-file $work/missing.md"
expect 0 "gh pr merge 7 --squash --subject s --body \"\$(sed 1,2d msg)\""
expect 0 "gh pr view 7 --json body"
expect 0 "git commit -m 'wrapped
text'"
expect 2 "gh api repos/o/r/issues/3/comments -F body=@$work/wrapped.md"
expect 0 "gh api repos/o/r/issues/3/comments -F body=@$work/good.md"
expect 2 "gh api repos/o/r/issues/3/comments -f body=\"\$(cat x)\""
expect 0 "gh api user --jq .login"
expect 0 "echo gh pr create --body-file $work/wrapped.md is text"
expect 2 "gh pr create --body-file $work/tag.md"
expect 2 "gh pr create --body-file $work/pipe.md"
expect 0 "gh pr create --body-file $work/html.md"
expect 0 "gh release edit v1.0.0 --notes-file $work/refs.md"
expect 2 "gh release create v1.0.0 --notes-file $work/wrapped.md"
expect 2 "gh release edit v1.0.0 -F $work/item.md"
expect 2 "gh release edit v1.0.0 --notes-file=$work/wrapped.md"
expect 0 "gh release edit v1.0.0 --notes-file $work/good.md"
expect 0 "gh release create v1.0.0 --title t --notes 'one line'"
expect 2 "gh release create v1.0.0 --notes \"\$(cat notes.md)\""
expect 2 "gh release create v1.0.0 -n 'two
lines'"
expect 2 "gh release create v1.0.0 --notes-from-tag"
expect 0 "gh release view v1.0.0 --json body"
expect 0 "gh release upload v1.0.0 dist/a.tar.gz"
expect 2 "gh api graphql -f query=q -F body=@$work/wrapped.md"
expect 0 "gh api graphql -f query=q -F body=@$work/good.md"

if ((fails)); then
  echo "gh_text_guard: $fails failed" >&2
  exit 1
fi
echo "gh_text_guard: ok"
