#!/usr/bin/env bash
set -uo pipefail
REPO_DIR=$(cd "$(dirname "$0")/../.." && pwd)
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

passes=0; fails=0
_ok()      { printf '  ✓ %s\n' "$1"; passes=$((passes+1)); }
_fail()    { printf '  ✗ %s\n      %s\n' "$1" "$2"; fails=$((fails+1)); }
_check()   { if [[ "$2" == "$3" ]]; then _ok "$1"; else _fail "$1" "expected: $2, got: $3"; fi; }
_section() { printf '\n%s\n' "$1"; }

home="$work/home"
mkdir -p "$home/.local/bin" "$work/new" "$work/old" "$work/link" "$work/tools"
shim="$home/.local/bin/codex"
cp "$REPO_DIR/src/.local/bin/codex" "$shim"
ln -s "$shim" "$work/link/codex"
printf '#!/bin/sh\necho "new $*"\n' > "$work/new/codex"
cat > "$work/old/codex" <<'STUB'
#!/bin/sh
for a; do [ "$a" = --no-daemon ] && { echo "error: unexpected argument '--no-daemon' found" >&2; exit 2; }; done
echo "old $*"
STUB
chmod +x "$shim" "$work/new/codex" "$work/old/codex"
for tool in env bash; do ln -s "$(command -v "$tool")" "$work/tools/$tool"; done
base="/usr/bin:/bin"

_section "inside herdr"
_check "adds --no-daemon" "new --no-daemon resume --last" "$(HERDR_ENV=1 PATH="$work/new:$base" "$shim" resume --last 2>&1)"
_check "keeps one --no-daemon when given" "new exec --no-daemon x" "$(HERDR_ENV=1 PATH="$work/new:$base" "$shim" exec --no-daemon x 2>&1)"
_check "leaves it out for a codex without it" "old login status" "$(HERDR_ENV=1 PATH="$work/old:$base" "$shim" login status 2>&1)"
_check "finds codex past itself and a link to itself" "new --no-daemon" "$(HERDR_ENV=1 PATH="$work/link:$home/.local/bin:$work/new:$base" codex 2>&1)"
_check "never runs itself without grep" "new --no-daemon x" "$(HERDR_ENV=1 PATH="$work/link:$work/tools:$work/new" codex x 2>/dev/null)"

_section "outside herdr"
_check "passes arguments through" "new exec x" "$(env -u HERDR_ENV PATH="$work/new:$base" "$shim" exec x 2>&1)"
_check "fails when no codex is on PATH" "127" "$(HERDR_ENV=1 PATH="$home/.local/bin:$base" "$shim" >/dev/null 2>&1; echo $?)"

_section "shell functions reach it ahead of any codex on PATH"
zfn="$(grep '^codex()' "$REPO_DIR/src/.zshrc")"
if zsh="$(command -v zsh)"; then
  _check "zsh" "new --no-daemon a b" "$(HOME="$home" HERDR_ENV=1 PATH="$work/new:$base" "$zsh" -fc "$zfn"'; codex a b' 2>&1)"
else
  _ok "zsh (not installed)"
fi
if fish="$(command -v fish)"; then
  _check "fish" "new --no-daemon a b" "$(HOME="$home" HERDR_ENV=1 PATH="$work/new:$base" "$fish" --no-config -c "source $REPO_DIR/src/.config/fish/functions/codex.fish; codex a b" 2>&1)"
else
  _ok "fish (not installed)"
fi

printf '\n%d passed, %d failed\n' "$passes" "$fails"
[[ $fails -eq 0 ]]
