#!/usr/bin/env bash
set -uo pipefail
REPO_DIR=$(cd "$(dirname "$0")/../.." && pwd)
SCRIPT="$REPO_DIR/scripts/post/login-neru.sh"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

passes=0; fails=0
_ok()      { printf '  ok %s\n' "$1"; passes=$((passes+1)); }
_fail()    { printf '  FAIL %s\n      %s\n' "$1" "$2"; fails=$((fails+1)); }
_check()   { if [[ "$2" == "$3" ]]; then _ok "$1"; else _fail "$1" "expected: $2, got: $3"; fi; }
_match()   { if [[ "$3" == *"$2"* ]]; then _ok "$1"; else _fail "$1" "expected to contain: $2, got: $3"; fi; }
_section() { printf '\n%s\n' "$1"; }

stub="$work/stub"
brew="$work/brew"
mkdir -p "$stub" "$brew/bin"
cat > "$stub/neru" <<'STUB'
#!/bin/sh
printf 'neru %s\n' "$*" >> "$STUB_LOG"
case "$1 $2" in
  "services status")
    if [ "${STATUS_RC:-0}" -ne 0 ]; then
      echo "Error: status failed" >&2
      exit "$STATUS_RC"
    fi
    printf '{\n  "supported": true,\n  "installed": %s,\n  "running": %s,\n  "starts_at_login": %s,\n  "message": "%s",\n  "error": "%s"\n}\n' \
      "${INSTALLED:-false}" "${RUNNING:-false}" "${AT_LOGIN:-false}" "${MESSAGE:-}" "${ERROR:-}"
    ;;
  "services install")
    if [ "${INSTALL_RC:-0}" -ne 0 ]; then
      echo "Error: failed to load service" >&2
      exit "$INSTALL_RC"
    fi
    echo "Service installed and loaded successfully"
    ;;
esac
STUB
chmod +x "$stub/neru"
status_call="neru services status --json"
install_call="neru services install"

run_script() {
  local path="$1"; shift
  : > "$work/log"
  out=$(env STUB_LOG="$work/log" DOTFILES_BREW_PREFIXES="$brew" PATH="$path" "$@" /bin/bash "$SCRIPT" 2>&1 </dev/null); rc=$?
}

_section "no service installed"
run_script "$stub:/usr/bin:/bin" MESSAGE='Service not installed: no plist at /x. Run `neru services install` to create it'
_check "exits 0" "0" "$rc"
_check "status, then install" "$(printf '%s\n%s' "$status_call" "$install_call")" "$(cat "$work/log")"
_check "prints nothing" "" "$out"

_section "service installed and running"
run_script "$stub:/usr/bin:/bin" INSTALLED=true RUNNING=true AT_LOGIN=true MESSAGE='Service installed: running, enabled at login'
_check "exits 0" "0" "$rc"
_check "install is not called" "$status_call" "$(cat "$work/log")"

_section "service installed and stopped"
run_script "$stub:/usr/bin:/bin" INSTALLED=true MESSAGE='Service installed: stopped, disabled at login'
_check "exits 0" "0" "$rc"
_check "install is not called" "$status_call" "$(cat "$work/log")"

_section "status reports an error"
run_script "$stub:/usr/bin:/bin" ERROR='launchctl print-disabled: Could not find domain'
_check "exits 1" "1" "$rc"
_match "the failure names the step" "login-neru: neru services status could not read launchd (launchctl print-disabled: Could not find domain)" "$out"
_check "install is not called" "$status_call" "$(cat "$work/log")"

_section "status fails"
run_script "$stub:/usr/bin:/bin" STATUS_RC=1
_check "exits 1" "1" "$rc"
_match "neru's error is shown" "Error: status failed" "$out"
_match "the failure names the step" "login-neru: reading the login service with neru services status failed (its error is above)" "$out"
_check "install is not called" "$status_call" "$(cat "$work/log")"

_section "install fails"
run_script "$stub:/usr/bin:/bin" INSTALL_RC=1
_check "exits 1" "1" "$rc"
_match "neru's error is shown" "Error: failed to load service" "$out"
_match "the failure names the step" "login-neru: registering Neru as a login service with neru services install failed (its error is above)" "$out"

_section "neru off PATH is found in a Homebrew prefix"
cp "$stub/neru" "$brew/bin/neru"
run_script "/usr/bin:/bin" INSTALLED=true
_check "exits 0" "0" "$rc"
_check "the prefix's neru is asked" "$status_call" "$(cat "$work/log")"
rm "$brew/bin/neru"

_section "neru is not installed"
run_script "/usr/bin:/bin"
_check "exits 0" "0" "$rc"
_check "nothing is called" "" "$(cat "$work/log")"
_check "prints nothing" "" "$out"

printf '\n%d passed, %d failed\n' "$passes" "$fails"
exit "$((fails > 0 ? 1 : 0))"
