#!/usr/bin/env bash
# mox: when os=darwin
set -uo pipefail

fail() {
  printf 'login-neru: %s\n' "$*" >&2
  exit 1
}

neru=$(command -v neru 2>/dev/null)
if [[ -z "$neru" ]]; then
  for prefix in ${DOTFILES_BREW_PREFIXES:-/opt/homebrew /usr/local}; do
    if [[ -x "$prefix/bin/neru" ]]; then
      neru="$prefix/bin/neru"
      break
    fi
  done
fi
[[ -n "$neru" ]] || exit 0

state=$("$neru" services status --json) || fail "reading the login service with neru services status failed (its error is above); fix that, then apply again"
error=$(sed -n 's/^[[:space:]]*"error"[[:space:]]*:[[:space:]]*"\(.*\)"[[:space:]]*,\{0,1\}$/\1/p' <<<"$state")
[[ -z "$error" ]] || fail "neru services status could not read launchd ($error); fix that, then apply again"
grep -Eq '"installed"[[:space:]]*:[[:space:]]*true' <<<"$state" && exit 0

"$neru" services install >/dev/null || fail "registering Neru as a login service with neru services install failed (its error is above); fix that, then apply again"
