# mox: when os=darwin
for prefix in ${DOTFILES_BREW_PREFIXES:-/opt/homebrew /usr/local}; do
  PATH=$PATH:$prefix/bin
done

keys_lock=${TMPDIR:-/tmp}/aerospace-keys.lock
keys_dir=${TMPDIR:-/tmp}/aerospace-keys
after="list-monitors --focused --format 'M|%{monitor-id}|%{monitor-name}'; list-windows --focused --format 'N|%{window-id}' || true"
centre_window="move-mouse window-force-center || move-mouse monitor-force-center || true"

recentre() {
  aerospace eval 'move-mouse window-force-center || move-mouse monitor-force-center' >/dev/null 2>&1
}

lock_keys() {
  [ -z "${AEROSPACE_KEYS_LOCKED:-}" ] || return 0
  mkdir -p "$keys_dir" || exit 0
  AEROSPACE_KEYS_LOCKED=1 exec /usr/bin/lockf -k -s -t 2 "$keys_lock" "$0" "$@"
}

one() {
  local line seen=''
  value=''
  while IFS= read -r line; do
    case $line in
    "$1|"*)
      [ -z "$seen" ] || return 2
      seen=1
      value=${line#"$1|"}
      ;;
    esac
  done <<EOF
$2
EOF
  [ -n "$seen" ]
}

remember() {
  local line
  {
    if [ -f "$keys_dir/previous" ]; then
      while IFS= read -r line; do
        [ "${line%|*}" = "$1" ] || [ "${line%|*}" = "${3-$1}" ] || printf '%s\n' "$line"
      done <"$keys_dir/previous"
    fi
    printf '%s|%s\n' "$1" "$2"
    [ $# -lt 4 ] || printf '%s|%s\n' "$3" "$4"
  } >"$keys_dir/previous.$$" && mv -f "$keys_dir/previous.$$" "$keys_dir/previous"
}

record_focus() {
  local monitor=$1 window=$2 current='' previous='' screen='' before='' changed=''
  case ${monitor%%|*} in '' | *[!0-9]*) return 1 ;; esac
  [ "${monitor#*|}" != "$monitor" ] && [ -n "${monitor#*|}" ] || return 1
  case $window in *[!0-9]*) return 1 ;; esac
  if [ -f "$keys_dir/focus" ]; then
    { IFS= read -r current; IFS= read -r previous; IFS= read -r screen; IFS= read -r before; } <"$keys_dir/focus"
  fi
  if [ -n "$window" ] && [ "$window" != "$current" ]; then
    previous=$current current=$window changed=1
  fi
  if [ "$monitor" != "$screen" ]; then
    before=$screen screen=$monitor changed=1
  fi
  [ -n "$changed" ] || return 0
  printf '%s\n%s\n%s\n%s\n' "$current" "$previous" "$screen" "$before" >"$keys_dir/focus.$$" && mv -f "$keys_dir/focus.$$" "$keys_dir/focus"
}

record() {
  local window='' monitor=${2:-}
  one N "$1"
  case $? in
  0) window=$value ;;
  1) ;;
  *) return 1 ;;
  esac
  if [ -z "$monitor" ]; then
    one M "$1" || return 1
    monitor=$value
  fi
  record_focus "$monitor" "$window"
}
