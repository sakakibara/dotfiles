#!/usr/bin/env bash
# mox: when os=darwin or os=linux
command -v herdr >/dev/null 2>&1 || exit 0
version="$(herdr --version 2>/dev/null)"
IFS=. read -r major minor patch <<<"${version##* }"
major="${major//[!0-9]/}" minor="${minor//[!0-9]/}" patch="${patch%%[!0-9]*}"
(( ${major:-0} > 0 || ${minor:-0} > 9 || (${minor:-0} == 9 && ${patch:-0} >= 5) )) || exit 0
herdr plugin link "$HOME/.agents/herdr-plugin" >/dev/null
