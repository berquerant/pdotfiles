#!/bin/bash

set -euo pipefail

d="$(
  cd "$(dirname "$0")"/.. || exit 1
  pwd
)"
. "${d}/bin/common.sh"

message() {
  cecho green "$1"
}

is_dry=false
if [ -n "${1:-}" ]; then
  is_dry=true
  message "Do dry run"
fi

exec_or_dry() {
  run_or_dry_cmd "${is_dry}" "$@"
}

message "Remove symbolic links to this repository root on home directory"

exec_query "Are you sure?" "Bye!"

exec_or_dry rm -f "${HOME}/dotfiles"
exec_or_dry rm -f "${HOME}/.zshrc2"

dotfiles=(
  .pythonrc.py
  .golangci.yml
  .aspell.conf
  .npmrc
  .Brewfile
)

message "Remove dotfiles on home directory"

for df in "${dotfiles[@]}"; do
  exec_or_dry rm -f "${HOME}/${df}"
done

message "Remove emacs configurations"

readonly emacsd="${EMACSD:?EMACSD is not set}"
exec_or_dry rm -f "${emacsd}/init.el"
exec_or_dry rm -f "${emacsd}/straight-default.el"
exec_or_dry rm -rf "${emacsd}/site-lisp"

message "Remove others"

exec_or_dry rm -f "${HOME}/Library/Application Support/.ruff.toml"

message "Dotfiles removed!"
if ${is_dry}; then
  message "Dry run done."
fi
