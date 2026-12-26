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

message "Install emacs configurations"

readonly emacsd="${EMACSD:?EMACSD is not set}"
exec_or_dry mkdir -p "${emacsd}"
exec_or_dry ln -snvf "${d}/.emacs.d/early-init.el" "${emacsd}/"
exec_or_dry ln -snvf "${d}/.emacs.d/init.el" "${emacsd}/"
exec_or_dry ln -snvf "${d}/.emacs.d/straight-default.el" "${emacsd}/straight-default.el"
exec_or_dry ln -snvf "${d}/.emacs.d/site-lisp" "${emacsd}/site-lisp"
exec_or_dry mkdir -p "${emacsd}/snippets"
exec_or_dry touch "${emacsd}/abbrev_defs"
exec_or_dry mkdir -p "${emacsd}/external-site-lisp"
