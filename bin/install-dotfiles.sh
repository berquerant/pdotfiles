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

message "Make symbolic links to this repository root on home directory"

exec_query "Are you sure?" "Bye!"

exec_or_dry ln -snvf "${d}" "${HOME}/dotfiles"

exec_or_dry ln -snvf "${d}/.zshrc" "${HOME}/.zshrc2"

dotfiles=(
  .pythonrc.py
  .golangci.yml
  .aspell.conf
  .npmrc
  .Brewfile
)

message "Install dotfiles on home directory"

for df in "${dotfiles[@]}"; do
  exec_or_dry ln -snvf "${d}/${df}" "${HOME}/"
done

"${d}/bin/install-emacs.sh" "$@"
EMACSD="${CMACSD:?CMACSD is not set}" "${d}/bin/install-emacs.sh" "$@"

message "Install others"

exec_or_dry ln -snvf "${d}/.ruff.toml" "${HOME}/Library/Application Support/.ruff.toml"
exec_or_dry ln -snvf "${d}/.subversion" "${HOME}/.subversion/config"
exec_or_dry mkdir -p "${HOME}/.config/leaf"
exec_or_dry ln -snvf "${d}/.leaf.toml" "${HOME}/.config/leaf/config.toml"

message "Dotfiles installed!"
message "Please make gitconfig to install .gitconfig"
if ${is_dry}; then
  message "Dry run done."
fi

exec_or_dry sudo chown -R "$(whoami)" /usr/local/bin
