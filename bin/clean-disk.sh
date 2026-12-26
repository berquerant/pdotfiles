#!/bin/bash

d="$(
  cd "$(dirname "$0")"/.. || exit 1
  pwd
)"
. "${d}/bin/common.sh"

__run() {
  cecho green "$*"
  if [ -z "$DEBUG" ]; then
    "$@"
  fi
}

clean_docker() {
  __run docker system prune -a --force --filter 'until=120h'
  __run docker builder prune -a --force --filter 'until=120h'
  __run docker volume prune -a --force
  __run docker system df -v
}

clean_brew() {
  __run brew cleanup --prune 5
}

clean_go() {
  du -sh "$(go env GOCACHE)"
  __run go clean -cache -testcache
}

clean_python() {
  local -r py_ver="${PY_VERSION:?PY_VERSION is not set}"
  pyenv versions --bare | { grep -Fxv -e "$py_ver" -e "system" || true; } | while read -r version; do
    [ -z "$version" ] && continue
    cecho yellow "UNINSTALL python ${version}"
    __run pyenv uninstall -f "$version"
  done
  local -r venvs="${HOME}/.local/share/virtualenvs"
  if [ -d "$venvs" ]; then
    find "$venvs" -mindepth 1 -maxdepth 1 | while IFS= read -r x; do
      du -sh "$x"
      __run rm -rf -- "$x"
    done
  fi
  __run uv cache prune
}

clean_ruby() {
  echo >&2 "clean_ruby: noop"
}

clean_node() {
  # clean $NPM_ROOT/_cacache
  __run npm cache verify
}

clean_etc() {
  local -r norm_tmpd="${TMPD:-}"
  if [ -z "$norm_tmpd" ] || [[ "$norm_tmpd" =~ ^/+\.?/*$ ]]; then
    echo "Invalid TMPD: ${norm_tmpd}" >&2
    return 1
  fi
  if [ -d "$norm_tmpd" ]; then
    du -sh "$norm_tmpd"
  fi
  __run rm -rf -- "$norm_tmpd"
  __run mkdir -p "$norm_tmpd"
}

run() {
  case "$1" in
  "go") clean_go ;;
  "python") clean_python ;;
  "ruby") clean_ruby ;;
  "node") clean_node ;;
  "brew") clean_brew ;;
  "docker") clean_docker ;;
  "etc") clean_etc ;;
  *) cecho yellow "Unknown target: $1" ;;
  esac
}

main() {
  if [ -z "$1" ]; then
    cecho green "${0##*/} TARGET [TARGET...]"
    cecho green "TARGET: go|python|ruby|node|brew|docker|etc|all"
    cecho green "dryrun if envvar DEBUG is not empty"
    return 1
  fi

  local args="$*"
  if [ "$1" = "all" ]; then
    args="go python ruby node brew docker etc"
  fi
  for arg in $args; do
    run "$arg"
  done
}

set -eo pipefail
main "$@"
