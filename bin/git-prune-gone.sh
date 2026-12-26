#!/usr/bin/env bash

set -euo pipefail

readonly name="${0##*/}"

log() {
  echo >&2 "$name: $*"
}

usage() {
  cat <<EOF
Usage: ${name} [-n|--dry-run] [-h|--help]

Delete local Git branches whose remote tracking branch is gone ([gone]),
along with their linked worktrees, after verifying that each branch is merged.

Behavior:
  - Runs 'git fetch --prune' (skipped in dry-run mode).
  - Skips the current branch, default branch (origin/HEAD), and main worktree.
  - Checks merge status before removing a worktree or branch:
    - Uses 'git branch -d' if merged into HEAD.
    - Uses 'git branch -D' if merged (including squash/rebase merge) into the default branch.
    - Skips unmerged branches without removing their worktrees.

Options:
  -n, --dry-run   Print actions that would be taken without making changes
  -h, --help      Show this help message and exit
EOF
}

dry_run=false

while [[ $# -gt 0 ]]; do
  case "$1" in
  -n | --dry-run)
    dry_run=true
    shift
    ;;
  -h | --help)
    usage
    exit 0
    ;;
  *)
    log "Unknown option: $1"
    usage >&2
    exit 1
    ;;
  esac
done

is_dry() {
  [[ "$dry_run" == true ]]
}

if ! git rev-parse --is-inside-work-tree >/dev/null 2>&1; then
  log "Not a git repository"
  exit 1
fi

if is_dry; then
  echo "[dry-run] git fetch --prune"
else
  git fetch --prune
fi

current_branch="$(git branch --show-current)"
default_branch=""
if origin_head="$(git symbolic-ref --short refs/remotes/origin/HEAD 2>/dev/null)"; then
  default_branch="${origin_head#origin/}"
else
  log "Warning: could not determine default branch (refs/remotes/origin/HEAD is not set)"
fi

main_worktree="$(git worktree list --porcelain | awk '!found && /^worktree / { print substr($0, 10); found=1 }')"

merge_target="HEAD"
if [[ -n "$default_branch" ]]; then
  if git show-ref --verify --quiet "refs/remotes/origin/${default_branch}"; then
    merge_target="origin/${default_branch}"
  elif git show-ref --verify --quiet "refs/heads/${default_branch}"; then
    merge_target="$default_branch"
  fi
fi

is_default_or_current() {
  local -r __branch="$1"
  [[ -n "$current_branch" && "$__branch" == "$current_branch" ]] ||
    [[ -n "$default_branch" && "$__branch" == "$default_branch" ]]
}

branch_delete_flag() {
  local -r __branch="$1"
  if git merge-base --is-ancestor "$__branch" HEAD 2>/dev/null; then
    echo "-d"
    return 0
  fi
  if [[ "$merge_target" != "HEAD" ]] && git merge-base --is-ancestor "$__branch" "$merge_target" 2>/dev/null; then
    echo "-D"
    return 0
  fi
  local target_tree merged_tree
  target_tree="$(git rev-parse "${merge_target}^{tree}" 2>/dev/null)" || return 1
  merged_tree="$(git merge-tree --write-tree "$merge_target" "$__branch" 2>/dev/null)" || return 1
  if [[ "$target_tree" == "$merged_tree" ]]; then
    echo "-D"
    return 0
  fi
  return 1
}

LC_ALL=C git for-each-ref --format='%(refname:short)%1f%(upstream:track)%1f%(worktreepath)' refs/heads |
  while IFS=$'\x1f' read -r branch track wt; do
    [[ "$track" == "[gone]" ]] || continue

    if is_default_or_current "$branch"; then
      log "Skip (default or current): ${branch}"
      continue
    fi

    if [[ -n "$wt" && "$wt" == "$main_worktree" ]]; then
      log "Skip (main worktree): ${branch} (${wt})"
      continue
    fi

    if ! delete_flag="$(branch_delete_flag "$branch")"; then
      log "Skip (not merged): ${branch}"
      continue
    fi

    if [[ -n "$wt" ]]; then
      if is_dry; then
        printf '[dry-run] git worktree remove -- %q\n' "$wt"
      else
        log "Delete worktree=${wt}"
        if ! git worktree remove -- "$wt"; then
          log "Skip (failed to remove worktree): ${wt}"
          continue
        fi
      fi
    fi

    if is_dry; then
      printf '[dry-run] git branch %s -- %q\n' "$delete_flag" "$branch"
    else
      log "Delete branch=${branch} (${delete_flag})"
      git branch "$delete_flag" -- "$branch" || log "Skip (failed to delete branch): ${branch}"
    fi
  done
