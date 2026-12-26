#!/bin/zsh

export GIT_USER="$(git config user.name)"
alias gdpull='git default-pull'
alias gprune='${DOTFILES_ROOT}/bin/git-prune-gone.sh'
alias glis='${DOTFILES_ROOT}/bin/git-ls.sh'
alias r='repo'
alias glint='${DOTFILES_ROOT}/bin/ghalint.sh'
alias clint='${DOTFILES_ROOT}/bin/codelint.sh'

repo() {
  location="$($DOTFILES_ROOT/bin/git-get.sh $@)"
  if [ -z "$location" ]; then
    return 1
  fi
  cd "$location"
}

export GIT_ITER_REPOS_ROOT=$HOME/src
alias gi='git-iter'

gtag() {
  git tag | semv -s "$@"
}
