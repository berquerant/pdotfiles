# Dotfiles for macOS

```shell
git clone https://github.com/berquerant/pdotfiles "${HOME}/src/github.com/berquerant/pdotfiles"
cd "${HOME}/src/github.com/berquerant/pdotfiles"
./xc init
ZDOTDIR="$PWD" zsh -i
./xc deploy ""
git config --global user.name "$USERNAME"
git config --global user.email "$USEREMAIL"
./xc git
./xc emacs
./xc install
```

## Install one by one

``` shell
./install ruby
```

Install libraries.

``` shell
./install r ruby
```

Install languages and libraries.

``` shell
./install t ruby
```

### targets and requirements

The names listed in the files in [targets](targets) can be specified as [./install](install) argument.

The file names in [requirements](requirements) can be specified as [./install r](install) argument.

Lines in target and requirements files can be commented out with leading '#'.

## microdotfiles

For minimal setup, use [microdotfiles](https://github.com/berquerant/microdotfiles).

## Uninstall

``` shell
./uninstall ruby
```

# Tasks

## doctor

Run comprehensive dotfiles integrity diagnostics.

``` shell
bash .agents/skills/dotfiles-doctor/scripts/doctor.sh --all
```

## init

Install tools using homebrew.

``` shell
git submodule update --init
bin/install-brew.sh
```

## install-via-git

Install install-via-git (ivg) CLI.

``` shell
bin/install-via-git-go.sh
```

## deploy

Deploy dotfiles configurations.

Inputs: DRYRUN

``` shell
if ! grep -q 'EDITOR_EMACS' "${HOME}/.zprofile" ; then
  echo 'export EDITOR_EMACS=lmacs' >> "${HOME}/.zprofile"
fi
DRY=$DRYRUN make -C sh-minimal-init
bin/install-dotfiles.sh $DRYRUN
```

## clean

Uninstall dotfiles configurations.

Inputs: DRYRUN

``` shell
DRY=$DRYRUN make -C sh-minimal-init uninstall
bin/clean-dotfiles.sh $DRYRUN
```

## gitconfig

Generate .gitconfig.

``` shell
make -C sh-minimal-init gitconfig
```

## git

Install git configurations.

Requires: gitconfig, emacs-light

## emacs

Install Emacs.

Requires: fonts, emacs-light, emacs-gui, emacs-cui

## fonts

Install fonts.

``` shell
bin/install-fonts.sh
```

## emacs-light

Install Emacs with minimal configurations.

``` shell
ln -snvf "${DOTFILES_ROOT}/bin/emacs-light.sh" /usr/local/bin/lmacs
ln -snvf "${DOTFILES_ROOT}/bin/emacs-less.sh" /usr/local/bin/umacs
```

## emacs-gui

Install GUI Emacs.

``` shell
./bin/install-emacs.sh
./install emacs-gui
```

## emacs-cui

Install CUI Emacs.

``` shell
EMACSD="$CMACSD" ./bin/install-emacs.sh
./install emacs-cui
```

## update-emacs

Update Emacs.

Requires: update-emacs-gui, update-emacs-cui

## update-emacs-gui

Update GUI Emacs.

``` shell
./install emacs-gui --update
```

## update-emacs-cui

Update CUI Emacs.

``` shell
./install emacs-cui --update
```

## install

Install tools except Emacs.

Requires: install-via-git, sub, util

## update

Update tools except Emacs.

Requires: update-submodules, install-via-git, update-brew, update-sub, update-util

## retry

Retry to install tools except Emacs.

Requires: install-via-git, retry-sub, retry-util

## cycle

Install all configurations and tools.

Requires: git, install-via-git, update-brew, sub, util

## recycle

Retry installing all configurations and tools.

Requires: git, install-via-git, update-brew, retry-sub, retry-util

## requirements

Install all [requirements](requirements).

``` shell
bin/install-requirements.sh all
```

## update-submodules

Update git submodules.

``` shell
git submodule update --remote
```

## update-brew

Update brew and formulae.

``` shell
bin/install-brew.sh
```

## renovate.json

Generate [renovate.json](renovate.json) from [renovate.yml](renovate.yml).

``` shell
yq -o json renovate.yml > renovate.json
```

## ivg-gen

Generate [renovate.lock](ivg/renovate.lock).

Requires: rnv

``` shell
bin/renovate-ivg.sh gen
```

## ivg-lock

Apply [renovate.lock](ivg/renovate.lock).

Requires: rnv

``` shell
bin/renovate-ivg.sh lock
```

## emacs-clean

Clean Emacs cache and straight packages.

Requires: emacs-clean-cache, emacs-clean-straight

## emacs-clean-cache

Clean Emacs cache directory.

``` shell
bin/clean-emacs.sh cache
```

## emacs-clean-straight

Clean Emacs straight packages directory.

``` shell
bin/clean-emacs.sh straight
```

## rust

Install rust.

``` shell
if which rustup > /dev/null ; then
  rustup self update
else
  curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y
fi
./install r rust
```

## uninstall-rust

Uninstall rust.

``` shell
rustup self uninstall -y
```

## go

Install go.

``` shell
./install r go
```

## ruby

Install ruby.

``` shell
./install r ruby
```

## python

Install python.

Requires: uv

``` shell
pyenv install --skip-existing "$PY_VERSION"
pyenv local "$PY_VERSION"
pip install --upgrade pip
```

## sub

Install sub dependencies.

Requires: rust, go, ruby, python, ivg-lock

## update-sub

Update sub dependencies.

Requires: rust, go, ruby, python, ivg-lock

## retry-sub

Retry installing sub dependencies.

Requires: rust, go, ruby, python, ivg-lock

## util

Install util dependencies.

Requires: util-tools

``` shell
bin/install-via-git-bulk.sh < targets/util
```

## update-util

Update util dependencies.

Requires: util-tools, ivg-lock

``` shell
# bin/install-via-git-bulk.sh --update < targets/util
bin/install-via-git-bulk.sh --retry < targets/util
```

## retry-util

Retry installing util dependencies.

Requires: util-tools

``` shell
bin/install-via-git-bulk.sh --retry < targets/util
```

## util-tools

Install prerequisite CLI tools for util targets.

Requires: awkfmt, golangci-lint, uv, ip2bin, semv, mise, emacs-keybind-dump, scptdisplay, git-iter-go, objdiff

## mise

Install [mise](https://github.com/jdx/mise).

``` shell
cargo binstall -y mise@${MISE_VERSION}
```

## emacs-keybind-dump

Install [emacs-keybind-dump](https://github.com/berquerant/emacs-keybind-dump).

``` shell
pip install "git+https://github.com/berquerant/emacs-keybind-dump.git@${EMACS_KEYBIND_DUMP_VERSION}"
```

## rnv

Install [rnv](https://github.com/berquerant/rnv).

``` shell
cargo install --git https://github.com/berquerant/rnv --tag ${RNV_VERSION}
```

## semv

Install [semv](https://github.com/berquerant/semv).

``` shell
cargo install --git https://github.com/berquerant/semv --tag ${SEMV_VERSION}
```

## ip2bin

Install [ip2bin](https://github.com/berquerant/ip2bin-rust).

``` shell
cargo install --git https://github.com/berquerant/ip2bin-rust --tag ${IP2BIN_VERSION}
```

## scptdisplay

Install [scptdisplay](https://github.com/berquerant/scptdisplay).

``` shell
cargo install --git https://github.com/berquerant/scptdisplay --tag v${SCPTDISPLAY_VERSION}
```

## uv

Install [uv](https://github.com/astral-sh/uv).

``` shell
curl -LsSf https://astral.sh/uv/${UV_VERSION}/install.sh | sh
```

## golangci-lint

Install flycheck wrapper for [golangci-lint](https://github.com/golangci/golangci-lint).

``` shell
# golangci-lint config verify -v
ln -snvf "${DOTFILES_ROOT}/bin/flycheck-golangci-lint.sh" /usr/local/bin/flycheck-golangci-lint.sh
```

## awkfmt

Install awkfmt.

``` shell
ln -snvf "${DOTFILES_ROOT}/bin/awkfmt.sh" /usr/local/bin/awkfmt
```

## git-iter-go

Install [git-iter](https://github.com/berquerant/git-iter-go).

``` shell
tmp="$(mktemp /usr/local/bin/git-iter.XXXXXX)"
trap 'rm -f "${tmp}"' EXIT
gh release download "${GIT_ITER_VERSION}" --repo berquerant/git-iter-go --pattern "git-iter_*_darwin_arm64" --output "${tmp}" --clobber
chmod +x "${tmp}"
mv -f "${tmp}" /usr/local/bin/git-iter
```

## objdiff

Install [objdiff](https://github.com/berquerant/k8s-object-diff-go).

``` shell
tmp="$(mktemp /usr/local/bin/objdiff.XXXXXX)"
trap 'rm -f "${tmp}"' EXIT
gh release download "${OBJDIFF_VERSION}" --repo berquerant/k8s-object-diff-go --pattern "objdiff_*_darwin_arm64" --output "${tmp}" --clobber
chmod +x "${tmp}"
mv -f "${tmp}" /usr/local/bin/objdiff
```

## agent-skills

Install skills, MCP server, and linter from [agent-skills](https://github.com/berquerant/agent-skills).

Requires: agent-skills-install, agent-skills-mcp, agent-skills-lint

## agent-skills-install

Install skills from [agent-skills](https://github.com/berquerant/agent-skills).

``` shell
gh skill install berquerant/agent-skills --all --pin "${AGENT_SKILLS_VERSION}" --scope user -f
```

## agent-skills-mcp

Install MCP server from [agent-skills](https://github.com/berquerant/agent-skills).

``` shell
tmp="$(mktemp /usr/local/bin/agent-skills-mcp.XXXXXX)"
trap 'rm -f "${tmp}"' EXIT
gh release download "${AGENT_SKILLS_VERSION}" --repo berquerant/agent-skills --pattern "agent-skills-mcp_*_darwin_arm64" --output "${tmp}" --clobber
chmod +x "${tmp}"
mv -f "${tmp}" /usr/local/bin/agent-skills-mcp
```

## agent-skills-lint

Install linter from [agent-skills](https://github.com/berquerant/agent-skills).

``` shell
tmp="$(mktemp /usr/local/bin/agent-skills-lint.XXXXXX)"
trap 'rm -f "${tmp}"' EXIT
gh release download "${AGENT_SKILLS_VERSION}" --repo berquerant/agent-skills --pattern "agent-skills-lint_*_darwin_arm64" --output "${tmp}" --clobber
chmod +x "${tmp}"
mv -f "${tmp}" /usr/local/bin/agent-skills-lint
```

## other

Install other dependencies.

``` shell
bin/install-via-git-bulk.sh < targets/other
```

## update-other

Update other dependencies.

``` shell
bin/install-via-git-bulk.sh --update < targets/other
```

## retry-other

Retry installing other dependencies.

``` shell
bin/install-via-git-bulk.sh --retry < targets/other
```

## additional

Install additional dependencies.

Requires: additional-tools, ndql

``` shell
bin/install-via-git-bulk.sh < targets/additional
```

## update-additional

Update additional dependencies.

Requires: additional-tools

``` shell
bin/install-via-git-bulk.sh --update < targets/additional
```

## retry-additional

Retry installing additional dependencies.

Requires: additional-tools

``` shell
bin/install-via-git-bulk.sh --retry < targets/additional
```

## additional-tools

Install prerequisite tools for additional targets (noop).

``` shell
echo noop
```

## ndql

Install [ndql](https://github.com/berquerant/ndql).

``` shell
tmp="$(mktemp /usr/local/bin/ndql.XXXXXX)"
trap 'rm -f "${tmp}"' EXIT
gh release download "${NDQL_VERSION}" --repo berquerant/ndql --pattern "ndql_*_darwin_arm64" --output "${tmp}" --clobber
chmod +x "${tmp}"
mv -f "${tmp}" /usr/local/bin/ndql
```
