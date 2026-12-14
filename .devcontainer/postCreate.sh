#!/bin/sh

set -ex

# Oh My Zsh and ~/.zshrc come from the common-utils feature.
if [ -d ~/.oh-my-zsh ]; then
  sed -i "/^plugins=/c\plugins=(git dotenv)" ~/.zshrc
fi

# Run make with the devcontainer database URLs by default.
if ! grep -q "alias make=" ~/.zshrc 2>/dev/null; then
  echo 'alias make="make -f /workspace/.devcontainer/Makefile"' >> ~/.zshrc
fi

# Git identity from .devcontainer/.env, in the config for the committer and tools.
if [ -n "${GIT_AUTHOR_NAME:-}" ]; then
  git config --global user.name "$GIT_AUTHOR_NAME"
fi
if [ -n "${GIT_AUTHOR_EMAIL:-}" ]; then
  git config --global user.email "$GIT_AUTHOR_EMAIL"
fi

# No ssh-agent in the container: use HTTPS and the PAT for SSH-style GitHub remotes.
# `${VAR:+set}` keeps `set -x` from printing the token.
if [ -n "${GIT_REMOTE_PAT:+set}" ]; then
  git config --global --replace-all url."https://github.com/".insteadOf "git@github.com:"
  git config --global --add url."https://github.com/".insteadOf "ssh://git@github.com/"
  # The helper reads the PAT from the environment, so no git config stores it.
  git config --global --replace-all credential.https://github.com.helper ""
  git config --global --add credential.https://github.com.helper \
    '!f() { test "$1" = get && echo "username=${GIT_REMOTE_USERNAME}" && echo "password=${GIT_REMOTE_PAT}"; }; f'
fi

opam init -a --shell=zsh

# Use the live repository for the latest package versions.
opam remote remove --all default
opam repository add default --all-switches --set-default https://opam.ocaml.org

if [ -n "$(git status --porcelain)" ]; then
  echo "Git detected file changes (likely a line ending issue)"
else
  echo "No git file changes detected"
fi

# Build, test and doc dependencies; veins comes from ask.opam's pin-depends. The image fixes
# the switch: a solver that wants another compiler should fail, not rebuild it.
make -C /workspace deps
# Dev-setup tools: ocamlformat (as pinned in .ocamlformat) and ocaml-lsp-server.
opam install --working-dir --with-test --with-doc --with-dev-setup --deps-only -y .
