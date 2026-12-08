#!/usr/bin/env bash
# Set up the external pieces config.org expects on a Linux machine.
# Safe to re-run: anything already in place is left alone.
#
#   ~/Apps/emacs-config/linux/setup.sh
#
# What it does:
#   1. clones the nano theme to ~/Apps/emacs/nano-minimal
#   2. clones jupyter and emacs-zmq from upstream and applies the local fixes
#      in linux/patches/ (they aren't on GitHub yet)
#   3. creates ~/envs and ~/uv-workspaces, plus the default "utils" venv
#   4. installs the global Python tools (ty, basedpyright, ruff) with uv
#   5. links init.el and early-init.el into ~/.emacs.d (if not there yet)
#   6. checks for the font, compilers and programs the config uses
set -euo pipefail

REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
SRC="$HOME/Apps/emacs"
PATCHES="$REPO/linux/patches"

say()  { printf '\n==> %s\n' "$*"; }
warn() { printf '  ! %s\n' "$*" >&2; }
have() { command -v "$1" >/dev/null 2>&1; }

have git || { echo "git is required" >&2; exit 1; }
mkdir -p "$SRC"

# Clone REPO_URL at BASE into DIR, put the patches on BRANCH and check it out.
clone_patched() {
  local url="$1" base="$2" branch="$3" dir="$4" patches="$5"
  if [ -d "$dir/.git" ]; then
    echo "  $dir exists, leaving it alone"
    return
  fi
  git clone "$url" "$dir"
  git -C "$dir" switch -c "$branch" "$base"
  # git am records a committer; fall back to a placeholder if none is set
  GIT_COMMITTER_NAME="$(git config user.name || echo setup.sh)" \
  GIT_COMMITTER_EMAIL="$(git config user.email || echo setup@localhost)" \
    git -C "$dir" am "$patches"/*.patch
}

say "nano theme"
if [ -d "$SRC/nano-minimal/.git" ]; then
  echo "  $SRC/nano-minimal exists, leaving it alone"
else
  git clone https://github.com/delnatan/nano-minimal.git "$SRC/nano-minimal"
fi

say "jupyter (upstream + local fixes)"
# base = upstream master the patches were made against
clone_patched https://github.com/emacs-jupyter/jupyter.git \
  05ea84067f784fb7cd1f829d7a0fadcad20466aa emacs-31-compat \
  "$SRC/jupyter" "$PATCHES/jupyter"

say "emacs-zmq (upstream + stderr fix)"
clone_patched https://github.com/nnicandro/emacs-zmq.git \
  fe856c43286674aa6770d95a81d915363f5df399 fix-stderr-pipe-blocking \
  "$SRC/emacs-zmq" "$PATCHES/emacs-zmq"

say "Python environments"
mkdir -p "$HOME/envs" "$HOME/uv-workspaces"
if ! have uv; then
  warn "uv not found; install it (https://docs.astral.sh/uv/) and re-run"
else
  if [ -x "$HOME/envs/utils/bin/python" ]; then
    echo "  ~/envs/utils exists, leaving it alone"
  else
    uv venv "$HOME/envs/utils"
    uv pip install --python "$HOME/envs/utils" \
      jupyter ipykernel ipywidgets numpy scipy pandas matplotlib
  fi
  for tool in ty basedpyright ruff; do
    if have "$tool" || { [ "$tool" = basedpyright ] && have basedpyright-langserver; }; then
      echo "  $tool already installed"
    else
      uv tool install "$tool"
    fi
  done
  case ":$PATH:" in
    *":$HOME/.local/bin:"*) ;;
    *) warn "~/.local/bin (where uv puts tools) is not on PATH" ;;
  esac
fi

say "~/.emacs.d"
mkdir -p "$HOME/.emacs.d"
for f in init.el early-init.el; do
  if [ -e "$HOME/.emacs.d/$f" ]; then
    echo "  ~/.emacs.d/$f exists, leaving it alone"
  else
    ln -s "$REPO/$f" "$HOME/.emacs.d/$f"
    echo "  linked ~/.emacs.d/$f -> $REPO/$f"
  fi
done

say "Checks"
for prog in cc make emacs xelatex dvisvgm; do
  have "$prog" || warn "$prog not found"
done
# emacs-zmq downloads a prebuilt module; building it instead needs these
for prog in autoconf automake libtool pkg-config; do
  have "$prog" || warn "$prog not found (only needed if emacs-zmq has to build its module)"
done
if have fc-list; then
  fc-list | grep -qi "Roboto Mono" || warn "Roboto Mono font not installed (nano theme uses it)"
  fc-list | grep -qi "Symbols Nerd Font" || warn "nerd-icons fonts missing: run M-x nerd-icons-install-fonts in Emacs"
fi

cat <<'EOF'

Done. Notes:
  * If you start Emacs from a desktop launcher, it may not see your shell's
    PATH (e.g. ~/.local/bin for ty/ruff); launching from a terminal avoids that.
  * The first start builds packages and tree-sitter grammars; give it a minute.
EOF
