# My Emacs configuration (Linux branch)

This is the `linux` branch: a trimmed copy of `main` (the macOS setup) that is
allowed to drift. It leaves out the Homebrew paths, org-agenda/capture,
citar/Zotero, notes-list and the personal tools (`DE_fun01.el`, `de-tools`,
`mote`, `svg-lib`).

Clone the repo to `~/Apps/emacs-config` (`init.el` loads `config.org` from
there), check out this branch, then run:

    ~/Apps/emacs-config/linux/setup.sh

The script links `init.el` and `early-init.el` into `~/.emacs.d` and puts these local packages in `~/Apps/emacs`:

- `nano-minimal`: https://github.com/delnatan/nano-minimal
- `jupyter`: upstream plus the fixes in `linux/patches/jupyter`
- `emacs-zmq`: upstream plus the fix in `linux/patches/emacs-zmq`

It also creates `~/envs/utils` (the default venv) and `~/uv-workspaces`,
installs `ty`, `basedpyright` and `ruff` with `uv tool install`, and warns
about missing fonts or programs.
