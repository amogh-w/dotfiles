# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this repo is

A personal dotfiles collection managed with [GNU stow](https://www.gnu.org/software/stow/). Each
top-level directory is a stow "package" that mirrors `$HOME` from that point down — e.g.
`fish/.config/fish/config.fish` stows to `~/.config/fish/config.fish`, `bash/.bashrc` stows to
`~/.bashrc`. Stow just symlinks; there's no renaming convention, no templating, no separate
source/deploy step — edit a file in the repo and the live symlink picks up the change immediately.

This is an agentic-first setup, not a general shell-config repo with AI tooling added on. Ovis is the main app for driving agents (installer-owned, documented in the README, not stowed), running on `herdr-app`'s core: `herdr-app`
(the Herdr desktop app for AI coding agents, used exclusively now; the old herdr TUI was dropped) and `claude` (Claude Code skills, shared across
every machine) are treated as core packages on the same footing as `fish`/`zsh`/`kitty`, and most of
the README's tool sections exist to wire AI coding agents (Claude Code and other
harnesses, reachable over SSH and phone companions) into day-to-day use rather than being optional
extras. Keep that framing in mind when deciding whether something belongs in this repo versus being
left to its own installer (see the "Claude skills/tools managed by their own installer" section of
the README) — tooling that supports agentic workflows is in scope even when it isn't a classic dotfile.

- `stow -t ~ <package>` — symlink a package's files into `$HOME` (run from the repo root).
- `stow -n -v -t ~ <package>` — dry run, shows what would be linked/conflict without touching anything.
- `stow -D -t ~ <package>` — remove a package's symlinks.
- `stow -R -t ~ <package>` — re-stow (unstow + stow); use after adding/removing a file in a package.
- See [STOW.md](STOW.md) for a full situation → command → effect cookbook and [SETUP.md](SETUP.md) for
  bootstrapping a new machine.

The repo currently spans two eras of setup:
- **Active (macOS, stowed)**: `bash`, `zsh`, `git`, `tmux`, `vim`, `fish`, `kitty`, `nvim`, `ranger`,
  `zathura`, `joshuto`, `herdr-app`, `claude`, `ccstatusline` — each symlinked into `$HOME` via
  `stow -t ~ <package>` (`claude` holds Claude Code skills; create `~/.claude/skills` and `~/.claude/statusline` before
  stowing it, see STOW.md). These are what the README and recent commit history focus on.
- **Windows**: there's no stow. Each skill folder under `claude/.claude/skills/` is linked into
  `%USERPROFILE%\.claude\skills\` with a directory junction (PowerShell snippet in
  [STOW.md](STOW.md#claude-skills)); re-run it after every pull. Herdr app's `settings.json` is a file
  symlink (`mklink`, see SETUP.md); its `keys.json` is macOS-only and not linked on Windows, where
  Power Tools' `install-windows.py` merges its Windows keys instead (README). `limits.mjs` is linked
  into `~/.claude/statusline\` with `mklink` too.
- **Legacy herdr TUI**: `herdr/` (`config.toml`) is kept in the repo as reference only. I've moved
  to the Herdr app and uninstalled the TUI, so don't re-stow it or maintain it.
- **Dormant**: `doom/` (`.doom.d`) and `jupyter/` (`.jupyter`) exist in the repo in the same
  package layout but are **not stowed** — not yet reviewed for deployment. The live `~/.doom.d` and
  `~/.jupyter` are real, independent files untouched by this repo until someone runs `stow -t ~ doom`
  (or `jupyter`) deliberately.
- **Legacy (Linux i3 rice, not deployed on macOS)**: `awesomewm/`, `alacritty/`, `compton/`, `dunst/`,
  `i3/`, `i3blocks/`, `nitrogen/`, `optimus-manager/`, `picom/`, `polybar/`, `rofi/`, `xresources/`,
  `gtk3/`, `nvimbackup/`. Already in the same stow-compatible per-package layout (e.g.
  `alacritty/.config/alacritty/alacritty.yml`), kept for reference and never stowed here.

There's no cross-tool code to "build" — changes are edits to individual config files. Verifying a
change means understanding the target application's config format (fish script, Lua, Vimscript,
TOML/INI, etc.), and running `stow -n -v -t ~ <package>` to confirm it would deploy cleanly — not
running a test suite. Since stow only symlinks, editing a file already stowed takes effect immediately
with no re-deploy step.

## Neovim config (`nvim/.config/nvim`)

Lua config using [lazy.nvim](https://github.com/folke/lazy.nvim) as the plugin manager.

- `init.lua` — entry point, requires `core.options` and `core.lazy`.
- `lua/core/` — non-plugin setup: `options.lua` (vim options), `keymaps.lua` (global keymaps),
  `lazy.lua` (bootstraps lazy.nvim and loads everything under `lua/plugins/`).
- `lua/plugins/` — one file per plugin, each returning a lazy.nvim plugin spec table. Adding a plugin
  means adding a new file here (or another entry in an existing spec) rather than editing a central list.
- `lua/helpers/` — small shared utilities imported by plugin specs (e.g. `colorscheme.lua`,
  `keys.lua`, `buffers.lua`).
- `lazy-lock.json` is the plugin version lockfile — don't hand-edit it; it's regenerated by lazy.nvim.

## Fish config (`fish/.config/fish`)

- `config.fish` — main entry point (aliases, env vars, abbreviations, sourcing).
- `conf.d/` — files here are auto-sourced by fish on startup (e.g. keybindings, theme, fzf setup).
- `functions/` — one fish function per file, filename must match the function name (fish autoload
  convention). Many `_fzf_*` functions implement custom fzf-driven widgets (history search, git log/status
  search, directory search, etc.) wired together by `fzf_configure_bindings.fish`.
- `completions/` — custom/vendored completion scripts for tools (`bun`, `copilot`, `fisher`, fzf key
  binding helpers).
- `fish_variables` (fish's serialized universal-variable state) is not tracked in this repo at all — it's
  regenerated by fish itself, not hand-edited config, so there's nothing to add/manage here.
