Managed with [GNU stow](https://www.gnu.org/software/stow/). Clone this repo to `~/.dotfiles` and run
`stow -t ~ <package>` per package to deploy — see [STOW.md](STOW.md) for the full command reference
and [SETUP.md](SETUP.md) for bootstrapping a new machine. [CLAUDE-SETUP.md](CLAUDE-SETUP.md) maps my whole
Claude Code, Herdr app and Ovis setup: settings, plugins, skills, MCP, statusline and mods.

This is an agentic-first setup, built around two apps that work as a pair:

- **[Herdr app](https://herdr.dev/download/)** is where the agents run: the desktop workspace for
  Claude Code, Codex and other coding agents, on its own runtime, `herdr-core`.
- **[Ovis](https://github.com/ovis-sh/ovis)** is how I drive them from anywhere: it runs on that same
  `herdr-core`, so from my phone or a browser (over my tailnet) I see the same live terminals, chat with
  the agents and answer their approval prompts.

Most of what's tracked under `claude/` and in the tool sections below exists to make AI coding agents
first-class citizens of this machine rather than something bolted onto a regular shell setup. The old
herdr TUI and its phone companions (Heeler, Collie) are gone.

# My current MacOS setup

![1](/Screenshots/6.png?raw=true "MacOS")

## Resources:  

- [fish shell](https://fishshell.com/) - Smart and user-friendly command-line shell  
- [Kitty](https://sw.kovidgoyal.net/kitty/) - Fast, feature-rich, and GPU-accelerated terminal emulator  
- [Neovim](https://neovim.io/) - Modernized and extensible Vim-based text editor for quick terminal edits  
- [Neovim + VSCode](https://github.com/vscode-neovim/vscode-neovim) - Perfect coding setup with Neovim integration in VSCode for enhanced productivity  
- [Ovis](https://github.com/ovis-sh/ovis) - **my main app.** The interface I use to drive coding agents
  (Claude Code, Codex): chat with them and answer their approval prompts from the desktop, my phone or
  a browser. It runs on the Herdr app's `herdr-core`, serves on my tailnet only
  (`https://amoghs-macbook-pro.tail77ea1.ts.net`, via `tailscale serve`), and replaces the old
  Heeler/Collie phone companions, both removed. Install: `curl -fsSL https://ovis.sh/install.sh | sh`.
  **Telemetry is on by default — keep `OVIS_TELEMETRY=0`** in `~/.config/ovis/env` (the server runs under
  launchd, so a shell export would not reach it). Its LaunchAgent is `sh.ovis.server`; `ovis status`,
  `ovis pair`, `ovis add`. Installer-owned, nothing tracked here.
- [Herdr app](https://herdr.dev/download/) - the native desktop app (GUI) for running AI coding
  agents, the runtime Ovis sits on, and my only herdr from here on. It runs on `herdr-core` (its own bundled runtime, `hc`) and
  keeps its own config at `~/.config/herdr-app/` — a different directory and schema from the old TUI's
  `~/.config/herdr/config.toml`. Only `settings.json` (app prefs: zoom,
  sounds, terminal rendering) and `keys.json` (keybindings) are tracked, under the `herdr-app` package
  — everything else there (`mods/`, `layouts/`, `themes/`, `data/`, `telemetry/`, generated docs like
  `AGENTS.md`) is bundled/generated content the app manages itself, not user config. Install:
  `curl -fsSL https://releases.herdr.dev/app/install.sh | sh`.

### Herdr app setup (untracked, so documented here)

Mods and layouts live in `~/.config/herdr-app/` and aren't in this repo, so on a new machine redo these.

- **Layout `main-alerts`** (previous layout, kept as a fallback): a clone of the shipped `main` (`herdr-app do layout.clone
  '{"name":"main","as":"main-alerts"}'`), because shipped layouts are read-only and a mod needs a layout I
  own. It never gets Herdr's updates to `main`; `ctrl-shift-l` switches back.
- **[Better Alerts](https://github.com/munza/herdr-mods/tree/main/better-alerts)** (`better-alerts` mod):
  a system notification when an agent needs me or finishes while I'm in another app; clicking it opens
  that agent. Install by pasting this into a Herdr agent: "Read ~/.config/herdr-app/AGENTS.md, then add
  this mod: https://github.com/munza/herdr-mods/tree/main/better-alerts". It's an empty floating block
  in `main-alerts`: `"floating": [{ "id": "better-alerts", "content": { "mod": "better-alerts" },
  "edge": "bottom", "align": "end" }]`. On macOS the notifier app (`bin/HerdrAlerts.app`) is built with the
  mod's `helper/build.sh`, which needs Xcode's Command Line Tools; rebuild it when the mod updates.
  Allow Herdr in System Settings → Notifications, since macOS remembers a refusal. It makes no network
  calls, but it reads agent screens (`hc read`) and runs `sh`, `open` and `osascript`.

- **[Herdr Power Tools](https://github.com/stefanoginella/herdr-powertools)** (layout `herdr-powertools`,
  19 mods in 14 packages): an editor, project search, Git panel and diff, file explorer, back/forward,
  quick actions, Spotify Mini and Agent Usage, laid out together. It's my active layout. Installed by
  cloning the repo and running `python3 docs/sync-mods.py`, which rsyncs `packages/*/mods/*` into
  `~/.config/herdr-app/mods/` and the layout into `layouts/`. Needs `rg`, `node`, `gh` and `git`; the
  commit-message writer uses `claude` or `codex`. I merged its keybindings (72, no conflicts) into the
  tracked `keys.json`. Two local changes to keep: the `better-alerts` floating block was added to the
  layout's JSON, so **don't re-run `sync-mods.py`**, which overwrites the layout and drops it, and the
  Agent Usage widget needs the statusline script below. It audits clean (no direct network code), but it
  reads `~/.claude/projects`, `~/.codex/sessions` and the usage cache, sends diffs to `claude`/`codex` for
  commit messages, and can copy, delete and trash files. Update by repeating the clone and sync, then
  re-adding the alerts block.

  On Windows use the repo's own installer instead: `py -3 docs\install-windows.py` from the clone
  (needs Git for Windows, Node and ripgrep: `winget install BurntSushi.ripgrep.MSVC`). It skips
  Spotify Mini (macOS only) and merges the repo's `keys.windows.json` into the live `keys.json`, keeping
  existing keys, so the tracked macOS `keys.json` is not linked there. No `better-alerts` on Windows (its
  notifier is macOS only), so re-running it to update is safe. Restart the Herdr app afterwards so it
  sees `rg` on the PATH.

### Herdr TUI (legacy — moved away from it)

I've moved off the herdr TUI (`herdr`, the terminal CLI) and use the Herdr app exclusively. The TUI is
uninstalled on my Mac, but the `herdr/` package (`config.toml`) and the plugin notes below stay in the
repo as reference, and are no longer deployed or maintained. Whether these plugins carry over to the
app is untested.

### Herdr plugins (TUI)

Plugin *installs* live outside this repo (`~/.config/herdr/plugins/github/...`) — only the config
fragments their setup writes into `herdr/.config/herdr/config.toml` are tracked. Reinstall each on a
new machine, then re-run its setup/action to regenerate that config.

- **[herdr-plugin-manager](https://github.com/speardragon/herdr-plugin-manager)**
  (`ray.plugin-manager`) - a TUI popup (bound to `prefix+p`) for installing, updating, enabling,
  disabling, and browsing a marketplace of herdr plugins, instead of typing `herdr plugin ...`
  commands by hand. Install: `herdr plugin install speardragon/herdr-plugin-manager`.
- **[herdr-automatic-rename](https://github.com/qu8n/herdr-automatic-rename)**
  (`herdr-automatic-rename`) - automatically names tabs after either the foreground process (like
  tmux's `automatic-rename`) or the agent session's context, instead of leaving them as plain
  numbered tabs. Needs a shell hook sourced from its install script in addition to the plugin
  itself; see its README's install script for the one-line setup.

### Claude statusline (ccstatusline + usage cache)

[ccstatusline](https://github.com/sirmalloc/ccstatusline) renders the Claude Code status line (model,
context length, git branch, git changes). `claude/.claude/statusline/limits.mjs` sits in front of it: it
saves Claude's 5-hour and weekly limits to `~/.claude/statusline/.usage-cache.json`, which the Power Tools
**Agent Usage** mod reads (without that file its widget says "No reading yet"), then hands the same input
to ccstatusline so the status line looks unchanged.

```
# ~/.claude/settings.json (untracked — see STOW.md's "Claude settings.json" section for why)
"statusLine": { "type": "command", "command": "node ~/.claude/statusline/limits.mjs" }
```

The command has no machine-specific paths, so unlike the old herdr-pacer wrapper it is safe to copy to
another machine. The limits only appear for Claude subscribers, after a session's first reply. Create
`~/.claude/statusline` as a real directory before stowing the `claude` package (see STOW.md), or stow
links the whole folder into the repo and the cache file gets written into it.

ccstatusline's own widget config is tracked and portable — `ccstatusline/.config/ccstatusline/settings.json`
has no machine-specific paths, so `stow -t ~ ccstatusline` on a new machine carries your widget
layout over as-is.

### Claude skills/tools managed by their own installer, not tracked here

Some things that show up under `~/.claude/` aren't this repo's to manage — their own upstream
installer owns both the skill file it drops into `~/.claude/skills/` and whatever else it registers
(an MCP server entry in `~/.claude.json`, a plugin marketplace entry in `~/.claude/settings.json`,
etc). Vendoring a static copy of just the skill-file half into this repo would drift from upstream
every time that tool updates itself — same reason `herdr-automatic-rename`'s shell hook isn't
tracked either (see STOW.md).

- **[REA](https://github.com/morluto/rea)** (`reverse-engineer-anything`) — reverse-engineering MCP
  tools (binaries, Electron apps, firmware, etc). Install/update: `npx rea-agents setup`. This
  registers `mcpServers.rea` in `~/.claude.json` *and* writes its own skill file into
  `~/.claude/skills/reverse-engineer-anything` — re-run the command after an upstream update
  instead of hand-editing anything in `~/.claude/skills/reverse-engineer-anything` directly.
- **[cuppa](https://github.com/amogh-w/cuppa)** — my own Claude Code plugin, in its own repo
  (`~/Projects/cuppa`). It routes UI work to Impeccable, Emil or Jakub and holds the Catppuccin
  palette. It also has build guides for Rust, Python and web, shared code modules and a playbook of
  things I've learned. `commit-style`, `trim-project-docs` and `md-to-pdf` used to live in this repo and
  now live there. Install or update it with
  `irm https://raw.githubusercontent.com/amogh-w/cuppa/main/install.ps1 | iex` (Windows) or
  `curl -fsSL https://raw.githubusercontent.com/amogh-w/cuppa/main/install.sh | sh` (macOS, Linux).
  The script also installs Impeccable, Emil, Jakub's interfaces, Matt Pocock's skills and Humanizer.
  On this Mac the `cuppa` marketplace points at the local folder, set in `~/.claude/settings.json`
  (untracked; see STOW.md's "Claude settings.json" section). `md-to-pdf` downloads its fonts once
  per machine into `~/.cache/cuppa/md-to-pdf/fonts` (`%LOCALAPPDATA%\cuppa\md-to-pdf\fonts` on Windows).
- **[Lavish](https://github.com/kunchenguid/lavish-axi)** (`lavish`) — opens agent-written HTML in a
  local browser UI so you can click elements, comment, and send feedback back to the agent. Install:
  `npx skills add kunchenguid/lavish-axi --skill lavish`, then `/lavish <topic>` in Claude Code.
  **Telemetry is on by default — keep `LAVISH_AXI_TELEMETRY=0` set** (done in `fish/config.fish`,
  `bash/.bashrc` and `zsh/.zshrc`, so it is already off in every stowed shell). Runs a local server on
  port 4387 (`LAVISH_AXI_PORT`). Like REA, its skill file lands in `~/.claude/skills/` and is owned by
  the installer, so re-run the command to update rather than editing it by hand.


# My old i3 rice, [reddit post here](https://www.reddit.com/r/unixporn/comments/gk7s94/i3gaps_nord_genesis_evangelion_rice_and_my_daily/).

![1](/Screenshots/5.png?raw=true "Merged")

## Resources:

- [Manjaro i3 Community Edition](https://manjaro.org/download/community/i3/) - Easiest pre-configured i3 setup to get you started
- [Nord Theme](https://github.com/arcticicestudio/nord) - An arctic, north-bluish color palette
- [alacritty](https://github.com/alacritty/alacritty) - A cross-platform, GPU-accelerated terminal emulator
- [Compton](https://github.com/chjj/compton) - Compton is a compositor for X
- [donst](https://github.com/dunst-project/dunst) - Lightweight and customizable notification daemon
- [i3wm](https://i3wm.org/) - i3 is a tiling window manager designed for X11, inspired by wmii, and written in C
- [i3blocks](https://github.com/vivien/i3blocks) - A feed generator for text based status bars
- [optimus-manager](https://github.com/Askannz/optimus-manager) - A Linux program to handle GPU switching on Optimus laptops
- [ranger](https://github.com/ranger/ranger) - A VIM-inspired filemanager for the console
- [tmux](https://github.com/tmux/tmux) - A terminal multiplexer
- [zathura](https://github.com/pwmt/zathura) - A document viewer
- [Rofi](https://github.com/davatorium/rofi) - A window switcher, application launcher and dmenu replacement
- [r/unixporn](https://www.reddit.com/r/unixporn) - Learn from the best here :D
