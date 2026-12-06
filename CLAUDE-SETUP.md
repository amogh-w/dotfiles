# Claude and Herdr setup

Everything about how I run AI coding agents on this Mac, in one place: Claude Code (settings, plugins, skills,
MCP, statusline), the Herdr app that hosts the agents, and Ovis, which drives them from my phone. The
[README](README.md) lists the tools and [STOW.md](STOW.md) covers the stow mechanics. This page is the map.

## How the pieces fit

```
phone / browser ──tailnet──▶ Ovis ─┐
                                   ├──▶ herdr-core (hc) ──▶ terminals running Claude Code, Codex, ...
Herdr app (desktop window) ────────┘
        │ mods + layout (Power Tools, Better Alerts)
        ▼
Claude Code ── settings, plugins, skills, MCP, statusline ──▶ usage cache ──▶ Agent Usage widget
```

- **Herdr app** is the desktop workspace. Every terminal and agent runs in **herdr-core** (`hc`), which keeps
  them alive when the window closes.
- **Ovis** runs on the same herdr-core, so my phone sees the same terminals and can answer approval prompts.
- **Claude Code** is the main agent. Its status line also feeds the Agent Usage widget in Herdr.

## What lives where

| Thing | Path | In this repo? |
|---|---|---|
| Claude skills I wrote | `claude/.claude/skills/` → `~/.claude/skills/` | yes, stowed |
| Statusline script | `claude/.claude/statusline/limits.mjs` → `~/.claude/statusline/` | yes, stowed |
| ccstatusline widget layout | `ccstatusline/.config/ccstatusline/settings.json` | yes, stowed |
| Herdr app prefs and keys | `herdr-app/.config/herdr-app/{settings,keys}.json` | yes, stowed |
| Claude settings | `~/.claude/settings.json` | no, untracked (see below) |
| Claude global instructions | `~/.claude/CLAUDE.md` | no |
| Claude plugins, MCP servers | `~/.claude/plugins/`, `~/.claude.json` | no, owned by Claude Code and installers |
| Herdr mods, layouts, themes | `~/.config/herdr-app/{mods,layouts,themes}/` | no, redo per machine |
| Ovis | `~/.local/share/ovis`, `~/.config/ovis/env` | no, installer-owned |

## Claude Code

### Settings (`~/.claude/settings.json`, untracked)

Kept out of the repo on purpose: tools keep rewriting `statusLine` and `hooks` with machine-specific paths.
Current values, to redo by hand on a new machine:

| Key | Value |
|---|---|
| `model` | `sonnet` |
| `effortLevel` | `low` |
| `theme` | `dark` |
| `attribution` | empty for commits and PRs, so no `Co-Authored-By` or "Generated with" lines |
| `agentPushNotifEnabled` | `true` |
| `statusLine` | `node ~/.claude/statusline/limits.mjs` |
| `enabledPlugins` | `swift-lsp@claude-plugins-official`, `cuppa@cuppa` |
| `extraKnownMarketplaces` | `cuppa` (local folder `~/Projects/cuppa`), `indie-apple-stack` (GitHub `rshankras/claude-code-apple-skills`) |

**Hooks:** one, a `SessionStart` hook for Rex (`rex __internal session-start --agent claude`).
Rex installs it itself, so don't hand-edit it.

### Global instructions (`~/.claude/CLAUDE.md`)

One rule: never run `git commit` (or anything that creates a commit) unless I ask for it in that turn. Staging,
diffing and status are fine. The auto-memory in `~/.claude/projects/.../memory/` records the same preference.

### Plugins

| Plugin | Marketplace | Scope | What it gives me |
|---|---|---|---|
| `swift-lsp` 1.0.0 | `claude-plugins-official` | user | Swift language server |
| `cuppa` 0.3.1 | `cuppa` (local, `~/Projects/cuppa`) | user | `cuppa-ui` (Tailwind v4 + Catppuccin UI kit) and `harness` (syncs and checks shared code across my phone-remote projects) |
| `apple-skills` | `indie-apple-stack` | project | Apple-platform skills from `rshankras/claude-code-apple-skills` |

### MCP servers (`~/.claude.json`)

- **`rea`**: reverse-engineering tools (binaries, Electron apps, firmware). `npx -y rea-agents@6.8.0 mcp`.
  Installed and updated with `npx rea-agents setup`, which also writes its skill into `~/.agents/skills/`.

### Skills

**Mine, tracked in this repo** (`claude/.claude/skills/`, stowed per skill folder):

| Skill | What it does |
|---|---|
| `catppuccin` | Exact Catppuccin palette and which color goes on which UI element |
| `commit-style` | Writes commits in my style: short past-tense Title Case subjects, no body, no trailers |
| `md-to-pdf` | Markdown to a styled A4 PDF, with a clickable contents page and color emoji (Playwright + Chromium, fonts downloaded on first run) |
| `paper-kb` | Research knowledge base over Zotero and Obsidian |
| `trim-project-docs` | Audits and trims `CLAUDE.md`/`AGENTS.md`-style docs, with a plan-mode gate before any write |

**Owned by an installer, deliberately not tracked** (a vendored copy would drift on every upstream update):

| Skill(s) | Owner | Notes |
|---|---|---|
| `lavish` | `npx skills add kunchenguid/lavish-axi --skill lavish` | Lives in `~/.agents/skills/`, symlinked into `~/.claude/skills/`. Keep `LAVISH_AXI_TELEMETRY=0` (set in the fish, bash and zsh configs). |
| `reverse-engineer-anything` | REA (`npx rea-agents setup`) | In `~/.agents/skills/` but not linked into `~/.claude/skills/` right now, so Claude doesn't list it. Re-run the setup if I want it. |
| `rex` | Rex app | A stub it manages |
| `use-spark` and 33 `persona-*` / `recipe-*` | Spark email app | Not used from this repo |
| `synced/` | Anthropic (app-synced built-ins: docx, pdf, xlsx, ...) | Never edit |

### Statusline

`limits.mjs` does two jobs. It saves Claude's 5-hour and weekly limits to `~/.claude/statusline/.usage-cache.json`,
then passes the same input to [ccstatusline](https://github.com/sirmalloc/ccstatusline), which draws the bar
(model, context length, git branch, git changes). Without the cache file, Herdr's Agent Usage widget says
"No reading yet". The limits exist only for Claude subscribers and only after a session's first reply.

Create `~/.claude/statusline` as a real directory before stowing `claude`, or stow links the whole folder into
the repo and the cache lands in my dotfiles.

## Herdr app

Install: `curl -fsSL https://releases.herdr.dev/app/install.sh | sh` (it sets up herdr-core). Config home is
`~/.config/herdr-app/`. Herdr rewrites `AGENTS.md`, the `.d.ts` files and `frame/` on every start, so never edit
those. Edits to `settings.json`, `keys.json`, layouts and mods apply live, and a bad file is kept aside as
`<name>.error`.

**Tracked** (`herdr-app` package): `settings.json` (zoom, sounds, terminal rendering, telemetry off) and
`keys.json` (the stock keymap plus the Power Tools bindings).

**Layouts** (`~/.config/herdr-app/layouts/`): `herdr-powertools` is active. `main-alerts` (a clone of Herdr's
`main`) is the fallback. `main`, `terminals` and `win98` are Herdr's own and read-only. `ctrl-shift-l` switches.

**Mods:**

| Mod(s) | Source | What it does |
|---|---|---|
| 19 Power Tools mods: `agent-usage`, `file-editor`, `file-explorer`, `git-panel`, `git-diff`, `project-search`, `go-to-file`, `back-and-forward`, `quick-actions`, `spaces-sidebar`, `mark-agents-unread`, `powertools-settings`, `spotify-mini`, `editor-links`, `hide-names` and four `*-names` | [herdr-powertools](https://github.com/stefanoginella/herdr-powertools) | An editor, search, Git review, usage forecast and more, laid out around the agents |
| `better-alerts` | [munza/herdr-mods](https://github.com/munza/herdr-mods/tree/main/better-alerts) | A system notification when an agent needs me or finishes, with a click to open it |

Handy keys from the Power Tools merge: `cmd-shift-u` usage, `cmd-shift-f` project search, `cmd-o` go to file,
`alt-q` quick actions, `cmd-shift-h` hide names for screenshots, `cmd-alt-1..9` jump to agent N,
`cmd-shift-left/right` back and forward, `ctrl-cmd-p` and `ctrl-cmd-arrows` for Spotify.

Two local changes to the otherwise-pristine Power Tools layout: the `better-alerts` floating block was added to
its JSON, so **never re-run `sync-mods.py`** (it overwrites the layout and drops the block). Better Alerts also
needs its macOS notifier built once (`helper/build.sh`, needs Xcode Command Line Tools) and Herdr allowed in
System Settings, Notifications.

What the mods reach (audited when installed): no direct network code. They read agent screens (`hc read`) and
`~/.claude/projects`, `~/.codex/sessions` and the usage cache. They run `git`, `gh`, `rg`, `node`, `open` and
`osascript`, and the Git panel can send a diff to `claude` for a commit message. File Explorer can copy, delete
and trash files.

## Ovis

My main app for driving agents from a phone or browser, on the same herdr-core. Installed with
`curl -fsSL https://ovis.sh/install.sh | sh`. It serves on my tailnet only, through `tailscale serve`, and starts at
login through a LaunchAgent. Anyone on the tailnet who isn't me needs a pairing code. Telemetry is off via
`OVIS_TELEMETRY=0` in `~/.config/ovis/env` (a shell export would not reach the launchd service). `ovis status`,
`ovis pair`, `ovis add`.

## New machine checklist

1. Clone to `~/.dotfiles`, `brew install stow`.
2. `mkdir -p ~/.claude/skills ~/.claude/statusline ~/.config/herdr-app`, then
   `stow -t ~ claude ccstatusline herdr-app` (plus the shell packages).
3. Create `~/.claude/settings.json` with the values above, including `statusLine`.
4. Install Claude Code, add the marketplaces, enable the plugins, run `npx rea-agents setup`, and install Lavish.
5. Install the Herdr app and start it once. Clone herdr-powertools and run `python3 docs/sync-mods.py`; clone the
   `better-alerts` mod, build its notifier, and add its floating block to the layout.
6. Install Ovis, put `OVIS_TELEMETRY=0` in `~/.config/ovis/env`, and restart it.
7. Needs on `PATH`: `node`, `rg`, `gh`, `git`, `rsync`, and `claude`.

## Retired, in case old files turn up

The herdr TUI and its plugins (herdr-pacer, herdr-automatic-rename, ray.plugin-manager, Heeler), Collie, and
Sheprd are all gone. The `herdr/` package stays in the repo as reference only; don't re-stow it.
