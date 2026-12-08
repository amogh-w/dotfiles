# Working with GNU stow

Source dir is `~/.dotfiles`. Each top-level directory (`fish/`, `nvim/`, `bash/`, ...) is a stow
"package" that mirrors `$HOME` from that point down — e.g. `fish/.config/fish/config.fish` stows to
`~/.config/fish/config.fish`. Stow just symlinks; there's no `dot_` renaming, no templating, no
source/dest translation step like chezmoi had.

| Situation | Command | Effect |
|---|---|---|
| Deploy a package (or all of them) | `cd ~/.dotfiles && stow -t ~ fish` (or list several: `stow -t ~ fish nvim zsh`) | Symlinks every file under `fish/` into the matching path under `~`, creating parent dirs as needed |
| Preview what stow would do first | `stow -n -v -t ~ fish` | Dry-run with verbose logging; touches nothing |
| Remove a package's symlinks | `stow -D -t ~ fish` | Deletes the symlinks stow created for that package, leaves the repo files untouched |
| Re-deploy after adding/removing files in a package | `stow -R -t ~ fish` | Unstow + restow in one step; use after adding a new file to a package so its symlink gets created |
| Edited a file, want to see the change deployed | Just edit the file in `~/.dotfiles/<package>/...` directly | No separate apply step — `$HOME` already points at the repo file via symlink, so it's live immediately |
| Adding a brand-new dotfile that isn't tracked yet | Move the real file into `~/.dotfiles/<package>/<same path relative to $HOME>`, then `stow -t ~ <package>` | Puts it under version control and symlinks it back into place in one motion |
| A target file already exists and isn't a symlink (stow refuses) | Either `rm` the live file first (if the repo copy is authoritative) or `stow --adopt -t ~ <package>` (pulls the live file's content into the repo, overwriting the repo copy) | `--adopt` is the safe move when the live file has drifted and you want to keep what's on disk |
| Want to add a whole new package for an app not yet tracked | `mkdir -p ~/.dotfiles/newapp/.config/newapp`, put its config there, `cd ~/.dotfiles && stow -t ~ newapp` | Same pattern as every other package — path under the package dir mirrors the path under `$HOME` |
| Setting up a new machine | `brew install stow`, `git clone <repo> ~/.dotfiles`, `cd ~/.dotfiles`, `stow -t ~ bash zsh git tmux vim kitty nvim ranger zathura joshuto`, `stow --no-folding -t ~ fish herdr`, `mkdir -p ~/.claude/skills ~/.claude/statusline && stow -t ~ claude` | Clones the repo and symlinks every active package into `$HOME`; `fish`/`herdr` need `--no-folding`, `claude` needs `~/.claude/skills` and `~/.claude/statusline` created first (see below) |
| Check what's actually symlinked from the repo | `find ~/.dotfiles -maxdepth 1 -type d ! -name .git` then `ls -la ~/.bashrc ~/.config/fish` etc. | Stow keeps no manifest of its own — a symlink pointing back into `~/.dotfiles/<package>/...` is confirmation it's active |
| Want to undo a bad edit | `cd ~/.dotfiles && git log --oneline -- <path>` then `git checkout <commit> -- <path>` | No separate deploy step needed — the live symlink picks up the reverted content immediately |

## Active packages

`bash`, `zsh`, `git`, `tmux`, `vim`, `fish`, `kitty`, `nvim`, `ranger`, `zathura`, `joshuto`, `herdr`,
`claude`, `ccstatusline` — each stowed into `$HOME`.

## Runtime/generated files inside a stowed package

By default stow symlinks a whole directory when every file under it comes from one package (tree
folding) — e.g. `stow -t ~ fish` makes `~/.config/fish` itself a symlink to
`~/.dotfiles/fish/.config/fish`. That's a problem for apps that also write *runtime* state next to
their config (fish's `fish_variables`, herdr's logs/lockfile/sockets): those writes land straight in
the git working tree, because the whole directory *is* the repo directory.

Fix: stow that package with `--no-folding` (`stow -v --no-folding -t ~ fish herdr`). That symlinks each
file individually and leaves `~/.config/fish` / `~/.config/herdr` as real directories, so app-written
runtime files stay local to `$HOME` and only the files actually tracked in the repo are symlinks. This
repo already stows `fish` and `herdr` with `--no-folding` for exactly this reason — if you add a new
package where the app mixes config and runtime files in the same directory, do the same.

`herdr/.config/herdr/config.toml` itself is tracked and mostly fine to commit as-is — the sidebar
rows and keybindings herdr plugins write there are portable (no per-install hashes). One exception:
herdr-pacer's setup also appends 1-3 `tab_bar_right` "tabbar" command segments, one per detected
agent CLI, each with an absolute per-machine path (username + plugin install hash + install-instance
id) baked in. Those are **not** portable and must be stripped back out before committing — see the
comment directly above `tab_bar_right` in that file for the exact reasoning and the recovery command.
Herdr plugins themselves aren't tracked by this repo though; see the README's "Herdr plugins" section
for what's installed and how to reinstall each one on a new machine.

## Claude skills

`claude/.claude/skills/<name>/` holds personal Claude Code skills. `~/.claude` is full of local
state (credentials, history, sessions), so it must never become a symlink into the repo. Always make
sure `~/.claude/skills` exists as a real directory before stowing:

```sh
mkdir -p ~/.claude/skills && stow -t ~ claude
```

Stow then links each skill folder on its own (`~/.claude/skills/local-pdf-translator` →
`~/.dotfiles/claude/.claude/skills/local-pdf-translator`). Edits inside a skill are live right away.
After adding a new skill folder to the repo, run `stow -R -t ~ claude` to link it. Skills you create
directly in `~/.claude/skills` stay local until you move them into the repo and restow.

This repo is the single source of truth across every machine you run Claude Code on — author or edit
a skill inside `claude/.claude/skills/<name>/` (not directly in `~/.claude/skills`), commit, then
`git pull` + restow on the other machines. Never copy `~/.claude/skills/synced` into the repo — it's
Claude Code's own auto-managed cache of built-in skills (`pdf`, `docx`, `morning`, etc.), not
something you authored, and it regenerates itself on every machine.

On Windows (no stow), link each skill with a directory junction from PowerShell, which needs no admin
rights:

```powershell
New-Item -ItemType Directory -Force "$HOME\.claude\skills" | Out-Null
# Drop junctions whose skill was removed from the repo (only links, never real folders)
Get-ChildItem "$HOME\.claude\skills" | Where-Object { $_.LinkType -eq 'Junction' -and -not (Test-Path ($_.Target -join '')) } |
  ForEach-Object { $_.Delete() }
Get-ChildItem "$HOME\.dotfiles\claude\.claude\skills" -Directory | ForEach-Object {
  $dest = "$HOME\.claude\skills\$($_.Name)"
  if (-not (Test-Path $dest)) { New-Item -ItemType Junction -Path $dest -Target $_.FullName }
}
```

## Claude settings.json is deliberately not tracked

`~/.claude/settings.json` is a real, untracked file — it is **not** in `claude/.claude/` and never
gets stowed, on purpose. It holds preferences (`model`, `theme`, `effortLevel`, `enabledPlugins`,
`agentPushNotifEnabled`) that would otherwise be fine to track, but it also tends to accumulate a
`statusLine` entry that isn't portable:

- A herdr TUI plugin's `statusLine.command` pointed at that plugin's installed path (a per-machine
  hash), so a committed path broke immediately on a new machine. I no longer use any: `statusLine` is
  now `node ~/.claude/statusline/limits.mjs`, whose script is tracked in `claude/.claude/statusline/`
  and has no machine-specific paths.
- Only one `statusLine` command can be active at a time. Installing any status-line tool (a plugin, or a
  standalone one like [ccstatusline](https://github.com/sirmalloc/ccstatusline)) overwrites whatever is
  already there rather than merging with it, which is why `limits.mjs` calls ccstatusline itself.

The file stays untracked because other tools keep rewriting `statusLine` locally, and none of that
needs to sync through this repo. On a new machine set `statusLine` to the `limits.mjs` command by hand.
If you want the other preferences in that file to travel with you, copy them by hand into a new
`claude/.claude/settings.json` and stow it, without `statusLine`.

### Claude statusline folder

`claude/.claude/statusline/limits.mjs` writes `~/.claude/statusline/.usage-cache.json` at runtime. Create
`~/.claude/statusline` as a real directory before stowing `claude`, same as `skills`:

```sh
mkdir -p ~/.claude/statusline && stow -t ~ claude
```

If the folder doesn't exist, stow links the whole directory into the repo, and the cache file lands in your
dotfiles.

## Dormant packages

`doom/` (`.doom.d`) and `jupyter/` (`.jupyter`) exist in the repo but are **not stowed** — same
"not yet reviewed for deployment" status they had under chezmoi's `.chezmoiignore`. Your live
`~/.doom.d` and `~/.jupyter` are real, independent files, untouched by this repo. Stow them
(`stow -t ~ doom`) only after reconciling any drift with `stow --adopt -t ~ doom`.

## Legacy packages

`awesomewm/`, `alacritty/`, `compton/`, `dunst/`, `i3/`, `i3blocks/`, `nitrogen/`, `optimus-manager/`,
`picom/`, `polybar/`, `rofi/`, `xresources/`, `gtk3/`, `nvimbackup/` — old Linux i3 rice, already in
stow-compatible layout (e.g. `alacritty/.config/alacritty/alacritty.yml`), kept for reference and not
stowed on macOS.
