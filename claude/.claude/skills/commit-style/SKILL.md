---
name: commit-style
description: Write git commit messages, split work into commits and merge branches in Amogh's personal style (short past-tense Title Case subjects like "Added Calendar", no body, no prefixes, no trailers). Use this whenever the user asks to commit, write or suggest a commit message, "commit this", split changes into commits, squash, amend a message, or merge a feature branch, in any repo, even if they don't mention style.
---

# Commit style

Amogh writes commits as short labels of what changed, read later as a list in `git log --oneline`. The goal is that a commit Claude writes is indistinguishable from one Amogh wrote by hand.

## Before anything: permission

Only run `git commit` (or `merge`, `commit --amend`, `rebase`, anything that creates a commit) when the user explicitly asks for it **in the current turn**. Earlier approval does not carry over. If they only asked for a message, or asked to stage, give the message and stop. Staging, `status` and `diff` are always fine.

## The message format

Subject line only. No body, no trailers (no `Co-Authored-By`, no "Generated with" lines), no period at the end, no `feat:`/`fix:` prefixes, no emoji.

1. **Start with a past-tense verb.** Amogh's usual ones: `Added`, `Updated`, `Changed`, `Fixed`. Also natural: `Removed`, `Moved`, `Renamed`, `Deleted`. Pick the one a person would say out loud about the change.
2. **Title Case the words**, with short joining words lowercase (`for`, `and`, `to`, `of`, `in`, `by`, `with`). Keep code names exactly as written: file names, functions, packages (`Added Docstrings for dsl.py`, `Added "jupyterlab"`).
3. **Keep it short**: usually 2–6 words, under about 50 characters. Name the thing, not the implementation story.
4. **Add the project's feature or ticket ids** when the repo asks for them (check the project `CLAUDE.md`, `PLAN.md`, or recent log), in parentheses at the end: `Added Timer Core (T-01..T-05)`.

Special cases:
- First commit of a repo: `Project Init`, or `Initialize <tool>` when it is a generated scaffold (`Initialize Vite`).
- Merges: `Merge <branch>` (e.g. `Merge feature/timer-core`).
- Milestone snapshots of documents or coursework are fine as plain labels: `Report Draft Submitted`, `Slides Done`.

### Examples from Amogh's history

```
Initialize Vite
Added Tailwind
Added Firebase Auth, Database and Basic UI
Added Catppuccin Theme
Added Theme Toggler
Updated UI for Breaks
Changed logic for Breaks
Fixed Timer Buttons and Calendar Active Date
Changed primitives.py into shapes.py and visualization.py
Added Screenshots
```

### Turning a diff into a subject

| Change | Good | Not this |
|---|---|---|
| New settings screen | `Added Settings Screen` | `feat(settings): add settings screen` |
| Bug where paused timer drifts after sleep | `Fixed Pause Drift After Sleep` | `Fix bug where the paused timer drifted when the laptop slept.` |
| Deleted old CSS workaround | `Removed Old CSS Workaround` | `Drop obsidian-base workaround from custom-style.scss` |
| Renamed a module | `Renamed store.ts to timerStore.ts` | `refactor: rename` |

## Splitting work into commits

Amogh prefers many small commits, one per finished piece, over one large commit. When several unrelated changes are staged or present:

1. Look at `git status`, `git diff --cached` and `git diff`, plus `git log --oneline -10` to match anything repo-specific.
2. Group the changes by feature or purpose and propose the commits as a short list of subjects with the files in each.
3. Commit them in order (only if asked to commit), staging each group with explicit paths. Never sweep in unrelated files, secrets, or anything git-excluded.

If the change is one coherent piece, one commit is right; don't split for its own sake.

## Branches and merges

For a new feature, work on a branch named like `feature/<short-name>` or `design/<short-name>`, branched from the default branch. Finish with a real merge commit so the feature stays visible in history:

```
git merge --no-ff <branch> -m "Merge <branch>"
```

Only create branches or merge when the user asks; otherwise just suggest it.

## When the repo disagrees

If a repo clearly has its own enforced convention from other contributors (for example a commit lint config or a team using conventional commits), follow the repo and mention it in one line. Amogh's style is for his own projects.
