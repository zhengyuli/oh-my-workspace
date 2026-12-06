# Feature Specification: Terminal and CLI Tools (ghostty, git, lazygit, ripgrep, starship, yazi, bat, tmux)

**Feature Branch**: `specs/baseline` (retroactive capture — see 005-terminal-cli-tools)

**Created**: 2026-12-04

**Status**: Implemented (baseline — documents an existing implementation; all requirements already built)

**Input**: Baseline capture of `terminal/ghostty/` and the seven `tool/*` packages, including their zsh-side redirections and `config-validation.bats` coverage.

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Ghostty terminal configuration (Priority: P1)

Ghostty (installed as a cask) gets a single 240-line config: Dracula theme, SauceCodePro Nerd Font at size 15 with thickening and OpenType features, bar cursor (deep-sky-blue, 0.8 opacity, no blink), padded/balanced windows with 0.98 opacity and 20px blur, tabs titlebar, display-p3 color space, shell integration (detect; cursor/sudo/title), unfocused command-finish notifications after 30s, 50k scrollback, clipboard handling (copy-on-select, paste protection, trim trailing spaces), xterm-ghostty TERM, quick terminal (left, 50%, 0.2s), option-as-alt (left), retro macOS icon, check-only auto-updates, 10 keybindings including `ctrl+l=unbind` (deliberately passthrough to zsh's clear-screen), and an optional `config.local` override (`config-file = ?config.local`, shipped absent by design).

**Why this priority**: The terminal is the host for everything else.

**Independent Test**: `ghostty +validate-config` on the linked file; structural tests assert no empty assignments and no duplicate keys.

**Acceptance Scenarios**:

1. **Given** the linked config, **When** `ghostty +validate-config` runs, **Then** it passes.
2. **Given** the config, **When** scanned, **Then** no key has an empty assignment and no non-repeatable key is duplicated.
3. **Given** `ctrl+l`, **When** pressed, **Then** the keybinding is unbound in ghostty so zsh's `clear-screen` receives it.

### User Story 2 - Git configuration with machine-local layer (Priority: P1)

Git gets a tracked config (delta pager with side-by-side off and line numbers, autocrlf=input, histogram diff with copied renames, zdiff3 conflicts, nvimdiff mergetool without prompt, rebase-pull with autostash/autosquash/updateRefs, fetch prune, rerere, push.autoSetupRemote, branch/tag sort, main default branch, fsckobjects, osxkeychain credentials, Go xfuncname diff driver, fsmonitor) plus `config.local` for git-lfs filters and user identity, included via `~/.config/git/config.local`. The zsh wrapper (003-zsh-modules FR-012) redirects all `git config --global` writes into config.local. A global ignore covers macOS/editor artifacts and `**/.claude/settings.local.json`.

**Why this priority**: Git behavior affects every commit; the tracked/layered split is the safety-relevant design.

**Independent Test**: Parse config/config.local; `git config --list --show-origin` on a provisioned machine.

**Acceptance Scenarios**:

1. **Given** both files, **When** parsed, **Then** they are valid and `config.local` is included by the tracked config.
2. **Given** a repo, **When** `git pull` runs, **Then** it rebases with autostash; `git diff` uses histogram with copies detection.
3. **Given** `git config --global user.name X`, **When** the wrapper runs, **Then** the write lands in config.local, never the tracked file.

### User Story 3 - File viewing, search, prompt, and TUI tools (Priority: P2)

- **lazygit**: Catppuccin Mocha Blue theme, nerd fonts v3, delta pager (`--dark --paging=never`), nvim editPreset, `[`/`]` tab cycling, no random tips/command log.
- **ripgrep**: smart-case + hidden search excluding `.git`, build dirs, minified/lock/binary artifacts, venv/pycache; line-number+column colored output with yellow line/green path highlights; 200-column cap with preview.
- **starship**: 2s command timeout, Dracula-timed custom date/time modules on the right, OS symbols, Nerd Font symbol overrides for ~20 language/tool modules, time module disabled.
- **bat**: Dracula theme, numbers+changes style, italic always, `less -FR` pager, `.conf`→INI syntax mapping; the zsh `cat` alias routes through it.
- **tmux**: C-a prefix, zero escape-time, 1-based indices with renumber, 50k history, mouse, vi mode, true color (`tmux-256color` + Tc overrides incl. `*-ghostty`), `|`/`-` splits with current path, vim-style pane nav, `r` reload, Dracula-palette status bar.

**Why this priority**: Daily-driver CLI surface; each is independent.

**Independent Test**: Each file has a config-validation test (TOML/YAML/parse/prefix greps); zsh tests cover the env redirections.

**Acceptance Scenarios**:

1. **Given** starship.toml, lazygit config.yml, yazi TOMLs, **When** validated, **Then** each parses (TOML/YAML).
2. **Given** tmux installed, **When** the server parses tmux.conf, **Then** it starts and `prefix C-a` is present.
3. **Given** `rg` with the rc file, **When** searching, **Then** it is smart-case, hidden, and colorized per the declared palette.

### User Story 4 - Yazi file manager with pinned plugin ecosystem (Priority: P2)

Yazi gets natural-bubble sorting with 1:3:4 ratio preview (lanczos3), git-status fetchers, and a pinned plugin set: smart-enter (on `l`/Enter), smart-filter (`F`), full-border, toggle-pane (`T`), zoom (`+`/`-`), git plugin (styled status signs), and catppuccin-mocha flavor — vendored in-repo AND installed via `ya pkg add` in a post-install hook (requires the package linked and `ya` on PATH; tolerates "already exists"/"aborted"; then `ya pkg install`). Keymap: `o` opens via shell, `?` help, vim-style navigation.

**Why this priority**: Richest package; the dual vendoring+hook mechanism is unique and must be specced accurately.

**Independent Test**: TOML validation tests for the 4 configs (2 conditional on presence); hook dispatch test in setup.bats.

**Acceptance Scenarios**:

1. **Given** linked yazi package and `ya` on PATH, **When** the post-install hook runs, **Then** the 7 pinned packages install (already-present tolerated) and `ya pkg install` runs.
2. **Given** `l` on a file, **When** pressed, **Then** smart-enter opens it appropriately.
3. **Given** a repo directory, **When** yazi lists it, **Then** git status signs show with the declared colors.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: Each package MUST be registered in `PKG_ALL` and linked to its XDG target — `terminal/ghostty→~/.config/ghostty`, `tool/{git,lazygit,ripgrep,yazi,bat,tmux}→~/.config/<name>` (directory links), `tool/starship→~/.config/starship.toml` (file link, the only file-level link in this group).
- **FR-002**: Ghostty config MUST match the inventory of User Story 1 (theme/font/cursor/window/shell-integration/notifications/scrollback/clipboard/quick-terminal/keybindings/local-override), with `ctrl+l=unbind` and optional `config.local` as declared behaviors.
- **FR-003**: Git MUST track `config` + `config.local` + `ignore` with the settings inventory of User Story 2; NO git aliases or abbreviations exist and none may be claimed.
- **FR-004**: lazygit MUST use the Catppuccin Mocha Blue theme, delta pager (v0.56+ `pagers` format), nvim editPreset, and `[`/`]` tab keys.
- **FR-005**: ripgrep rc MUST implement the search/ignore/output/performance inventory of User Story 3; `RIPGREP_CONFIG_PATH` must point at it (zsh-side).
- **FR-006**: starship.toml MUST implement the format/custom date-time modules/OS symbols/symbol overrides inventory; `STARSHIP_CONFIG`/`STARSHIP_CACHE` point at it (zsh-side).
- **FR-007**: bat config MUST set theme/style/pager/syntax mapping as declared; the zsh `cat` alias routes through `bat --style=plain --paging=never`.
- **FR-008**: tmux.conf MUST implement the prefix/indices/history/mouse/vi-mode/true-color/splits/status-bar inventory, with `*-ghostty` included in the Tc override.
- **FR-009**: Yazi MUST ship the 4 TOML configs + init.lua + package.toml with vendored plugins/flavors, the declared keymap, and git-status fetchers; the post-install hook installs the 7 pinned packages only when the package is linked and `ya` exists, tolerating already-present/aborted output, and warnings-only on `ya pkg install` failure.
- **FR-010**: Every config file MUST keep its config-validation test (parse/syntax/structure) green; conditional tests (package.toml/flavor.toml/tmux) skip when the artifact or binary is absent.

### Key Entities

- **Tool package**: one `tool/<name>` (or `terminal/<name>`) directory, dir- or file-linked per FR-001.
- **Vendored plugin**: a pinned plugin/flavor copy inside `tool/yazi/` that the post-install hook also installs via `ya pkg add`.
- **config.local layers**: git's `config.local` (tracked identity + lfs) and ghostty's optional `config.local` (unshipped override).

## Evidence & Traceability *(baseline verification anchors)*

Ghostty: `terminal/ghostty/config:29-239` (theme :29, fonts :35-45, cursor :51-60, window :66-89, shell :95-96, notify :105-108, scrollback :115, clipboard :122-146, terminal :152-163, multi-surface :170-179, quick :186-191, macos :198-207, keybinds :214-233, local override :239). Git: `tool/git/config:30-214` (per-section anchors), `config.local:1-9`, `tool/git/ignore:26-43`. Lazygit: `tool/lazygit/config.yml:31-87`. Ripgrep: `tool/ripgrep/rc:37-122`. Starship: `tool/starship/starship.toml:30-201`. Yazi: `tool/yazi/yazi.toml:27-63`, `keymap.toml:28-73`, `theme.toml:28-54`, `init.lua:26-51`, `package.toml:1-34`; hook `setup.sh:1080-1120` (list :1089-1097). Bat: `tool/bat/config:30-54`. Tmux: `tool/tmux/tmux.conf:36-113`.

Test anchors (`tests/config-validation.bats`): starship TOML (:10-17), yazi×4 + conditional (:37-88), lazygit YAML (:94-101), git parse (:107-121), ghostty structure (:127-144), bat (:150-161), tmux (:167-179), shell syntax (:185-209); setup-side: ripgrep link `tests/setup.bats:745-764`, starship is_linked `:302-309`, yazi hook dispatch `:703-707`, ghostty fallback `:635-639`; zsh-side env redirections `tests/zsh-00-env.bats:58-71`, cat alias `tests/zsh-20-aliases.bats:17-21`.

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **~~`tool/git/config.local` is tracked and contains real identity~~ CORRECTED (2026-12-04)**: verification against git history (`git log --all`, `git ls-tree master`) shows `config.local` was **never tracked** — the `.gitignore` rule (`**/config.local`, `.gitignore:109`) is and always was effective, and the identity exists only in the owner's working tree. The tracked config header ("identity intentionally omitted") and the zsh wrapper comment ("machine-specific, not tracked") are accurate as written; the wrapper's `git config --global` writes land on the untracked on-disk file. (The original deviation claim was a baseline-audit error; see specs/010 for the correction.)
2. **No health check for bat and tmux** (no `_health_tool_for` descriptor) — silently skipped by `install --all` (mirrors setup-engine deviation 5).
3. **Ripgrep rc and lazygit/ghostty/starship contents are syntax-validated only** — no semantic assertions on settings values (theme names, keybinds, flags untested).
4. **Ghostty `config.local` override is unshipped and untested** (optional by `?` prefix).
5. **Yazi dual presence**: plugins are both vendored in-repo and installed by `ya pkg add`; smart-enter pins a different rev (`ac82af3`) than the other five (`1962818`).
6. **Tmux/gostty test conditionality**: tmux server test skips without tmux installed; package/flavor tests skip when artifacts are absent.
7. **Brewfile installability anchors**: ghostty is a cask (:144) with preview deps (ffmpegthumbnailer/sevenzip/poppler :150-154) and lua (:218) for yazi plugins; git-delta (:62) backs both git and lazygit pagers.
8. **yazi 26.x upgrade (2026-12-05)**: yazi 26.9.1 (Brewfile is unpinned, tracks latest). v26.8.15 added automatic dark/light theme switching (#4196) — with only `dark` pinned, a light-mode detection fell back to the default palette — and superseded `[help]` keys (`on`/`run`/`footer` → `chord`/`action`/removed, #4074). **Resolved by 012**: `theme.toml` pins catppuccin-mocha for both modes and overrides the stale `[help]` styles (necessary because upstream still ships the old keys even at rev 38c08d8); the `[help]` styles are overridden via the tracked theme.toml (the vendored flavor is untracked — see the vendoring correction below; upstream `yazi-rs/flavors` main still ships the old keys — revisit the rev pin and drop the override when it adapts). Package/flavor pins live in `tool/yazi/package.toml`, which is **gitignored by design** (`.gitignore:121`, ya-generated) — fresh clones get latest revs via the hook's `ya pkg add`; 012 upgraded them 1962818→97fc4fe to stop v26 background-task errors.

## Assumptions

- macOS-first (osxkeychain credentials, `macos-*` ghostty options, NS pasteboard).
- The Dracula/Catppuccin themes are consistent across ghostty, bat, lazygit, yazi, tmux by convention.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: `ghostty +validate-config`, TOML/YAML parses, git config parse, bat structure checks, and the tmux parse all pass in `tests/config-validation.bats`.
- **SC-002**: After `install --all`, every FR-001 target exists as a symlink into the workspace.
- **SC-003**: The yazi post-install hook yields a working plugin set (smart-enter on `l`, git signs in listings) on a provisioned machine.
- **SC-004**: `git config --global --list` on a provisioned machine shows the tracked config merged with config.local and no aliases.

9. **config.local lifecycle (017)**: the git package gained a post-install hook — on first install, a missing `~/.config/git/config.local` is derived from the tracked `config.local.example` (lfs filters active, `[user]` identity commented); user-managed files are never overwritten. git-lfs added to the Brewfile (was missing — the lfs filters had no binary).