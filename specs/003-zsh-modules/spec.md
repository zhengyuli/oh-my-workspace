# Feature Specification: Zsh Environment Modules

**Feature Branch**: `specs/baseline` (retroactive capture — see 003-zsh-modules)

**Created**: 2026-12-04

**Status**: Implemented (baseline — documents an existing implementation; all requirements already built)

**Input**: Baseline capture of `shell/zsh/` — bootstrap files (zshenv/zprofile/zshrc), 10 `conf.d` modules, autoloaded functions, and their BATS coverage.

## User Scenarios & Testing *(mandatory)*

### User Story 1 - XDG-correct bootstrap (Priority: P1)

Opening any zsh (login or interactive) establishes the XDG base directories before anything else: `XDG_CONFIG_HOME`, `XDG_CACHE_HOME`, `XDG_DATA_HOME`, `XDG_STATE_HOME` each default to the standard path under `$HOME` but respect pre-existing values; `ZDOTDIR` is exported as `$XDG_CONFIG_HOME/zsh`. Login shells source only `00-env` and `05-path`; interactive shells load every `conf.d/*.zsh` in lexicographic order, skipping `*.example.zsh`; non-interactive shells load nothing beyond zshenv/zprofile.

**Why this priority**: Every module assumes these variables; a wrong bootstrap breaks all downstream behavior.

**Independent Test**: Source zshenv/zprofile/zshrc in isolated zsh with a fake `$HOME` and assert variable values and which modules were sourced.

**Acceptance Scenarios**:

1. **Given** unset XDG vars, **When** zshenv loads, **Then** each defaults to `$HOME/.config|/.cache|/.local/share|/.local/state`.
2. **Given** pre-existing `XDG_CONFIG_HOME`, **When** zshenv loads, **Then** it is not overwritten.
3. **Given** a non-interactive shell, **When** zshrc is reached, **Then** the module loader returns early.
4. **Given** an interactive shell, **When** zshrc loads, **Then** `99-local.example.zsh` is skipped and modules load in 00→05→10→15→20→30→40→50→60→70→99 order.

### User Story 2 - Environment and search paths (Priority: P1)

Interactive sessions get a fixed environment: editors `EDITOR`/`VISUAL=nvim`, `PAGER=less`, `LANG=en_US.UTF-8`, `umask 022`, history under `$XDG_STATE_HOME/zsh/history`, tool data dirs redirected to XDG (`GOPATH`, `BUN_INSTALL`, `CARGO_HOME`, `RUSTUP_HOME`), editor/pager/search tool redirections (`VIMINIT`, `RIPGREP_CONFIG_PATH`, `STARSHIP_CONFIG`, `STARSHIP_CACHE`), Homebrew shell probing (`/opt/homebrew` then `/usr/local`) with analytics/auto-update disabled, `LS_COLORS` cached from `gdircolors` with a fallback, and fzf defaults built on `fd`. Search paths are unique-typed arrays with a strict priority: `$HOME/.local/bin` first, then tool bins (cargo/go/bun), then Homebrew bin/sbin; fpath puts `$ZDOTDIR/functions` first; every file in `functions/` is autoloaded.

**Why this priority**: Deterministic PATH/env ordering prevents shadowing and makes tool redirections predictable.

**Independent Test**: Source 00-env and 05-path with mocks; assert each variable and the `path`/`fpath`/`manpath` arrays, dedup behavior, and exclusion of non-existent dirs.

**Acceptance Scenarios**:

1. **Given** a clean env, **When** 00-env loads, **Then** all variables above hold their specified values and state/cache dirs are created.
2. **Given** duplicate PATH entries pre-existing, **When** 05-path loads, **Then** the array is deduplicated.
3. **Given** non-existent tool bin dirs, **When** 05-path loads, **Then** they are silently excluded from `path`.
4. **Given** files in `$ZDOTDIR/functions`, **When** 05-path loads, **Then** each is autoloaded; an empty dir does not error.

### User Story 3 - Shell behavior contract (Priority: P2)

The shell sets exactly 20 options and unsets 7 (all 27 with 1:1 test coverage), configures history at `HISTSIZE=60000` / `SAVEHIST=50000` with 10 history options (notably `HIST_IGNORE_DUPS` rather than `HIST_IGNORE_ALL_DUPS`, to coexist with `SHARE_HISTORY`), and defines the alias surface: eza-based ls family with darwin/non-darwin fallbacks, safety aliases (`cp/mv/rm -iv`, `mkdir -pv`), navigation (`..`, `...`, `-`), editor aliases to nvim/emacs, `cat→bat` when available, colored grep aliases, disk aliases, and `reload-zsh`/`reload-conf` reloaders that modules must survive (readonly guards on history/completion constants).

**Why this priority**: These are the daily-driver behaviors every keystroke touches.

**Independent Test**: Source each module with mocks; assert each option bit, history sizes, and alias definitions.

**Acceptance Scenarios**:

1. **Given** each of the 27 options, **When** 10-options loads, **Then** its set/unset state matches the inventory (fully 1:1 tested).
2. **Given** reload via `reload-conf`, **When** 15-history/30-completion re-run, **Then** readonly constant re-assignment does not error.
3. **Given** eza absent on darwin, **When** 20-aliases loads, **Then** ls falls back to `ls -G` variants; with eza present, eza variants are used.

### User Story 4 - Completion system (Priority: P2)

Completion uses compinit with a cached zcompdump in `$XDG_CACHE_HOME/zsh` (default freshness 20h, configurable via `COMPDUMP_MAX_AGE_HOURS`), zcompile guarded by a lock dir, and a zstyle surface: smart-case matcher, LS_COLORS list coloring, ignored patterns (build artifacts, `node_modules`, logs, temp files), dir-first lists, squeezed slashes, cached ssh completion, completer chain `_extensions _complete _ignored` (no `_approximate` — fzf-tab owns fuzzy).

**Why this priority**: Large interactive-quality surface, but no functional risk beyond completion UX.

**Independent Test**: Source 30-completion with compinit preconditions; assert zcompdump location, default age, and key zstyle values.

**Acceptance Scenarios**:

1. **Given** no zcompdump, **When** 30-completion loads, **Then** it is created under `$XDG_CACHE_HOME/zsh`.
2. **Given** `COMPDUMP_MAX_AGE_HOURS` unset, **When** freshness is computed, **Then** 20 is used (readonly-guarded).
3. **Given** completion for a directory listing, **When** zstyles apply, **Then** dirs list first and slashes squeeze.

### User Story 5 - Plugin stack (Priority: P2)

Zinit bootstraps from `$XDG_DATA_HOME/zinit/zinit.git` (auto-clone on absence, guarded against double-load) and loads exactly 6 plugins in order: fzf-tab synchronously (owns Tab), then turbo-waited zsh-completions (0a), history-substring-search (0b, arrow-key bindings in 3 encodings), zsh-autosuggestions (0b, strategy history+completion), zsh-autopair (0b), and fast-syntax-highlighting last (0c, wrapping ZLE widgets). fzf-tab gets preview zstyles (cd → eza, bat/eza file preview, sensitive-variable masking for TOKEN/KEY/SECRET/PASSWORD/API/CREDENTIAL/PRIVATE/AUTH/DSN/CERT, process previews, brew/man/git previews) and direnv hook is cached when direnv exists.

**Why this priority**: The plugin stack defines most modern-shell feel; load order is load-bearing (fzf-tab before turbo plugins, highlighting last).

**Independent Test**: Source 40-plugins with Zinit mocked; assert guard, home path, plugin order, config variables.

**Acceptance Scenarios**:

1. **Given** zinit already initialized, **When** 40-plugins re-runs, **Then** nothing re-loads (guard).
2. **Given** zinit.git missing and clone failing, **When** 40-plugins loads, **Then** it prints errors and returns 1.
3. **Given** autosuggestions, **When** configured, **Then** strategy is `(history completion)` and highlight style is the dim gray value.

### User Story 6 - Prompt and terminal title (Priority: P3)

With starship on PATH, init is cached in `$XDG_CACHE_HOME/zsh/starship-init.zsh` (regenerated when the binary is newer); without it, a vcs_info fallback prompt (blue path, green git branch, yellow `>`, time right-prompt) is used. The window title is updated by a precmd hook only for known terminals (iTerm/WezTerm/ghostty/Apple_Terminal/alacritty/kitty or under tmux).

**Why this priority**: Cosmetic but user-visible; the fallback keeps non-starship machines working.

**Independent Test**: Source 50-prompt with/without a starship mock; assert cache creation/reuse and fallback PROMPT/RPROMPT.

**Acceptance Scenarios**:

1. **Given** starship available, **When** 50-prompt loads, **Then** the cached init file is created and reused when fresh.
2. **Given** starship absent, **When** 50-prompt loads, **Then** vcs_info fallback is registered with PROMPT_SUBST.
3. **Given** TERM_PROGRAM=ghostty (or tmux/iTerm), **When** the precmd fires, **Then** the title hook runs; unknown terminals get no hook.

### User Story 7 - Keybindings and tool integrations (Priority: P3)

Emacs keymap at `KEYTIMEOUT=10` (100ms) with a fixed binding set (history search on ^P/^N, word ops incl. ghostty-only ^H, line editing ^A/^E/^K/^U/^Y, ^L clear, Tab deliberately not rebound for fzf-tab, custom `sudo-command-line` widget on Esc-Esc). Tool integrations in 70-tools: bun completion sourced from `$BUN_INSTALL/_bun` when present; uv completion generated to a cache (regenerated when binary newer); carapace bridged over zsh/fish/bash via cache; fzf key-bindings sourced (not completion — fzf-tab owns Tab); zoxide init cached (`--cmd z`, `zi` alias removed); and a `git()` wrapper that redirects `git config --global` writes to `$XDG_CONFIG_HOME/git/config.local` while reads merge the tracked config via `--global --includes`, with flag-aware read/write classification.

**Why this priority**: High daily value; the git wrapper is the riskiest piece (it reinterprets a command).

**Independent Test**: Source modules with tool mocks; assert caches, bindings, and the git wrapper classification helpers.

**Acceptance Scenarios**:

1. **Given** uv present, **When** 70-tools loads, **Then** the completion cache is created and sourced.
2. **Given** `git config --global user.name X`, **When** the wrapper runs, **Then** the write lands in config.local; `git config --global --get` reads through `--includes`.
3. **Given** a non-config git command, **When** the wrapper runs, **Then** it passes through to the real git unchanged.
4. **Given** TERM_PROGRAM=ghostty, **When** 60-keybinds loads, **Then** ^H is bound to backward-kill-word.

### User Story 8 - Machine-local overrides and helper functions (Priority: P3)

`99-local.zsh` (gitignored pattern `**/conf.d/99-local.zsh`) is the designated machine-local layer, last in load order; `99-local.example.zsh` documents the pattern and never loads. `$ZDOTDIR/functions` provides autoloaded helpers: `brew-upgrade` (update→upgrade→cleanup in order, propagating failure) and `jsonpp` (python3 json.tool piped through bat, non-zero exit on invalid JSON).

**Why this priority**: Escape hatch and small utilities.

**Independent Test**: `tests/zsh-functions.bats` covers both helpers with the brew mock; the local layer is deliberately untested.

**Acceptance Scenarios**:

1. **Given** brew failing mid-`brew-upgrade`, **When** it runs, **Then** the non-zero status propagates.
2. **Given** invalid JSON piped to jsonpp, **When** it runs, **Then** it exits non-zero.
3. **Given** the loader, **When** it walks conf.d, **Then** `99-local.example.zsh` is never sourced.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: zshenv MUST establish the four XDG variables (respecting pre-existing values) and export `ZDOTDIR=$XDG_CONFIG_HOME/zsh`.
- **FR-002**: zprofile MUST source exactly `00-env.zsh` and `05-path.zsh` for login shells; zshrc MUST gate on interactivity and load `conf.d/*.zsh` lexicographically, skipping `*.example.zsh`.
- **FR-003**: 00-env MUST set the environment inventory of User Story 2 — editors, pager, LANG, umask, HISTFILE, tool data dirs, tool redirections, Homebrew probe + no-analytics/no-auto-update, LS_COLORS cache/fallback, fzf opts — every value respecting pre-existing overrides where declared.
- **FR-004**: 05-path MUST define unique-typed `path/fpath/manpath/infopath/cdpath` with the priority order of User Story 2, nullglob-qualified entries, functions-dir-first fpath, and autoload of `functions/*`.
- **FR-005**: 10-options MUST set the 20 options and unset the 7 options enumerated in `10-options.zsh:30-102`; every one MUST keep its 1:1 test in `tests/zsh-10-options.bats`.
- **FR-006**: 15-history MUST set `HISTSIZE=60000`, `SAVEHIST=50000` (readonly-guarded constants) and the 10 history options of `15-history.zsh:53-81`, deliberately using `HIST_IGNORE_DUPS` (not `_ALL_DUPS`) for `SHARE_HISTORY` compatibility.
- **FR-007**: 20-aliases MUST define the alias inventory of User Story 3 with eza/darwin fallback behavior and reload-safe reloaders.
- **FR-008**: 30-completion MUST cache compinit state in `$XDG_CACHE_HOME/zsh/zcompdump` (default 20h freshness, `COMPDUMP_MAX_AGE_HOURS` override, readonly-guarded) and apply the zstyle inventory of `30-completion.zsh:83-136`, with completer chain `_extensions _complete _ignored`.
- **FR-009**: 40-plugins MUST bootstrap Zinit at `$XDG_DATA_HOME/zinit/zinit.git` (auto-clone, double-load guard, rc 1 on failed clone) and load exactly 6 plugins in the order fzf-tab → zsh-completions → history-substring-search → zsh-autosuggestions → zsh-autopair → fast-syntax-highlighting, with the wait tiers 0a/0b/0c and the fzf-tab zstyle inventory of `40-plugins.zsh:125-181` (including sensitive-variable preview masking).
- **FR-010**: 50-prompt MUST use cached starship init when available and a vcs_info fallback otherwise; the title precmd MUST fire only for the known terminal set.
- **FR-011**: 60-keybinds MUST select emacs keymap, `KEYTIMEOUT=10`, the binding inventory of `60-keybinds.zsh:45-121`, leave Tab unbound (fzf-tab), and provide the `sudo-command-line` widget on Esc-Esc, with ^H backward-kill-word scoped to `TERM_PROGRAM == ghostty`.
- **FR-012**: 70-tools MUST provide the cached integrations (bun `_bun` sourcing, uv/carapace/zoxide caches, fzf key-bindings-only) and the `git()` wrapper with write-to-config.local / read-with-`--includes` semantics and flag-aware classification (`70-tools.zsh:112-201`).
- **FR-013**: `99-local.zsh` MUST be the last-loading machine-local layer with an example template that never loads; `functions/` MUST provide `brew-upgrade` and `jsonpp` with the failure-propagation behaviors above.

### Key Entities

- **Module**: a `conf.d/NN-name.zsh` file with a numbered responsibility band (env/path/options/history/aliases/completion/plugins/prompt/keybinds/tools/local).
- **Cache artifacts**: zcompdump, gdircolors/direnv/starship/uv/carapace/zoxide caches under `$XDG_CACHE_HOME/zsh`, all regenerated when their source binary is newer.
- **config.local**: `$XDG_CONFIG_HOME/git/config.local` — the destination of all `git config --global` writes through the wrapper.

## Evidence & Traceability *(baseline verification anchors)*

Bootstrap: `shell/zsh/zshenv:29-40`, `zprofile:31-34`, `zshrc:32-48`. Modules: `00-env.zsh:31-179`, `05-path.zsh:32-114`, `10-options.zsh:30-102`, `15-history.zsh:33-81`, `20-aliases.zsh:29-99`, `30-completion.zsh:42-136`, `40-plugins.zsh:29-199`, `50-prompt.zsh:33-65`, `60-keybinds.zsh:30-121`, `70-tools.zsh:32-201`, `99-local.zsh` / `99-local.example.zsh`. Functions: `shell/zsh/functions/brew-upgrade:24-27`, `functions/jsonpp:29-31`.

Test anchors: `tests/zsh-env.bats` (XDG/ZDOTDIR), `tests/zsh-00-env.bats`, `zsh-05-path.bats`, `zsh-10-options.bats` (full 1:1), `zsh-15-history.bats` (full 1:1), `zsh-20-aliases.bats`, `zsh-30-completion.bats`, `zsh-40-plugins.bats`, `zsh-50-prompt.bats`, `zsh-60-keybinds.bats`, `zsh-70-tools.bats` (incl. git wrapper unit tests), `zsh-functions.bats`; helper `tests/zsh-helper.bash` (run_zsh: isolated zsh, mocked PATH, fake-HOME XDG).

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **~~`99-local.zsh` is tracked in git despite the "never commit" header~~ CORRECTED (2026-12-04)**: verification against git history (`git log --all`, `git ls-tree`) shows `99-local.zsh` was **never tracked** — the `.gitignore` rule (`**/conf.d/99-local.zsh`, `.gitignore:98`) is and always was effective; only `99-local.example.zsh` is committed. The file exists on disk with live machine-local values (company proxy `set_proxy()` executed at every startup, `OPENCODE_DISABLE_CLAUDE_CODE=1`), which is the intended machine-local behavior. FR-013 covers the mechanism. (The original deviation claim was a baseline-audit error; see specs/010 for the correction.)
2. **Untested behaviors** (code exists, no test): Homebrew prefix probe (00-env:121-131), `FZF_CTRL_T_COMMAND`, INFOPATH, zcompdump zcompile lock, several zstyle groups (messages/group-name/kill/ssh/scp/rsync, completer first element), Zinit auto-clone success path, autopair and fast-syntax-highlighting loading, all fzf-tab preview zstyles, title-hook terminals beyond ghostty/iTerm/tmux, sudo widget toggle behavior, bun `_bun` sourcing, fzf key-bindings sourcing, git wrapper destructive-unset warning, `cats` alias, 99-local contents.
3. **Machine-local proxy executes on every interactive startup** (99-local.zsh:88) — a spec cannot treat 99-local as dormant documentation.
4. **Test harness scoping**: `run_zsh` fixes `HOMEBREW_PREFIX=/opt/homebrew` and mock PATH; module tests never exercise real binary discovery.
5. **Ghostty ^H binding is terminal-conditional** (FR-011); on other terminals it does not exist.
6. **fzf-tab owns Tab and fuzzy matching**: completer chain omits `_approximate` by design; `menu` zstyle is `no` by design.

## Assumptions

- macOS-first: darwin fallbacks (e.g. `ls -G`) are specified; non-darwin variants exist but are secondary.
- The Zinit bootstrap requires network on first interactive launch (auto-clone), not at setup time.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: A fresh interactive zsh on a mocked `$HOME` sources all modules without error and produces the env/PATH/alias/prompt state of FR-003..FR-012.
- **SC-002**: All 15 zsh test files pass with no network access, using only `tests/mocks/zsh/` and `tests/mocks/setup/` mocks.
- **SC-003**: Every option in FR-005 and history setting in FR-006 has a 1:1 passing test.
- **SC-004**: A `reload-conf` re-source does not error (readonly-guarded constants hold).
