# Feature Specification: Editors (Neovim-first vimrc + Emacs)

**Feature Branch**: `specs/baseline` (retroactive capture — see 004-editors)

**Created**: 2026-12-04

**Status**: Implemented (baseline — documents an existing implementation; all requirements already built)

**Input**: Baseline capture of `editor/vim/` (single vimrc serving Vim fallback + Neovim primary) and `editor/emacs/` (modular elisp config, 30.2+).

## User Scenarios & Testing *(mandatory)*

### User Story 1 - One vimrc, two editors (Priority: P1)

A single 832-line `editor/vim/vimrc` serves both editors: plain Vim runs a plugin-free fallback (options, theme, mappings, grep integration); Neovim additionally gets lazy.nvim plugins and built-in LSP, gated by `has('nvim')` / `has('nvim-0.11')`. The whole `editor/vim` directory is symlinked to `~/.config/vim`; `EDITOR`/`VISUAL` are `nvim` (set by the zsh env module) and `VIMINIT` sources this vimrc through the XDG path. All four provider hosts (python3/ruby/perl/node) are disabled and modelines are off.

**Why this priority**: This is the primary editing surface; the shared-file architecture is the load-bearing decision.

**Independent Test**: Open fixtures in nvim (plugins/LSP paths) and vim (fallback paths) and observe behavior; zsh tests already assert EDITOR/VISUAL/VIMINIT wiring.

**Acceptance Scenarios**:

1. **Given** Neovim, **When** vimrc loads, **Then** lazy.nvim is bootstrapped (cloned to the nvim data dir if absent, stable branch) and 5 plugin specs load with their lazy-load triggers.
2. **Given** plain Vim, **When** vimrc loads, **Then** no plugin manager loads and no error occurs.
3. **Given** either editor, **When** vimrc loads, **Then** Dracula highlighting, `relativenumber`, `scrolloff=8`, 4-space indent, `undofile` with XDG undo/state dirs hold.

### User Story 2 - Neovim editing features (Priority: P1)

Neovim gets: Telescope (pinned 0.1.8, fzf-native build) behind 7 `<leader>` mappings (`ff/fg/fb/fr/gs/gc/fw`) with rg/fd-backed search excluding build/VCS artifacts; fugitive behind `Git*` commands feeding a cached git-branch statusline; treesitter parser installation on demand plus built-in `vim.treesitter.start()` highlighting for 15+ filetypes (markdown regex syntax disabled in favor of it); and built-in 0.11 LSP with 5 servers (clangd, basedpyright, ts_ls, gopls, rust_analyzer), buffer-local keymaps on attach (gd/gD/gr/gi/gy/ga/F2/C-s/K), default `gr*` keymaps deleted, and a telescope live-grep `gr` fallback that only fires in non-LSP buffers.

**Why this priority**: These are the features that make nvim the primary editor.

**Independent Test**: Launch nvim on fixture files; trigger `<leader>ff`, LSP attach in a Go/Python file, treesitter highlight in markdown.

**Acceptance Scenarios**:

1. **Given** a Go file, **When** opened, **Then** gopls attaches and `gd`/`gr`/`ga`/`<F2>` are buffer-local.
2. **Given** a markdown file, **When** opened, **Then** treesitter highlighting runs and regex `syntax` is disabled for that buffer.
3. **Given** a non-LSP buffer, **When** `gr` is pressed, **Then** telescope live-greps the word under cursor (loading telescope on demand).

### User Story 3 - Emacs 30.2+ modular environment (Priority: P2)

Emacs boots from `early-init.el` + `init.el` with XDG-redirected data/cache/state, requires ≥ 30.2 (hard error below), uses `use-package` + gcmh, and loads 27 `omw-*` modules in a fixed order across lib/editor/tool/lang/config/text groups. The editing stack: vertico + orderless + marginalia + corfu + cape (yasnippet/file/dabbrev) completion; consult/embark/wgrep/dumb-jump search (ripgrep-backed xref); dirvish file explorer with two bundled site-packages (dired-single, dired-custom-extension) and a dotfile-omit filter; magit (`C-c g *`), vterm (`C-x C-t`), pdf-tools, pass/auth-source-pass, and claude-code-ide (installed via `:vc` git pin, bound `C-c C-'`). Appearance: doom-dracula, doom-modeline, centaur-tabs with winum (`M-1..9`), dashboard with random banner and navigator, mixed-pitch markdown, CJK font stack with sis input-method switching on macOS.

**Why this priority**: Full second editor environment; heavy but self-contained.

**Independent Test**: Launch `emacs` (GUI and `-nw`) on fixtures; invoke magit status, consult-line, dirvish, dashboard.

**Acceptance Scenarios**:

1. **Given** Emacs < 30.2, **When** init loads, **Then** it errors deliberately rather than misbehaving.
2. **Given** a project directory, **When** `C-c g s` is pressed, **Then** magit-status opens and `q` kills it.
3. **Given** TTY emacs, **When** completion runs, **Then** corfu-terminal keeps corfu usable; the dashboard falls back to the official banner.
4. **Given** a user who has not set `omw/emacs-user-name`/`-email`, **When** the dashboard opens, **Then** it shows the customize-group hint (defaults ship empty by design).

### User Story 4 - Language toolchains (Priority: P2)

Both editors define language support: eglot hooks 11 modes in Emacs; tool binaries are ensured per-language through explicit install specs (basedpyright/ruff via uv, gopls/gofumpt via go, rust-analyzer/rustfmt via rustup, typescript-language-server/bash-language-server/yaml-language-server/vscode-json-languageserver/docker-langserver/cmake-language-server via bun/uv, clangd via brew llvm). Python gets pet-managed venv indicator and ruff formatting before save; Go uses tabs; indent widths are 4 (python/rust/c) or 2 (js/ts/json/yaml/web/ruby/lua/vim/shell).

**Why this priority**: Makes the editors actual development environments.

**Independent Test**: Open files of each language; confirm LSP attach and the declared install-spec commands exist in the modules.

**Acceptance Scenarios**:

1. **Given** a python buffer with a venv, **When** opened, **Then** pet resolves the interpreter and eglot attaches basedpyright.
2. **Given** a Go buffer, **When** saved, **Then** tabs (noexpandtab off) and gofumpt-installed tooling are the convention.
3. **Given** any prog buffer, **When** saved, **Then** untabify + copyright/time-stamp update run (before-save minor mode).

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: `editor/vim` and `editor/emacs` MUST be registered in `PKG_ALL` and directory-linked to `~/.config/vim` and `~/.config/emacs` respectively.
- **FR-002**: The single vimrc MUST serve Vim (plugin-free fallback) and Neovim (plugins + LSP) with `has('nvim')`/`has('nvim-0.11')` guards, providers disabled, modelines off, and XDG-redirected viminfo/undo/runtimepath with auto-created dirs.
- **FR-003**: Neovim MUST lazy-load exactly 5 plugin specs (Telescope+pinned 0.1.8 with fzf-native, fugitive, treesitter parser-installer, nvim-web-devicons, render-markdown) with the declared triggers, leader set before lazy loads (`<space>`/`\`).
- **FR-004**: Neovim MUST provide built-in 0.11 LSP for exactly 5 servers (clangd, basedpyright, ts_ls, gopls, rust_analyzer) with the buffer-local keymap set, deleted default `gr*` maps, and telescope `gr` fallback in non-LSP buffers.
- **FR-005**: Treesitter highlighting MUST be provided by built-in `vim.treesitter.start()` on FileType for the declared filetype list; markdown regex syntax MUST be disabled where treesitter handles it.
- **FR-006**: The custom statusline MUST show mode, cached git branch (refreshed on BufEnter/FocusGained), path, flags, filetype, encoding, position.
- **FR-007**: Autocommands MUST restore cursor position, strip trailing whitespace before write (with the declared skip list), equalize splits on resize, and run checktime on focus/file events.
- **FR-008**: Filetype overrides MUST apply the declared indent map (python 4; js/ts/json/yaml/html/css/scss 2; ruby/lua/vim/zsh/bash/sh 2; rust 4; go tabs) and gitcommit (spell en_us, textwidth 72).
- **FR-009**: Emacs MUST require ≥ 30.2, redirect data/cache/state to XDG, resolve its config root through symlinks, and load the 27 `omw-*` modules in the declared order.
- **FR-010**: Emacs completion/search MUST be the vertico/orderless/marginalia/corfu/cape + consult/embark/wgrep/dumb-jump stack with the declared bindings (`C-s` consult-line, `C-x b` consult-buffer, `C-.` embark-act, `r` wgrep in grep mode).
- **FR-011**: Emacs MUST provide dirvish-based exploration with the two bundled site-packages, omit filter for dotfiles/build artifacts, external-open on macOS, and the declared dired keymap.
- **FR-012**: Emacs MUST provide magit (`C-c g s/S/l/b/d`), vterm (`C-x C-t`), pdf-tools with view-restore under `$XDG_STATE_HOME/emacs`, pass/auth-source-pass with loopback pinentry, and claude-code-ide via `:vc` pin (`C-c C-'`).
- **FR-013**: Emacs appearance MUST be doom-dracula + doom-modeline + centaur-tabs/winum (`M-1..9`) + dashboard (random banner, navigator, agenda item) + CJK font stack, with `omw/emacs-user-name`/`-email` deliberately defaulting to empty and hinting via the dashboard.
- **FR-014**: Language support MUST follow the eglot-mode list (11 modes) and per-language tool install specs (uv/go/rustup/bun/brew), with python pet+venv indicator+ruff-before-save and the declared indent map shared with FR-008's vim side.
- **FR-015**: Org-mode, Emacs tree-sitter, and any editor-adjacent behavior not present in the configs MUST NOT be claimed (see Deviations 5).

### Key Entities

- **vimrc**: the shared Vim/Neovim entry file; the Neovim half is plugin + LSP host, the Vim half is the fallback.
- **omw-* module**: one elisp file per editor concern, loaded in the fixed `init.el:300-337` order.
- **Tool spec**: `(TOOL INSTALL-CMD PACKAGE-MANAGER)` triple declaring how an LSP/formatter binary is obtained.

## Evidence & Traceability *(baseline verification anchors)*

Vim: registration/links `setup.sh:563-565`, `PKG_ALL` (`setup.sh:46-47`); vimrc sections — providers `editor/vim/vimrc:41-44`, XDG `:61-74`, theme `:86-217`, options `:225-394`, mappings `:288-404`, grep `:401-417`, LSP `:419-530`, statusline `:547-576`, lazy bootstrap `:587-613`, plugin specs `:616-726`, telescope config `:632-695`, autocommands `:750-832`, treesitter start `:820-830`.

Emacs: `editor/emacs/early-init.el:33-58`, `init.el:26-145` (bootstrap/GC/archives), core packages `init.el:152-293`, module load list `init.el:300-337`; modules under `editor/emacs/lisp/{lib,editor,tool,lang,config,text}/` (omw-utils, omw-proxy, omw-font, omw-appearance, omw-edit, omw-search, omw-template, omw-completion, omw-explorer, omw-pass, omw-git, omw-term, omw-pdf, omw-ai, omw-prog, omw-cc, omw-go, omw-rust, omw-python, omw-typescript, omw-elisp, omw-shell, omw-cmake, omw-yaml, omw-json, omw-dockerfile, omw-vimrc, omw-gitconfig, omw-markdown); bundled packages `editor/emacs/site-packages/dired-single-0.3.1/`, `dired-custom-extension-0.0.1/`.

Test anchors (indirect only): `tests/zsh-00-env.bats:11-18` (EDITOR/VISUAL), `:128-131` (VIMINIT), `tests/zsh-20-aliases.bats:41-98` (editor aliases), `tests/zsh-60-keybinds.bats:25-27`; setup-side package resolution untested for editors.

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **Editor configs had zero direct test coverage until 010**: `tests/config-validation.bats` now carries offline vim/nvim/emacs validation (spec 010 US4). **Resolved by 010.** The new tests exposed and fixed two plain-Vim defects (2026-12-04): the treesitter `lua <<` block was unguarded (E319 under vim without +lua; now `has('nvim')`-guarded) and `g:colors_name='Dracula'` made `syntax enable` re-source a nonexistent colors/ file (E185; the hand-rolled theme no longer sets colors_name). Link registration for `editor/*` remains untested in `tests/setup.bats`.
2. **Known defect, unfixed (2026-12-04)**: vim and nvim share one state file — vimrc sets `viminfofile=$XDG_STATE_HOME/vim/viminfo`, which nvim maps to shadafile (msgpack). Plain vim reads nvim's msgpack as E575 noise and cannot persist viminfo; nvim reads vim's plain text the other way. **Resolved by 011** (spec 011-fix-editor-state-files: nvim keeps the existing path via explicit `shadafile` — zero migration; plain vim moved to `viminfo.vim`; proven by a pre-seeded binary-file test).
2. **Plain `vim` is never installed** (Brewfile installs `neovim` only) yet the health check requires a `vim` binary — it passes via macOS's `/usr/bin/vim`, not repo provisioning.
3. **emacs health check may soft-fail**: `emacs-app` cask does not put `emacs` on PATH by default; no repo step links it (mirrors setup-engine deviation 5).
4. **`cask "zed"` is installed but unconfigured** — no `editor/zed` package exists.
5. **No org-mode configuration and no Emacs tree-sitter exist anywhere** — FR-015 forbids claiming them; the dashboard "agenda" item uses the built-in agenda only.
6. **`gr` semantics differ per buffer** (telescope live-grep in non-LSP buffers; xref references in LSP buffers) and visual-mode `gra` is sacrificed by deleting nvim 0.11 defaults.
7. **`docs/rules/vimrc.md` (superseded by 013 — was `.claude/rules/vimrc.md`) says "no plugin manager by design"** — accurate only for Vim; Neovim uses lazy.nvim in the same file. The rule statement should be scoped.
8. **claude-code-ide is pinned to `:rev :newest`** via git `:vc` because it is not on ELPA/MELPA; future candidates (copilot/gptel/aider/ellama) are comments, not implemented.
9. **Emacs consult `C-s`/`C-r` replace isearch** — the spec does not claim isearch behavior.
10. **README example `./setup.sh install zsh git vim`** uses the fallback-editor selector; neovim is the actual EDITOR target.

## Assumptions

- Neovim ≥ 0.11 (built-in `vim.lsp.config`/`vim.lsp.enable` API) and Emacs ≥ 30.2 are the supported baselines.
- Editor tool binaries (LSP servers, formatters) are installed on demand via the declared specs, not pre-provisioned by setup.sh.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: `nvim` and `vim` both start cleanly from the linked `~/.config/vim/vimrc` with no error output on a provisioned machine.
- **SC-002**: `emacs` starts under 30.2+ with the dashboard, dracula theme, and all 27 modules loaded (no load errors in `*Messages*`).
- **SC-003**: The zsh-level editor wiring (EDITOR/VISUAL/VIMINIT/aliases) keeps passing its existing tests.
- **SC-004**: LSP attaches for all 5 nvim servers and all 11 eglot modes on representative files.
