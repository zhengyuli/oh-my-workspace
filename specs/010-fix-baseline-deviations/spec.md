# Feature Specification: Fix Baseline Deviations (tracking hygiene, doc alignment, editor tests)

**Feature Branch**: `010-fix-baseline-deviations`

**Created**: 2026-12-04

**Status**: Implemented (2026-12-04 — verified: tracking state, example template, doc alignment, editor tests; gates: bash -n/zsh -n/shellcheck clean, BATS 341/341)

**Input**: Fix the 4 baseline deviations recorded in specs 001/003/004/005, with the user's chosen resolutions. Mid-implementation verification (git log --all, git ls-tree) **corrected deviations 1 and 2**: `99-local.zsh` and `tool/git/config.local` were never tracked — the gitignore rules are effective and the privacy risk never existed. US1/US2 therefore re-scope to correcting the false baseline records and adding the approved example template; the untrack actions are verified no-ops.

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Machine-local zsh values are verifiably outside the repository (Priority: P1)

The repository's record is made truthful: `shell/zsh/conf.d/99-local.zsh` is confirmed untracked and ignored (existing state, `git log --all` empty), and specs 003/005's false "tracked" deviation claims are corrected with the verification evidence. The loading mechanism is unchanged.

**Why this priority**: A spec claiming tracked state that git contradicts is exactly the inconsistency this feature exists to eliminate.

**Independent Test**: `git log --all -- <path>` and `git ls-files` show no tracking; `git check-ignore` matches; the corrected spec entries cite the verification.

**Acceptance Scenarios**:

1. **Given** the repo, **When** `git log --all -- shell/zsh/conf.d/99-local.zsh` runs, **Then** no commits touch the path and `git ls-files` lists only `99-local.example.zsh`.
2. **Given** the owner's working tree, **When** inspected, **Then** the on-disk file exists untouched and `git status` shows it as ignored.
3. **Given** specs/003 Deviations 1, **When** read, **Then** the claim is corrected with the verification command evidence.

### User Story 2 - Git identity stays outside the repository behind a template (Priority: P1)

`tool/git/config.local` is confirmed untracked and ignored (existing state). The user-approved addition remains: a tracked `tool/git/config.local.example` (lfs filters + placeholder identity) gives fresh clones a concrete reference, complementing the zsh wrapper's on-demand creation of user.* writes. Documentation that describes the tracking state stays accurate.

**Why this priority**: The template is the user-approved deliverable; the tracking state needs only verification.

**Independent Test**: `git ls-files` lists only the example; the example parses; a fresh clone's git config loads without error.

**Acceptance Scenarios**:

1. **Given** the repo, **When** `git log --all -- tool/git/config.local` runs, **Then** no commits touch the path and `git ls-files` lists only the example.
2. **Given** a fresh clone, **When** `git config --list` runs, **Then** no error occurs (missing include ignored) and no identity is set.
3. **Given** the example file, **When** `git config -f tool/git/config.local.example --list` runs, **Then** it parses and contains no real identity.
4. **Given** `git config --global user.name X` through the zsh wrapper, **When** it runs, **Then** `~/.config/git/config.local` is created on demand and subsequent reads resolve it.

### User Story 3 - Documentation matches the implemented backup behavior (Priority: P2)

All user-facing documentation states the implemented conflict behavior: linking backs up any existing non-matching destination (regular files and foreign directories) to `<target>.pre-link-backup[.N]` regardless of `--force`; `--force` additionally recreates already-correct symlinks. Affected: setup.sh's help text (backup framed as force-only), README's `--force`/backup descriptions, and CLAUDE.md's troubleshooting phrasing.

**Why this priority**: Misleading safety documentation can cause users to skip --dry-run precautions.

**Independent Test**: Grep the three documents; the backup wording no longer scopes backups to `--force`, and the described behavior matches `specs/001-setup-engine` FR-006.

**Acceptance Scenarios**:

1. **Given** `./setup.sh help` (or no-args), **When** printed, **Then** the backup wording states the any-conflict behavior.
2. **Given** README and CLAUDE.md, **When** the `--force`/backup sections are read, **Then** both describe backups as part of any conflicting link, with `--force` documented as relink-recreation.
3. **Given** specs/001-setup-engine Deviations entry 1, **When** this feature completes, **Then** the entry is annotated as resolved by 010.

### User Story 4 - Editor configs gain offline validation tests (Priority: P2)

`tests/config-validation.bats` gains editor checks in the same style as the existing tool tests, all runnable without network: a headless load of the vimrc in vim, an equivalent Neovim load only when it can be done offline (plugin bootstrap requires cloning — skipped otherwise), and an Emacs syntax scan of the elisp sources, each skipped when its binary is absent and each running against isolated HOME/XDG state so user data is never touched.

**Implementation discovery**: the new vim test exposed two real plain-Vim defects that spec 004's existing acceptance ("no error occurs") already forbids — an unguarded `lua <<` treesitter block (E319/E480/E492 under `vim` without +lua) and `g:colors_name` pointing at a nonexistent colors/ file (E185 when `syntax enable` re-sources it). Both were fixed in the vimrc as required by spec 004. A third finding — vim and nvim sharing one viminfo/shada file whose formats (plain text vs msgpack) break each other (E575) — is recorded as a defect but NOT fixed here (behavior change out of scope; candidate for a follow-up feature).

**Why this priority**: Closes the zero-coverage gap flagged by the baseline audit; constitution principle III requires tested changes.

**Independent Test**: `bats tests/config-validation.bats` — new editor tests pass offline on a machine with the editors installed and skip cleanly where binaries are missing.

**Acceptance Scenarios**:

1. **Given** vim installed, **When** the vimrc test runs, **Then** a headless load (isolated HOME/XDG) exits 0 with no errors.
2. **Given** nvim installed with lazy.nvim bootstrapped, **When** the nvim test runs, **Then** the headless load exits 0; without lazy.nvim it skips (offline guard).
3. **Given** emacs installed, **When** the elisp syntax scan runs over `early-init.el`, `init.el`, and all `lisp/**/*.el`, **Then** every file scans clean; the test skips if emacs is absent.
4. **Given** no network, **When** the full config-validation suite runs, **Then** every new test passes or skips — none attempts to clone or download.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: The untracked-and-ignored state of `shell/zsh/conf.d/99-local.zsh` MUST be verified (`git log --all` empty, `git ls-files` lists only the example, `git check-ignore` matches) and specs/003's Deviations 1 MUST be corrected to record that verified state with evidence.
- **FR-002**: The untracked-and-ignored state of `tool/git/config.local` MUST be verified likewise, specs/005's Deviations 1 MUST be corrected, and a `tool/git/config.local.example` (lfs filters + placeholder identity, valid syntax, no real name/email) MUST be committed.
- **FR-003**: setup.sh help text, README.md, and CLAUDE.md MUST describe conflict backup as unconditional for existing conflicting destinations and `--force` as recreation of already-correct symlinks — matching specs/001 FR-006.
- **FR-004**: `tests/config-validation.bats` MUST gain editor tests (vim headless load; nvim headless load offline-guarded; Emacs elisp syntax scan) that skip when the binary is absent, run against isolated HOME/XDG state, and never require network. The test-exposed plain-Vim defects that violate spec 004's existing acceptance MUST be fixed in the vimrc (treesitter `lua` block guarded to `has('nvim')`; hand-rolled theme without `g:colors_name`); the shared viminfo/shada file defect MUST be recorded but not fixed here.
- **FR-005**: The affected baseline specs (001 deviation 1, 003 deviation 1, 004 deviation 1, 005 deviation 1) MUST have their Deviations entries annotated as resolved by this feature.
- **FR-006**: No behavior may change beyond the above: the symlink engine, module loading, git wrapper semantics, and editor configurations remain behavior-identical — with the single exception of the vimrc plain-Vim error fixes required by spec 004's existing acceptance (FR-004), which change plain-Vim behavior only in the direction of "loads without errors".

### Key Entities

- **Machine-local layer**: per-machine files (`99-local.zsh`, `config.local`) that live in the working tree and link/install targets, never in git; templates (`*.example`) are the tracked references.
- **Editor validation test**: an offline, skip-capable BATS test asserting a config loads/parses headlessly.

## Evidence & Traceability

Deviation sources: `specs/001-setup-engine/spec.md` Deviations 1 (backup wording), `specs/003-zsh-modules/spec.md` Deviations 1 (99-local tracked), `specs/004-editors/spec.md` Deviations 1 (editor zero coverage), `specs/005-terminal-cli-tools/spec.md` Deviations 1 (config.local tracked identity). Current anchors: `.gitignore:98`, `tool/git/config.local:1-9`, `tool/git/config:214` (include line), `setup.sh:1440-1444` (help backup wording), `shell/zsh/conf.d/70-tools.zsh:169-201` (wrapper), `tests/config-validation.bats` (existing skip pattern, e.g. tmux at :167-179).

## Deviations & Known Gaps

1. **Baseline-audit correction (this feature's origin)**: the evidence-gathering pass for specs 003/005 reported both files as git-tracked; direct verification (`git log --all`, `git ls-tree master`) proved otherwise. Root cause: the "tracked" claim was inferred from working-tree presence and file headers without a git query, and the spec-writing audit checked code anchors but not tracking-state claims. Tracking-state claims now carry the verification commands.
2. Neovim's headless load triggers lazy.nvim bootstrap (a network clone) on a clean machine; the test therefore either skips nvim or pre-seeds the plugin manager offline — decided at plan time, no network in CI either way (FR-004).
3. Untracking is moot (files were never tracked); no history rewrite is needed or possible for content that was never committed.
4. The Emacs batch check validates syntax/compilation, not full runtime load (which needs network-dependent package installs).

## Assumptions

- The repository owner accepts that fresh clones lack `99-local.zsh`/`config.local` until recreated from the examples (the example templates and wrapper behavior cover this).
- `vim` is available on test machines via macOS's system binary; nvim/emacs presence varies, hence skip guards.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: `git ls-files` contains neither `shell/zsh/conf.d/99-local.zsh` nor `tool/git/config.local`; both files remain functional on disk.
- **SC-002**: A fresh clone provisions and runs zsh + git without errors and without any real identity/proxy/secrets present in tracked files.
- **SC-003**: Help/README/CLAUDE.md backup wording matches specs/001 FR-006, verified by grep.
- **SC-004**: `bats tests/` passes with the new editor tests included, fully offline (new count > 336; skips where binaries absent).
