# Feature Specification: Setup Engine (symlink provisioning)

**Feature Branch**: `specs/baseline` (retroactive capture — see 001-setup-engine)

**Created**: 2026-12-04

**Status**: Implemented (baseline — documents an existing implementation; all requirements already built)

**Input**: Baseline capture of `setup.sh` (1505-line symlink engine: install/uninstall/status/help, conflict resolution, prerequisites, hooks, health check).

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Provision a machine's configuration (Priority: P1)

A user runs `./setup.sh install --all` on macOS. Five phases run in order: Prerequisites (Xcode CLI, Homebrew) → Homebrew Bundle (`brew bundle` from the repo Brewfile) → Link Packages (all 13 registered packages, in registry order) → Post-Install Hooks (zsh shell switch, yazi plugins) → Health Check (binary resolution for linked, known packages). Per-package link failures are counted but never abort the run; the command exits 1 if any package failed. `--dry-run` performs the same walk with `[dry-run]`-prefixed output and zero filesystem mutation; `--force` recreates every symlink even when already correct.

**Why this priority**: This is the repository's core purpose — every other capability exists to serve it.

**Independent Test**: Run under mocked HOME, PATH, brew, curl, uname; assert phase output, symlink creation under `$HOME/.config/...`, and exit codes.

**Acceptance Scenarios**:

1. **Given** a fresh `$HOME` and all prerequisites present, **When** `install --all` completes, **Then** every registered package's links exist, all 5 phase headers printed, exit 0 when no link failed.
2. **Given** `--dry-run`, **When** install runs, **Then** nothing is linked, unlinked, backed up, or installed; brew bundle phase prints `[dry-run] would run brew bundle`; hook phase prints `[dry-run] would run post-install hooks`.
3. **Given** `--force`, **When** install runs, **Then** already-correct symlinks are removed and re-created.
4. **Given** `--all` together with package names, **When** install runs, **Then** it exits 2 with a mutual-exclusion error.
5. **Given** `install` with no args, **When** it runs, **Then** help prints and exit is 0.
6. **Given** a specific package (`install zsh`), **When** install runs, **Then** only 2 phases run (Link Packages, Post-Install Hooks) — no brew bundle, no health check.

### User Story 2 - Safe conflict resolution (Priority: P1)

When a link destination already exists, the engine resolves it before linking: foreign symlinks are removed with a warning; non-empty directories whose contents are entirely workspace-owned are removed outright; regular files and foreign directories are moved to `<target>.pre-link-backup` (suffixing `.1`, `.2`, … if taken). The engine refuses to touch anything outside `$HOME`, including `..` traversal via realpath, and suggests `sudo rm -rf` for unreadable directories.

**Why this priority**: This is what makes the engine safe to point at an existing machine — data loss prevention is non-negotiable.

**Independent Test**: Plant fixtures (foreign symlink, owned-symlink directory, regular file, `..` path) and run `_resolve_conflict` / `_create_link` under a mocked HOME.

**Acceptance Scenarios**:

1. **Given** a regular file at the destination, **When** linking, **Then** the file is backed up as `<target>.pre-link-backup` before the link is created.
2. **Given** a backup name already taken, **When** backing up, **Then** the next numeric suffix is used.
3. **Given** a directory of entirely workspace-owned symlinks, **When** linking, **Then** it is removed outright.
4. **Given** a foreign symlink at the destination, **When** linking, **Then** it is removed with a `[warn] Removing foreign symlink` line.
5. **Given** a destination outside `$HOME` or reachable only via `..`, **When** linking, **Then** the engine refuses and exits 1.
6. **Given** dry-run, **When** a conflict exists, **Then** the intended action is printed and nothing changes.

### User Story 3 - Remove configuration cleanly (Priority: P2)

`./setup.sh uninstall <pkg>...|--all` removes only symlinks that point exactly at this workspace's source paths; foreign symlinks and real files are left untouched. Empty parent directories are pruned up to `$HOME`. `uninstall --all` filters to currently-linked packages, warns, and requires an interactive `Continue? [y/N]` (skipped in dry-run); anything but `y` aborts with exit 0. Unlike `install`, `uninstall` with no arguments is an error (exit 1).

**Why this priority**: Reversibility is required for a tool that overwrites `$HOME` destinations.

**Independent Test**: Plant owned/foreign symlinks and nested empty dirs; run `unlink_package` / `cmd_uninstall` under mocked HOME.

**Acceptance Scenarios**:

1. **Given** a workspace-owned symlink at the destination, **When** unlinking, **Then** it is removed and empty parents are pruned.
2. **Given** a foreign symlink or regular file, **When** unlinking, **Then** it is left untouched and the package reports `not linked, skipping` with exit 0.
3. **Given** `uninstall --all` with linked packages, **When** the user answers anything but `y`, **Then** nothing is removed and exit is 0.
4. **Given** `uninstall` with no args, **When** it runs, **Then** it exits 1 with a usage error.

### User Story 4 - Inspect state (Priority: P2)

`./setup.sh status [pkg...]` is read-only: it prints a Prerequisites phase (Xcode CLI / Homebrew present or missing) and a Packages phase (`[ok] <pkg>: linked` / `[warn] <pkg>: not linked`) for all 13 packages or the requested subset; invalid package names exit 1 after a warning.

**Why this priority**: Users need a trustable answer to "what is actually linked".

**Independent Test**: Run `cmd_status` with mocked prerequisites over linked and unlinked fixtures.

**Acceptance Scenarios**:

1. **Given** no args, **When** status runs, **Then** all 13 packages are reported.
2. **Given** a valid subset, **When** status runs, **Then** only those packages are reported.
3. **Given** an unknown package name, **When** status runs, **Then** a warning prints and exit is 1.

### User Story 5 - Bootstrap missing prerequisites (Priority: P2)

If Xcode CLI Tools are missing, the engine triggers `xcode-select --install`, polls every 5s for up to 600s, then verifies `clang --version`. If Homebrew is missing or below version 4.4, the engine downloads the official install/uninstall scripts (curl, 60s connect timeout, up to 3 attempts with exponential backoff from 5s) and reinstalls. In dry-run, missing prerequisites only print what would happen.

**Why this priority**: Required for truly fresh machines, but only exercised there.

**Independent Test**: Mock xcode-select/brew/curl/sleep and drive `ensure_prerequisites` and `_ensure_homebrew_version` with version fixtures.

**Acceptance Scenarios**:

1. **Given** Homebrew ≥ 4.4, **When** version check runs, **Then** it passes.
2. **Given** Homebrew 3.9 or an unparseable version string, **When** version check runs, **Then** it fails with the specific diagnostic.
3. **Given** downloads failing twice then succeeding, **When** a download runs, **Then** it retries with backoff and succeeds; after 3 total failures it errors.

### User Story 6 - Post-install hooks and health check (Priority: P3)

After linking, `install` runs package hooks with a fixed contract (rc 0 = `[ok] done`, rc 2 = `[info] skipped`, other = `[error] failed`): the zsh hook adds zsh to `/etc/shells` and `chsh -s` when not already the shell; the yazi hook installs 7 pinned yazi plugins/flavors via `ya pkg add` when `ya` exists. `install --all` ends with a Health Check that resolves the tool binary for each linked package with a known descriptor (11 of 13 packages; `tool/bat` and `tool/tmux` deliberately have none and are skipped), using an optional fallback path for ghostty's app bundle.

**Why this priority**: Convenience and validation; failures here don't corrupt anything.

**Independent Test**: Override hook functions / mock binaries and call the hook runner and health checker directly.

**Acceptance Scenarios**:

1. **Given** rc 2 from a hook, **When** the hook phase runs, **Then** output is `[info] <name>: skipped` and the run continues.
2. **Given** a linked package with a health descriptor and its binary on PATH, **When** health check runs, **Then** `[ok] <friendly>: <path>` prints.
3. **Given** `tool/bat` or `tool/tmux` linked, **When** health check runs, **Then** they are silently skipped (no descriptor).

### User Story 7 - Predictable output and exit codes (Priority: P3)

All tagged output is 4-space indented, `[ok]`/`[info]` to stdout and `[error]`/`[warn]` to stderr, with colors disabled under `NO_COLOR` or non-TTY stdout. Exit codes: 0 success; 1 runtime failure; 2 usage error (unknown command/flag, `--all` misuse); 130 on SIGINT/SIGTERM after killing background jobs. Package name resolution accepts short names (`zsh`) or full paths (`shell/zsh`), deduplicates, warns on unknown names, and fails only when nothing valid remains.

**Why this priority**: Contract for humans and scripts; no functional risk.

**Independent Test**: Probe log wrappers, `_misuse`, and `validate_pkgs` directly (the suite sources setup.sh without executing).

**Acceptance Scenarios**:

1. **Given** `NO_COLOR=1`, **When** logs print, **Then** no ANSI escapes appear.
2. **Given** an unknown command, **When** it runs, **Then** exit is 2 with the help text shown.
3. **Given** mixed valid/invalid package names, **When** validating, **Then** valid ones are kept, unknown ones warned, duplicates collapsed.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: The engine MUST provide commands `install`, `uninstall`, `status`, `help` (plus `-h`/`--help`), refusing non-Darwin platforms, printing help on bare invocation, and exiting 2 on unknown commands.
- **FR-002**: The package registry MUST contain exactly 13 packages — `shell/zsh`, `editor/vim`, `editor/emacs`, `terminal/ghostty`, `tool/git`, `tool/lazygit`, `tool/ripgrep`, `tool/starship`, `tool/yazi`, `tool/bat`, `tool/tmux`, `prog-lang/python/uv`, `prog-lang/typescript/bun` — resolved by short or full name.
- **FR-003**: Every package MUST declare its link mappings in a link registry of `type:source:target` entries (`dir` or `file`, source relative to the package, absolute `$HOME`-anchored target); the registry contents MUST match the table in Evidence & Traceability (E-REG).
- **FR-004**: A package MUST be considered linked iff every expected destination is a symlink resolving to the exact workspace source path.
- **FR-005**: Linking MUST be idempotent (already-correct links are untouched and reported); `--force` MUST recreate every link.
- **FR-006**: Conflict resolution MUST back up regular files and foreign directories to `<target>.pre-link-backup[.N]`, remove foreign symlinks and fully workspace-owned directories, refuse paths outside `$HOME` (including realpath traversal), and never mutate under dry-run.
- **FR-007**: Missing parent directories MUST be created; broken symlinks in the ancestor chain MUST be removed first.
- **FR-008**: Per-link failures MUST NOT abort a package; per-package failures MUST NOT abort `install --all`; the command exit MUST be 1 if any package failed.
- **FR-009**: Uninstall MUST remove only workspace-owned symlinks, prune empty parent directories, require interactive confirmation for `--all`, and treat not-linked packages as success.
- **FR-010**: `status` MUST be read-only and report prerequisite and per-package linked state.
- **FR-011**: Prerequisites MUST ensure Xcode CLI Tools (with GUI-install polling: 5s interval, 600s cap, clang verification) and Homebrew ≥ 4.4 (official uninstall/reinstall below minimum), with retries (3 attempts, exponential backoff from 5s) on downloads.
- **FR-012**: `install --all` MUST run brew bundle from `pkg-manager/homebrew/Brewfile`; bundle failures MUST warn but never fail the install.
- **FR-013**: Post-install hooks MUST follow the rc 0/2/other → ok/skipped/failed contract; only `shell/zsh` (shell switch) and `tool/yazi` (7 pinned plugins) have hooks.
- **FR-014**: Health check MUST run only for `install --all`, only for linked packages with a descriptor, with a fallback path for ghostty; `tool/bat` and `tool/tmux` MUST have no descriptor.
- **FR-015**: Dry-run MUST perform zero mutations across install, uninstall, conflict resolution, prerequisite installs, and hooks, printing intent with a `[dry-run]` prefix.
- **FR-016**: Exit codes MUST be 0/1/2/130 as specified in User Story 7; SIGINT/SIGTERM MUST kill background jobs and exit 130.
- **FR-017**: Output MUST follow the 4-space-indented tag contract and NO_COLOR/non-TTY color suppression; an ERR trap MUST name the failing function, line, and exit code.
- **FR-018**: The script MUST be source-safe (`main` guard) so the bats suite can unit-test its functions.

### Key Entities

- **Package**: a directory under the repo (e.g. `tool/git`) registered in `PKG_ALL`, owning a link registry and optional hook/health descriptor.
- **Link**: a `type:source:target` mapping from a repo file/dir to an absolute `$HOME`-anchored destination.
- **Backup**: `<target>.pre-link-backup` (+ numeric suffixes) created before overwriting non-workspace content.

## Evidence & Traceability *(baseline verification anchors)*

Code anchors (`setup.sh`): constants/registry (`:44-58`, `:62-68`), logging/colors (`:78-149`), traps (`:182-214`), `pkg_category`/`pkg_name` (`:221-228`), `validate_pkgs` (`:253-294`), prerequisite checks (`:301-326`, `:361-424`), `_download` (`:334-354`), Homebrew version gate (`:433-499`), `ensure_prerequisites` (`:516-540`), brew bundle (`:502-511`), link registry (`:555-609`), `_dir_all_ours` (`:619-646`), `_resolve_conflict` (`:656-729`), `_create_link` (`:743-786`), `_collect_links` (`:820-854`), `is_linked` (`:864-887`), `link_package` (`:901-926`), `relink_package` (`:938-968`), `unlink_package` (`:983-1032`), zsh hook (`:1043-1073`), yazi hook (`:1080-1120`), `_hook_run` (`:1127-1136`), hook dispatch (`:1142-1145`), health check (`:1168-1214`), `_link_one` (`:1222-1229`), `cmd_install` (`:1241-1319`), `cmd_uninstall` (`:1329-1391`), `cmd_status` (`:1395-1425`), `cmd_help` (`:1427-1469`), `main` (`:1476-1504`).

Test anchors (`tests/setup.bats`, 79 tests): package resolution (10–77), is_linked (178–309), `_resolve_conflict` (203–280), `_create_link` (329–380), `_collect_links` (295), link/relink/unlink (414–465), help/no-args/unknown (541–561), status (580–595), uninstall errors (605–612), dry-run (667–687), `_download` (146–164), Homebrew version (480–503), `_phase` (133), logs (87–131), cleanup (568), hooks dispatch (515–535, 703–710), health (622–639, 721–731).

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **Backup is not force-only**: help text and README associate `*.pre-link-backup` with `--force`, but conflict resolution (and thus backup) runs for any destination that exists, force or not (setup.sh:759-765). The behavior documented in FR-006 is the implemented one. **Resolved by 010** (spec 010-fix-baseline-deviations US3: setup.sh help, README, CLAUDE.md reworded to the unconditional-conflict behavior).
2. **XDG targets are `$HOME`-anchored**: the engine never reads `XDG_CONFIG_HOME`; all targets are hardcoded `$HOME/.config/...` (setup.sh:555-609). `$HOME` override is the supported isolation mechanism. (Constitution Principle I applies to config contents, not the engine's targets.)
3. **Prerequisites run before package validation**: `install bogus-pkg` performs real prerequisite checks before failing with "No valid packages specified" (setup.sh:1260 vs 1301).
4. **`brew bundle` can never fail the install** (FR-012 as implemented: always returns 0, warnings only); no test covers the bundle-failure warning path.
5. **Health check gaps**: `tool/bat` and `tool/tmux` have no descriptors (intentional, FR-014); the emacs descriptor checks a PATH binary that the `emacs-app` cask does not expose by default — a known soft failure with no handling.
6. **Status phase numbering quirk**: output shows `[1/1] Prerequisites` then `[2/2] Packages` (setup.sh:1407-1415).
7. **Dead/near-dead code**: `pkg_category` is defined and tested but unused by setup.sh logic; the `_cleanup` temp-file glob matches nothing the script creates.
8. **Untested behaviors** (no bats coverage): macOS guard, unknown-flag misuse, Xcode/Homebrew install flows, `install --all` happy path end-to-end, `uninstall --all` confirmation, hook bodies (only dispatch is tested), SIGINT exit 130, ghostty fallback resolution at runtime.
9. **Bash version**: header says bash 4.3+; macOS stock bash is 3.2, so Homebrew's `bash` (Brewfile:43) must be present for the requirement to hold.
10. **Unused mocks**: `chflags`, `killall`, `lsregister`, `nvram`, `pmset` stubs in `tests/mocks/setup/` are never invoked by setup.sh (they serve other suites).

## Assumptions

- Target platform is macOS with Homebrew; the engine is not portable to other OSes by design.
- Interactive confirmation is available for `uninstall --all` (CI usage should use `--dry-run` or per-package uninstall).

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: On a mocked fresh `$HOME`, `install --all` links all 13 packages and exits 0; every created path is a symlink into the workspace.
- **SC-002**: No operation in any mode can create, modify, or remove anything outside `$HOME`.
- **SC-003**: The full `tests/setup.bats` suite (79 tests) passes without network access.
- **SC-004**: `install --dry-run --all` and `uninstall --dry-run --all` produce zero filesystem mutations (asserted by dedicated tests).
