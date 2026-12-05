# Feature Specification: Fix Editor State Files (vim viminfo vs nvim shada)

**Feature Branch**: `011-fix-editor-state-files`

**Created**: 2026-12-05

**Status**: Implemented (2026-12-05 — strict red-green: seeded vim test failed pre-fix, passes post-fix; nvim path/content byte-identical; gates: BATS 341/341)

**Input**: Fix the shared-state defect recorded in `specs/004-editors` Deviations 2: one state file serves two editors whose formats differ, so each editor errors on the other's data.

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Plain vim starts clean and persists its history (Priority: P1)

A user opens plain vim on the provisioned machine. The editor loads with no format errors, and after editing, its history/marks persist across sessions. Today every vim launch spams format-mismatch errors reading the shared state file (nvim's binary format) and cannot persist anything there.

**Why this priority**: The error spam and broken persistence are the visible defect.

**Independent Test**: Headless vim load against an isolated state tree containing a binary (nvim-format) file at the shared path must produce no errors and must write its own state to a different file.

**Acceptance Scenarios**:

1. **Given** the shared state path holds nvim-format binary content, **When** vim starts headless, **Then** no format errors appear and exit is clean.
2. **Given** a vim session ends, **When** vim next starts, **Then** history persists in vim's own state file.

### User Story 2 - Neovim state history survives the fix untouched (Priority: P1)

The fix must not move, reformat, or reset Neovim's existing state data: the current binary state file at `$XDG_STATE_HOME/vim/viminfo` (verified to contain nvim's shada data) keeps serving nvim exactly as today, with zero data loss and no migration step.

**Why this priority**: History/marks loss is unacceptable; a no-migration fix removes the whole risk class.

**Independent Test**: After the fix, nvim's state file path is unchanged and its content is still readable by nvim; no new file appears in its place.

**Acceptance Scenarios**:

1. **Given** the fix applied, **When** nvim starts and exits, **Then** it reads and writes the same state path as before the fix.
2. **Given** the pre-fix state file, **When** the fix is applied, **Then** no file is renamed, moved, or regenerated.

### User Story 3 - State placement stays XDG-compliant (Priority: P2)

Both editors' state files continue to live under `$XDG_STATE_HOME` (with the existing fallback), honoring pre-existing XDG environment overrides — consistent with constitution Principle I and the vimrc's existing XDG redirection design.

**Why this priority**: Prevents the fix from regressing the XDG discipline.

**Independent Test**: Headless runs with overridden `XDG_STATE_HOME` write state only under the override.

**Acceptance Scenarios**:

1. **Given** `XDG_STATE_HOME` overridden to a temp tree, **When** either editor runs and exits, **Then** its state file appears only inside the override.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: Neovim's state file MUST remain exactly `$XDG_STATE_HOME/vim/viminfo` (its current effective location, already holding live shada data) — same path, same format, no migration.
- **FR-002**: Plain vim's state file MUST be a distinct plain-text path under the same state directory (for example a `viminfo`-suffixed sibling), never the path of FR-001.
- **FR-003**: Each editor MUST read and write only its own state file; a binary/mismatched file at the other editor's path MUST produce no errors at startup.
- **FR-004**: Both paths MUST be computed from the existing XDG state variable with the current `${VAR:-$HOME/default}` fallback (Principle I).
- **FR-005**: The offline test suite MUST prove the separation: a headless vim load against an isolated state tree pre-seeded with binary content at the FR-001 path exits 0 with no format errors; the existing editor tests stay green.
- **FR-006**: Documentation that describes the state layout (`specs/004-editors` Deviations 2, the vimrc header's State comment if it names the old single path) MUST be updated to the two-file layout, with 004's deviation annotated as resolved.

### Key Entities

- **nvim shada file**: `$XDG_STATE_HOME/vim/viminfo` — msgpack format, nvim-only (unchanged by this feature; the filename is historical).
- **vim viminfo file**: a sibling plain-text file — vim-only, created on first write.
- **State dir**: `$XDG_STATE_HOME/vim/` (created on demand, as today).

## Evidence & Traceability

Defect record: `specs/004-editors/spec.md` Deviations 2. Code: `editor/vim/vimrc:66` (`let &viminfofile = s:state . '/vim/viminfo'`), state-dir creation `:69-74`, header comment naming the shared path. Verified facts (2026-12-05): nvim maps the `viminfofile` setting onto its shadafile option (headless probe printed the assigned path as `shadafile`); the on-disk `$XDG_STATE_HOME/vim/viminfo` is msgpack starting with nvim's shada generator marker ("generator nvim version NVIM v0.12"). Test infrastructure to extend: `tests/config-validation.bats` editor tests (added by 010), hermetic HOME/XDG isolation pattern in the vim test.

## Deviations & Known Gaps

1. **Filename aesthetics**: nvim's msgpack state file keeps the historical name `viminfo` under `state/vim/` — accurate-but-odd naming, chosen deliberately to avoid any data migration. Renaming to `shada` (with a one-time move) was considered and rejected as unnecessary risk for a cosmetic gain; can be revisited as a separate feature.
2. vim's new state file starts empty (vim never successfully persisted before — nothing to preserve).
3. The nvim branch of the fix must set the shada path explicitly; relying on nvim's default state location would orphan the existing data (history loss) and is therefore forbidden (FR-001).

## Assumptions

- Neovim continues to map the viminfo-family setting onto its shada storage (verified behavior; if a future nvim version changes this, the explicit paths in FR-001/FR-002 keep both editors correct).
- Only the two editors in this repo matter; external tools touching `$XDG_STATE_HOME/vim/` are out of scope.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: `vim` starts with zero format errors on a machine whose shared state path holds nvim data, and persists history across two consecutive headless sessions.
- **SC-002**: nvim's state path and content are byte-identical in location before and after the fix (no rename, no reset).
- **SC-003**: The full offline BATS suite stays green, including a new test proving the vim/nvim state-file separation.
- **SC-004**: All state files remain under the (possibly overridden) `XDG_STATE_HOME`.
