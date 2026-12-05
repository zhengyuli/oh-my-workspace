# Implementation Plan: Fix Editor State Files

**Branch**: `011-fix-editor-state-files` | **Date**: 2026-12-05 | **Spec**: [spec.md](./spec.md)

**Input**: Feature specification from `/specs/011-fix-editor-state-files/spec.md`

## Summary

Split the editors' shared state file into two: Neovim keeps its current msgpack shada path (explicit `shadafile`, zero migration), plain vim gets its own sibling plain-text viminfo file. One vimrc edit + header comment + one hermetic test extension + spec/doc annotations. No data moves.

## Technical Context

**Language/Version**: Vim script (vimrc), BATS

**Primary Dependencies**: existing editor tests in `tests/config-validation.bats` (010), vim/nvim binaries (skip-guarded)

**Storage**: `$XDG_STATE_HOME/vim/` — `viminfo` (nvim shada, unchanged) + `viminfo.vim` (plain vim, new)

**Testing**: `bats tests/` (341 baseline) + one strengthened vim test (pre-seeded binary file flips the 010-era green test to its true red form pre-fix, stays green post-fix)

**Target Platform**: macOS (Darwin)

**Performance Goals**: none (zero-cost edit)

**Constraints**: fully offline tests; no file renames/moves (FR-001/002); XDG state placement (Principle I)

**Scale/Scope**: 1 vimrc block (~10 lines incl. comments), 1 test extension, 2 doc annotations

## Constitution Check

*GATE: Must pass before Phase 0 research. Re-check after Phase 1 design.*

| Principle | Status | Notes |
|-----------|--------|-------|
| I. XDG Compliance | PASS | Both paths from `$XDG_STATE_HOME` with existing fallback |
| II. Symlink Engine Is the Only Installer | PASS | No installer changes |
| III. Tested Changes | PASS | Test strengthened to cover the actual defect (pre-seeded binary file) |
| IV. Surgical Changes | PASS | Only the state-file block, header comment, test, and spec annotations |
| V. Simplicity & Verification Honesty | PASS | No-migration option is the simplest zero-data-loss design |

Post-design re-check: PASS.

## Project Structure

### Documentation (this feature)

```text
specs/011-fix-editor-state-files/
├── plan.md              # This file
├── research.md          # Phase 0 output (R1/R2 verified empirically)
├── data-model.md        # Phase 1 output
├── quickstart.md        # Phase 1 output
└── tasks.md             # Phase 2 output (/speckit-tasks)
```

### Source Code (repository root)

```text
editor/vim/vimrc                      # state-file block (:66 area) split per editor; header State comment
tests/config-validation.bats          # vim test: pre-seed binary content at the nvim path
specs/004-editors/spec.md             # Deviations 2 annotated "Resolved by 011"
```

**Structure Decision**: No new files or directories; changes land in existing locations. `contracts/` skipped (internal config repository, no external interfaces).

## Complexity Tracking

*(empty — no constitution violations)*
