# Implementation Plan: Fix Baseline Deviations

**Branch**: `010-fix-baseline-deviations` | **Date**: 2026-12-04 | **Spec**: [spec.md](./spec.md)

**Input**: Feature specification from `/specs/010-fix-baseline-deviations/spec.md`

## Summary

Four targeted fixes to the deviations recorded by the baseline audit: (1) untrack the machine-local zsh layer, (2) untrack git identity behind a tracked example template, (3) align setup.sh/README/CLAUDE.md wording with the implemented conflict-backup behavior, (4) add offline editor-config validation tests. No runtime behavior changes beyond file tracking state and documentation text (spec FR-006).

## Technical Context

**Language/Version**: Bash 4.3+ (setup.sh), BATS (bats-core), Git; tests run zsh -c subprocesses

**Primary Dependencies**: bats-core, shellcheck (existing suite); vim/nvim/emacs binaries (skip-guarded)

**Storage**: git index (tracking state changes only); no data stores

**Testing**: `bats tests/` — existing 336 tests must stay green; new tests added to `tests/config-validation.bats`

**Target Platform**: macOS (Darwin) with Homebrew

**Project Type**: configuration repository (dotfiles + symlink engine)

**Performance Goals**: editor tests add < 10s to the suite (skip when binaries absent)

**Constraints**: tests must run fully offline (constitution Principle III; no network in BATS)

**Scale/Scope**: 2 git-untrack operations + 1 example file + 3 doc files + 1 test file extension + 4 baseline-spec annotations

## Constitution Check

*GATE: Must pass before Phase 0 research. Re-check after Phase 1 design.*

| Principle | Status | Notes |
|-----------|--------|-------|
| I. XDG Compliance | PASS | No path handling changes |
| II. Symlink Engine Is the Only Installer | PASS | Engine behavior untouched (FR-006); only help wording changes |
| III. Tested Changes | PASS | FR-004 adds tests; all changes verified by existing + new BATS |
| IV. Surgical Changes | PASS | Only the 4 deviation targets touched; no adjacent refactoring |
| V. Simplicity & Verification Honesty | PASS | nvim test skip is the simple offline-safe choice; no speculative features |

Post-design re-check: PASS (no violations; nothing added to Complexity Tracking).

## Project Structure

### Documentation (this feature)

```text
specs/010-fix-baseline-deviations/
├── plan.md              # This file
├── research.md          # Phase 0 output
├── data-model.md        # Phase 1 output
├── quickstart.md        # Phase 1 output
└── tasks.md             # Phase 2 output (/speckit-tasks)
```

### Source Code (repository root)

```text
shell/zsh/conf.d/99-local.zsh        # untrack (git rm --cached; keep on disk)
tool/git/config.local                # untrack (git rm --cached; keep on disk)
tool/git/config.local.example        # NEW: tracked template (lfs + placeholder identity)
.gitignore                           # add tool/git/config.local rule (99-local rule exists at :98)
setup.sh                             # cmd_help --force wording (:1441-1443)
README.md                            # force/backup flow wording (~:415 area, usage section)
CLAUDE.md                            # troubleshooting backup wording (:69 area, :194)
tests/config-validation.bats         # NEW editor tests (vim load, nvim skip-guarded, emacs batch)
specs/00{1,3,4,5}-*/spec.md          # Deviations entries annotated "resolved by 010"
```

**Structure Decision**: No new directories; changes land in existing package/test/doc locations per the baseline structure.

## Complexity Tracking

*(empty — no constitution violations)*
