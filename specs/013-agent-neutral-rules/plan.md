# Implementation Plan: Agent-Neutral Style Governance

**Branch**: `013-agent-neutral-rules` | **Date**: 2026-12-05 | **Spec**: [spec.md](./spec.md)

**Input**: Feature specification from `/specs/013-agent-neutral-rules/spec.md`

## Summary

Move the 7 convention files to `docs/rules/`, make AGENTS.md the single instruction hub (discipline + project docs + conventions table), collapse CLAUDE.md to an AGENTS.md import, move Claude-specific sections to agent/claude/setup.md, delete `.claude/rules/` + `.claude/commands/`, and ship the TOML style gate as `bin/style-check` + `tests/style.bats` + a tracked pre-commit hook (merging the existing untracked .elc hook) with an installer.

## Technical Context

**Language/Version**: Bash (checker + hook installer), BATS, Markdown

**Primary Dependencies**: python3 (tomllib for TOML checks), bats-core

**Storage**: none

**Testing**: `bats tests/` (342 baseline) + `tests/style.bats` (gate self-tests: clean tree passes, seeded fixture fails)

**Target Platform**: macOS (Darwin)

**Constraints**: offline; conventions moved verbatim; mechanical subset only (TOML first)

**Scale/Scope**: 7 file moves, 3 doc restructures, 1 checker script, 1 test file, 1 hook + installer, constitution 1.0.0 → 1.1.0

## Constitution Check

*GATE: Must pass before Phase 0 research. Re-check after Phase 1 design.*

| Principle | Status | Notes |
|-----------|--------|-------|
| I. XDG Compliance | PASS | No path handling changes |
| II. Symlink Engine Is the Only Installer | PASS | Hook installer is repo tooling, not config linking |
| III. Tested Changes | PASS | The feature IS a gate; self-tested red/green |
| IV. Surgical Changes | PASS | Conventions move verbatim; docs restructured as specified |
| V. Simplicity & Verification Honesty | PASS | Minimal mechanical subset; no speculative abstractions |

Post-design re-check: PASS. Constitution itself is amended by this feature (1.1.0, MINOR per governance: new gate = materially expanded guidance).

## Project Structure

### Documentation (this feature)

```text
specs/013-agent-neutral-rules/
├── plan.md / research.md / data-model.md / quickstart.md / tasks.md
```

### Source Code (repository root)

```text
docs/rules/{bash,config,elisp,toml,vimrc,yaml,zsh}.md   # moved verbatim from .claude/rules/
AGENTS.md                                                # hub: discipline + project docs + conventions table
CLAUDE.md                                                # collapsed to @AGENTS.md import
agent/claude/setup.md                                    # + GLM API config + skill routing sections
bin/style-check                                          # NEW: mechanical style gate (TOML subset)
bin/hooks/pre-commit                                     # NEW: tracked hook (style-check + ported .elc check)
bin/install-hooks                                        # NEW: installs bin/hooks/* into .git/hooks
tests/style.bats                                         # NEW: gate wired into the suite
.specify/memory/constitution.md                          # 1.1.0 amendment
specs/00{3,4}-*/spec.md                                  # annotate .claude/rules references as superseded
.claude/rules/ .claude/commands/                         # deleted
README.md                                                # validation/test sections updated
```

**Structure Decision**: `contracts/` skipped (internal repository). Gate covers the 6 tracked TOMLs (git ls-files '*.toml'); package.toml is untracked/ya-generated and excluded.

## Complexity Tracking

*(empty — no constitution violations)*
