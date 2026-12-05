# Implementation Plan: Fix Yazi Theme on 26.x

**Branch**: `012-fix-yazi-theme-26` | **Date**: 2026-12-05 | **Spec**: [spec.md](./spec.md)

**Input**: Feature specification from `/specs/012-fix-yazi-theme-26/spec.md`

## Summary

Two minimal fixes for yazi 26.9.1: pin the catppuccin-mocha flavor for both dark and light modes in `theme.toml` (defeats the new auto dark/light switching fallback to the default palette), and migrate the vendored flavor's `[help]` section to the post-26.8.15 schema (`on`→`chord`, `run`→`action`, drop `footer`). Plus a regression test guarding the removed keys, and a spec-005 deviation note.

## Technical Context

**Language/Version**: TOML configs (yazi package), BATS

**Primary Dependencies**: existing config-validation tests; official schema `https://yazi-rs.github.io/schemas/theme.json`

**Storage**: none

**Testing**: `bats tests/` (341 baseline) + 1 new regression test (removed `[help]` keys must not reappear)

**Target Platform**: macOS (Darwin)

**Performance Goals**: none

**Constraints**: offline tests; no behavior change beyond theme files (FR-006)

**Scale/Scope**: 2 file edits + 1 test + 1 spec annotation

## Constitution Check

*GATE: Must pass before Phase 0 research. Re-check after Phase 1 design.*

| Principle | Status | Notes |
|-----------|--------|-------|
| I. XDG Compliance | PASS | Config files, XDG-linked as today |
| II. Symlink Engine Is the Only Installer | PASS | No installer changes; hook skip semantics preserved (FR-004) |
| III. Tested Changes | PASS | Regression test guards the removed keys |
| IV. Surgical Changes | PASS | Only theme.toml [flavor], vendored flavor [help], one test, one spec note |
| V. Simplicity & Verification Honesty | PASS | Minimal key remap, no speculative light flavor |

Post-design re-check: PASS.

## Project Structure

### Documentation (this feature)

```text
specs/012-fix-yazi-theme-26/
├── plan.md / research.md / data-model.md / quickstart.md / tasks.md
```

### Source Code (repository root)

```text
tool/yazi/theme.toml                                  # [flavor]: add light = "catppuccin-mocha"
tool/yazi/flavors/catppuccin-mocha.yazi/flavor.toml   # [help]: on→chord, run→action, drop footer
tests/config-validation.bats                          # NEW regression test (removed help keys)
specs/005-terminal-cli-tools/spec.md                  # Deviations note: 26.x upgrade + 012 resolution
```

**Structure Decision**: No new files; `contracts/` skipped (internal config repository).

## Complexity Tracking

*(empty — no constitution violations)*
