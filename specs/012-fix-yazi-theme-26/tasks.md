# Tasks: Fix Yazi Theme on 26.x

**Branch**: `012-fix-yazi-theme-26` | **Spec**: [spec.md](./spec.md) | **Plan**: [plan.md](./plan.md)

**Tests**: included — one regression test guarding the removed `[help]` keys (research R2).

## Phase 1: Setup

- [X] T001 Verify baseline: `bats tests/` green (341 expected) before any change

## Phase 2: User Story 1 — Dark theme regardless of terminal detection (P1)

**Goal**: catppuccin-mocha applies in both flavor modes.

**Independent Test**: `[flavor]` declares dark + light as the same flavor; TOML parse stays green.

- [X] T002 [US1] Edit `tool/yazi/theme.toml` `[flavor]` section (`:28-29`): add `light = "catppuccin-mocha"` below `dark`, with a comment citing v26.8.15 auto dark/light switching (#4196) as the why
- [X] T003 [US1] Verify: tomllib parse of theme.toml passes; `[flavor]` has both keys equal to `catppuccin-mocha`

## Phase 3: User Story 2 — Flavor help palette matches 26.x schema (P2)

**Goal**: vendored flavor `[help]` uses only schema-valid keys with the intent-preserving color remap.

**Independent Test**: flavor.toml parses; `[help]` keys ⊆ {action, border, chord, hovered}; regression test green.

- [X] T004 [US2] **Revised during implementation**: add a tracked `[help]` override to `tool/yazi/theme.toml` instead of patching the vendored flavor — `tool/yazi/flavors/` is gitignored/untracked, so a vendored patch would not survive fresh clones. Keys per research R1: `chord` (#94e2d5), `action` (#f5c2e7), `hovered` unchanged, no `footer`; comment cites changelog #4074 and the untracked-vendoring discovery
- [X] T005 [US2] Regression test in `tests/config-validation.bats`: "yazi theme [help] has no removed keys" — tomllib-parses the tracked theme.toml (no skip guard needed); green (28/28)

## Phase 4: User Story 3 — Baseline spec reflects the 26.x state (P3)

**Goal**: spec-implementation consistency maintained.

**Independent Test**: specs/005 names the 26.x behaviors and the 012 resolution.

- [X] T006 [P] [US3] Add a Deviations entry to `specs/005-terminal-cli-tools/spec.md`: yazi upgraded to 26.9.1 (Brewfile unpinned), v26.8.15 added auto dark/light theme switching and superseded `[help]` keys; both addressed by 012 (light-mode flavor pin + vendored `[help]` migration); revisit pin bump when upstream `yazi-rs/flavors` adapts

## Phase 5: Polish & Cross-Cutting

- [X] T007 Verified hook non-interference: `./setup.sh install yazi` rc=0, theme.toml hash preserved (override is in the linked tracked file); `ya pkg install` transient warn cleared by direct run (rc=0, "Done!")
- [X] T008 Run full gates: `bats tests/` fully green (342 — 341 + new test)
- [X] T009 Update spec 012 Status Draft → Implemented; walk `specs/012-fix-yazi-theme-26/quickstart.md` sections 1–4 and record results

## Phase 6: US4 — Background tasks stop erroring (pink "N left" badge)

**Goal**: pinned 25.x-era plugins stop erroring under yazi 26 (pink `progress_error` badge with "N left").

**Independent Test**: package.toml carries new revs; TOML tests green; user visual confirmation.

- [X] T010 [US4] Diagnose: binary-strings located `"%d left"` task label; pink bg = flavor `progress_error` (#f9e2af on #f38ba8); upstream plugin main diverged from pin 1962818
- [X] T011 [US4] Run `ya pkg upgrade` in `tool/yazi`: plugins → rev 97fc4fe, flavor → rev 38c08d8; vendored flavor overwritten by upstream (expected — theme.toml `[help]` override remains necessary)
- [X] T012 [US4] Amend spec 012 (US4/FR-007) and spec 005 framing (package.toml gitignored by design at `.gitignore:121`); record upstream `[help]` staleness at 38c08d8

## Dependencies

- T001 → everything
- T002 → T003; T004/T005 (independent of US1); T006 independent
- T007-T009 depend on all user stories

## Parallel Execution

- T004, T005, T006 touch disjoint files — parallelizable
- T003, T005, T007 are verification gates

## Implementation Strategy

- MVP = US1 (one line kills the reported breakage); US2/US3 are schema-hygiene and record-keeping
