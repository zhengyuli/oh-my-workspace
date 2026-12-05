# Tasks: Fix Rules Best Practices

**Branch**: `014-fix-rules-best-practices` | **Spec**: [spec.md](./spec.md) | **Plan**: [plan.md](./plan.md)

## Phase 1: Setup

- [X] T001 Verify baseline: `bats tests/` green (347) and capture the current starship root-keys state

## Phase 2: User Story 1 — Starship format (P1)

- [X] T002 [US1] Move `format = '$all${custom.rdate}${custom.rtime}$line_break$character'` from below `[time]` to root level (next to `command_timeout`) in `tool/starship/starship.toml`; keep the explanatory comment
- [X] T003 [US1] Verify: tomllib root keys contain `format`; `[time]` has none; style gate + bats green

## Phase 3: User Story 2 — Compliance debts (P1)

- [X] T004 [P] [US2] Unalign `tool/yazi/theme.toml` `[help]` (`chord =`, `action =`, `hovered =` — single space around `=`)
- [X] T005 [P] [US2] In `platform/darwin/defaults.sh`: add `readonly SCREEN_PASSWORD_LAST_MAJOR=13` near the other constants and use it in `_screen()`'s `< 14` gate

## Phase 4: User Story 3 — Rule corrections (P1)

- [X] T006 [P] [US3] `docs/rules/bash.md` anti-short-circuit section: add the set -e exception (`cmd || rc=$?`, `cmd || true`, `cmd || fallback` in assignments are sanctioned; the ban targets `&&`/`||` used to hide real branching); note the rationale (standard set -e toolkit)
- [X] T007 [P] [US3] `docs/rules/zsh.md`: same exception in its copied anti-pattern section
- [X] T008 [P] [US3] `docs/rules/elisp.md`: replace setq-inside-:config guidance with setopt/:custom for defcustoms, setq for plain defvar/options; reconcile with the Variable Assignment section
- [X] T009 [P] [US3] `docs/rules/vimrc.md`: rewrite the has() rule (feature tests preferred; version-prefixed has() sanctioned for API gating) and add a Neovim section: `_G.`-prefixed Lua function names, `set nomodeline` as security requirement, nocompatible guaranteed via VIMINIT sourcing
- [X] T010 [P] [US3] `docs/rules/toml.md`: correct the trailing-comma claim (arrays: allowed per TOML 1.0; inline tables: prohibited)
- [X] T011 [P] [US3] `docs/rules/yaml.md`: update the lazygit example to the `pagers` list schema (v0.56+)
- [X] T012 [US3] Verify by grep: no superseded wording remains in the five rule files

## Phase 5: Polish

- [X] T013 Run full gates: `bin/style-check`, `bash -n platform/darwin/defaults.sh`, `shellcheck`, `bats tests/` green; spec 014 Status → Implemented; quickstart walk recorded (347/347; NOTE: T005 constant named `SCREEN_PASSWORD_LAST_MAJOR=13` with `<=` — semantics identical to `< 14`)

## Dependencies

- T001 → all; T002→T003; T004-T011 independent; T013 last

## Implementation Strategy

- All edits are surgical statement-level changes; no rule restructure (P2 deferred)
