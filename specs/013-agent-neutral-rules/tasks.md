# Tasks: Agent-Neutral Style Governance

**Branch**: `013-agent-neutral-rules` | **Spec**: [spec.md](./spec.md) | **Plan**: [plan.md](./plan.md)

**Tests**: included — the style gate ships with self-tests (clean tree green, seeded fixture red).

## Phase 1: Setup

- [X] T001 Verify baseline: `bats tests/` green (342 expected) and snapshot the untracked `.git/hooks/pre-commit` content (59 lines, .elc guard) to `specs/013-agent-neutral-rules/before/` for porting

## Phase 2: User Story 1 — Any coding agent discovers the style rules (P1)

**Goal**: docs/rules/ is the tracked source; AGENTS.md is the hub; Claude-only rule dirs are gone.

**Independent Test**: 7 files under docs/rules/; `.claude/rules`/`.claude/commands` absent; AGENTS.md carries discipline + conventions table.

- [X] T002 [US1] Move conventions verbatim: `git mv`-equivalent (files are tracked) `.claude/rules/{bash,config,elisp,toml,vimrc,yaml,zsh}.md` → `docs/rules/`; update any internal references to `.claude/rules` inside them
- [X] T003 [US1] Restructure `AGENTS.md` as the hub: keep existing project documentation; insert the AI Coding Discipline sections ported verbatim from the global `~/.claude/AGENTS.md` (Think before coding / Simplicity / Surgical changes / Verification honesty / Enforcement); replace the "Coding Conventions" pointer block with a table mapping each file type → `docs/rules/<name>.md` + a read-before-edit instruction; remove the GLM API Configuration and Skill routing sections (they move in T005)
- [X] T004 [US1] Delete `.claude/rules/` and `.claude/commands/` (lint.md — its checks are superseded by bin/style-check + the existing gates); keep `.claude/skills/` untouched

## Phase 3: User Story 2 — CLAUDE.md is a pure pointer (P1)

**Goal**: no Claude-only fork of the docs.

**Independent Test**: CLAUDE.md ≤ 10 lines importing AGENTS.md; GLM + skill routing live in agent/claude/setup.md.

- [X] T005 [P] [US2] Append the GLM API Configuration section and Skill routing section (from the old CLAUDE.md/AGENTS.md) to `agent/claude/setup.md`, adjusted to that document's style
- [X] T006 [P] [US2] Rewrite `CLAUDE.md` to ≤ 10 lines: H1, one-sentence preamble, `@AGENTS.md` import

## Phase 4: User Story 3 — Mechanical style violations are caught automatically (P1)

**Goal**: bin/style-check (TOML subset) green on tree, red on fixtures, wired into the suite and a tracked hook.

**Independent Test**: gate exit 0 on tree; exit 1 + file:line on seeded fixture; `bats tests/style.bats` green; hook installed.

- [X] T007 [US3] Create `bin/style-check` (executable): iterate TOML files from `git ls-files '*.toml'` (or paths given as args); enforce — header mode line + Time-stamp within first 4 lines, three-line delimiter structure (79-char `# ---`, title-only middle line, Title Case minus minor words), blank line after closing delimiter, no consecutive blank lines, no trailing whitespace, no end-of-line comments, yazi `mgr.ratio` sums to 8; report `file:line: finding` to stderr, exit 1 on any finding; port the .elc guard logic from the snapshot into `bin/hooks/pre-commit` and create `bin/install-hooks` (symlink bin/hooks/* → .git/hooks/)
- [X] T008 [US3] Create `tests/style.bats`: (a) `bin/style-check` passes on the current tree; (b) a seeded temp fixture (trailing EOL comment + 78-char delimiter) fails with non-zero exit and named file; (c) `bin/install-hooks` creates the .git/hooks symlink (run with HOME/git-dir isolated or verify dry behavior); wire into the suite — `bats tests/style.bats` green
- [X] T009 [US3] Install hooks locally (`bin/install-hooks`), update `README.md` validation/testing sections (add `bin/style-check`, `bats tests/style.bats`, hook install step) and the Health Stack entry now living in AGENTS.md

## Phase 5: User Story 4 — Governance documents reflect the new layout (P2)

**Goal**: constitution and specs stay consistent.

**Independent Test**: constitution 1.1.0; no un-annotated `.claude/rules` references in tracked files.

- [X] T010 [P] [US4] Amend `.specify/memory/constitution.md` → 1.1.0: Principle IV cites `docs/rules/` (with per-type file names), Quality Gates gains `bin/style-check`, Last Amended 2026-12-05; Sync Impact comment at top noting the MINOR bump (remove before commit)
- [X] T011 [P] [US4] Annotate baseline specs: specs/003 and specs/004 `.claude/rules` references get "(superseded by 013 — now docs/rules/)" markers; grep tracked files for remaining un-annotated references and fix (README/AGENTS.md included)

## Phase 6: Polish & Cross-Cutting

- [X] T012 Run full gates: `bash -n bin/style-check bin/hooks/pre-commit bin/install-hooks`, `shellcheck bin/*`, `bats tests/` fully green (342 + style tests), `./setup.sh install --dry-run --all` unaffected
- [X] T013 Update spec 013 Status Draft → Implemented; walk `specs/013-agent-neutral-rules/quickstart.md` sections 1–4 and record results

## Dependencies

- T001 → everything
- T002 → T003 → T004 (move → hub → delete, order matters)
- T005/T006 parallel to Phase 2 after T003 extracts the sections
- T007 → T008 → T009; T010/T011 parallel with Phase 4
- T012/T013 depend on all stories

## Parallel Execution

- T005, T006, T010, T011 touch disjoint files — parallelizable
- T004 (delete) must follow T002+T003 (move + hub)

## Implementation Strategy

- MVP = US1 + US2 (agent-neutral layout); the gate (US3) is the enforcement half — both P1, do both before merging
- Conventions move verbatim: no rewriting of rule prose in this feature
