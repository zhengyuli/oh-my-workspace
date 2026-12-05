# Feature Specification: Conventions as LLM Editing Guidance (015)

**Feature Branch**: `015-conventions-guidance` | **Created**: 2026-12-05
**Status**: Implemented
**Input**: User decision — the convention files exist as **editing guidance for LLMs** (read-before-edit → correct output format), not as script-enforced rules. Rename docs/rules → docs/conventions; remove bin/style-check; add the missing lua.md.

## User Scenarios & Testing

### US1 - Agent-neutral naming (P1)
`docs/conventions/` replaces `docs/rules/` — no collision with Claude Code's reserved "rules" mechanism; the name states what the files are. All live references updated.
**Test**: grep live files (AGENTS.md/README/CLAUDE.md/docs/conventions/bin) → zero `docs/rules`/`style-check` references; `git ls-files docs/conventions` lists 8 files.

### US2 - Gate removed, guidance primary (P1)
`bin/style-check` and `tests/style.bats` are deleted. **Revised per user decision (2026-12-05): the entire `bin/` directory is deleted, including the pre-commit hook** — the original untracked .elc guard (backed up at install time) is restored to `.git/hooks/pre-commit`, returning the hook layer to its pre-013 state. Rationale: the user's goal is LLM editing guidance; the gate's TOML-only asymmetry made it a half-measure. Empirical note recorded: 012 showed LLMs still drift (alignment violation despite the rule), so the validity tests in config-validation.bats remain the backstop.
**Test**: bin/ contains only hooks/ + install-hooks; `bats tests/` green (342); hook runs green.

### US3 - Lua conventions (P2)
`docs/conventions/lua.md` covers the two Lua contexts (yazi init.lua; vimrc embedded `lua << EOF`): headers, naming (`_G.omw_*`/`_G.vimrc#*` prefix discipline), pcall for optional deps, require placement, theme-palette duality, validation via the headless nvim test. The AGENTS.md table gains the `.lua` row.
**Test**: AGENTS.md table includes Lua → lua.md; the file follows its own conventions (header, no EOL comments).

## Requirements
- FR-001: `docs/rules/` → `docs/conventions/` verbatim (git mv, history preserved); lua.md added.
- FR-002: AGENTS.md conventions table maps every tracked config type incl. `.lua`, with the LLM-guidance framing.
- FR-003: bin/style-check + tests/style.bats removed; **entire bin/ deleted per user revision** and the original .elc guard hook restored from its backup; README/constitution updated (1.1.1, PATCH: rename + gate removal).
- FR-004: No other content changes; conventions text unchanged from 014 except the lua.md addition.

## Evidence & Traceability
User decisions (2026-12-05): rename to conventions; delete the gate; add lua.md. 012 incident (LLM alignment drift) documented as the reason config-validation.bats stays as backstop.

## Deviations & Known Gaps
1. With the gate gone, convention compliance for non-TOML types is guidance-only — validity tests (config-validation.bats, syntax gates) remain the automated layer.
2. Markdown conventions (AGENTS.md/README/specs) have no conventions file — not requested; note for the future.

## Assumptions
- AGENTS.md's mapping table is the discovery mechanism; conventions file names match their type so an agent that reads one can navigate to siblings.

## Success Criteria
- SC-001: `git ls-files docs/conventions` = 8 files (7 moved + lua.md); zero stale refs in live files.
- SC-002: bin/ no longer exists; the pre-013 .elc guard hook is back in .git/hooks; `bats tests/` 342/342 green offline.
- SC-003: Constitution at 1.1.1 documenting the rename and gate removal.
