# Feature Specification: Agent-Neutral Style Governance (AGENTS.md hub + style gate)

**Feature Branch**: `013-agent-neutral-rules`

**Created**: 2026-12-05

**Status**: Implemented (2026-12-05 — docs/rules/ live, AGENTS.md hub, CLAUDE.md pointer, .claude/rules+commands removed, gate green + self-tested, constitution 1.1.0; BATS 347/347)

**Input**: Style constraints currently live in `.claude/rules/` (7 files) and are only discoverable by Claude Code; the user switches coding agents and needs the constraints to survive that switch. Decision: AGENTS.md becomes the single hub, CLAUDE.md collapses to a reference, Claude-specific files are removed, and the mechanical style subset becomes an automated gate (the repo's own discipline principle: "prefer an automated gate over adding more prose").

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Any coding agent discovers the style rules (Priority: P1)

A developer (or agent) opens the repository with any coding agent — Codex, Claude Code, or a future tool. AGENTS.md (the de-facto cross-agent standard) is the single instruction hub: it carries the AI Coding Discipline, the project documentation, and a per-file-type table mapping each file extension to its convention file under `docs/rules/`. No agent-specific directory holds authoritative rules.

**Why this priority**: This is the entire point of the feature — agent neutrality.

**Independent Test**: Grep AGENTS.md for pointers to all 7 convention files under `docs/rules/`; verify no tracked `.claude/rules/` remains; verify AGENTS.md carries the discipline sections (Think before coding, Simplicity, Surgical changes, Verification honesty, Enforcement).

**Acceptance Scenarios**:

1. **Given** the repo, **When** AGENTS.md is read, **Then** it contains the discipline sections, project documentation, and the file-type → rule-file table.
2. **Given** the repo, **When** `ls .claude/rules .claude/commands` runs, **Then** neither directory exists.
3. **Given** docs/rules/, **When** listed, **Then** all 7 convention files are present with unchanged content (moved, not rewritten — content ported verbatim except internal cross-references updated).

### User Story 2 - CLAUDE.md is a pure pointer (Priority: P1)

CLAUDE.md shrinks to a minimal file whose only job is to pull in AGENTS.md (via the memory-import syntax), so Claude Code users get exactly the same instructions as every other agent — no Claude-only fork of the project docs. Claude-specific operational notes (GLM API configuration, skill routing) move to `agent/claude/setup.md`, their proper home.

**Why this priority**: Duplicate hubs drift; the fork is the failure mode being removed.

**Independent Test**: CLAUDE.md contains only the import/reference plus at most a one-line preamble; the GLM and skill-routing content exists in agent/claude/setup.md.

**Acceptance Scenarios**:

1. **Given** the new CLAUDE.md, **When** read, **Then** it imports AGENTS.md and nothing else substantive.
2. **Given** agent/claude/setup.md, **When** read, **Then** it carries the GLM API configuration section and the skill-routing list.

### User Story 3 - Mechanical style violations are caught automatically (Priority: P1)

A checker validates the mechanical subset of the conventions across the repository's declarative configs: header block (mode declaration, Time-stamp), the three-line Level-1 delimiter structure (79-character dashes, Title Case titles, blank line after closing delimiter), no consecutive blank lines, no trailing whitespace, no end-of-line comments, and tool-specific mechanical rules (yazi `mgr.ratio` sums to 8). It runs as part of the BATS suite and is wired into the Health Stack so every agent, human, and CI run applies the same ruler.

**Why this priority**: The gate is what actually makes rules survive agent switches.

**Independent Test**: The full suite passes on the current tree (which was just hand-audited); planting a violation (e.g. a trailing comment or wrong delimiter length) in a fixture makes the check fail with a precise file:line report.

**Acceptance Scenarios**:

1. **Given** the current tree, **When** the style gate runs, **Then** it passes with zero findings.
2. **Given** a temp fixture with a deliberate violation, **When** the checker runs against it, **Then** it fails naming the file and line.
3. **Given** the full BATS suite, **When** it runs offline, **Then** the style checks are included and green.

### User Story 4 - Governance documents reflect the new layout (Priority: P2)

The constitution (Principle IV cites the rules location; Quality Gates lists the gates) and the baseline specs that mention `.claude/rules/` are updated to the new paths. The constitution version increments per its own governance rules (MINOR — materially expanded guidance: new automated gate).

**Why this priority**: The governance layer must stay consistent with the layout it governs.

**Independent Test**: No tracked file references `.claude/rules/` or `.claude/commands/lint.md` except historical, annotated records.

**Acceptance Scenarios**:

1. **Given** the constitution, **When** read, **Then** Principle IV cites `docs/rules/`, Quality Gates includes the style gate, and the version is 1.1.0 with Last Amended updated.
2. **Given** `grep -r '.claude/rules'`, **When** run over tracked files, **Then** only annotated historical references in baseline specs remain (marked superseded by 013).

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: All 7 convention files MUST move verbatim from `.claude/rules/` to `docs/rules/` (bash, config, elisp, toml, vimrc, yaml, zsh), with only path references inside them updated.
- **FR-002**: AGENTS.md MUST be the single hub: existing project documentation + the AI Coding Discipline sections + a "Coding Conventions" table mapping each file type to its `docs/rules/` file with a read-before-edit instruction.
- **FR-003**: CLAUDE.md MUST contain only a reference/import of AGENTS.md (plus at most a one-line preamble); GLM API configuration and skill routing MUST move to `agent/claude/setup.md`.
- **FR-004**: `.claude/rules/` and `.claude/commands/` MUST be removed from the repository.
- **FR-005**: A style checker MUST validate the mechanical rule subset across tracked declarative configs (TOML files initially), reporting `file:line` for each finding, exit non-zero on any violation, and passing cleanly on the current tree.
- **FR-006**: The checker MUST run as part of the BATS suite (new test file) and be registered in the documentation's Health Stack / validation command list; a pre-commit hook MUST invoke it locally.
- **FR-007**: The constitution MUST be amended to 1.1.0 (Principle IV path update, Quality Gates addition) and all tracked references to `.claude/rules/` updated or annotated.
- **FR-008**: README must stay accurate: its testing/validation sections reflect the new gate and the rules location.

### Key Entities

- **docs/rules/**: the agent-neutral convention library (7 files, verbatim move).
- **AGENTS.md**: the cross-agent instruction hub (discipline + project docs + conventions table).
- **Style checker**: a script enforcing the mechanical subset; the automated counterpart of the prose rules.
- **Pre-commit hook**: local enforcement point invoking the checker before each commit.

## Evidence & Traceability

Current state verified 2026-12-05: `.claude/rules/` holds 7 files (4040 lines total: bash 702, config 337, elisp 661, toml 435, vimrc 553, yaml 471, zsh 881); `.claude/commands/lint.md` exists (27KB); repo `AGENTS.md` already mirrors CLAUDE.md's project documentation (verified section-for-section); the user's global `~/.claude/AGENTS.md` carries the AI Coding Discipline (Think before coding / Simplicity / Surgical changes / Verification honesty / Enforcement); the mechanical style checks were prototyped during the 012 audit and passed on the repaired tree (yazi TOMLs, 0 findings); constitution v1.0.0 Principle IV cites `.claude/rules/`; specs 003/004 reference `.claude/rules/zsh.md` / `vimrc.md`.

## Deviations & Known Gaps

1. The bash/zsh/elisp/vimrc/yaml subsets are NOT mechanically enforced yet — only the TOML subset ships in this feature (the prototype that proved the approach); extending coverage is a follow-up feature.
2. The AI Coding Discipline content comes from the user's global `~/.claude/AGENTS.md`; after the merge the global file remains (other repos rely on it) — the repo copy is authoritative for this repo.
3. Baseline specs (003/004) keep their historical references with a one-line "superseded by 013" annotation rather than rewriting history.
4. `.claude/skills/` (speckit) stays — it is tooling, not rules, and Spec Kit manages its own location.
5b. **`docs/` was fully gitignored** at implementation time (`.gitignore:216`, historical reason) — `docs/rules/` would have been untracked. Fixed by ignoring only `docs/superpowers/` (the user's actual intent); the rules now track, and the docs-vs-specs boundary is documented in AGENTS.md/README.
6. Historical archives (dated plans under `docs/superpowers/plans/`, baseline-spec records) retain their original `.claude/rules` references — history is not rewritten; live instruction files (AGENTS.md/README/CLAUDE.md/docs/rules) are verified clean by grep.
6. AGENTS.md also carried a pre-existing corruption (mechanical `Claude→Codex` rename leaving wrong paths like `agent/Codex/setup.md`, `.Codex/rules/`) and the pre-010 backup wording — both fixed during the hub rewrite.

## Assumptions

- AGENTS.md is accepted by the target agents (Codex reads it natively; Claude Code via the CLAUDE.md import; the pattern extends to future agents).
- The pre-commit hook is local tooling (git config core.hooksPath or .git/hooks installation documented in setup); hooks are not pushed via git, so the README documents one setup step.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: `git ls-files` shows rules under `docs/rules/` only; `.claude/rules` and `.claude/commands` no longer exist on disk.
- **SC-002**: AGENTS.md is self-contained: discipline + project docs + conventions table; CLAUDE.md is ≤ 10 lines and imports AGENTS.md.
- **SC-003**: The style gate passes on the current tree, fails on a seeded fixture, and runs green inside the full offline BATS suite.
- **SC-004**: Constitution at 1.1.0; zero un-annotated tracked references to `.claude/rules` outside baseline-spec history notes.
