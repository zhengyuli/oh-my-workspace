# Research: Agent-Neutral Style Governance

## R1: Pre-commit hook installation model

**Decision**: tracked `bin/hooks/pre-commit` + `bin/install-hooks` (symlinks each `bin/hooks/*` into `.git/hooks/`), documented as a one-time README step; pre-setup.sh stays untouched (it is claude-scoped).

**Rationale**: git does not version hooks (verified: only an untracked `.git/hooks/pre-commit` exists — 59 lines blocking staged `.elc` files). A tracked hook + installer makes the gate reproducible across machines; merging the existing .elc check into the tracked hook preserves the current protection (nothing is lost on replacement).

**Alternatives considered**: `core.hooksPath` (global config, affects all repos — rejected); keeping the hook untracked (current state, not reproducible — rejected).

## R2: Gate coverage

**Decision**: the 6 tracked TOMLs from `git ls-files '*.toml'` (uv.toml, bunfig.toml, starship.toml, yazi/{keymap,theme,yazi}.toml). `tool/yazi/package.toml` excluded (untracked, ya-generated — verified `.gitignore:121`).

**Rationale**: offline, deterministic, matches the prototyped checks from the 012 audit.

## R3: CLAUDE.md import mechanics

**Decision**: new CLAUDE.md = H1 + one sentence + `@AGENTS.md` import line (the same memory-import mechanism the user's global CLAUDE.md already uses for `@AGENTS.md`/`@RTK.md`).

**Rationale**: Claude Code resolves `@path` imports at session start; a repo-level import of AGENTS.md gives Claude exactly what Codex gets.

## R4: Discipline content source

**Decision**: port the five discipline sections verbatim from the user's global `~/.claude/AGENTS.md` (Think before coding / Simplicity / Surgical changes / Verification honesty / Enforcement) into repo AGENTS.md, marked as the repo-authoritative copy; the global file stays untouched (other repos depend on it).

**Rationale**: the repo must be self-contained for agents on machines without the global file.

## R5: Constitution amendment

**Decision**: v1.0.0 → 1.1.0 (MINOR: new automated gate = materially expanded guidance). Principle IV's `.claude/rules/` citation → `docs/rules/`; Quality Gates list gains the style-check entry; Last Amended → 2026-12-05.

**Rationale**: the constitution's own governance rules define MINOR for materially expanded guidance; a gate addition qualifies.
