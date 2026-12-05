# Data Model: Agent-Neutral Style Governance

## Entities

### ConventionFile (moved)

7 files `.claude/rules/{name}.md` → `docs/rules/{name}.md`, content verbatim except internal path references.

### InstructionHub (restructured)

| File | Before | After |
|---|---|---|
| AGENTS.md | project docs mirror | discipline + project docs + conventions table |
| CLAUDE.md | full project docs | `@AGENTS.md` import + preamble |
| agent/claude/setup.md | setup guide | + GLM API config + skill routing sections |

### StyleGate (new)

- `bin/style-check`: iterates tracked TOMLs; per-file checks: header (mode line, Time-stamp), delimiter structure (opening/title/closing, 79 chars, Title Case), blank after closing delimiter, no consecutive blanks, no trailing whitespace, no EOL comments, yazi ratio sum = 8.
- Output: `file:line: finding`; exit 1 on any finding.
- `tests/style.bats`: (a) clean tree passes, (b) seeded fixture fails with named file/line.
- `bin/hooks/pre-commit`: style-check + ported .elc guard; `bin/install-hooks`: symlink into .git/hooks.

### Constitution (amended)

Version 1.0.0 → 1.1.0; Principle IV path; Quality Gates entry; Last Amended date.

## Validation Rules

- `git ls-files 'docs/rules/*'` → 7 files; `.claude/rules`/`.claude/commands` absent.
- CLAUDE.md ≤ 10 lines containing `@AGENTS.md`.
- Gate: exit 0 on tree, exit 1 + file:line on seeded fixture, green in full BATS run.
- `grep -r '\.claude/rules'` over tracked files → only annotated historical mentions.
