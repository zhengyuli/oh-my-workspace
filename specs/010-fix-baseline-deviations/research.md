# Research: Fix Baseline Deviations

## R1: Git `include.path` pointing at a missing file

**Decision**: Fresh clones (no `~/.config/git/config.local`) are safe — no repo change needed beyond untracking.

**Rationale**: Empirically verified: a repo with `git config include.path <missing>` runs `git config --list` successfully (exit 0, include silently ignored). The tracked `tool/git/config:214` include line therefore needs no guard.

**Alternatives considered**: `includeIf` with `exists` guard — unnecessary complexity for a behavior git already provides.

## R2: Editor test strategy (offline constraint)

**Decision**:
- **vim**: `vim -Nu <link-target or repo vimrc> -n -es -i NONE` headless load; non-zero exit or stderr output fails. Uses the repo file (not the symlink) so the test runs on any checkout.
- **nvim**: skip unless `lazy.nvim` already exists under nvim's data dir (`stdpath("data")/lazy/lazy.nvim`). Verified `editor/vim/vimrc:587-594` bootstraps by `git clone` when missing — an unguarded headless load would hit the network, violating the offline test constraint. When lazy.nvim is present, `nvim --headless -u <vimrc>` loads offline and is run.
- **emacs**: syntax scan (forward-sexp over each elisp source) instead of byte-compile. **Decision revised during implementation**: byte-compile *evaluates* top-level `(require ...)` forms, which fail on machines without the melpa packages installed (load-path has only repo dirs), making the test machine-dependent. The sexp scan is purely syntactic, zero-dependency, and still offline. Skipped when `emacs` is absent.

**Rationale**: Constitution Principle III (no network in tests) plus the existing skip pattern (tmux test, `tests/config-validation.bats:167-179`).

**Alternatives considered**:
- Pre-seeding lazy.nvim via a fixture clone — needs network once, rejected.
- Sexp-balance scan instead of byte-compile for elisp — faster but misses real syntax errors; byte-compile is the standard and still offline.
- `emacs --batch -l init.el` full load — requires package downloads, rejected.

## R3: Untrack mechanics

**Decision**: `git rm --cached <file>` preserves the on-disk file (owner's proxy/identity keep working); the existing `.gitignore:98` rule covers `99-local.zsh` immediately; a new rule `tool/git/config.local` is added to the Tool Files section of `.gitignore` (after the copilot grandfather note block, matching section style per `.claude/rules/gitignore.md`).

**Rationale**: Untrack (not delete) was the user's explicit resolution; history rewrite (removing secrets/identity from past commits) is explicitly out of scope (spec Deviations 2) — noted for the owner.

**Alternatives considered**: `git filter-repo` history scrub — invasive, breaks remotes; deferred to the owner's decision.

## R4: `config.local.example` content

**Decision**: Copy the current `tool/git/config.local` structure: `[filter "lfs"]` block (smudge/process/required/clean, from `config.local:1-5`) plus `[user]` block with placeholder values (`name = Your Name`, `email = you@example.com`). Must parse as valid git config (testable).

**Rationale**: Mirrors what the wrapper writes and what a real config.local needs; placeholders prevent accidental identity tracking of the example itself.

## R5: Documentation wording targets

**Decision** — exact spots (verified in-source):
- `setup.sh:1441-1443`: rewrite flag help to state backups happen for *any* conflicting destination, `--force` additionally recreates already-correct symlinks.
- `README.md` force/conflict flow (~:408-420) and usage examples (~:20): reword "force — backs up conflicting files" to the unconditional-conflict phrasing.
- `CLAUDE.md:69-71` (troubleshooting "Use `--force` to back it up automatically") and `:194` (Option 1 comment): same rewording.

**Rationale**: All three describe backup as force-scoped; the implemented behavior (`setup.sh:759-765`, `_resolve_conflict` called for any existing destination) is authoritative per specs/001 FR-006 and the user's decision to fix docs, not behavior.

## R6: Baseline spec annotation format

**Decision**: Append one line to each affected Deviations entry: `**Resolved by 010** (spec 010-fix-baseline-deviations, <FR>)`. Four files: 001 (Deviations 1), 003 (Deviations 1), 004 (Deviations 1), 005 (Deviations 1).

**Rationale**: Keeps baseline specs as an accurate historical record rather than rewriting them (retroactive specs describe what was).
