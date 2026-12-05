# Feature Specification: Fix Rules Best Practices (P0 bugs + P1 rule corrections)

**Feature Branch**: `014-fix-rules-best-practices`

**Created**: 2026-12-05

**Status**: Implemented (2026-12-05 — starship root format restored; yazi alignment + defaults.sh constant fixed; 5 rule corrections + vimrc Neovim section; BATS 347/347)

**Input**: The 013-era rules evaluation (3 independent reviews of the 7 rule files) found two real runtime bugs and five rule-vs-best-practice conflicts. This feature implements the P0 fixes (runtime bugs + one self-introduced style debt) and P1 rule corrections (each verified against current tool best practice). P2 (header/dedup slimming) and P3 (gate extension) are deliberately deferred to a follow-up feature.

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Starship prompt actually applies its custom format (Priority: P1)

The root-level `format` key in `tool/starship/starship.toml` (line 56) sits after the `[time]` table header, so TOML parses it as `time.format` — the intended custom prompt format (custom date/time modules + line break) has never been applied. Moving the root `format` above the first `[table]` restores it; `starship` renders the configured prompt.

**Why this priority**: The only finding that changes actual runtime behavior.

**Independent Test**: tomllib parses the file with `format` present at the root level; `starship prompt` renders the custom format (visual confirmation available on the user's machine).

**Acceptance Scenarios**:

1. **Given** the corrected file, **When** tomllib parses it, **Then** root keys include `format` and `[time]` no longer contains the stray key.
2. **Given** the corrected file, **When** the style gate and TOML tests run, **Then** all green.

### User Story 2 - Config files comply with the alignment/constant rules (Priority: P1)

Two code-side compliance debts: `tool/yazi/theme.toml` `[help]` values are space-aligned (violating toml.md "never align"; introduced by 012), and `platform/darwin/defaults.sh:199` uses a bare `< 14` literal (violating bash.md no-magic-numbers where the surrounding code names constants).

**Why this priority**: Both are violations of rules the repo enforces; the theme.toml one was introduced by this session's own work.

**Independent Test**: grep confirms one-space `=` alignment in theme.toml's `[help]`; defaults.sh names the macOS-version constant.

**Acceptance Scenarios**:

1. **Given** theme.toml, **When** inspected, **Then** `[help]` uses single-space `=`.
2. **Given** defaults.sh, **When** the screen-domain gate is read, **Then** the macOS version threshold is a named constant with the other constants.

### User Story 3 - Rules match current best practice (Priority: P1)

Five rule statements are corrected:

1. **bash.md + zsh.md anti-short-circuit**: standalone `||` is banned, but under the same files' mandatory `set -euo pipefail` the idioms `cmd || rc=$?`, `cmd || true`, and `cmd || fallback` in assignments are the standard toolkit (setup.sh uses them 12 times, correctly). The rule gains an explicit exception for these set -e idioms; the ban remains for hiding control flow in branches that read as conditionals.
2. **elisp.md :custom vs setq**: the current rule mandates setq-inside-:config, which silently bypasses defcustom setters. Corrected to: `setopt`/`:custom` for defcustoms (setter fires), `setq` for plain defvar/options.
3. **vimrc.md has() version numbers**: "never use version numbers" conflicts with Vim's own design (`has('patch-…')`, `has('nvim-0.11')`) and the vimrc's correct 0.11 gating. Corrected to: prefer feature tests; version-prefixed `has()` is the sanctioned way to gate API availability.
4. **toml.md trailing commas**: "TOML does not support trailing commas" misstates the spec (TOML 1.0 allows them in arrays). Corrected to: trailing commas allowed in arrays, prohibited in inline tables (where they are genuinely invalid).
5. **yaml.md lazygit example**: the rule teaches the pre-v0.56 `git.paging.pager` object; corrected to the `pagers` list format the actual config uses.

Plus the vimrc.md scope correction: the rule declares "Vim only, Neovim out of scope" while ~40% of the governed file is Neovim Lua. The rule gains an explicit Neovim section: embedded Lua (`lua << EOF`) naming rules (`_G.` functions prefixed), `set nomodeline` as a stated security requirement, the VIMINIT-sourced `nocompatible` constraint, and the version-gated `has()` allowance — without duplicating the Neovim config wholesale.

**Why this priority**: Rules that contradict best practice actively teach wrong patterns to every agent that reads them.

**Independent Test**: Each corrected statement is grep-verifiable; no rule file still contains the superseded wording.

**Acceptance Scenarios**:

1. **Given** docs/rules/bash.md, **When** the anti-short-circuit section is read, **Then** the set -e idiom exception is present with the setup.sh-style examples.
2. **Given** docs/rules/elisp.md, **When** the variable-assignment section is read, **Then** setopt/:custom-vs-setq guidance is correct for defcustoms.
3. **Given** docs/rules/vimrc.md, **When** read, **Then** the has() rule allows version prefixes and a Neovim section exists covering Lua naming, nomodeline, and nocompatible.
4. **Given** docs/rules/toml.md, **When** the anti-pattern is read, **Then** the claim matches the TOML 1.0 spec (arrays OK, inline tables not).
5. **Given** docs/rules/yaml.md, **When** the lazygit section is read, **Then** it shows the `pagers` list format.

### User Story 4 - Governance records stay consistent (Priority: P2)

Baseline specs referencing the corrected rules stay accurate: spec 005's evidence mentions yazi theme alignment context if needed; the constitution is unchanged (no principle-level change — these are rule-file corrections, not governance). Spec 014 records the evaluation provenance.

**Why this priority**: Consistency, low risk.

**Independent Test**: grep shows no stale claims in live docs.

**Acceptance Scenarios**:

1. **Given** the repo, **When** the fixes are read, **Then** the spec records what was corrected and why.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: `tool/starship/starship.toml` MUST have `format` as a root-level key (before the first `[table]`), preserving its exact value.
- **FR-002**: `tool/yazi/theme.toml` `[help]` MUST use single-space `=` (no alignment); `platform/darwin/defaults.sh` MUST name the macOS version threshold constant in the screen domain.
- **FR-003**: docs/rules/bash.md and docs/rules/zsh.md MUST carve out the set -e idioms (`cmd || rc=$?`, `cmd || true`, `cmd || fallback` in assignments) from the short-circuit anti-pattern.
- **FR-004**: docs/rules/elisp.md MUST replace the setq-inside-:config mandate with setopt/:custom for defcustoms, setq for plain options.
- **FR-005**: docs/rules/vimrc.md MUST allow version-prefixed has() for API gating and MUST gain a Neovim section covering embedded-Lua `_G.` naming, `set nomodeline` security, and the nocompatible-via-VIMINIT constraint.
- **FR-006**: docs/rules/toml.md MUST state the trailing-comma rule per the TOML 1.0 spec (arrays allowed, inline tables prohibited); docs/rules/yaml.md MUST show lazygit's v0.56+ `pagers` list schema.
- **FR-007**: No other rule content changes (P2 slimming/dedup explicitly out of scope); all existing gates stay green.

### Key Entities

- **Rule corrections**: five surgical edits to rule files + one scope-adding section (vimrc Neovim).
- **Runtime fix**: starship root `format` placement.

## Evidence & Traceability

Evaluation provenance: three independent reviews (2026-12-05) of docs/rules/{bash,zsh,toml,yaml,config,elisp,vimrc}.md with the actual implementations. Verified directly this session: starship root keys lack `format` while `time.format` exists (tomllib); weekday errors in 6 hand-written Time-stamps (date -j cross-check); setup.sh `||` idiom count (12) — the code is correct, the rule is wrong. 012's theme.toml alignment was introduced by this session (self-reported).

## Deviations & Known Gaps

1. P2 items (header slimming, ~400-line dedup, zsh.md scope exclusion, missing-practice codification: NO_COLOR, cache-then-source, atomic write, RETURN trap, signal handling) and P3 items (gate coverage for YAML/lua/elisp, table-scope check) are intentionally deferred to a follow-up feature.
2. The starship fix may visibly change the prompt (the format was designed but never applied) — expected, it is a restoration of intent.

## Assumptions

- The evaluation's best-practice verdicts are sound (each correction cites the governing spec/tool behavior; the :custom/setq and has() corrections follow Emacs 29+/Vim upstream documentation).

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: tomllib shows starship `format` at root level; `[time]` has no stray `format`.
- **SC-002**: All five rule corrections verified by grep; no superseded wording remains.
- **SC-003**: Full BATS suite green; style gate green on the corrected TOMLs.
- **SC-004**: `starship prompt` (or user visual check) renders the custom date/time format.
