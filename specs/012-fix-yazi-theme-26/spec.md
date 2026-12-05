# Feature Specification: Fix Yazi Theme on 26.x (flavor light pin + help schema)

**Feature Branch**: `012-fix-yazi-theme-26`

**Created**: 2026-12-05

**Status**: Implemented (2026-12-05 — flavor pinned both modes; [help] override in tracked theme.toml; plugin pins upgraded 1962818→97fc4fe for the errored-task badge; BATS 342/342)

**Input**: After the Homebrew upgrade to yazi 26.9.1, theme colors broke. Verified causes: (1) v26.8.15 added automatic dark/light theme switching, and the repo's `theme.toml` defines only `dark` — a light-mode detection makes yazi fall back to its built-in default palette; (2) the pinned catppuccin-mocha flavor (rev 9511cb0) carries `[help]` keys removed in v26.8.15 (`on`/`run`/`footer` → `chord`/`action`/removed).

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Dark theme regardless of terminal detection (Priority: P1)

Whatever yazi's terminal-background probe decides (dark, light, or unreportable), the file manager renders with the catppuccin-mocha flavor — the repo's aesthetic is dark-first (Dracula/Catppuccin across ghostty, bat, lazygit, tmux), and a sudden default-palette light render is the reported breakage.

**Why this priority**: This is the visible breakage reported by the user.

**Independent Test**: theme.toml declares the same flavor for both modes; TOML validation stays green.

**Acceptance Scenarios**:

1. **Given** any terminal color-scheme report (light, dark, none), **When** yazi starts, **Then** the catppuccin-mocha flavor applies in both modes.
2. **Given** the config, **When** validated against the official theme schema, **Then** `[flavor]` remains valid (`dark` + `light` are the only documented keys).

### User Story 2 - Flavor's help palette matches the 26.x schema (Priority: P2)

The vendored flavor's `[help]` section uses the post-26.8.15 keys (`chord`, `action`, `hovered`; `footer` removed) so the command palette (formerly help menu) is styled instead of silently dropping three of its four style rules.

**Why this priority**: Removes the confirmed schema staleness; without it the palette falls back to defaults.

**Independent Test**: Validate the vendored `flavor.toml` against the official schema — zero unknown keys; the new keys carry the flavor's catppuccin colors (reusing the removed keys' values where a counterpart exists).

**Acceptance Scenarios**:

1. **Given** the patched vendored flavor, **When** schema-checked, **Then** no unknown keys in any section.
2. **Given** the patch, **When** `ya pkg add` runs again (post-install hook), **Then** the vendored copy survives (already-exists skip semantics) — no upstream regression re-introduces stale keys.

### User Story 4 - Background tasks stop erroring (pink "N left" badge) (Priority: P1)

After the first fix landed, the user reported a persistent pink-background "N left" badge on the status bar. Verified: the badge is yazi's task-progress indicator (`"%d left"` = remaining background tasks, rendered with `[status] progress_error` = yellow on `#f38ba8` when tasks error); the pinned 25.x-era plugin rev (1962818) errors under yazi 26's API — the git fetcher runs on every directory listing, making the error state constant. Fix: upgrade all plugin pins to the current rev (97fc4fe) and the flavor to 38c08d8 via `ya pkg upgrade`.

**Why this priority**: Same reported breakage class as US1 — constant visual noise on every screen.

**Independent Test**: package.toml carries the new revs; TOML tests stay green; user confirms the badge is gone in the terminal.

**Acceptance Scenarios**:

1. **Given** the upgraded pins, **When** yazi lists directories, **Then** the git fetcher no longer errors and the pink error badge disappears.
2. **Given** `tool/yazi/package.toml` is gitignored by design (ya-generated, `.gitignore:121`), **When** a fresh clone runs the post-install hook, **Then** `ya pkg add` pins the then-latest revs automatically — no tracking needed.

### User Story 3 - Baseline spec reflects the 26.x state (Priority: P3)

`specs/005-terminal-cli-tools` documents yazi 25.x-era behavior (pinned revs, help-menu naming). The spec's yazi entries gain a deviation note recording the 26.x upgrade, the auto dark/light switching behavior, and this feature's resolution — keeping the spec-implementation consistency guarantee intact.

**Why this priority**: The consistency audit is the repo's standing requirement.

**Independent Test**: The 005 spec names the auto-switching behavior and its resolution; anchors remain accurate.

**Acceptance Scenarios**:

1. **Given** specs/005, **When** read, **Then** its yazi notes cover the 26.x schema change and the 012 resolution.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: `tool/yazi/theme.toml` `[flavor]` MUST set both `dark = "catppuccin-mocha"` and `light = "catppuccin-mocha"` so terminal color-scheme detection can never fall back to the built-in default palette.
- **FR-002**: The tracked `tool/yazi/theme.toml` MUST carry a `[help]` section overriding the flavor's stale styles with schema-valid keys — `chord`, `action`, `hovered` (`on`→`chord` and `run`→`action` reuse the existing color values; `footer` dropped, no counterpart). The vendored flavor is NOT patched: `tool/yazi/flavors/` is gitignored (`.gitignore:119-120`) and untracked, so any edit there is lost on fresh clones — overriding via theme.toml is the documented, durable mechanism.
- **FR-003**: Every tracked yazi TOML (yazi/keymap/theme/package) MUST pass TOML validation; `theme.toml`'s `[help]` keys MUST be a subset of the schema's `{action, border, chord, hovered}` — guarded by a regression test asserting none of the removed keys (`on`/`run`/`desc`/`footer`) reappear.
- **FR-004**: No setup.sh change; the hook's already-exists skip semantics stay as-is. Because the override lives in the tracked theme.toml (dir-linked), hook re-runs cannot undo FR-001/FR-002 by construction.
- **FR-005**: `specs/005-terminal-cli-tools/spec.md` MUST record the yazi 26.x upgrade facts (auto dark/light switching, removed `[help]` keys) and the 012 resolution in its Deviations section.
- **FR-006**: No other yazi behavior changes: keymap, yazi.toml, init.lua, the vendored flavor files, and the post-install hook stay untouched. (Amended by US4: plugin/flavor rev pins are upgraded — the pins live in the ya-generated, gitignored `package.toml`, not tracked content.)
- **FR-007**: Plugin pins MUST be upgraded to a yazi-26-compatible rev (`ya pkg upgrade`: plugins → 97fc4fe, flavor → 38c08d8) so background fetcher tasks stop erroring; the pink error badge ("N left") MUST disappear.

### Key Entities

- **Flavor pin**: `yazi-rs/flavors:catppuccin-mocha` rev 9511cb0 — vendored copy is the effective source (linked into `~/.config/yazi/flavors/`; hook skips existing).
- **Flavor mode**: dark/light — both pinned to the same dark flavor by FR-001.

## Evidence & Traceability

Verified 2026-12-05: yazi 26.9.1 (`yazi --version`); changelog v26.8.15 "Automatic dark/light theme switching (#4196)" and "`[help]` of theme.toml: supersede `on` with `chord`, supersede `run` and `desc` with `action`, remove `footer` (#4074)", v26.9.x "Tune light/dark theme detection (#4265)"; official docs `rt::Term.light()` (nil when terminal doesn't report); schema validation (`https://yazi-rs.github.io/schemas/theme.json`): repo theme.toml all sections valid; vendored flavor `[help]` unknown keys `footer, on, run` (schema keys: `action, border, chord, hovered`); installed copy at `~/.config/yazi/flavors/` carries the same stale keys; upstream yazi-rs/flavors main still ships the old keys (bump alone won't fix). Anchors: `tool/yazi/theme.toml:29-30` (`[flavor]`), vendored `flavor.toml` `[help]` section; hook skip semantics `setup.sh:1080-1120`.

## Deviations & Known Gaps

1. **Trigger confirmation pending**: the exact on-machine trigger (ghostty reporting light, or detection misfire) was not reproducible headlessly; FR-001 removes the failure mode regardless of trigger.
2. **Upstream lag**: `yazi-rs/flavors` main still ships the removed `[help]` keys — the theme.toml override is a local necessity; revisit when upstream adapts (bump the rev pin then, drop the override if it matches).
3. The `footer` style has no 26.x counterpart — dropped, not remapped.
4. Naming: nvim's shada file keeps the historical `viminfo` name (011) — unrelated here but recorded by the same audit.

## Assumptions

- The repo stays dark-first; if a light flavor is wanted later, it becomes a new feature (FR-001 does not prevent adding one).
- `ya pkg add` skip semantics hold as documented in spec 005 (verified in setup evidence).

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: Schema validation of all yazi TOMLs (including the vendored flavor) reports zero unknown keys.
- **SC-002**: `[flavor]` declares catppuccin-mocha for both dark and light.
- **SC-003**: The offline BATS suite stays green (341) — existing yazi TOML validations untouched and passing.
- **SC-004**: A second hook run does not revert the vendored `[help]` patch.
