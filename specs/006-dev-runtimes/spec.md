# Feature Specification: Development Runtimes (uv for Python, bun for TypeScript)

**Feature Branch**: `specs/baseline` (retroactive capture — see 006-dev-runtimes)

**Created**: 2026-12-04

**Status**: Implemented (baseline — documents an existing implementation; all requirements already built)

**Input**: Baseline capture of `prog-lang/python/uv/` and `prog-lang/typescript/bun/`, their zsh integration, Brewfile installation, and test coverage.

## User Scenarios & Testing *(mandatory)*

### User Story 1 - uv as the primary Python toolchain (Priority: P1)

uv (installed via Homebrew, "replaces pyenv/pip") gets a three-setting global config: system certificate trust (for corporate proxies/self-signed CAs), `python-preference = "managed"` (prefer uv-managed interpreters), and `compile-bytecode = true` (faster CLI startup). The whole `prog-lang/python/uv` directory links to `~/.config/uv` (making the config `~/.config/uv/uv.toml`). The zsh side guarantees `$HOME/.local/bin` (uv tool install destination) as the highest-priority PATH entry and caches uv's zsh completion (regenerated when the uv binary is newer). uv-managed cache/data/state paths rely on uv's native XDG defaults (documented, not enforced).

**Why this priority**: uv is the primary Python runtime path for both interactive use and the claude-agent prerequisites.

**Independent Test**: TOML validation; zsh tests for the completion cache and PATH priority.

**Acceptance Scenarios**:

1. **Given** uv.toml, **When** TOML-parsed, **Then** exactly the three settings hold (no mirrors, no python pin, no required-version — none exist).
2. **Given** uv on PATH, **When** 70-tools loads, **Then** `$XDG_CACHE_HOME/zsh/uv-completion.zsh` is created from `uv generate-shell-completion zsh`.
3. **Given** `uv tool install <tool>`, **When** the binary lands in `~/.local/bin`, **Then** it resolves first in PATH.

### User Story 2 - bun as the primary JavaScript/TypeScript runtime (Priority: P1)

bun (installed via the `oven-sh/bun` tap) gets `telemetry = false`, exact-version installs, and an install cache redirected to `~/.cache/bun/install/cache`. The repo file `bunfig.toml` links to `~/.config/.bunfig.toml` (leading dot at the target only). The zsh side exports `BUN_INSTALL=$XDG_DATA_HOME/bun` (upstream issue #1678 workaround — needed for bun's install/bin dirs, distinct from bunfig's native XDG support), adds `$BUN_INSTALL/bin` as PATH priority 2, and sources bun's self-generated `$BUN_INSTALL/_bun` completion when present (no generation/caching — bun must have run `bun completions` itself).

**Why this priority**: bun is both a runtime and a prerequisite of the claude-agent setup (bunx).

**Independent Test**: TOML validation; zsh tests for BUN_INSTALL and PATH priority.

**Acceptance Scenarios**:

1. **Given** bunfig.toml, **When** TOML-parsed, **Then** `telemetry = false`, `[install] exact = true`, and the cache dir override hold (no [test]/[run]/registry settings exist).
2. **Given** BUN_INSTALL unset, **When** 00-env loads, **Then** it defaults to `$XDG_DATA_HOME/bun` and `$BUN_INSTALL/bin` joins PATH when the dir exists.
3. **Given** bun has generated `_bun`, **When** 70-tools loads, **Then** it is sourced; if absent, nothing errors.

### User Story 3 - Node/Python as declared fallbacks (Priority: P3)

The Brewfile additionally installs `node` (compatibility) and `python` (fallback) alongside bun/uv, declaring bun/uv as the primary pair — a deliberate coexistence, not an accident.

**Why this priority**: Documents the toolchain policy so specs don't treat node/python as primary.

**Independent Test**: Brewfile section contents.

**Acceptance Scenarios**:

1. **Given** the "Language Runtimes & Modern Toolchain" Brewfile section, **When** read, **Then** bun (tapped), uv, node, and python are all present with the primary/fallback comments.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: `prog-lang/python/uv` and `prog-lang/typescript/bun` MUST be registered in `PKG_ALL`, linked respectively as directory → `~/.config/uv` and file `bunfig.toml` → `~/.config/.bunfig.toml` (note the asymmetric target styles).
- **FR-002**: uv.toml MUST contain exactly: `system-certs = true`, `python-preference = "managed"`, `compile-bytecode = true` — no index/mirror config, no python version pin, no `required-version`, no `python-downloads` anywhere in the repo.
- **FR-003**: bunfig.toml MUST contain exactly: `telemetry = false`, `[install] exact = true`, `[install.cache] dir = "~/.cache/bun/install/cache"` — no `[test]`/`[run]`/registry config.
- **FR-004**: The zsh environment MUST set `BUN_INSTALL=${BUN_INSTALL:-$XDG_DATA_HOME/bun}`, place `$BUN_INSTALL/bin` at PATH priority 2 and `$HOME/.local/bin` at priority 1, cache uv completions with binary-newer regeneration, and source (never generate) bun's `_bun` completion.
- **FR-005**: Both runtimes MUST be Homebrew-installed (uv direct, bun via `oven-sh/bun` tap) with node/python as declared compatibility/fallback installs.
- **FR-006**: Health checks MUST resolve `uv` and `bun` binaries on PATH (no fallback paths).
- **FR-007**: uv's XDG cache/data/state paths (`~/.cache/uv`, `~/.local/share/uv`, `~/.local/state/uv`) MUST be treated as uv-native defaults documented in the config header — not enforced or tested by this repo.

### Key Entities

- **uv**: Python package/project manager and interpreter manager (primary; replaces pyenv/pip).
- **bun**: JavaScript/TypeScript runtime and package manager (primary), provider of `bunx` used by the claude-agent helper.
- **Completion caches**: `$XDG_CACHE_HOME/zsh/uv-completion.zsh` (generated) vs `$BUN_INSTALL/_bun` (consumed only).

## Evidence & Traceability *(baseline verification anchors)*

uv: `prog-lang/python/uv/uv.toml:35,43,51` (three settings), header claims `:16-21`; zsh: `shell/zsh/conf.d/70-tools.zsh:41-50`, `05-path.zsh:38-42`; links `setup.sh:603-605`; health `setup.sh:1181`; Brewfile `pkg-manager/homebrew/Brewfile:200-201`.
bun: `prog-lang/typescript/bun/bunfig.toml:28,36-41`, header `:17`; zsh: `00-env.zsh:79-80`, `05-path.zsh:46`, `70-tools.zsh:32-34`; links `setup.sh:607-609`; health `setup.sh:1182`; Brewfile `:196-198`; node/python fallback `:203-208`.

Test anchors: `tests/config-validation.bats:19-25` (uv TOML), `:29-35` (bunfig TOML); `tests/zsh-70-tools.bats:117-120` (uv cache), `tests/zsh-00-env.bats:113-115` (BUN_INSTALL), `tests/zsh-05-path.bats:28-31,103-107` (PATH priorities); `tests/setup.bats:16-32,77-81` (uv pkg_category/pkg_name/links-var).

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **bun's `_bun` completion is never provisioned** — nothing runs `bun completions`; the sourcing is a silent no-op unless the user ran it. No dedicated test exists (only that 70-tools sources cleanly).
2. **bun plumbing is less tested than uv**: no `pkg_category`/`pkg_name`/links-var tests for `prog-lang/typescript/bun`; the `~/.config/.bunfig.toml` target is untested.
3. **bunfig header filename mismatch**: header says `.bunfig.toml`, repo file is `bunfig.toml` (dot exists only at the link target).
4. **"No BUN_* env overrides needed" (bunfig.toml:17) coexists with the `BUN_INSTALL` export** — bunfig needs none for its own paths; the shell sets BUN_INSTALL for install/bin dirs (upstream #1678). FR-004 phrases this precisely.
5. **TOML validation is syntax-only** (`tomllib` parse) — key validity against uv/bun's schemas is unverified.
6. **uv XDG paths are comment-only claims** (uv.toml:16-21) — no env/config/test enforces them (FR-007).
7. **`~/.local/bin` precedence for uv tools** is covered only by the generic "in PATH" test, not a uv-specific one.

## Assumptions

- uv and bun are installed via Homebrew before first shell use (Brewfile consumed by `install --all`).
- `bun completions` having been run is a user action; the spec claims only conditional sourcing.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: `~/.config/uv/uv.toml` and `~/.config/.bunfig.toml` exist as workspace symlinks after `install --all` and pass TOML validation.
- **SC-002**: In a fresh interactive shell, `uv` completions are cached and sourced; `BUN_INSTALL` points at `$XDG_DATA_HOME/bun` with its bin dir on PATH.
- **SC-003**: `uv tool install`ed binaries resolve ahead of Homebrew and system paths.
- **SC-004**: The claude-agent prerequisite check (`pre-setup.sh`) finds both `bun` and `uv` on PATH.
