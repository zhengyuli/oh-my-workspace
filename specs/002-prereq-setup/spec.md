# Feature Specification: Claude Code Prerequisites Setup (pre-setup.sh)

**Feature Branch**: `specs/baseline` (retroactive capture — see 002-prereq-setup)

**Created**: 2026-12-04

**Status**: Implemented (baseline — this spec documents an existing implementation, all requirements are already built)

**Input**: Baseline capture of `agent/claude/pre-setup.sh` (5-phase Claude Code prerequisites/GLM setup) plus its companion guide `agent/claude/setup.md`.

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Fresh-machine prerequisites gate (Priority: P1)

A user with a new macOS machine runs `agent/claude/pre-setup.sh` (manually, outside Claude Code — it prompts for an API key). The script verifies the platform and environment before making any change: macOS Darwin-only, macOS version ≥ 13.0, five required tools on PATH (`git jq curl bun uv`), and reachability of the GitHub API. Any failure aborts with an actionable message and exit code 1.

**Why this priority**: Nothing else runs until the gate passes; a wrong platform or missing tools must fail fast with recovery hints.

**Independent Test**: Run the script under mocked `uname`/`sw_vers`/`curl`/`command -v`; each failure mode exits 1 with its specific message.

**Acceptance Scenarios**:

1. **Given** non-Darwin `uname -s`, **When** prerequisites run, **Then** script logs `Not macOS (<uname>)` and fails.
2. **Given** macOS below 13.0, **When** prerequisites run, **Then** script logs `macOS <ver> (need 13.0+)` and fails.
3. **Given** any of the five tools missing, **When** prerequisites run, **Then** script counts them, logs a warning naming the count, prints the recovery hint `brew bundle --file=<workspace>/pkg-manager/homebrew/Brewfile`, and fails.
4. **Given** GitHub API unreachable within 10s, **When** prerequisites run, **Then** script logs `Cannot reach GitHub API (timeout: 10s)` and fails.

### User Story 2 - Claude CLI installation (Priority: P1)

If `claude` is not on PATH, the script installs it via `https://claude.ai/install.sh` (120s cap); if already installed it reports the version and skips. A successful install that isn't yet on PATH (e.g. `~/.claude/bin`) warns non-fatally instead of failing.

**Why this priority**: Without the CLI nothing downstream is usable.

**Independent Test**: With a `claude` mock on PATH, script skips; without one, it invokes the install pipeline.

**Acceptance Scenarios**:

1. **Given** `claude` already on PATH, **When** install phase runs, **Then** script logs `claude CLI already installed: <version>` and returns success without downloading.
2. **Given** `claude` absent, **When** install phase runs, **Then** script fetches and runs the official install script (connect timeout 10s, max 120s).
3. **Given** install succeeded but `claude` still not on PATH, **When** re-check runs, **Then** script logs two warns ("installed but not yet in PATH", "Will be available after opening a new terminal") and returns success (non-fatal).

### User Story 3 - GLM credential configuration (Priority: P1)

The script never writes credentials itself. If `~/.claude/settings.json` already contains both `ANTHROPIC_BASE_URL` and `ANTHROPIC_AUTH_TOKEN`, it skips configuration. Otherwise it runs `bunx @z_ai/coding-helper` interactively (language, API key, plan prompts) and tolerates a non-zero helper exit with a warning. If the helper never created `settings.json` (user cancelled), the script aborts with a re-run hint.

**Why this priority**: Credentials are the core of GLM API compatibility; the script's own behavior must be clearly separated from the external helper's.

**Independent Test**: With a jq mock reporting both keys present, helper is skipped; with `MOCK_BUNX_RC=42`, script continues and warns.

**Acceptance Scenarios**:

1. **Given** settings.json with both credential keys, **When** GLM phase runs, **Then** script logs `GLM credentials already configured — skipping ZAI helper` and skips the helper.
2. **Given** no credentials, **When** GLM phase runs, **Then** script runs `bunx @z_ai/coding-helper` after two info lines describing the interactive prompts.
3. **Given** the helper exits non-zero, **When** the phase ends, **Then** script logs `ZAI helper exited with code <rc> (may need re-run later)` and continues.
4. **Given** the helper exited without creating settings.json, **When** main flow continues, **Then** script warns `settings.json not created — ZAI helper may have been cancelled` and aborts with exit 1.

### User Story 4 - Post-configuration rewrite of settings.json (Priority: P2)

After configuration, the script atomically rewrites `~/.claude/settings.json`: sets `.model` to `sonnet[1m]`, sets three GLM model mappings (`ANTHROPIC_DEFAULT_HAIKU_MODEL=glm-4.5-air`, `ANTHROPIC_DEFAULT_SONNET_MODEL=glm-5-turbo`, `ANTHROPIC_DEFAULT_OPUS_MODEL=glm-5.2`), and four compatibility flags (`ENABLE_TOOL_SEARCH=0`, `CLAUDE_CODE_DISABLE_EXPERIMENTAL_BETAS=1`, `CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1`, `CLAUDE_CODE_ATTRIBUTION_HEADER=0`). The rewrite preserves the file's original permissions and never leaves a partial file on failure.

**Why this priority**: Depends on US3's settings.json existing; needed for GLM compatibility but only runs after credentials exist.

**Independent Test**: Run the rewrite against a fixture settings.json and inspect the output document.

**Acceptance Scenarios**:

1. **Given** settings.json missing, **When** post-fixes run, **Then** script logs `settings.json not found at <path>` and fails.
2. **Given** valid settings.json, **When** post-fixes run, **Then** the file contains the exact model value, three model mappings, and four flag values listed above.
3. **Given** jq fails during rewrite, **When** post-fixes run, **Then** script logs `jq failed to process settings.json`, fails, and the original file is untouched (write goes to a temp file, replacement is atomic).
4. **Given** original file has permissions X, **When** rewrite completes, **Then** permissions are restored to X (fallback `600` when unreadable).

### User Story 5 - Post-setup verification (Priority: P2)

The script verifies the result before declaring success: settings.json exists and is valid JSON; all 9 required env vars are non-null and non-empty (2 credentials + 3 model mappings + 4 compatibility flags); `.model` equals `sonnet[1m]`; Claude CLI presence is checked non-fatally. Any fatal check failure exits 1 with a re-run hint.

**Why this priority**: Guarantees a known-good end state; runs only after US3/US4.

**Independent Test**: Feed the verifier a jq mock returning each variable in turn (null/empty variants fail; uniform `sonnet[1m]` passes).

**Acceptance Scenarios**:

1. **Given** valid settings.json with all 9 vars and correct model, **When** verification runs, **Then** script succeeds.
2. **Given** any of the 9 vars null or empty, **When** verification runs, **Then** script logs `<var> missing or empty` and fails.
3. **Given** `.model` different from `sonnet[1m]`, **When** verification runs, **Then** script logs `model = <val> (expected sonnet[1m])` and fails.
4. **Given** `claude` not on PATH at verification time, **When** verification runs, **Then** script warns but still succeeds.

### User Story 6 - Output discipline and structure (Priority: P3)

All output follows a fixed contract: 5 numbered phases (`[N/M]` headers) in order Prerequisites → Claude CLI → GLM Configuration → Verification → Post Setup; log lines prefixed `[ok]`/`[info]` on stdout and `[error]`/`[warn]` on stderr; colors disabled when `NO_COLOR` is set or stdout is not a TTY; failures print the failing function, line, and exit code via an ERR trap; sourcing the script never executes `main`.

**Why this priority**: UX and testability contract, no functional risk.

**Independent Test**: Source the script and probe the log helpers, `_phase` counter, and color behavior.

**Acceptance Scenarios**:

1. **Given** `NO_COLOR` set or non-TTY stdout, **When** logs print, **Then** no ANSI escapes appear (bold/dim included).
2. **Given** phases run in order, **When** each starts, **Then** an incrementing `[N/M]` header prints.
3. **Given** the script is sourced rather than executed, **When** sourced, **Then** `main` does not run.
4. **Given** a function fails, **When** the ERR trap fires, **Then** the error names the function, line, and exit code.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: The script MUST abort when the platform is not macOS Darwin, logging `Not macOS (<uname>)`.
- **FR-002**: The script MUST require macOS ≥ 13.0 and abort below it, logging the actual version and the requirement.
- **FR-003**: The script MUST require `git`, `jq`, `curl`, `bun`, and `uv` on PATH; when any are missing it MUST log the missing count and the Brewfile recovery hint, then abort.
- **FR-004**: The script MUST verify GitHub API reachability with a 10-second timeout and abort on failure.
- **FR-005**: The script MUST skip Claude CLI installation when `claude` is already on PATH and MUST report the detected version.
- **FR-006**: The script MUST install Claude CLI via `https://claude.ai/install.sh` when absent, with a 120-second cap; install failure MUST abort.
- **FR-007**: The script MUST treat a successful install whose binary is not yet on PATH as a non-fatal warning, never an abort.
- **FR-008**: The script MUST skip GLM configuration when settings.json already contains both `ANTHROPIC_BASE_URL` and `ANTHROPIC_AUTH_TOKEN`.
- **FR-009**: The script MUST run `bunx @z_ai/coding-helper` for credential setup when credentials are absent, and MUST tolerate (warn, continue) a non-zero helper exit.
- **FR-010**: The script MUST abort when the GLM helper ran but settings.json was not created.
- **FR-011**: The script MUST rewrite settings.json to set `.model = "sonnet[1m]"`, model mappings `glm-4.5-air` (haiku), `glm-5-turbo` (sonnet), `glm-5.2` (opus), and flags `ENABLE_TOOL_SEARCH=0`, `CLAUDE_CODE_DISABLE_EXPERIMENTAL_BETAS=1`, `CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1`, `CLAUDE_CODE_ATTRIBUTION_HEADER=0`.
- **FR-012**: The settings.json rewrite MUST be atomic (temp file + rename) and MUST preserve original file permissions (fallback `600`).
- **FR-013**: The script MUST verify settings.json exists, is valid JSON, has all 9 required env vars non-null/non-empty, and has `.model == "sonnet[1m]"`; verification failure MUST exit 1.
- **FR-014**: The script MUST treat Claude CLI absence at verification time as a non-fatal warning.
- **FR-015**: The script MUST run exactly 5 phases in order (Prerequisites, Claude CLI, GLM Configuration, Verification, Post Setup) with incrementing `[N/M]` headers.
- **FR-016**: Log output MUST follow the `[ok]`/`[info]` (stdout) and `[error]`/`[warn]` (stderr) prefix contract, with colors disabled under `NO_COLOR` or non-TTY stdout.
- **FR-017**: The script MUST be sourceable without side effects (a `main` guard).
- **FR-018**: `agent/claude/setup.md` MUST document the full post-pre-setup configuration as an executable guide: 7 plugin marketplaces (1 auto-configured), 8 plugins, 6 MCP servers (3 auto-configured by the GLM helper, 1 plugin-provided, 1 manual required `markitdown`, 1 manual optional `tavily`), the RTK hook (brew install + `rtk init -g`), claude-hud statusline, the gstack skill pack, and a 9-point verification script with `MIN_PLUGIN_COUNT=8` and `MIN_MCP_COUNT=5`.

### Key Entities

- **settings.json** (`~/.claude/settings.json`): the Claude Code settings document; carries `.model`, `.env.*` (credentials written by the external helper, model mappings + flags written by this script), `.hooks`, `.statusLine`. Never partially written.
- **Pre-setup phases**: five sequential stages whose order and abort behavior define the script's control flow.

## Evidence & Traceability *(baseline verification anchors)*

Code anchors: `agent/claude/pre-setup.sh` — constants (`:34-42`), colors/log helpers (`:51-113`), `_abort` (`:117-122`), `_check_cmd` (`:142-160`), version comparison (`:169-209`), `_check_prerequisites` (`:216-253`), `_install_claude` (`:263-285`), `_configure_glm` (`:299-322`), `_apply_post_fixes` (`:335-381`), `_verify` (`:394-452`), `main` (`:461-500`), `main` guard (`:503-505`). Guide anchors: `agent/claude/setup.md:9-14, 74-115, 119-186, 190-254, 258-292, 296-335, 339-381, 385-513`.

Test anchors (`tests/pre-setup.bats`): NO_COLOR (45, 52), log prefixes (62–83), `_phase` (88, 98), `_abort` (111), source guard (244), `_check_cmd` (122, 130, 137, 412), platform/version/network failures (294, 302, 310), version-comparison edge cases (147–171, 254–284), install skip (181), GLM skip/helper failure (342, 353), post-fixes missing/jq-failure/success (224, 400, 232), `_verify` all cases (192, 200, 209, 366, 376, 386), ERR handler (423).

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **FR-011 values are code-verified but not test-verified**: the jq test mock only echoes input; no bats test asserts the actual model mapping/flag values land in settings.json. Any future regression in the values would pass the suite.
2. Untested paths (code exists, no test): missing-tools recovery hint (FR-003), install-failure and not-in-PATH branches (FR-006/007), cancelled-helper abort (FR-010), permission restoration (FR-012), main-level aborts (FR-001/002/006/013 via `main`).
3. `agent/claude/setup.md` attributes "GLM API configuration" to pre-setup.sh (setup.md:14); in reality the script only verifies credentials and writes model mappings/flags — credentials and the zai marketplace/3 GLM MCP servers come from the external `@z_ai/coding-helper` (pre-setup.sh:300-314).
4. "8 plugins" (setup.md:186) holds only if the GLM helper installed `glm-plan-usage`; a human following Steps 2.2–2.7 installs 7. Verification accordingly uses `MIN_PLUGIN_COUNT=8` depending on the helper.
5. "6 MCP servers" includes the optional `tavily`; verification uses `MIN_MCP_COUNT=5`.
6. Compatibility-flag values are checked only for presence (non-null/non-empty), not exact values (`"0"`/`"1"`), both in `_verify` and setup.md's Step 7.
7. Path convention inconsistency: pre-setup.sh's usage header and completion hint say `./claude/pre-setup.sh` while the file lives at `agent/claude/pre-setup.sh`.
8. The idempotency claim (setup.md:40-42) and RTK "60-90% token savings" are external-tool claims with no repo evidence — documented, not guaranteed, by this spec.

## Assumptions

- Target is macOS (Darwin) ≥ 13.0 with Homebrew; the Brewfile recovery hint assumes the workspace layout is intact.
- The ZAI helper requires interactive terminal input; the script is therefore run by a human, not by Claude Code (setup.md:9).
- Network access to github.com, claude.ai, and the GLM API is available during setup.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: On a clean macOS 13+ machine with the five tools installed and network up, one run of the script ends with exit 0, settings.json containing the exact model/flag values of FR-011, and the Post Setup guidance printed.
- **SC-002**: Every gate failure (platform, version, tools, network) exits non-zero before any system change is made.
- **SC-003**: The full `tests/pre-setup.bats` suite passes without network access, using only the mocks in `tests/mocks/pre-setup/` and `tests/mocks/setup/`.
- **SC-004**: A re-run against an already-configured machine skips both CLI install and GLM helper and still exits 0.
