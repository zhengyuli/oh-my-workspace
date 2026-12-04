# Feature Specification: Claude Agent Configuration Guide (agent/claude)

**Feature Branch**: `specs/baseline` (retroactive capture — see 009-claude-agent-config)

**Created**: 2026-12-04

**Status**: Implemented (baseline — documents an existing implementation; all requirements already built)

**Input**: Baseline capture of `agent/claude/setup.md` (634-line executable configuration document consumed by Claude Code after pre-setup.sh) and its relationship to `pre-setup.sh` (covered by 002-prereq-setup).

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Post-pre-setup Claude Code provisioning (Priority: P1)

After pre-setup.sh completes (002-prereq-setup), a human runs Claude Code and executes setup.md's command blocks sequentially: 6 manual marketplace adds (`anthropics/claude-plugins-official`, `jarrodwatts/claude-hud`, `kepano/obsidian-skills`, `DietrichGebert/ponytail`, `mvanhorn/last30days-skill`, `nextlevelbuilder/ui-ux-pro-max-skill`; a 7th, `zai-coding-plugins`, is auto-configured by the GLM helper), 8 plugin installs (7 manual + `glm-plan-usage` auto-configured, shown for reference), MCP server configuration (3 auto-configured by the GLM helper: web-reader/web-search-prime/zai-mcp-server; context7 plugin-provided; markitdown manual-required via `uv tool install`; tavily manual-optional), the RTK hook (`brew install rtk`, `rtk init -g`), the claude-hud statusline (in-Claude slash commands), and the gstack skill pack (`git clone` into `~/.claude/skills/gstack` + interactive `./setup`).

**Why this priority**: This is the agent environment's substance.

**Independent Test**: Execute the guide's Step 7 verification script (9 checks) on a provisioned machine.

**Acceptance Scenarios**:

1. **Given** all steps executed, **When** the Step 7 verification runs, **Then** plugin count ≥ 8, MCP count ≥ 5, PreToolUse hook present, rtk on PATH, statusLine present, gstack skills ≥ 30, markitdown-mcp on PATH, GLM env vars present, and both settings files valid JSON.
2. **Given** a human following Steps 2.2–2.7 without the GLM helper having run, **When** plugin count is checked, **Then** only 7 are enabled (the 8th depends on the helper — see Deviations 2).
3. **Given** tavily skipped, **When** MCP count is checked, **Then** 5 servers remain (tavily is optional by design).

### User Story 2 - Guide-as-contract boundary (Priority: P1)

setup.md declares itself an executable configuration document: pre-setup.sh MUST be run by the human outside Claude Code (interactive API key input); Claude Code executes setup.md's command blocks; all commands are claimed safe to re-run; troubleshooting (GLM key validation via curl, marketplace re-add, manual clone fallback, reset procedure) is explicitly NOT an execution step. The guide must not contradict the script: the tool list (git/jq/curl/bun/uv), macOS 13+ requirement, and the model-mapping/flag key names match pre-setup.sh exactly.

**Why this priority**: The doc/script boundary prevents double-configuration and credential exposure.

**Independent Test**: Cross-check setup.md's claims against pre-setup.sh anchors (done in 002's evidence); run the verification script.

**Acceptance Scenarios**:

1. **Given** setup.md, **When** read, **Then** it instructs Claude Code never to execute pre-setup.sh and to start only after it completed.
2. **Given** the guide's GLM claims, **When** compared with pre-setup.sh, **Then** tool lists and key names match; credentials attribution is correctly split (helper writes credentials; script writes model mappings/flags).

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: setup.md MUST document, as sequentially executable command blocks: 6 manual marketplace adds, 8 plugins (one install command each), MCP servers by source (3 helper-auto, 1 plugin-provided, markitdown manual via uv, tavily manual-optional), RTK hook install, claude-hud statusline slash commands, and the gstack skill pack clone+setup.
- **FR-002**: The Step 7 verification script MUST check the 9 points of User Story 1 with thresholds `MIN_PLUGIN_COUNT=8` and `MIN_MCP_COUNT=5`.
- **FR-003**: The guide MUST enforce the human/executable boundary: pre-setup.sh run manually by the human before Claude Code (interactive prompts), troubleshooting sections excluded from execution.
- **FR-004**: The guide's claims MUST stay consistent with pre-setup.sh: prerequisite tool list (`git jq curl bun uv`), macOS 13+, GLM env-var key names, and the settings.json keys checked by verification.
- **FR-005**: The GLM model-mapping values (`sonnet[1m]`, `glm-4.5-air`, `glm-5-turbo`, `glm-5.2`) and the four compatibility-flag values are documented by the script (002-prereq-setup FR-011); the guide documents the resulting environment without re-stating them as separate configuration steps.

### Key Entities

- **Marketplace/plugin/MCP registry**: the Claude Code installation state (~/.claude.json, plugin list) verified by the Step 7 script.
- **gstack skill pack**: cloned skill collection under `~/.claude/skills/gstack`, updated via `./setup -q` or `/gstack-upgrade`.

## Evidence & Traceability *(baseline verification anchors)*

Code anchors (`agent/claude/setup.md`): boundary header `:3-5, 9-14`, overview/idempotency `:23-42`, marketplaces `:74-115`, plugins `:119-186`, MCP `:190-254`, hooks `:258-292`, auxiliary tools `:296-335`, skills `:339-381`, verification `:385-513`, troubleshooting `:517-619`. Script-side counterparts: `agent/claude/pre-setup.sh:234` (tool list), `:299-322` (GLM helper), `:356-363` (model/flags).

Test anchors: none in-repo (documentation + external-tool configuration; verification is runtime). The setup-side test coverage for pre-setup.sh itself lives in 002-prereq-setup's evidence.

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **Plugin/MCP counts depend on external tools**: "8 plugins" holds only if the ZAI helper installed `glm-plan-usage`; "6 MCP servers" includes the optional tavily — hence the ≥8/≥5 verification thresholds rather than exact equality.
2. **setup.md slightly over-attributes GLM configuration to pre-setup.sh** (":14"): the script verifies credentials and writes model mappings/flags; credentials, the zai marketplace, and 3 GLM MCP servers come from the external `@z_ai/coding-helper`.
3. **Idempotency claim (:40-42) and RTK "60-90% token savings"** are external-tool claims with no repo evidence.
4. **Path convention inconsistency**: pre-setup.sh's usage header says `./claude/pre-setup.sh` while the file lives at `agent/claude/pre-setup.sh` (also flagged in 002).
5. **The verification script checks flag presence, not values** (`jq -e` truthiness; "0" is truthy) — exact flag values are guaranteed only by the script's write (002 FR-011).
6. **No in-repo tests** for setup.md — it is documentation; its consistency with the script is maintained by review, not CI.

## Assumptions

- Network access to github.com, claude.ai, and the GLM API during configuration.
- The guide is executed once per machine after pre-setup.sh; the reset procedure (troubleshooting) is destructive and documented as such.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: Executing setup.md's steps on a provisioned machine yields a Step 7 verification pass (≥8 plugins, ≥5 MCP servers, hook, rtk, statusline, ≥30 skills, markitdown-mcp, GLM env, valid JSON).
- **SC-002**: setup.md's prerequisite/tool/key claims stay in sync with pre-setup.sh (review check against 002's evidence anchors).
- **SC-003**: A new machine reaches a working Claude Code environment by pre-setup.sh + setup.md alone, with no undocumented manual steps.
