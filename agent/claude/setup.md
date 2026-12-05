# Claude Code Environment Setup Guide

> **For Human Readers**: This is a configuration guide for setting up Claude Code plugins, MCP servers, hooks, and auxiliary tools.
>
> **For Claude Code**: This is an executable configuration document. Please execute the command blocks in each Step sequentially. Refer to the Troubleshooting section if you encounter errors.

## Prerequisites

**IMPORTANT**: Run `agent/claude/pre-setup.sh` manually in your terminal BEFORE entering Claude Code. Claude Code MUST NOT execute this script — it requires interactive input (API key, plan selection) that only a human can provide.

It handles:
- System prerequisites check (macOS 13+, git, jq, curl, bun, uv)
- Claude CLI installation
- GLM API configuration (model mapping, env vars)

```bash
# Run this in your terminal, NOT inside Claude Code
./agent/claude/pre-setup.sh
```

After `pre-setup.sh` completes successfully, open Claude Code and follow Steps 1–7 below.

## Configuration Overview

This guide will configure the following components:

| Component               | Count | Purpose                                                             |
|-------------------------|-------|---------------------------------------------------------------------|
| **Plugin Marketplaces** | 7     | Official + community + GLM plugin sources                           |
| **Plugins**             | 8     | Quota tracking, docs, research, design, workflow, compression     |
| **MCP Servers**         | 6     | Vision, web search, documentation, document conversion            |
| **Hooks**               | 1     | Token optimization (RTK)                                            |
| **Auxiliary Tools**     | 2     | RTK (token savings), claude-hud (status bar)                        |
| **Skills**              | 30+   | gstack slash-command skills (QA, review, security, design)          |

## Execution Order

**Must execute in order, do not skip or reorder**

> **Idempotent**: All commands in this guide are safe to re-run.
> Plugin marketplace add, plugin install, and MCP add skip or overwrite
> existing entries without error.

**Claude Code starts here** — execute Steps 1–7 sequentially:

```
Step 1: Plugin Marketplaces    -> Add plugin sources
Step 2: Install Plugins        -> Install 8 plugins
Step 3: MCP Servers            -> Configure MCP servers
Step 4: Hooks                  -> Set up automation hooks
Step 5: Auxiliary Tools        -> Install auxiliary tools
Step 6: Skills                 -> Install gstack skill pack
Step 7: Verification           -> Verify all configurations
```

Appendix: Troubleshooting (reference only — not an execution step)

## Official Reference Resources

- **Claude Code**: https://docs.anthropic.com/en/docs/claude-code
- **Claude Plugins Official**: https://github.com/anthropics/claude-plugins-official
- **GLM API Documentation**: https://open.bigmodel.cn/dev/api
- **claude-hud**: https://github.com/jarrodwatts/claude-hud
- **RTK**: https://github.com/rtk-ai/rtk
- **Obsidian Skills**: https://github.com/kepano/obsidian-skills
- **Ponytail**: https://github.com/DietrichGebert/ponytail
- **UI/UX Pro Max**: https://github.com/nextlevelbuilder/ui-ux-pro-max-skill
- **superpowers**: https://github.com/obra/superpowers-marketplace
- **last30days**: https://github.com/mvanhorn/last30days-skill
- **gstack**: https://github.com/garrytan/gstack

---

## Step 1: Plugin Marketplaces

### Description

Claude Code supports a plugin system to extend functionality. This guide uses 7 plugin marketplaces (1 auto-configured by GLM helper, 6 added manually):

| Marketplace                 | Purpose              | Source                                                          |
|-----------------------------|----------------------|-----------------------------------------------------------------|
| **claude-plugins-official** | Official plugins     | [GitHub](https://github.com/anthropics/claude-plugins-official) |
| **zai-coding-plugins**      | GLM-specific plugins | Auto-configured by `@z_ai/coding-helper`                        |
| **claude-hud**              | Status bar display   | [GitHub](https://github.com/jarrodwatts/claude-hud)             |
| **obsidian-skills**         | Obsidian vault tools | [GitHub](https://github.com/kepano/obsidian-skills)             |
| **ponytail**                | YAGNI enforcement    | [GitHub](https://github.com/DietrichGebert/ponytail)             |
| **last30days-skill**        | Topic research       | [GitHub](https://github.com/mvanhorn/last30days-skill)          |
| **ui-ux-pro-max-skill**    | UI/UX design system  | [GitHub](https://github.com/nextlevelbuilder/ui-ux-pro-max-skill) |

### Add Plugin Marketplaces

```bash
# Add official plugin marketplace
claude plugin marketplace add anthropics/claude-plugins-official

# Add Claude HUD status bar
claude plugin marketplace add jarrodwatts/claude-hud

# Add Obsidian skills
claude plugin marketplace add kepano/obsidian-skills

# Add Ponytail YAGNI-enforcement plugin
claude plugin marketplace add DietrichGebert/ponytail

# Add last30days research skill
claude plugin marketplace add mvanhorn/last30days-skill

# Add UI/UX Pro Max design system
claude plugin marketplace add nextlevelbuilder/ui-ux-pro-max-skill

# Note: zai-coding-plugins is auto-configured by bunx @z_ai/coding-helper in pre-setup.sh

# Verify all marketplaces are added
claude plugin marketplace list
```

---

## Step 2: Install Plugins

### Description

Now install 8 plugins. Each plugin includes installation command and description.

### 2.1 GLM Plugin Marketplace (1 plugin)

> Auto-configured by `bunx @z_ai/coding-helper` in pre-setup.sh. Shown here for reference.

```bash
# glm-plan-usage - GLM Coding Plan usage query
claude plugin install glm-plan-usage@zai-coding-plugins
```

### 2.2 Official Plugin Marketplace (2 plugins)

```bash
# context7 - Document query
claude plugin install context7@claude-plugins-official

# superpowers - Core skill library (14 engineering workflow skills)
claude plugin install superpowers@claude-plugins-official
```

### 2.3 last30days Marketplace (1 plugin)

```bash
# last30days - Research topics across Reddit, X, YouTube, HN, Polymarket, GitHub etc.
claude plugin install last30days@last30days-skill
```

### 2.4 claude-hud Marketplace (1 plugin)

```bash
# claude-hud - Status bar display
claude plugin install claude-hud@claude-hud
```

### 2.5 Obsidian Skills Marketplace (1 plugin)

```bash
# obsidian - Obsidian vault skills (markdown, bases, canvas, CLI, defuddle)
claude plugin install obsidian@obsidian-skills
```

### 2.6 Ponytail Marketplace (1 plugin)

```bash
# ponytail - YAGNI-driven development (lazy senior dev mode)
claude plugin install ponytail@ponytail
```

### 2.7 UI/UX Pro Max Marketplace (1 plugin)

```bash
# ui-ux-pro-max - AI design intelligence (67 styles, 161 reasoning rules)
claude plugin install ui-ux-pro-max@ui-ux-pro-max-skill
```

### Verify All Plugins

```bash
# List all installed plugins
claude plugin list

# Should see 8 plugins
```

---

## Step 3: MCP Servers

### Description

MCP (Model Context Protocol) server configuration (6 total):

**Auto-configured MCP (via GLM configuration in pre-setup.sh):**
- `web-reader` - Web content reader
- `web-search-prime` - Web search
- `zai-mcp-server` - Multimodal content analysis (vision, OCR, video, etc.)

**Plugin auto-configured MCP:**
- `context7` - Library documentation query (via `context7` plugin)

**Independent configuration MCP (global):**
- `markitdown` - Document/file conversion to Markdown (PDF, DOCX, PPTX, XLSX, etc.)
- `tavily` - Advanced web search (optional)

### Configure tavily-search (Optional)

```bash
# 1. Obtain Tavily API Key
# Visit: https://tavily.com/
# Register account and get API Key

# 2. Add global MCP configuration
# Replace <YOUR_TAVILY_KEY> with your actual API key
TAVILY_KEY="<YOUR_TAVILY_KEY>"
claude mcp add --transport http --scope user tavily \
  "https://mcp.tavily.com/mcp/?tavilyApiKey=${TAVILY_KEY}"

# 3. Verify configuration
jq '.mcpServers | keys' ~/.claude.json
```

**Reference:** [Tavily Official Site](https://tavily.com/)

### Configure markitdown

```bash
# 1. Install markitdown CLI (standalone file conversion tool)
uv tool install markitdown

# 2. Install markitdown-mcp (MCP server for Claude Code)
uv tool install markitdown-mcp

# 3. Add global MCP configuration
claude mcp add --scope user markitdown markitdown-mcp

# 4. Verify
markitdown --version
claude mcp list | grep markitdown
```

**Reference:** [MarkItDown GitHub](https://github.com/microsoft/markitdown)

### Verify All MCP

```bash
# List all MCP servers
claude mcp list

# Verify GLM MCP configuration
jq '.mcpServers | keys' ~/.claude.json
```

---

## Step 4: Hooks

### Description

Hooks are Claude Code automation scripts:

| Hook    | Trigger           | Purpose                   | Source                                      |
|---------|-------------------|---------------------------|---------------------------------------------|
| **RTK** | PreToolUse (Bash) | Token optimization 60-90% | [rtk-ai/rtk](https://github.com/rtk-ai/rtk) |

### Install RTK

```bash
# Install RTK
brew install rtk

# Initialize RTK Hook (auto-configure to Claude Code)
rtk init -g

# Verify installation
rtk --version
rtk init --show
```

**RTK Features:**
- Automatically rewrites Bash commands to save tokens (60-90% savings)
- Intelligent filtering and compression of command output
- Supports git, gh, cargo, npm, docker, kubectl and other commands

### Verify Hooks

```bash
# Check hooks configuration
jq '.hooks' ~/.claude/settings.json
```

---

## Step 5: Auxiliary Tools

### Description

Auxiliary tools were installed in previous steps and only need verification and configuration:

- **claude-hud** - Installed in Step 2.4
- **RTK** - Installed in Step 4

### Configure claude-hud Statusline

Run the following slash commands inside Claude Code:

```
/claude-hud:setup

# Optional: Configure HUD display options
/claude-hud:configure
```

**HUD Display Content:**
- Project path, Git status
- Context usage, Token usage
- Tool activity, Agent status, Todo progress

### Verify All Tools

```bash
# 1. Verify claude-hud
claude plugin list | grep claude-hud
jq '.statusLine' ~/.claude/settings.json

# 2. Verify RTK
rtk --version
rtk init --show

# 3. Verify Plugin count
claude plugin list 2>/dev/null | grep -c '✔ enabled' || true
printf 'Expected: 8 plugins\n'
```

---

## Step 6: Skills

### Description

Skills are specialized Claude Code capabilities installed as SKILL.md
files in `~/.claude/skills/`.

| Skill Pack | Skills | Purpose                                                  | Source                                                     |
|------------|--------|----------------------------------------------------------|------------------------------------------------------------|
| **gstack** | 30+    | QA, code review, security audit, design review, shipping | [garrytan/gstack](https://github.com/garrytan/gstack)      |

### gstack

```bash
# Clone into Claude Code skills directory
git clone --single-branch --depth 1 \
  https://github.com/garrytan/gstack.git \
  ~/.claude/skills/gstack

# Build browser binary and register skills
cd ~/.claude/skills/gstack && ./setup
```

During setup, choose skill naming:
- **Short names** (recommended): `/qa`, `/ship`, `/review`
- **Namespaced**: `/gstack-qa`, `/gstack-ship`, `/gstack-review`

#### Verify

```bash
# Count installed skills
ls -d ~/.claude/skills/*/SKILL.md 2>/dev/null | wc -l

# Should show 30+ skills
```

#### Update

```bash
cd ~/.claude/skills/gstack && git pull && ./setup -q
```

Or use `/gstack-upgrade` inside Claude Code.

---

## Step 7: Verification

### Description

After completing all configurations, perform comprehensive verification.

### Complete Verification Script

```bash
#!/usr/bin/env bash
set -euo pipefail

readonly SCRIPT_NAME="Claude Code Environment Verification"
readonly MIN_PLUGIN_COUNT=8
readonly MIN_MCP_COUNT=5

# --- Logging ---
_pass() { printf '  ✓ %s\n' "$*"; }
_fail() { printf '  ✗ %s\n' "$*" >&2; }

printf '=========================================\n'
printf ' %s\n' "$SCRIPT_NAME"
printf '=========================================\n'

# 1. GLM Configuration Check
printf '\n[1/9] GLM Configuration Check\n'
if jq -e '.env.ANTHROPIC_BASE_URL' ~/.claude/settings.json >/dev/null 2>&1; then
  _pass "GLM API endpoint configured"
else
  _fail "GLM configuration missing"
fi
if jq -e '.env.CLAUDE_CODE_ATTRIBUTION_HEADER' ~/.claude/settings.json >/dev/null 2>&1; then
  _pass "Attribution header disabled"
else
  _fail "CLAUDE_CODE_ATTRIBUTION_HEADER not set (add \"CLAUDE_CODE_ATTRIBUTION_HEADER\": \"0\" to env)"
fi

# 2. Plugin Count Check
printf '\n[2/9] Plugin Count Check\n'
if command -v claude >/dev/null 2>&1; then
  PLUGIN_COUNT="$(claude plugin list 2>/dev/null | grep -c '✔ enabled' || true)"
  if (( PLUGIN_COUNT >= MIN_PLUGIN_COUNT )); then
    _pass "Plugin count: $PLUGIN_COUNT"
  else
    _fail "Low plugin count: $PLUGIN_COUNT (expected >= $MIN_PLUGIN_COUNT)"
  fi
else
  _fail "claude CLI not in PATH"
fi

# 3. MCP Check
printf '\n[3/9] MCP Check\n'
if [[ -f ~/.claude.json ]]; then
  MCP_COUNT="$(jq '.mcpServers | length' ~/.claude.json 2>/dev/null || true)"
  if (( MCP_COUNT >= MIN_MCP_COUNT )); then
    _pass "MCP count: $MCP_COUNT"
  else
    _fail "Low MCP count: $MCP_COUNT (expected >= $MIN_MCP_COUNT)"
  fi
else
  _fail "~/.claude.json not found"
fi

# 4. Hooks Check
printf '\n[4/9] Hooks Check\n'
if jq -e '.hooks.PreToolUse' ~/.claude/settings.json >/dev/null 2>&1; then
  _pass "Hooks configured"
else
  _fail "Hooks not configured"
fi

# 5. RTK Check
printf '\n[5/9] RTK Check\n'
if command -v rtk >/dev/null 2>&1; then
  _pass "RTK installed: $(rtk --version 2>&1 | head -1)"
else
  _fail "RTK not installed"
fi

# 6. claude-hud Check
printf '\n[6/9] claude-hud Check\n'
if jq -e '.statusLine' ~/.claude/settings.json >/dev/null 2>&1; then
  _pass "claude-hud configured"
else
  _fail "claude-hud not configured (run /claude-hud:setup)"
fi

# 7. gstack Skills Check
printf '\n[7/9] gstack Skills Check\n'
if [[ -d ~/.claude/skills/gstack ]]; then
  SKILL_COUNT="$(ls -d ~/.claude/skills/*/SKILL.md 2>/dev/null | wc -l | tr -d ' ')"
  _pass "gstack installed: $SKILL_COUNT skills"
else
  _fail "gstack not installed (see Step 6)"
fi

# 8. MarkItDown Check
printf '\n[8/9] MarkItDown Check\n'
if command -v markitdown-mcp >/dev/null 2>&1; then
  _pass "markitdown-mcp installed"
else
  _fail "markitdown-mcp not installed (run: uv tool install markitdown-mcp)"
fi

# 9. Configuration File Format Check
printf '\n[9/9] Configuration File Format Check\n'
if jq empty ~/.claude/settings.json 2>/dev/null; then
  _pass "settings.json OK"
else
  _fail "settings.json INVALID"
fi
if jq empty ~/.claude.json 2>/dev/null; then
  _pass ".claude.json OK"
else
  _fail ".claude.json INVALID"
fi

printf '\n=========================================\n'
printf ' Verification Complete\n'
printf '=========================================\n'
```

**Save and Execute:**

```bash
pbpaste > /tmp/verify-claude-env.sh
chmod +x /tmp/verify-claude-env.sh
/tmp/verify-claude-env.sh
```

---

## Appendix: Troubleshooting

### GLM Configuration Issues

**Problem: Invalid GLM API Key**
```bash
# Diagnose: replace <YOUR_API_KEY> with your actual key
GLM_KEY="<YOUR_API_KEY>"
curl -H "Authorization: Bearer ${GLM_KEY}" https://open.bigmodel.cn/api/anthropic

# Solution
# Re-run agent/claude/pre-setup.sh
./agent/claude/pre-setup.sh
```

### Plugin Issues

**Problem: Plugin Installation Failed**
```bash
# Check if marketplace is added
claude plugin marketplace list

# Re-add marketplace
claude plugin marketplace add anthropics/claude-plugins-official

# Manually clone marketplace (if re-add fails)
if [[ -d ~/.claude/plugins/marketplaces ]]; then
  cd ~/.claude/plugins/marketplaces
  git clone https://github.com/anthropics/claude-plugins-official.git
else
  printf 'error: directory not found: ~/.claude/plugins/marketplaces\n' >&2
fi
```

**Problem: Plugin Not Loading**
```bash
# Restart Claude Code
# Ctrl+C to exit, then run claude again

# Reinstall Plugin
claude plugin install plugin-name@marketplace
```

### MCP Issues

**Problem: MCP Servers Not Showing**
```bash
# List MCP servers
claude mcp list

# Check configuration
jq '.mcpServers' ~/.claude.json

# Restart Claude Code
```

### Hooks Issues

**Problem: Hooks Not Working**
```bash
# Check configuration
jq '.hooks' ~/.claude/settings.json

# Check RTK
rtk --version
rtk init --show
```

### Network Issues

**Problem: Cannot Access GitHub**
```bash
# Check network connectivity
curl -I https://github.com

# Set proxy (if needed)
export HTTPS_PROXY="http://proxy.company.com:port"
```

### Complete Reset

**Problem: All Configuration Failed**

> **Warning**: This deletes ALL Claude Code data — CLI binary, plugins, MCP servers, hooks, skills (including gstack), and settings. You must re-run `pre-setup.sh` and all setup steps from scratch.

```bash
# 1. Backup important files (if still readable)
if [[ -f ~/.claude/settings.json ]]; then
  cp ~/.claude/settings.json ~/settings.json.backup
fi
if [[ -f ~/.claude.json ]]; then
  cp ~/.claude.json ~/claude.json.backup
fi

# 2. Delete all Claude Code data (CLI + config + plugins)
rm -rf ~/.claude/
rm -rf ~/.config/rtk/

# 3. Reinstall CLI + GLM config
./agent/claude/pre-setup.sh

# 4. Re-apply all setup steps (from Step 1)
```

---

**Configuration Complete!**

Your Claude Code environment is now fully configured with:
- GLM model configuration
- 8 plugins
- 6 MCP servers
- RTK token optimization
- claude-hud status bar
- 30+ gstack skills

Enjoy using Claude Code!

---

# Appendix: GLM API Configuration (moved from CLAUDE.md, 2026-12-05)

This environment uses Zhipu GLM API instead of Anthropic. The following env vars in `~/.claude/settings.json` are critical for GLM compatibility — do NOT remove:
- `ENABLE_TOOL_SEARCH: "0"` — prevents tool search conflicts
- `CLAUDE_CODE_DISABLE_EXPERIMENTAL_BETAS: "1"` — prevents unsupported API calls
- `CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC: "1"` — stops Anthropic telemetry
- `CLAUDE_CODE_ATTRIBUTION_HEADER: "0"` — disables attribution header for GLM API compatibility

Model mapping (as written by `agent/claude/pre-setup.sh:356-363`): model `sonnet[1m]`, Haiku → glm-4.5-air, Sonnet → glm-5-turbo, Opus → glm-5.2.

---

# Appendix: Skill Routing (moved from CLAUDE.md, 2026-12-05)

When the user's request matches an available skill, invoke it via the Skill tool. The
skill has multi-step workflows, checklists, and quality gates that produce better
results than an ad-hoc answer. When in doubt, invoke the skill. A false positive is
cheaper than a false negative.

Key routing rules:
- Product ideas, "is this worth building", brainstorming → invoke /office-hours
- Strategy, scope, "think bigger", "what should we build" → invoke /plan-ceo-review
- Architecture, "does this design make sense" → invoke /plan-eng-review
- Design system, brand, "how should this look" → invoke /design-consultation
- Design review of a plan → invoke /plan-design-review
- Developer experience of a plan → invoke /plan-devex-review
- "Review everything", full review pipeline → invoke /autoplan
- Bugs, errors, "why is this broken", "wtf", "this doesn't work" → invoke /investigate
- Test the site, find bugs, "does this work" → invoke /qa (or /qa-only for report only)
- Code review, check the diff, "look at my changes" → invoke /review
- Visual polish, design audit, "this looks off" → invoke /design-review
- Developer experience audit, try onboarding → invoke /devex-review
- Ship, deploy, create a PR, "send it" → invoke /ship
- Merge + deploy + verify → invoke /land-and-deploy
- Configure deployment → invoke /setup-deploy
- Post-deploy monitoring → invoke /canary
- Update docs after shipping → invoke /document-release
- Weekly retro, "how'd we do" → invoke /retro
- Second opinion, codex review → invoke /codex
- Safety mode, careful mode, lock it down → invoke /careful or /guard
- Restrict edits to a directory → invoke /freeze or /unfreeze
- Upgrade gstack → invoke /gstack-upgrade
- Save progress, "save my work" → invoke /context-save
- Resume, restore, "where was I" → invoke /context-restore
- Security audit, OWASP, "is this secure" → invoke /cso
- Make a PDF, document, publication → invoke /make-pdf
- Launch real browser for QA → invoke /open-gstack-browser
- Import cookies for authenticated testing → invoke /setup-browser-cookies
- Performance regression, page speed, benchmarks → invoke /benchmark
- Review what gstack has learned → invoke /learn
- Tune question sensitivity → invoke /plan-tune
- Code quality dashboard → invoke /health
