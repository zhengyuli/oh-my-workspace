# Lua Conventions

Editing guidance for the Lua in this repository. Lua appears in two
contexts — a standalone file (`tool/yazi/init.lua`) and embedded blocks
inside other formats — and each has its own section below.

## Scope

Applies to `tool/yazi/init.lua` and every `lua << EOF` block inside
`editor/vim/vimrc`.

## File Header

Standalone Lua files carry the standard repo header — mode line,
Time-stamp, Level-0 delimiter block:

```lua
-- init.lua -*- mode: lua; -*-
-- Time-stamp: <2026-12-05 00:00:00 Friday by zhengyu.li>
--
-- =============================================================================
-- Title - Brief description
-- =============================================================================
```

Embedded `lua << EOF` blocks skip the header — the host file owns it;
open the block with a Vim script comment above explaining what and why.

## Delimiter Hierarchy

Use the repo's comment-delimiter hierarchy with Lua comment syntax:

```lua
-- -----------------------------------------------------------------------------
-- Setup Order
-- -----------------------------------------------------------------------------

-- --- Naming ---
local function omw_helper() end
```

One blank line before the Level-1 opening delimiter, one after the
closing delimiter; two or more consecutive blank lines are prohibited;
no trailing whitespace.

## Indentation

2 spaces. No tabs.

## Line Length

120 characters soft limit. URLs and long string literals that cannot be
wrapped are exempt.

## Comments

`--` comments, explain WHY not WHAT, on their own line. No trailing
comments after statements.

## Naming

snake_case for variables and functions. Prefer `local`; avoid leaking
into globals. A global is only allowed when a mapping or autocmd must
resolve it by name (Neovim embedded blocks): prefix it with the file's
namespace using Lua-legal identifiers — `_G.omw_*` or
`_G.vimrc_*` — never an unprefixed `_G` name. (Vim script's `#`
separator is invalid in Lua identifiers; use underscores.)

## Requires

`require` calls in dependency order. In embedded blocks, keep the
require adjacent to the code that uses it. In standalone files, either
hoist all requires to the top, or — when each require is paired 1:1
with its setup call (the yazi init.lua pattern) — colocate the require
with its section; do not mix both styles in one file.

## Error Handling

Wrap uncertain or optional dependencies in `pcall` — a failed optional
dependency must degrade, never abort the host config:

```lua
local ok, _ = pcall(require, "optional_module")
```

Never swallow errors silently: pair `pcall` with a fallback or a
deliberate no-op comment explaining why silence is correct.

## Strings and Tables

Double quotes for strings (matches the Neovim/Yazi ecosystem). Trailing
commas are allowed in multiline tables (Lua permits them; they keep
diffs clean). Single-line tables stay on one line.

## Anti-Patterns

### Don't: Unprefixed Globals

```lua
-- WRONG — resolvable from anywhere, collides with plugins
function telescope_live_grep_word() end

-- CORRECT — namespaced under the file's prefix
function _G.vimrc_telescope_live_grep_word() end
```

### Don't: End-of-Line Comments

```lua
-- WRONG
local ratio = {1, 3, 4}  -- preview widest

-- CORRECT
-- Preview widest
local ratio = {1, 3, 4}
```

### Don't: Silent pcall

```lua
-- WRONG — failure invisible, debugging becomes guesswork
pcall(require, "optional_module")

-- CORRECT — degrade deliberately, with a comment saying why
local ok, _ = pcall(require, "optional_module")
if not ok then
  return  -- optional dependency; the config works without it
end
```

## Yazi init.lua

Setup calls run in registration order — plugin behaviors depend on it.
Keep the order stable and comment each setup with its purpose.

Plugin options use named keys with plain values, ordered as the plugin's
documentation lists them; pin plugin versions in `package.toml`
(ya-generated, untracked), never in this file.

Plugin theming (styles/signs) belongs in `theme.toml` — e.g. git.yazi's
`[git]` section is the plugin-documented place, and the flavor does not
define it. Keep all yazi colors out of `init.lua`: this file wires
plugins, `theme.toml` paints them.

## Embedded Lua in vimrc

Embedded blocks exist for APIs Vim script cannot express: treesitter
language registration, `vim.treesitter.start()` autocmds, telescope
live-grep callbacks. Do not move Vim-script-expressible logic into Lua —
the Vim half of the file must stay loadable by plain Vim.

Highlights set from Lua use `vim.api.nvim_set_hl` and must mirror the
hand-rolled Dracula palette in the `hi` section — one palette, two
syntaxes; change both sides together.

Keep blocks short and single-purpose: one `lua << EOF` block per
concern.

## Security

Never hardcode tokens or keys in Lua — read them from the environment
(`os.getenv`) or the machine-local layers (`99-local.zsh`,
`config.local`). Theme color constants are not secrets.

## References

1. [Lua 5.1 Manual](https://www.lua.org/manual/5.1/) (LuaJIT baseline)
2. [Neovim Lua Guide](https://neovim.io/doc/user/lua-guide.html)
3. [Yazi Plugin Docs](https://yazi-rs.github.io/docs/plugins/overview/)

## Validation

Standalone files: `tests/config-validation.bats` loads yazi's config
through the editor tests. Embedded blocks: the headless nvim load test
in the same file exercises the Lua blocks — a Lua error aborts nvim and
fails the test.
