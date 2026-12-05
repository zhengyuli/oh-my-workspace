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

## Indentation

2 spaces. No tabs.

## Naming

snake_case for variables and functions. Prefer `local`; avoid leaking
into globals. A global is only allowed when a mapping or autocmd must
resolve it by name (Neovim embedded blocks): prefix it with the file's
namespace — `_G.omw_*` or `_G.vimrc#*` — never an unprefixed `_G` name.

## Requires

`require` calls at the top of the file (or the top of the block), in
dependency order. In embedded blocks, keep the require adjacent to the
code that uses it.

## Error Handling

Wrap uncertain or optional dependencies in `pcall` — a failed optional
dependency must degrade, never abort the host config:

```lua
local ok, _ = pcall(require, "optional_module")
```

Never swallow errors silently: pair `pcall` with a fallback or a
deliberate no-op comment explaining why silence is correct.

## Comments

`--` comments, explain WHY not WHAT, on their own line. No trailing
comments after statements.

## Strings and Tables

Double quotes for strings (matches the Neovim/Yazi ecosystem). Trailing
commas are allowed in multiline tables (Lua permits them; they keep
diffs clean). Single-line tables stay on one line.

## Blank Lines

One blank line between logical steps; never two consecutive blank
lines; no trailing whitespace.

## Yazi init.lua

Setup calls run in registration order — plugin behaviors depend on it.
Keep the order stable and comment each setup with its purpose.

Plugin options use named keys with plain values, ordered as the plugin's
documentation lists them; pin plugin versions in `package.toml`
(ya-generated, untracked), never in this file.

Git status colors are theme constants (catppuccin) — when changing
theme, update `init.lua` and `theme.toml` together; they are one visual
system split across two files.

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

## Validation

Standalone files: `tests/config-validation.bats` loads yazi's config
through the editor tests. Embedded blocks: the headless nvim load test
in the same file exercises the Lua blocks — a Lua error aborts nvim and
fails the test.
