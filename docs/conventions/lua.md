-- lua.md -*- mode: lua; -*-
-- Time-stamp: <2026-12-05 00:00:00 Friday by zhengyu.li>
--
-- =============================================================================
-- Lua Conventions - Lua in this repository (yazi init.lua + vimrc Lua blocks)
--
-- Author: zhengyu li <lizhengyu419@outlook.com>
-- Keywords: lua, yazi, neovim, conventions
-- Dependencies: Lua 5.1+ (LuaJIT), Neovim 0.11+ (embedded blocks)
--
-- Copyright (C) 2026 zhengyu li
--
-- History:
--   2026-12-05 00:00 zhengyu li <lizhengyu419@outlook.com> created.
--
-- Commentary:
--   This file is editing guidance for LLMs and humans. Lua appears in two
--   places here: `tool/yazi/init.lua` (a standalone file) and `lua << EOF`
--   blocks inside `editor/vim/vimrc` (embedded in Vim script). Follow the
--   shared rules below, then the per-context section.
-- =============================================================================

-- -----------------------------------------------------------------------------
-- Shared Rules
-- -----------------------------------------------------------------------------

-- --- Header ---
-- Standalone Lua files (e.g. yazi init.lua) carry the standard repo header:
-- mode line, Time-stamp, Level-0 delimiter block. Embedded `lua << EOF`
-- blocks inside other formats skip the header — the host file owns it.

-- --- Indentation ---
-- 2 spaces. No tabs.

-- --- Naming ---
-- snake_case for variables and functions.
-- Locals: `local`. Avoid leaking into globals.
-- A global is only allowed when a mapping/autocmd must resolve it by name
-- (Neovim embedded blocks): prefix it with the file's namespace —
--   _G.omw_*  or  _G.vimrc#*  — never an unprefixed _G name.

-- --- Requires ---
-- `require` calls at the top of the file (or the top of the block),
-- in dependency order. In embedded blocks, require inside the block's
-- scope and keep it adjacent to the code that uses it.

-- --- Error Handling ---
-- Wrap uncertain or optional dependencies in pcall — a failed optional
-- dependency must degrade, never abort the host config:
--
--   local ok, _ = pcall(require, "optional_module")
--
-- Never swallow errors silently: pair pcall with a fallback or a
-- deliberate no-op comment explaining why silence is correct.

-- --- Comments ---
-- `--` comments, explain WHY not WHAT, on their own line. No trailing
-- comments after statements.

-- --- Strings & Tables ---
-- Double quotes for strings (matches the Neovim/Yazi ecosystem).
-- Trailing commas allowed in multiline tables (Lua permits them; they
-- make diffs cleaner). Single-line tables stay on one line.

-- --- Blank Lines ---
-- One blank line between logical steps; never two consecutive blank
-- lines; no trailing whitespace.

-- -----------------------------------------------------------------------------
-- Yazi init.lua (tool/yazi/init.lua)
-- -----------------------------------------------------------------------------

-- Setup calls run in registration order — plugin behaviors depend on it.
-- Keep the order stable and comment each setup with its purpose.

-- Plugin options use named keys with plain values; keep the key order
-- matching the plugin's documentation, and pin plugin versions in
-- package.toml (ya-generated, untracked) rather than in this file.

-- Git status colors are theme constants (catppuccin) — when changing
-- theme, update init.lua and theme.toml together; they are one visual
-- system split across two files.

-- -----------------------------------------------------------------------------
-- Embedded Lua in vimrc (editor/vim/vimrc)
-- -----------------------------------------------------------------------------

-- Embedded blocks exist for APIs Vim script cannot express: treesitter
-- language registration, `vim.treesitter.start()` autocmds, telescope
-- live-grep callbacks. Do not move Vim-script-expressible logic into Lua
-- — the Vim half of the file must stay loadable by plain Vim.

-- Highlights set from Lua use `vim.api.nvim_set_hl` and must mirror the
-- hand-rolled Dracula palette in the `hi` section — one palette, two
-- syntaxes; change both sides together.

-- Keep blocks short and single-purpose: one `lua << EOF` block per
-- concern, with a Vim script comment above explaining what and why.

-- -----------------------------------------------------------------------------
-- Validation
-- -----------------------------------------------------------------------------

-- Standalone files: the BATS suite loads yazi's config via the editor
-- tests (tests/config-validation.bats).
-- Embedded blocks: the headless nvim load test (same file) exercises the
-- Lua blocks; a Lua error aborts nvim and fails the test.

-- lua.md ends here
