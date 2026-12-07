-- init.lua -*- mode: lua; -*-
-- Time-stamp: <2026-03-25 00:00:00 Tue by zhengyu.li>
-- =============================================================================
-- Yazi - Initialization Script
--
-- Usage:    Automatically loaded by yazi on startup
--
-- Plugins (installed via ya pkg):
--   - full-border:   Complete frame around all panels
--   - git:           Git status indicators
--   - smart-enter:   Enter directory or open file (key binding)
--   - smart-filter:  Interactive filtering (key binding)
--   - smart-paste:   Paste into the hovered directory (key binding)
--   - jump-to-char:  Vim-style f<char> jump (key binding)
--   - mime-ext:      Fast extension-based MIME detection
--   - toggle-pane:   Toggle preview pane (key binding)
--
-- References:
--   1. https://yazi-rs.github.io/docs/configuration/init/
--   2. https://yazi-rs.github.io/docs/tips/
-- =============================================================================

-- -----------------------------------------------------------------------------
-- UI Plugins
-- -----------------------------------------------------------------------------

-- Enable full border plugin for complete frame around all panels
require("full-border"):setup()

-- -----------------------------------------------------------------------------
-- Git Plugin
-- -----------------------------------------------------------------------------

-- Git status styles/signs live in theme.toml's [git] section (the
-- plugin-documented place); this file only wires the plugin.
require("git"):setup {
	order = 1500,
}

-- -----------------------------------------------------------------------------
-- MIME Provider
-- -----------------------------------------------------------------------------

-- Fast MIME detection via extension database (replaces the preset file(1)
-- fetcher). Requires BOTH setup calls: mime-ext swaps the fetchers, and
-- mime-ext.local configures the database. fallback_file1 preserves accuracy:
-- types missing from the extension database fall back to the preset file(1)
-- provider (vendored source verified — the README's options belong to the
-- mime-ext.local entry point, not mime-ext:setup).
require("mime-ext"):setup()
require("mime-ext.local"):setup {
	fallback_file1 = true,
}
