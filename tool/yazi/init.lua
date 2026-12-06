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
--   - toggle-pane:   Toggle preview pane (key binding)
--   - zoom:          Zoom preview pane (key binding)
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
