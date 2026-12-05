# Data Model: Fix Rules Best Practices

## Changes

| Target | Before | After |
|---|---|---|
| starship.toml:56 | `format` inside `[time]` scope | root-level `format` (same value), before first table |
| yazi theme.toml:47-50 | aligned `chord   =` / `action  =` | single-space `=` |
| defaults.sh:199 | `(( macos_major < 14 ))` | named constant (e.g. `SCREEN_PASSWORD_MIN_MAJOR=14`) near the other readonlys |
| bash.md + zsh.md anti-short-circuit | blanket ban on standalone `||` | ban + set -e exception (`\|\| rc=$?`, `\|\| true`, `\|\| fallback` in assignments) |
| elisp.md :custom vs setq | setq-inside-:config mandate | setopt/:custom for defcustoms; setq for plain defvar/options |
| vimrc.md has() | "not version numbers" | feature tests preferred; version-prefixed has() sanctioned for API gating |
| vimrc.md scope | "Vim only; Neovim out of scope" | + Neovim section: `_G.` prefixed Lua functions, `set nomodeline` security, nocompatible-via-VIMINIT note |
| toml.md trailing commas | "TOML does not support trailing commas" | arrays: allowed (TOML 1.0); inline tables: prohibited |
| yaml.md lazygit example | pre-v0.56 `git.paging.pager` object | `pagers` list schema |

## Validation Rules

- tomllib root keys contain `format`; style gate green; bats green; grep: no superseded wording in the five rule files.
