# Feature Specification: High-Value Yazi Plugins (019)

**Branch**: `019-yazi-plugins-high-value` | **Created**: 2026-12-07
**Status**: Planned
**Input**: User request to adopt high-value plugins from the official 21-plugin list (yazi-rs/plugins main), cross-checked against community recommendations. Selected after conflict/dependency analysis: smart-paste, jump-to-char, mime-ext. Deferred: diff/chmod/mactag/vcs-files/compress (usage-dependent), mount/rclone/piper/term-cwd/no-status/types/visual-pivot (low value for this repo).

## User Story — Plugin QoL upgrades with zero lost functionality (P1)

Three official plugins (all MIT, no external deps; `ya pkg add` pins the latest rev per package — the existing five are at their latest from 012):

1. **smart-paste** — `p` pastes into the hovered directory (CWD fallback when hovering a file). Direct upgrade of the mark/copy flow adopted in 015; verified binding from vendored README: `on = "p" run = "plugin smart-paste"`.
2. **jump-to-char** — vim-style `f<char>` jump to the first file starting with that char. Verified binding: `on = "f" run = "plugin jump-to-char"`. **Deliberate trade**: replaces the default filter on `f` — no functionality lost because `F` (smart-filter, bound since 015) is the stronger filtering path. Documented in the keymap comment.
3. **mime-ext** — extension-database MIME provider (faster previews than `file(1)`). Verified setup from vendored README: init.lua `require("mime-ext"):setup()` with `fallback_file1 = true` — unknown types fall back to the preset `file(1)` path, preserving accuracy for unknown extensions while speeding up known ones.

## Requirements
- FR-001: setup.sh `_YAZI_PACKAGES` gains the three plugins; `ya pkg add` vendors them at the latest rev (untracked, ya-generated per 005 design).
- FR-002: keymap.toml gains the two verified bindings; the f-replaces-filter trade is documented in a comment.
- FR-003: init.lua gains the mime-ext setup with `fallback_file1 = true` and a why-comment; the header plugin list comment updated (8 plugins).
- FR-004: No other behavior changes; existing tests untouched.

## Deviations
- Deliberate key trade: lowercase `f` no longer runs the default filter (smart-filter on `F` remains the filtering path). Recorded for the help-menu reader.
- Vendored plugin dirs and package.toml remain untracked (005 design, unchanged).

## Success Criteria
- SC-001: setup.bats 80/80 + config-validation 28/28 green.
- SC-002: `ya pkg` listing shows 8 plugins; `?` help shows the three new descs.
- SC-003: User visual: `f<char>` jumps, `p` pastes into hovered dir, previews feel faster.
