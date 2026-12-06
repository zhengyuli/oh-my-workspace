# Feature Specification: Yazi Git Icons + Brewfile Convergence (018)

**Branch**: `018-yazi-git-icons` | **Created**: 2026-12-06
**Status**: Implemented
**Input**: User report — yazi git linemode icons looked odd after the yazi 26 upgrade. Root cause: init.lua's git block used keys from the pre-split schema (`modified`/`modified_sign` etc.); the v97fc4fe plugin reads `unstaged`/`staged`/`unknown`/`clean` instead, so our letter signs never applied and plugin-default glyphs mixed with two live overrides (`?`, `!`).

## User Story — Consistent Nerd Font git signs from the plugin-documented config place (P1)
Git status styles/signs move to theme.toml's `[git]` section (the plugin-documented place; the flavor does not define `[git]`): 8 catppuccin styles + 8 Nerd Font signs (⭘ ignored, ? untracked, 󰦒 unstaged, ✔ staged, ✚ added, ✖ deleted); clean/clean_sign deliberately omitted (clean files show no marker). init.lua only wires the plugin. Verified against the vendored plugin source (main.lua theme()) and the upstream README for rev 97fc4fe.
**Reversal (user decision, same day)**: imagemagick removed from the Brewfile and the zoom.yazi plugin deleted entirely (Brewfile, keymap +/− bindings, init.lua plugin list, setup.sh `_YAZI_PACKAGES`, vendored dir, package.toml) — yazi's built-in preview adapters cover image viewing, and the user does not use the zoom feature, so the heavy source-build dependency chain (llvm/rust were required to build from source) was not justified.

Also: the yazi trio's Level-1 delimiter sandwiches completed (opening delimiters were genuinely missing — 016's structural check only looked forward from delimiters and missed this form); Brewfile gains imagemagick (zoom.yazi hard dependency, verified in the vendored plugin source) and utftex moves to Document Tools.

## Requirements
- FR-001: theme.toml `[git]` carries the 16 plugin-documented keys (styles + signs); verified by the TOML tests.
- FR-002: init.lua contains no `th.git` assignments.
- FR-003: yazi.toml/keymap.toml/theme.toml titles all have the three-line delimiter sandwich.
- FR-004: Brewfile: imagemagick under the yazi subsection; utftex under Document Tools.

## Deviations
- 016's commit message claimed the delimiter sandwiches were completed — the structural check only looked forward from delimiter lines and missed the two-line title form. Corrected here; the checker lesson recorded.

## Success Criteria
- SC-001: config-validation 28/28 with `[git]` present.
- SC-002: User visual confirmation of the new signs in the terminal (pending — font-dependent).
