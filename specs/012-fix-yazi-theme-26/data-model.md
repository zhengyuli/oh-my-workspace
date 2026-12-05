# Data Model: Fix Yazi Theme on 26.x

## Entities

### FlavorMode (edited)

| Field | Before | After |
|---|---|---|
| dark | `"catppuccin-mocha"` | `"catppuccin-mocha"` (unchanged) |
| light | unset → default palette on light detection | `"catppuccin-mocha"` |

### HelpSection (edited)

| Key | Before | After |
|---|---|---|
| on | `{ fg = "#94e2d5" }` | removed |
| run | `{ fg = "#f5c2e7" }` | removed |
| footer | `{ fg = "#313244", bg = "#cdd6f4" }` | removed (no counterpart) |
| chord | absent | `{ fg = "#94e2d5" }` (ex-on) |
| action | absent | `{ fg = "#f5c2e7" }` (ex-run) |
| hovered | `{ reversed = true, bold = true }` | unchanged |

## Validation Rules

- theme.toml parses (existing test) and `[flavor]` has exactly dark+light set.
- flavor.toml parses; `[help]` keys ⊆ {action, border, chord, hovered}.
- Full bats suite green; hook re-run does not revert (already-exists skip).
