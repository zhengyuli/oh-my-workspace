# Data Model: Fix Editor State Files

## Entities

### StateFile (split)

| Field | nvim | plain vim |
|---|---|---|
| path | `$XDG_STATE_HOME/vim/viminfo` (unchanged) | `$XDG_STATE_HOME/vim/viminfo.vim` (new) |
| format | msgpack shada | plain-text viminfo |
| set via | explicit `shadafile` under `has('nvim')` | `viminfofile` in the else-branch |
| pre-fix content | live shada data (preserved byte-for-byte) | none (never persisted) |
| created | already exists | on first write |

### StateDir (unchanged)

- `$XDG_STATE_HOME/vim/`, `${XDG_STATE_HOME:-$HOME/.local/state}` fallback, mkdir-on-demand loop untouched.

## Validation Rules

- Post-fix headless vim with binary content pre-seeded at the nvim path: exit 0, no E575/E136 in log.
- nvim path pre/post-fix identical: same filename, same content, no rename (checked by inspection + test isolation).
- Test suite green (341 baseline; the strengthened vim test is the only behavioral change).
- Docs: 004 Deviations 2 annotated; vimrc header State comment names both files.
