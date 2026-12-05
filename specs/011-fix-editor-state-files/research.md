# Research: Fix Editor State Files

## R1: Does nvim honor an explicit `shadafile` setting?

**Decision**: Yes — pin nvim's shada path explicitly.

**Rationale**: Verified headless: `let &shadafile="/tmp/r1-shada"` is reflected in `vim.o.shadafile` (nvim reads the assignment directly, no aliasing surprise). Pinning is required because dropping the current `viminfofile` assignment would revert nvim to its default `~/.local/state/nvim/shada/main.shada`, orphaning the live data at `state/vim/viminfo` (history loss — forbidden by spec FR-001).

**Alternatives considered**: rely on nvim defaults + one-time manual copy — violates the no-migration requirement and risks a stale copy.

## R2: Reproduction of the defect (red baseline for the test)

**Decision**: The strengthened vim test pre-seeds binary (msgpack-shaped) content at the shared path inside the hermetic state tree.

**Rationale**: Verified pre-fix: with `\001\317...generator nvim...` bytes at `$XDG_STATE_HOME/vim/viminfo`, headless vim exits 1 with E575 ×2. Post-fix (vim reads its own `viminfo.vim` sibling) the same run must exit 0. This gives a genuine red→green flip rather than a test that was green for the wrong reason.

**Alternatives considered**: asserting only exit 0 without seeding (the current 010 test) — it passes both pre- and post-fix on clean trees, so it never exercises the defect.

## R3: vim's new state filename

**Decision**: `$XDG_STATE_HOME/vim/viminfo.vim`.

**Rationale**: `viminfo` is taken by nvim's data (FR-001 forbids moving it); the `.vim` suffix marks the plain-text vim-editor file unambiguously inside the shared `state/vim/` directory. vim has no persisted state today (every prior write attempt failed), so an empty start loses nothing.

**Alternatives considered**: renaming nvim's file to `shada` with a one-time `mv` — clean names but a data-moving migration the spec forbids; rejected for cosmetic gain only.

## R4: Where the split lives in vimrc

**Decision**: Replace the single unconditional `let &viminfofile` (vimrc:66) with a `has('nvim')` branch; update the file-header State comment that documents the (now single) path.

**Rationale**: One block, one concern, matches the existing `has('nvim')` guard idiom (010's treesitter guard). The dir-creation loop and `$XDG_STATE_HOME` fallback above it are unchanged.

## R5: Doc/spec annotation targets

**Decision**: `specs/004-editors/spec.md` Deviations 2 → append "**Resolved by 011**"; vimrc header's XDG comment lines updated to the two-file layout. README needs no change (does not document editor state paths).

**Rationale**: Keeps the baseline record accurate per the established convention (001/003/004/005 pattern from 010).
