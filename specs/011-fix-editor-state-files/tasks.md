# Tasks: Fix Editor State Files

**Branch**: `011-fix-editor-state-files` | **Spec**: [spec.md](./spec.md) | **Plan**: [plan.md](./plan.md)

**Tests**: included — TDD ordering (red test first per research R2, then the fix turns it green).

## Phase 1: Setup

- [X] T001 Verify baseline: `bats tests/` green (341 expected) before any change

## Phase 2: User Story 1 — Plain vim starts clean and persists history (P1)

**Goal**: vim no longer reads the nvim-format file; its own plain-text state file is used.

**Independent Test**: headless vim with binary content pre-seeded at `$XDG_STATE_HOME/vim/viminfo` exits 0 with no E575/E136.

- [X] T002 [US1] RED: strengthen the vim test in `tests/config-validation.bats` — inside the hermetic tree, pre-seed `$tmp_home/.local/state/vim/viminfo` with binary bytes (`printf '\001\317\000generator nvim fake-msgpack'`) before the run; run the suite and confirm this test now FAILS (E575 ⇒ rc=1) while everything else stays green
- [X] T003 [US1] GREEN: split the state block in `editor/vim/vimrc` — replace the unconditional `let &viminfofile = s:state . '/vim/viminfo'` (`:66`) with a `has('nvim')` branch: nvim sets `&shadafile = s:state . '/vim/viminfo'` (existing msgpack data path, research R1), plain vim sets `&viminfofile = s:state . '/vim/viminfo.vim'` (research R3); comment explains the format mismatch (why)
- [X] T004 [US1] Verify: the seeded test now passes; the E575 log lines are gone; run `bats tests/config-validation.bats` fully green

## Phase 3: User Story 2 — Neovim state history survives untouched (P1)

**Goal**: zero migration — nvim's path, format, and content unchanged.

**Independent Test**: nvim headless run resolves its state to the unchanged path; no rename/move of the real file.

- [X] T005 [US2] Verify nvim path resolution: `nvim --headless -u editor/vim/vimrc -c 'lua io.write(vim.o.shadafile)' -c 'qa!'` (with XDG_STATE_HOME overridden to a temp tree) prints `<state>/vim/viminfo` — same path as pre-fix
- [X] T006 [US2] Verify no data movement: `git status --porcelain` shows no changes outside `editor/vim/vimrc`, `tests/config-validation.bats`, and spec docs; the real `$XDG_STATE_HOME/vim/viminfo` on this machine is byte-identical before/after (compare `shasum` snapshots around the change)

## Phase 4: User Story 3 — State placement stays XDG-compliant (P2)

**Goal**: both files honor `XDG_STATE_HOME` override with the existing fallback.

**Independent Test**: headless runs with overridden `XDG_STATE_HOME` place state only under the override.

- [X] T007 [US3] Verify override behavior: repeat T002's scenario and T005's probe with a different `XDG_STATE_HOME` override; assert `find "$td" -name 'viminfo*'` lists only files under the override (nvim's at `vim/viminfo`, vim's at `vim/viminfo.vim` after an explicit `wviminfo` write if needed)

## Phase 5: Polish & Cross-Cutting

- [X] T008 [P] Update `editor/vim/vimrc` file-header XDG comment (State line) to document both state files; update `specs/004-editors/spec.md` Deviations 2 with `**Resolved by 011**`
- [X] T009 Run full gates: `bats tests/` fully green (341)
- [X] T010 Update spec 011 Status Draft → Implemented; walk `specs/011-fix-editor-state-files/quickstart.md` sections 1–3 and record results

## Dependencies

- T001 → everything
- T002 (RED) → T003 (GREEN) → T004; T005-T007 verify after T003
- T008-T010 depend on all user stories

## Parallel Execution

- T006's snapshot steps and T008's doc edits touch disjoint files — parallelizable after T003

## Implementation Strategy

- MVP = US1 (the visible defect); US2/US3 are verification gates on the same edit
- Strict red-green: T002 must fail before T003 is applied — that is what proves the test exercises the defect
