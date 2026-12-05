# Tasks: Fix Baseline Deviations

**Branch**: `010-fix-baseline-deviations` | **Spec**: [spec.md](./spec.md) | **Plan**: [plan.md](./plan.md)

**Revision note (2026-12-04)**: Mid-implementation verification corrected deviations 1 & 2 — `99-local.zsh` and `tool/git/config.local` were **never tracked** (gitignore rules effective; `git log --all` empty for both). US1/US2 re-scoped to verification + baseline-spec record correction + the approved example template. The original untrack tasks are gone.

**Tests**: included — spec FR-004 explicitly requests new editor validation tests; the offline BATS suite is the verification mechanism throughout.

## Phase 1: Setup

- [X] T001 Verify working tree baseline: `bats tests/` — 336/336 pass (verified, exit 0)
- [X] T002 [P] Capture pre-change doc wording: saved to `specs/010-fix-baseline-deviations/before/doc-wording.txt`

## Phase 2: Foundational

- [X] T003 ~~Add `.gitignore` rule~~ **NO-OP (verified)**: `**/config.local` already exists at `.gitignore:109` and `**/conf.d/99-local.zsh` at `:98`; both rules verified effective via `git check-ignore`. No duplicate added (gitignore conventions forbid shadowed duplicates).

## Phase 3: User Story 1 — Machine-local zsh values verifiably outside the repository (P1)

**Goal**: Tracking state verified untracked+ignored; specs/003 deviation record corrected with evidence.

**Independent Test**: `git log --all -- shell/zsh/conf.d/99-local.zsh` empty; `git ls-files` lists only the example; spec 003 cites the verification.

- [X] T004 [US1] Verify state: `git log --all -- shell/zsh/conf.d/99-local.zsh` (empty), `git ls-tree master` (absent), `git check-ignore` (matches `.gitignore:98`), on-disk file present and untouched
- [X] T005 [US1] Correct `specs/003-zsh-modules/spec.md` Deviations 1 with the verified state and commands (done: strikethrough + CORRECTED note)

## Phase 4: User Story 2 — Git identity stays outside the repository behind a template (P1)

**Goal**: Tracking state verified; `config.local.example` tracked as fresh-clone reference.

**Independent Test**: `git log --all -- tool/git/config.local` empty; example parses; fresh-clone `git config --list` exits 0.

- [X] T006 [US2] Correct `specs/005-terminal-cli-tools/spec.md` Deviations 1 with the verified state and commands (done: strikethrough + CORRECTED note)
- [X] T007 [US2] Create `tool/git/config.local.example` per data-model: `[filter "lfs"]` block (smudge/process/required/clean, from on-disk `config.local:1-5`) plus `[user]` placeholders `name = Your Name` / `email = you@example.com`; no real identity
- [X] T008 [US2] Verify acceptance: `git config -f tool/git/config.local.example --list` parses; `git config --list` exits 0 with the missing include; `git ls-files` lists only the example; on-disk file unchanged

## Phase 5: User Story 3 — Documentation matches implemented backup behavior (P2)

**Goal**: No user-facing doc scopes conflict backup to `--force`; wording matches specs/001 FR-006.

**Independent Test**: grep across setup.sh/README.md/CLAUDE.md shows unconditional-backup phrasing.

- [X] T009 [US3] Rewrite `setup.sh` `cmd_help` flag help: backups happen for ANY conflicting destination; `--force` additionally relinks already-correct symlinks
- [X] T010 [P] [US3] Update `README.md`: Symlink Conflicts section reworded (phantom error message removed — no such error exists in setup.sh; unconditional backup + foreign-symlink removal documented)
- [X] T011 [P] [US3] Update `CLAUDE.md`: troubleshooting section reworded ("refuses to overwrite" → unconditional backup; Option 1 comment fixed)
- [X] T012 [US3] Verified: grep shows no force-scoped backup claims across the three docs; `./setup.sh help` renders; `bash -n` passes

## Phase 6: User Story 4 — Editor configs gain offline validation tests (P2)

**Goal**: `tests/config-validation.bats` gains vim/nvim/emacs checks, all offline and skip-guarded.

**Independent Test**: `bats tests/config-validation.bats` passes offline; editor tests skip cleanly when binaries/lazy.nvim absent.

- [X] T013 [US4] Add vim test to `tests/config-validation.bats`: skip if `vim` absent; hermetic (isolated HOME/XDG); `vim -Nu ... -n -es -i NONE -U NONE '+qa!'` must exit 0. **Exposed real defects** (see T013b)
- [X] T013b [US4] Fix spec-004-required plain-Vim defects in `editor/vim/vimrc`: guard treesitter `lua <<` block + markdown syntax= disable with `has('nvim')` (E319 under plain vim); drop `g:colors_name` (E185 on `syntax enable` re-source). Shared viminfo/shada defect recorded in spec 004, not fixed here
- [X] T014 [US4] Add nvim test: offline-guarded on lazy.nvim presence; hermetic XDG_STATE_HOME isolation; passes (verified ok 22)
- [X] T015 [US4] Add emacs test: skip if `emacs` absent; syntax scan via new `tests/editor-syntax-check.el` helper (forward-sexp bounded by point-max + no-progress guard; single batch invocation over all 31 files). **Revised from byte-compile**: byte-compile evaluates top-level `(require ...)` and fails without melpa packages
- [X] T016 [US4] Run `bats tests/config-validation.bats` offline: 27/27 pass, no skips on this machine, no network attempted. Also added: skip guard for `git/config.local is parseable` (absent on fresh clones) + parseability + no-real-identity tests for `config.local.example`

## Phase 7: Polish & Cross-Cutting

- [X] T017 [P] Annotated specs 001 (Deviations 1) and 004 (Deviations 1) with `**Resolved by 010**`; 003/005 carry the stronger CORRECTED notes from Phase 3/4
- [X] T018 Run full gates: `bash -n`, `zsh -n shell/zsh/conf.d/*.zsh`, `shellcheck`, then `bats tests/` — all green
- [X] T019 Update spec 010 Status Draft → Implemented; walk `quickstart.md` sections 1–4 and record results

## Dependencies

- T001 → everything (baseline green, verified)
- US1 (done) → informed US2's correction tasks
- US2 (T007-T008), US3 (T009-T012), US4 (T013-T016) independent of each other
- T017-T019 depend on all user stories

## Parallel Execution

- T007, T009, T010/T011, T013-T015 touch disjoint files — parallelizable
- T012, T016, T018 are sequential verification gates

## Implementation Strategy

- MVP (privacy/record correction) = US1 + US2 — US1 done, T007/T008 remain
- US3 and US4 are independently shippable increments
- Every phase ends with a verifiable command
