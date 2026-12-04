# Feature Specification: Darwin Platform Defaults (macOS system preferences)

**Feature Branch**: `specs/baseline` (retroactive capture — see 007-darwin-platform)

**Created**: 2026-12-04

**Status**: Implemented (baseline — documents an existing implementation; all requirements already built)

**Input**: Baseline capture of `platform/darwin/defaults.sh` (453 lines, 75 `defaults write` operations across 12 domains, plus pmset/nvram/lsregister/chflags/osascript/killall side effects).

## User Scenarios & Testing *(mandatory)*

### User Story 1 - One-shot macOS preference provisioning (Priority: P1)

A user runs `./defaults.sh` manually (it is standalone — setup.sh never invokes it). It quits System Preferences/Settings via osascript, applies 12 preference domains in fixed order (general UI, keyboard, trackpad/mouse, screen, Finder, Dock, Mission Control, Terminal, Time Machine, TextEdit, App Store, Messages), restarts the affected apps (cfprefsd, Dock, Finder, Messages, SystemUIServer, Terminal — skipping not-running ones), and prints a logout/restart reminder. The script runs under `set -euo pipefail` with an ERR trap naming function/line/code; any failing `defaults write` aborts mid-run (partial application is possible by design).

**Why this priority**: This is the entire feature — the domain walk is its contract.

**Independent Test**: Source the script with mocked `defaults`/`sudo`/`osascript`/`killall` and inspect the mock logs (existing 8-test suite).

**Acceptance Scenarios**:

1. **Given** a clean run with mocks, **When** `main` completes, **Then** all 12 domain functions ran in order and the 6 restarts were issued (not-running skipped).
2. **Given** the script sourced rather than executed, **When** sourced, **Then** `main` does not run.
3. **Given** a failing `defaults write`, **When** it fails, **Then** the ERR trap reports function/line and the script aborts.

### User Story 2 - Preference domains (Priority: P1)

The 12 domains set the following (exact value inventory = the domain function body; representative highlights below):

- **General UI** (:101-144): 24h standby delay (sudo pmset, AC only), startup sound off (sudo nvram), Launch Services DB rebuild, medium sidebar, always-visible scrollbars, expanded save/print panels, save-to-disk-not-iCloud, printer auto-quit, 0.001s window resize, silent crash reporter.
- **Keyboard** (:151-163): full keyboard access, KeyRepeat 2, InitialKeyRepeat 15, press-and-hold off.
- **Trackpad/Mouse** (:170-185): tap-to-click (3 registrations), two-finger right-click, spring loading with zero delay; corner right-click deliberately NOT set.
- **Screen** (:192-210): ask-for-password + immediate delay **only on macOS < 14** (sw_vers gate), screenshots to `~/Desktop` as non-shadowed PNG.
- **Finder** (:217-268): new windows open `$HOME`, external/removable/servers shown (internal hidden), all extensions shown, status/path bars, POSIX path title, folders-first, current-folder search, no .DS_Store on network/USB, auto-open disk images, list view, unhide `~/Library` and `/Volumes` (sudo), expanded Info panes, no Quick Look animation.
- **Dock** (:275-297): minimize-to-app, indicator lights, 0.1s expose, autohide with zero delay/animation, translucent hidden, no recents.
- **Mission Control** (:304-318): no MRU spaces rearrange, per-display Spaces, group windows by app.
- **Terminal** (:325-337): UTF-8 encodings, secure keyboard entry, no line marks.
- **Time Machine** (:344-349): no new-disk backup prompts.
- **TextEdit** (:356-363): plain text, UTF-8 read/write.
- **App Store** (:370-382): update checks on, automatic download off, critical updates auto-install, commerce auto-update off.
- **Messages** (:389-399): smart quotes and continuous spell check off.

**Why this priority**: The domains are the actual requirements; each is independently applied.

**Independent Test**: Per-domain grep tests over the defaults mock log (existing suite: 8 tests, one keyword per covered domain).

**Acceptance Scenarios**:

1. **Given** macOS ≥ 14, **When** the screen domain runs, **Then** askForPassword is skipped (gate) but screenshots still configure.
2. **Given** a run, **When** the Finder domain executes, **Then** the mock log contains `AppleShowAllExtensions`, `NewWindowTarget`, and the unhide chflags calls.
3. **Given** a re-run, **When** any domain executes, **Then** it is idempotent (unconditional rewrites); the side effects (lsregister rebuild, killall restarts) repeat.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: `defaults.sh` MUST be a standalone, non-interactive, flag-less script (no dry-run mode), source-safe via the `BASH_SOURCE[0]` guard, executable as `./defaults.sh`.
- **FR-002**: It MUST apply exactly the 12 domains in the fixed order of `main` (:434-446), preceded by the osascript quits and followed by the 6 app restarts and the logout reminder.
- **FR-003**: Each domain MUST set exactly the preferences enumerated in its function body (75 total operations); the bodies are the source of truth for exact values, anchored per domain in Evidence & Traceability.
- **FR-004**: The two screensaver password preferences MUST be gated to macOS < 14 (sw_vers check); all others unconditional.
- **FR-005**: sudo MUST be used only where required (pmset, nvram, `chflags /Volumes`); the script otherwise runs unprivileged.
- **FR-006**: The trackpad corner right-click mapping MUST remain deliberately absent (documented omission, not commented-out code).
- **FR-007**: The script MUST abort on the first failing command (set -e) with the ERR-trap diagnostic; killall failures on non-running apps MUST be swallowed.
- **FR-008**: `${HOME}`-dependent values (screenshot location, Finder new-window path) MUST resolve at runtime, never hardcoded absolute paths.

### Key Entities

- **Domain function**: one `_domain()` per macOS preference area; the unit of application and testing.
- **Side-effect commands**: pmset/nvram/lsregister/chflags/osascript/killall invocations surrounding the defaults writes.

## Evidence & Traceability *(baseline verification anchors)*

Code anchors (`platform/darwin/defaults.sh`): strict mode/ERR trap `:40-52`, domain functions `_general_ui :101-144`, `_keyboard :151-163`, `_trackpad_mouse :170-185`, `_screen :192-210`, `_finder :217-268`, `_dock :275-297`, `_mission_control :304-318`, `_terminal :325-337`, `_time_machine :344-349`, `_textedit :356-363`, `_app_store :370-382`, `_messages :389-399`, `_restart_apps :406-422`, `main :425-448`, source guard `:451-453`. Standalone status: no reference to `platform/darwin` anywhere in `setup.sh` (only the Darwin guard at `setup.sh:1476`).

Test anchors (`tests/darwin-defaults.bats`, 8 tests): source guard (:24-26), NSGlobalDomain grep (:28-32), KeyRepeat/InitialKeyRepeat (:34-38), Clicking (:40-44), AppleShowAllExtensions (:46-50), autohide (:52-56), DoNotOfferNewDisksForBackup (:58-62), main osascript pre-step (:64-69, test name says `_restart_apps` but asserts main's osascript quit). Mocks: `tests/mocks/zsh/{defaults,osascript}`, `tests/mocks/setup/{sudo,pmset,nvram,chflags,killall,lsregister}`, `tests/mocks/pre-setup/sw_vers`; syntax gate `tests/config-validation.bats:195-196`.

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **Coverage is shallow by design**: only 8 tests, each greping one keyword per domain; no test asserts values (e.g. KeyRepeat = 2), and 7 of 12 domains have no dedicated test at all (screen, mission control, terminal, textedit, app store, messages, and most preferences of the tested domains).
2. **The macOS-13 branch of the version gate is untested**: the sw_vers mock defaults to 14.0, so the `< 14` branch never executes under tests.
3. **pmset/nvram/lsregister/chflags invocations are mocked but never asserted called.**
4. **No dry-run/flags** — unlike setup.sh, the repo's bash dry-run convention is not implemented here (FR-001 states the absence explicitly rather than implying it).
5. **Partial application risk**: with `set -e`, one failing write aborts mid-run; killall failures are the only swallowed errors (FR-007).
6. **Header says bash 3.2+** vs the repo convention's "bash 4.3+" template — cosmetic mismatch.
7. **Test-name mismatch**: the last test is named `_restart_apps calls osascript` but actually exercises main's osascript pre-step.
8. **`sw_vers` and the version gate live in a script that has no other version-dependent behavior** — the gate is localized to `_screen`.

## Assumptions

- macOS (Darwin) is the only target; the script has no internal platform gate (Darwin gating exists only conceptually — nothing invokes it from setup.sh).
- Re-running is safe/idempotent but visibly restarts Dock/Finder/Terminal each time.

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: `bash -n platform/darwin/defaults.sh` passes and the 8-test suite passes on any macOS machine with the mocks.
- **SC-002**: A full run applies all 12 domains (mock-log completeness checkable against FR-003's anchors) and ends with the logout reminder.
- **SC-003**: Re-running the script changes no outcomes (idempotent rewrites).
- **SC-004**: On macOS ≥ 14 the screensaver-password branch is skipped without error.
