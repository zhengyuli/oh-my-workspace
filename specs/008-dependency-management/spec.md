# Feature Specification: Dependency Management (Homebrew Brewfile)

**Feature Branch**: `specs/baseline` (retroactive capture — see 008-dependency-management)

**Created**: 2026-12-04

**Status**: Implemented (baseline — documents an existing implementation; all requirements already built)

**Input**: Baseline capture of `pkg-manager/homebrew/Brewfile` (233 lines) and its single consumption point in `setup.sh`.

## User Scenarios & Testing *(mandatory)*

### User Story 1 - Brewfile as the single dependency source (Priority: P1)

Every system dependency is declared in `pkg-manager/homebrew/Brewfile` and installed by exactly one mechanism: the "Homebrew Bundle" phase of `./setup.sh install --all` (`brew bundle --file=$BREWFILE`). It is not run for specific-package installs, `status`, or `uninstall`. Bundle failures warn and suggest `brew update && ./setup.sh install --all` but never fail the install. The Brewfile is fixed at `$WORKSPACE_DIR/pkg-manager/homebrew/Brewfile` (readonly, not env-overridable).

**Why this priority**: This is the dependency policy — one file, one consumption path, one failure contract.

**Independent Test**: `brew bundle check` against a provisioned machine; dry-run test asserts the phase is skipped with the `[dry-run]` message.

**Acceptance Scenarios**:

1. **Given** `install --all`, **When** the bundle phase runs, **Then** `brew bundle --file=$BREWFILE` executes.
2. **Given** a specific-package install, **When** it runs, **Then** no brew bundle phase appears.
3. **Given** `brew bundle` failing, **When** the phase runs, **Then** the install continues with warnings and still exits per link results.

### User Story 2 - Declared dependency inventory (Priority: P1)

The Brewfile declares: 2 taps (`laishulu/homebrew`, `oven-sh/bun`), 45 brews including the 2 tapped (`macism`, `bun`), and 6 casks (SauceCodePro Nerd Font, ghostty, emacs-app, zed, rectangle, raycast); no `mac_app_store` entries. Sections: dev/testing (bats-core, shellcheck), shell (bash, zsh, starship, direnv, zoxide, carapace), VCS (git, lazygit, git-delta), security (gnupg, pass, pinentry), search/viewing (fzf, ripgrep, fd, eza, bat), build tools, compiler/libraries (llvm, openssl@3, …), documents (pandoc), spell (aspell), terminal (tmux, ghostty cask, yazi + preview deps ffmpegthumbnailer/sevenzip/poppler), editors (neovim, emacs-app, zed), data processing (jq, yq, fx), utilities (wget, btop, coreutils, tldr, mole), runtimes (uv, node-compat, python-fallback, go, rustup, lua, utftex), productivity casks.

**Why this priority**: The inventory is what a fresh machine receives; drift between declared and required dependencies is the main risk.

**Independent Test**: `brew bundle check` / section-by-section read; cross-reference against package requirements.

**Acceptance Scenarios**:

1. **Given** the Brewfile, **When** `brew bundle check` runs on a provisioned machine, **Then** all entries are satisfied.
2. **Given** each zsh module's external tool calls (eza, fd, fzf, direnv, zoxide, carapace, starship, gdircolors/coreutils), **When** cross-referenced, **Then** each is declared in the Brewfile.
3. **Given** the editor/runtime requirements, **When** cross-referenced, **Then** neovim, emacs-app, uv, bun (tapped), llvm (clangd), and the yazi preview deps are declared.

---

## Requirements *(mandatory)*

### Functional Requirements

- **FR-001**: The Brewfile MUST be the only dependency declaration; new tool requirements MUST be added there (constitution), never documented as manual steps.
- **FR-002**: It MUST be consumed only by `brew bundle` in the `install --all` bundle phase; failures MUST warn (with the recovery suggestion) and never fail the install.
- **FR-003**: The inventory MUST be exactly: 2 taps, 45 brews (incl. `macism` and tapped `bun`), 6 casks (font-sauce-code-pro-nerd-font, ghostty, emacs-app, zed, rectangle, raycast), 0 mas entries, in the section structure of User Story 2.
- **FR-004**: The Brewfile MUST cover more than `PKG_ALL` by design (tools consumed by zsh modules, editors, build toolchain) and MUST contain everything the 13 packages and their hooks need — with the known exception that `vim`/`emacs` PATH binaries are provided by `neovim`/`emacs-app` (see Deviations 2).
- **FR-005**: The Brewfile path MUST be derived from `WORKSPACE_DIR` and be readonly in setup.sh.

### Key Entities

- **Brewfile**: the single declarative dependency manifest (taps/brews/casks, no mas).
- **Bundle phase**: the sole consumption point, inside `install --all` only.

## Evidence & Traceability *(baseline verification anchors)*

Code anchors: `pkg-manager/homebrew/Brewfile:1-233` — sections at `:29-37` (dev+font), `:43-52` (shell), `:58-62` (VCS), `:68-72` (security), `:78-86` (search), `:92-102` (build), `:108-124` (compiler), `:130` (pandoc), `:136` (aspell), `:142-154` (terminal + yazi deps), `:160-165` (editors), `:170-174` (data), `:180-191` (utilities + macism), `:194-221` (runtimes incl. taps), `:227-233` (casks). Consumption: `setup.sh:65-66` (BREWFILE), `:502-511` (`_run_brew_bundle`), `:1275-1280` (phase).

Test anchors: `tests/setup.bats` "cmd_install --dry-run --all: skips brew bundle" (678); brew mock (`tests/mocks/setup/brew`: `--version`/`bundle`/`install` behaviors).

## Deviations & Known Gaps *(spec-implementation consistency record)*

1. **`brew bundle` can never fail the install** (always returns 0, warnings only) — intentional (FR-002), but the bundle-failure warning path has no test.
2. **emacs/vim binary gap**: `emacs-app` cask does not expose `emacs` on PATH by default and plain `vim` is not installed — both health-check descriptors (`setup.sh:1172-1173`) can soft-fail; no repo step handles this.
3. **zed cask is installed but unconfigured** (no `editor/zed` package).
4. **No `mac_app_store` entries exist** — stated to prevent spec drift.
5. **Bundle is not idempotency-checked in tests** beyond the dry-run skip; `brew bundle check` is never run by the repo.

## Assumptions

- Homebrew ≥ 4.4 (enforced by setup.sh's prerequisite gate) is the bundle executor.
- Network access is required for the bundle phase only (all other phases are local).

## Success Criteria *(mandatory)*

### Measurable Outcomes

- **SC-001**: `brew bundle --file=pkg-manager/homebrew/Brewfile check` reports no missing dependencies on a provisioned machine.
- **SC-002**: Every external binary called by zsh modules and package hooks resolves from a Brewfile-declared formula.
- **SC-003**: The dry-run install test confirms the bundle phase is the only install-time dependency action.
