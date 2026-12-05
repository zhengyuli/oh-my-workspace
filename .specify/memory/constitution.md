# oh-my-workspace Constitution

## Core Principles

### I. XDG Compliance (NON-NEGOTIABLE)

All managed configuration MUST live under the XDG Base Directory variables:
`$XDG_CONFIG_HOME`, `$XDG_DATA_HOME`, `$XDG_CACHE_HOME`, `$XDG_STATE_HOME`.
Hardcoded user-specific paths (`/Users/<name>/...`, `~/.config` literals in
scripts) are prohibited. Environment variables MUST be resolved at runtime with
`${VAR:-$HOME/default}` fallbacks so configurations work on any machine. Any
new configuration file MUST be mapped to its target through the symlink engine
in `setup.sh` and registered in `PKG_ALL` — files that exist in the repository
but are not linked are dead weight and MUST NOT be added.

### II. Symlink Engine Is the Only Installer

`./setup.sh` is the single entry point for provisioning. Configuration changes
MUST reach their target locations via the symlink engine (`install`, `--force`,
`--dry-run`, `unlink`), never via manual `cp` or ad-hoc scripts. The engine MUST
refuse to overwrite real files without `--force` (which backs up first), and
this safety behavior MUST NOT be weakened. New packages MUST follow the
existing directory taxonomy (`shell/`, `editor/`, `terminal/`, `tool/`,
`prog-lang/`, `platform/`).

### III. Tested Changes

Every change to shell behavior MUST be verified by the BATS suite
(`bats tests/`). Zsh modules MUST be tested through `zsh -c` subprocesses with
isolated `$HOME`, mocked PATH, and no network access. External tools called by
modules MUST have mocks in `tests/mocks/`. Bash scripts (`setup.sh`,
`pre-setup.sh`, `defaults.sh`) MUST remain sourceable — guarded by
`BASH_SOURCE[0]` — so their functions are unit-testable. A change that cannot
be exercised by the existing test architecture needs a design change, not a
test exemption.

### IV. Surgical Changes

Every changed line MUST trace directly to the request being implemented.
Refactoring, reformatting, renaming, or "improving" adjacent code is
prohibited. Unrelated dead code or bugs noticed in passing MUST be mentioned,
not fixed. Style MUST match surrounding code, and the per-type conventions in
`docs/rules/` (bash.md, zsh.md, elisp.md, config.md, toml.md, yaml.md,
vimrc.md) are binding for each file type touched. The mechanical subset is
enforced automatically by `bin/style-check` (see Quality Gates).

### V. Simplicity and Verification Honesty

Build only what was asked: no features, options, abstractions, or error
handling for scenarios that cannot happen. If 200 lines could be 50, rewrite
before delivering. Claims of completion MUST be backed by commands actually
run and their output; skipped checks MUST be reported as NOT_RUN, never
implied green. A green claim without the command and its output is not
evidence.

## Additional Constraints

- **Target platform**: macOS (Darwin) with Homebrew. Platform-specific
  configuration lives in `platform/darwin/`. Cross-platform portability is a
  goal for shared configs but MUST NOT be pursued by adding untested
  Linux-only branches.
- **Script languages**: `setup.sh` and platform scripts in POSIX-compatible
  bash; zsh modules use zsh features deliberately and are validated with
  `zsh -n`, not shellcheck.
- **Secrets**: No credentials, tokens, or machine-identifying data in tracked
  files. Environment-specific values belong in untracked files outside this
  repository or in files covered by `.gitignore`.
- **Dependencies**: Managed exclusively via `pkg-manager/homebrew/Brewfile`;
  new tool requirements MUST be added there, not documented as manual steps.
- **AI tooling**: Files under `agent/`, `.claude/`, `.codex/` follow the same
  linking and testing rules as user-facing configuration.

## Development Workflow and Quality Gates

All gates MUST pass before a change is considered complete:

0. Style: `bin/style-check` — mechanical convention subset (headers,
   delimiter structure, blank lines, end-of-line comments, trailing
   whitespace) across tracked TOML files; runs in the pre-commit hook
1. Syntax: `bash -n setup.sh`, `bash -n platform/darwin/defaults.sh`,
   `bash -n agent/claude/pre-setup.sh`, `zsh -n shell/zsh/conf.d/*.zsh`
2. Lint: `shellcheck` on POSIX-compatible bash scripts only
3. Tests: `bats tests/` (full suite) or the specific module's test file
   during iteration
4. Config validation: TOML via `python3 -c "import tomllib; ..."`,
   `ghostty +validate-config`, `git config --list --show-origin` as applicable

New zsh modules MUST ship with a `tests/zsh-<NN>-<name>.bats` file using the
`zsh-helper.bash` utilities, and any external tool they call MUST get a mock
script in `tests/mocks/zsh/`. Changes to `setup.sh` behavior MUST extend the
setup mock tests in `tests/mocks/setup/`.

When a rule above is repeatedly violated in practice, the remedy is an
automated gate (test, CI check, pre-commit hook), not more prose.

## Governance

This constitution governs all work in this repository and supersedes
conflicting informal practice. Amendments MUST:

1. Be proposed in a spec (`/speckit.specify`) or directly as a diff to this
   file with rationale
2. Increment the version: MAJOR for principle removal/redefinition,
   MINOR for new principles or materially expanded guidance, PATCH for
   clarifications
3. Update the Last Amended date and record the change

All PRs and reviews MUST verify compliance with the Core Principles. Every
principle MUST be verifiable by a command or a concrete review question;
principles that cannot be verified MUST be reworded or removed.

**Version**: 1.1.0 | **Ratified**: 2026-12-03 | **Last Amended**: 2026-12-05
