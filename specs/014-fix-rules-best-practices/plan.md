# Implementation Plan: Fix Rules Best Practices

**Branch**: `014-fix-rules-best-practices` | **Date**: 2026-12-05 | **Spec**: [spec.md](./spec.md)

## Summary

Two runtime/compliance fixes (starship root format placement; yazi theme alignment + defaults.sh named constant) and five surgical rule corrections (set -e `||` exception; setopt/:custom vs setq; version-prefixed has(); TOML trailing-comma spec accuracy; lazygit pagers schema) plus a Neovim scope section for vimrc.md. P2/P3 deferred.

## Technical Context

**Language/Version**: Markdown rule files; TOML; bash (one constant)
**Primary Dependencies**: existing gates (style-check, bats, shellcheck)
**Testing**: bats tests/ (347 baseline) + style gate
**Target Platform**: macOS
**Scale/Scope**: 2 config fixes + 5 rule edits + 1 rule section

## Constitution Check

| Principle | Status | Notes |
|-----------|--------|-------|
| I. XDG Compliance | PASS | No path changes |
| II. Symlink Engine Only Installer | PASS | No installer changes |
| III. Tested Changes | PASS | All fixes verified by gates/greps |
| IV. Surgical Changes | PASS | Only the enumerated statements edited |
| V. Simplicity & Verification Honesty | PASS | Deferred items explicitly listed |

Post-design re-check: PASS.

## Project Structure

```text
tool/starship/starship.toml             # move root format above first table
tool/yazi/theme.toml                    # unalign [help] =
platform/darwin/defaults.sh             # name the macOS 14 threshold constant
docs/rules/{bash,zsh}.md                # set -e || exception
docs/rules/elisp.md                     # setopt/:custom vs setq
docs/rules/vimrc.md                     # has() version allowance + Neovim section
docs/rules/toml.md                      # trailing-comma per TOML 1.0
docs/rules/yaml.md                      # lazygit pagers schema
specs/014-fix-rules-best-practices/     # this feature's artifacts
```

**Structure Decision**: contracts/ skipped (internal). No new files outside specs/.

## Complexity Tracking

*(empty)*
