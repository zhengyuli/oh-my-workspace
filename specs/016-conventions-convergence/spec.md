# Feature Specification: Conventions Convergence (016)

**Branch**: `016-conventions-convergence` | **Created**: 2026-12-06
**Status**: Implemented
**Input**: The 4-audit compliance matrix (342 rule statements, 21 minor violations, 2 rule-text gaps). Goal: zero known deviations between docs/conventions/ and matched code.

## User Story — Zero compliance debt (P1)
All 21 audited violations fixed mechanically (delimiter sandwiches, docstrings, [ ] modernization, nesting early-returns, magic-number constants, setopt, indentation, filenames, Title Case); the 2 rule-text gaps closed (elisp :commands, config.md mode-mapping); 3 sanctioned-exception refinements added to the rules (defaults.sh preference-comment exception, bats minimal headers, feature-local setopt).
**Test**: full gates (bats 342, bash -n, zsh -n, shellcheck, elisp scan) + scripted violation re-count = 0 + setup.sh dry-run output unchanged (A6 refactor is the only behavior-risk item).

## Requirements
- FR-001: Every violation from the 2026-12-06 audit matrix fixed exactly as planned (21 items, A1–A13 groups).
- FR-002: setup.sh A6 refactors preserve behavior — verified by dry-run diff and the full test suite.
- FR-003: Rule-text updates are additive refinements (no rule removals).
- FR-004: Time-stamp staleness and Brewfile/.gitignore convention gaps remain out of scope (documented).

## Success Criteria
- SC-001: Re-running the audit's mechanical checks finds 0 violations.
- SC-002: bats 342/342, all syntax gates green, `install --dry-run --all` output identical.
