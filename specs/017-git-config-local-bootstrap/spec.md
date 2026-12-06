# Feature Specification: Git config.local Bootstrap Hook (017)

**Branch**: `017-git-config-local-bootstrap` | **Created**: 2026-12-06
**Status**: Implemented (2026-12-06 — hook + example restructure + Brewfile git-lfs; setup.bats 80/80 incl. 3 new hook tests; full suite 343/343)
**Input**: User question — fresh clones cannot use git-lfs (config.local with its [filter "lfs"] section is untracked and never derived); only the zsh wrapper's on-demand write creates it, and no identity guidance exists.

## User Story — First install yields a working git-lfs and a guided identity (P1)
`./setup.sh install tool/git` (or --all) derives `~/.config/git/config.local` from the tracked `config.local.example` when absent: the `[filter "lfs"]` section becomes active immediately; the `[user]` identity ships commented (never silently "Your Name"), with in-file instructions to uncomment or set via `git config --global` (the zsh wrapper redirects those writes here). Existing/user-managed files are never overwritten.
**Test**: hook body tests in setup.bats (derive/skip-existing/skip-not-linked); git-lfs added to the Brewfile so the lfs binary resolves.

## Requirements
- FR-001: setup.sh gains `_post_install_git` (skip unless linked; derive only when absent; rc contract 0/2/1) registered in the hook dispatch.
- FR-002: config.local.example's `[user]` values become commented instructions; parseability test stays green.
- FR-003: `git-lfs` is declared in pkg-manager/homebrew/Brewfile (008's dependency rule).
- FR-004: docs/conventions/config.md documents the derive-on-install lifecycle; spec 005 records it.

## Deviations
- None new; the .elc-guard hook remains outside setup.sh's scope (it is local tooling, not package provisioning).

## Success Criteria
- SC-001: Fresh-clone simulation (mocked HOME + linked git) yields config.local with active lfs filters and commented identity.
- SC-002: Re-run and pre-existing-file cases skip without mutation.
- SC-003: Full BATS suite green.
