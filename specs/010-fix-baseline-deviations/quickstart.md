# Quickstart: Fix Baseline Deviations

End-to-end validation after implementing tasks.md. Run from the repo root on macOS.

## Prerequisites

- macOS with Homebrew; `bats-core` installed (Brewfile)
- Optional: `vim` (always on macOS), `nvim`, `emacs` — tests skip what is absent
- The owner's working tree contains the machine-local files (they are preserved, never deleted)

## 1. Tracking hygiene

```bash
# Untracked paths must not appear (only .example remains)
git ls-files | grep -E 'conf\.d/99-local\.zsh|tool/git/config\.local'
# expect: only tool/git/config.local.example

# Both real files must be ignored, not flagged as untracked changes
git check-ignore shell/zsh/conf.d/99-local.zsh tool/git/config.local
git status --porcelain   # neither path appears

# On-disk files still exist and work
test -f shell/zsh/conf.d/99-local.zsh && test -f tool/git/config.local && echo OK

# Example template parses
git config -f tool/git/config.local.example --list >/dev/null && echo OK
```

## 2. Docs match implementation

```bash
grep -n 'pre-link-backup' setup.sh README.md CLAUDE.md
# no wording may scope the backup to --force; force sections describe relink-recreation
```

## 3. Editor validation tests

```bash
bats tests/config-validation.bats
# existing tests stay green; new editor tests pass (or skip) per installed binaries
```

## 4. No behavior change

```bash
bats tests/                 # full suite green (new total > 336)
./setup.sh install --dry-run --all   # output unchanged vs master
```

## 5. Fresh-clone sanity (optional, strongest check)

```bash
git clone . /tmp/omw-fresh && cd /tmp/omw-fresh
git config --list >/dev/null && echo "git config loads OK"   # missing include ignored
ZDOTDIR="$PWD/shell/zsh" zsh -i -c 'echo shell OK'           # loads without 99-local
```

## Expected outcomes

- SC-001/002: untracked + ignored + functional on disk; example tracked and parseable
- SC-003: doc grep shows unconditional-backup wording
- SC-004: full suite green, offline
