# Quickstart: Fix Editor State Files

Run from the repo root on macOS after implementing tasks.md.

## Prerequisites

- macOS with vim (system) and nvim (Homebrew); bats-core
- No network needed anywhere

## 1. Defect is gone (vim)

```bash
td=$(mktemp -d); mkdir -p "$td/state/vim"
printf '\001\317\000generator nvim fake-msgpack' > "$td/state/vim/viminfo"
HOME="$td" XDG_STATE_HOME="$td/state" \
  vim -Nu editor/vim/vimrc -n -es -i NONE -U NONE '+qa!'
echo "rc=$?"   # expect 0 (pre-fix: 1 with E575)
rm -rf "$td"
```

## 2. nvim data untouched

```bash
# path before == path after; nothing renamed or moved
grep -n 'shadafile\|viminfofile' editor/vim/vimrc
ls -la "$XDG_STATE_HOME/vim/"   # viminfo still there, same size
```

## 3. Tests

```bash
bats tests/config-validation.bats   # editor tests green (vim test now seeded)
bats tests/                         # full suite green
```

## Expected outcomes

- SC-001: step 1 exits 0
- SC-002: step 2 shows unchanged path/content
- SC-003: step 3 all green
- SC-004: all state under the (overridden) XDG_STATE_HOME
