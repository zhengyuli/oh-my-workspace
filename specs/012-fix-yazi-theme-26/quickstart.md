# Quickstart: Fix Yazi Theme on 26.x

Run from the repo root on macOS after implementing tasks.md.

## Prerequisites

- yazi 26.9.1 (Homebrew); bats-core; python3 (tomllib)

## 1. Flavor pinned for both modes

```bash
python3 -c "
import tomllib
t = tomllib.load(open('tool/yazi/theme.toml','rb'))['flavor']
assert t['dark'] == 'catppuccin-mocha' and t['light'] == 'catppuccin-mocha', t
print('flavor pinned:', t)"
```

## 2. Flavor help section schema-clean

```bash
python3 -c "
import tomllib
h = tomllib.load(open('tool/yazi/flavors/catppuccin-mocha.yazi/flavor.toml','rb'))['help']
removed = {'on','run','desc','footer'}
assert not removed & set(h), h
print('help keys:', sorted(h))"
```

## 3. Tests

```bash
bats tests/config-validation.bats   # includes the new regression test
bats tests/                         # full suite green
```

## 4. Hook re-run does not revert

```bash
# vendored copy is dir-linked; simulate the hook's ya pkg add skip
# (already-exists tolerated) — verify file unchanged:
shasum tool/yazi/flavors/catppuccin-mocha.yazi/flavor.toml   # note hash
# re-run: ./setup.sh install yazi    # hook tolerates existing
shasum tool/yazi/flavors/catppuccin-mocha.yazi/flavor.toml   # same hash
```

## Expected outcomes

- SC-001: steps 1-2 print clean
- SC-003: step 3 green
- SC-004: step 4 hashes match
