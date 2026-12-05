# Quickstart: Fix Rules Best Practices

## 1. Starship format at root

```bash
python3 -c "
import tomllib
d = tomllib.load(open('tool/starship/starship.toml','rb'))
assert 'format' in d and 'format' not in d['time'], (d.keys(), d['time'].keys())
print('root format OK')"
starship prompt   # visual: custom date/time right segment renders
```

## 2. Compliance fixes

```bash
sed -n '/^\[help\]/,/^\[/p' tool/yazi/theme.toml   # single-space = 
grep -n 'MIN_MAJOR' platform/darwin/defaults.sh    # named constant
```

## 3. Rule corrections

```bash
grep -n 'rc=\$?' docs/rules/bash.md docs/rules/zsh.md
grep -n 'setopt' docs/rules/elisp.md
grep -n 'version-prefixed\|nvim-0.11' docs/rules/vimrc.md
grep -n 'inline table' docs/rules/toml.md
grep -n 'pagers' docs/rules/yaml.md
```

## 4. Gates

```bash
bin/style-check && bats tests/
```
