# Quickstart: Agent-Neutral Style Governance

Run from the repo root on macOS after implementing tasks.md.

## 1. Layout

```bash
ls docs/rules/                      # 7 convention files
test ! -d .claude/rules && test ! -d .claude/commands && echo "claude-only dirs gone"
head -5 CLAUDE.md                   # @AGENTS.md import
grep -c 'Think before coding' AGENTS.md   # discipline merged
```

## 2. Style gate

```bash
bin/style-check                     # exit 0 on current tree
# seeded fixture fails with file:line
td=$(mktemp -d); printf '[x]\nkey = "v" # trailing\n' > "$td/f.toml"
bin/style-check "$td/f.toml"; echo "rc=$? (expect non-zero)"; rm -rf "$td"
bats tests/style.bats
```

## 3. Hook

```bash
bin/install-hooks && git config core.hooksPath >/dev/null 2>&1 || true
ls -l .git/hooks/pre-commit         # points at bin/hooks/pre-commit
```

## 4. Full suite + governance

```bash
bats tests/                         # green (342 + style tests)
grep -n '1.1.0' .specify/memory/constitution.md
grep -rn '\.claude/rules' --include='*.md' . | grep -v specs/00 || echo "no live references"
```
