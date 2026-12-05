# AGENTS.md

macOS dotfiles repository with a built-in symlink engine for XDG-compliant configuration management. This file is the single instruction hub for ANY coding agent working in this repository — read it before writing code.

## AI Coding Discipline

Behavioral floor for AI coding agents in any project. Self-contained; depends on no plugin, skill, or tool.

### Think before coding

- State assumptions and ambiguities before implementing. When a request has two
  reasonable readings, present them instead of silently choosing one.
- Push back when a simpler design exists — that is part of the job, not resistance.

### Simplicity

- Build only what was asked: no features, options, abstractions, "flexibility",
  or error handling for scenarios that cannot happen.
- If 200 lines could be 50, rewrite. Test: would a senior engineer call this
  overcomplicated? If yes, simplify before delivering.

### Surgical changes

- Every changed line should trace directly to the request. Do not refactor,
  reformat, rename, or "improve" adjacent code; match the surrounding style.
- Unrelated dead code or bugs noticed in passing: mention them, do not fix them.
  Remove only orphans your own change created.

### Verification honesty

- Report only checks actually run; name skipped checks NOT_RUN. A green claim
  without the command and its output is not evidence.

### Enforcement

- When a rule above is repeatedly violated in practice, prefer an automated
  gate (test, CI check, pre-commit hook) over adding more prose.

## Project Scope

**This is a configuration management repository**, not a code repository.

**Contains**: Configuration files (`.toml`, `.yml`, `.conf`, `.el`, `.sh`, `.zsh`), setup scripts, and a BATS test suite
**Purpose**: Manage dotfiles and tool configurations across machines

## Getting Started

For new users setting up the dotfiles repository:

1. **Clone the repository:**
   ```bash
   git clone https://github.com/zhengyuli/oh-my-workspace.git
   cd oh-my-workspace
   ```

2. **Preview changes (recommended):**
   ```bash
   ./setup.sh install --dry-run --all
   ```

3. **Run full setup:**
   ```bash
   ./setup.sh install --all
   ```

4. **Verify installation:**
   ```bash
   ./setup.sh status
   ```

## Architecture

### Package Structure

Organized by category in repository root:
- `shell/` — Shell configs (zsh)
- `editor/` — Text editors (vim, emacs)
- `terminal/` — Terminal emulators (ghostty)
- `tool/` — CLI utilities (git, bat, tmux, lazygit, ripgrep, starship, yazi)
- `prog-lang/` — Language runtimes (python/uv, typescript/bun)
- `platform/` — Platform-specific configs (darwin)

Files map directly to their targets under `$XDG_CONFIG_HOME` via the built-in symlink engine.

**XDG Base Directory compliance**: Use `$XDG_CONFIG_HOME` (`~/.config`), `$XDG_DATA_HOME`, `$XDG_CACHE_HOME`, `$XDG_STATE_HOME` for all paths — never hardcode user-specific directories.

### Directory Structure

See [Directory Structure](README.md#directory-structure) in README for the full tree.

### Tooling and Documentation Layout

- `bin/` — repository maintenance tooling (NOT user configuration): `style-check`
  gate, `hooks/` (tracked git hook sources), `install-hooks`. Unix-standard
  location for executables; package dirs above are for user-facing configs only.
- `docs/rules/` — the agent-neutral convention library (tracked, authoritative;
  see Coding Conventions). `docs/superpowers/` holds AI-session plan archives
  and is gitignored.
- `specs/` — Spec Kit (SDD) feature artifacts: one directory per feature with
  `spec.md` / `plan.md` / `tasks.md`, generated and consumed by the speckit
  commands. Boundary rule: durable, cross-feature knowledge → `docs/`;
  per-feature process artifacts → `specs/<NNN>/`.

## Development Workflow

```bash
# Full setup (prerequisites + packages + symlinks)
./setup.sh install --all

# Link specific packages
./setup.sh install zsh git vim

# Relink after changes
./setup.sh install --force zsh

# Preview changes
./setup.sh install --dry-run --all

# Check status
./setup.sh status
```

**Package Registry**: See `PKG_ALL` array in `setup.sh`

**Dependencies**: Managed via `pkg-manager/homebrew/Brewfile`

## Coding Conventions

Detailed conventions live in `docs/rules/` — agent-neutral and authoritative.
Before editing a file type for the first time in a session, read its rule file:

| File type | Rule file |
|-----------|-----------|
| Bash scripts (`.sh`) | [docs/rules/bash.md](docs/rules/bash.md) |
| Zsh modules (`.zsh`) | [docs/rules/zsh.md](docs/rules/zsh.md) |
| Emacs Lisp (`.el`) | [docs/rules/elisp.md](docs/rules/elisp.md) |
| Vim script (vimrc, `.vim`) | [docs/rules/vimrc.md](docs/rules/vimrc.md) |
| TOML (`.toml`) | [docs/rules/toml.md](docs/rules/toml.md) |
| YAML (`.yml`, `.yaml`) | [docs/rules/yaml.md](docs/rules/yaml.md) |
| Extension-less configs (`config`, `rc`) | [docs/rules/config.md](docs/rules/config.md) |

The mechanical subset (headers, delimiter structure, blank lines, end-of-line
comments, trailing whitespace) is enforced automatically by `bin/style-check`
— see Validation below. Prose rules guide what the gate cannot judge.

## Testing

**Test framework**: [BATS](https://github.com/bats-core/bats-core) (Bash Automated Testing System)

```bash
# Run full suite
bats tests/

# Run specific module
bats tests/zsh-00-env.bats

# Run with verbose output
bats --verbose-run tests/
```

**Test architecture**: BATS orchestrates; zsh modules run via `zsh -c` subprocesses for native zsh feature support. All tests use isolated `$HOME`, mock PATH, and no network access.

**Key files**:
- `tests/zsh-helper.bash` — shared utilities (`run_zsh`, `setup_zsh_env`, `teardown_zsh_env`)
- `tests/mocks/zsh/` — mock scripts for zsh tests (brew, starship, fzf, uv, zoxide, defaults, etc.)
- `tests/mocks/setup/` — mock scripts for setup.sh tests (curl, uname, etc.)
- `tests/mocks/pre-setup/` — mock scripts for pre-setup.sh tests (bunx, claude, jq, sw_vers)
- `tests/style.bats` — mechanical style gate self-tests (clean tree passes, seeded fixture fails)

**Adding tests for a new zsh module**:
1. Create `tests/zsh-<NN>-<name>.bats`
2. Use `load zsh-helper` + `setup() { setup_zsh_env; }` + `teardown() { teardown_zsh_env; }`
3. Test with `run_zsh "$MODULE" '<zsh expression>'` — gives `$status` and `$output`
4. Add mock scripts to `tests/mocks/zsh/` if the module calls external tools
5. Run with `bats tests/zsh-<NN>-<name>.bats`

**Adding tests for bash scripts** (setup.sh, defaults.sh):
1. Add source guard (`if [[ "${BASH_SOURCE[0]}" == "$0" ]]; then main "$@"; fi`)
2. Source the script in `setup()`, test individual functions with `run <function_name>`
3. Mock external commands in `tests/mocks/setup/`

## Validation

```bash
# Style gate (mechanical convention subset — TOML files)
bin/style-check

# Bash syntax check
bash -n setup.sh
bash -n platform/darwin/defaults.sh

# Bash lint (POSIX-compatible scripts only)
shellcheck setup.sh agent/claude/pre-setup.sh platform/darwin/defaults.sh

# Zsh syntax check (shellcheck has poor zsh support)
zsh -n shell/zsh/conf.d/*.zsh

# TOML validation (Python 3.11+)
python3 -c "import tomllib; tomllib.load(open('file.toml','rb'))"

# Tool-specific
ghostty +validate-config
git config --list --show-origin
```

Install the pre-commit hook once per clone so the gate runs before every commit:

```bash
bin/install-hooks
```

## Health Stack

- style: bin/style-check
- shell: shellcheck setup.sh platform/darwin/defaults.sh agent/claude/pre-setup.sh
- test: bats tests/
- bash-syntax: bash -n setup.sh platform/darwin/defaults.sh agent/claude/pre-setup.sh
- zsh-syntax: zsh -n shell/zsh/conf.d/*.zsh

## Quick Reference

| Task              | Command                                  |
|-------------------|------------------------------------------|
| First-time setup  | See Getting Started section above        |
| Prerequisites     | Xcode CLI Tools + Homebrew               |
| Claude Code setup | See `agent/claude/setup.md` (8 plugins, 6 MCP servers, 30+ gstack skills, RTK, claude-hud) |
| Full setup        | `./setup.sh install --all`               |
| Link package      | `./setup.sh install <package>`           |
| Relink            | `./setup.sh install --force <package>`   |
| Preview           | `./setup.sh install --dry-run <package>` |
| Status            | `./setup.sh status`                      |
| Unlink            | `./setup.sh uninstall <package>`         |
| Style gate        | `bin/style-check`                        |
| Install hooks     | `bin/install-hooks`                      |
| Run all tests     | `bats tests/`                            |
| Run one test file | `bats tests/<file>.bats`                 |

## Troubleshooting

### Common Issues

**Link conflict: file already exists**

The symlink engine backs up any conflicting destination (real file, dir, or
foreign symlink) to `*.pre-link-backup` automatically — on any install, not
only `--force`. `--force` relinks already-correct symlinks (e.g. after adding
new dotfiles):

```bash
# Option 1: install (backs up conflicts to *.pre-link-backup)
./setup.sh install zsh

# Option 2: manual backup and remove
cp ~/.zshrc ~/.zshrc.bak
rm ~/.zshrc
./setup.sh install zsh
```

---

For detailed coding standards, see [docs/rules/](docs/rules/).
