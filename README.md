# oh-my-workspace

> AI-era macOS developer workspace — AI agent configs, modern CLI tools, and opinionated dotfiles.

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)
[![macOS](https://img.shields.io/badge/Platform-macOS-lightgrey.svg)]()
[![Shell: Zsh](https://img.shields.io/badge/Shell-Zsh-green.svg)]()
[![Tests: 347](https://img.shields.io/badge/Tests-347%20passing-brightgreen.svg)]()
[![PRs Welcome](https://img.shields.io/badge/PRs-welcome-brightgreen.svg)]()

## Quick Start

```bash
# Clone the repository
git clone https://github.com/zhengyuli/oh-my-workspace.git ~/oh-my-workspace
cd ~/oh-my-workspace

# Install everything (prerequisites + packages + symlinks)
./setup.sh install --all

# Open a new terminal or source zshenv
source ~/.zshenv
```

That's it. Your development environment is ready.

**What this does:**
- Installs Xcode CLI and Homebrew
- Installs all packages from `Brewfile` (see [Package Reference](#package-reference))
- Creates symlinks for all dotfiles via a built-in symlink engine
- Offers to switch your default shell to Zsh

## Features

- **Modern Shell** — Zsh with Starship prompt, zoxide (smart cd), direnv, and carapace completions
- **Dual Editor Setup** — Vim and Emacs configurations included
- **Fast Terminal** — Ghostty terminal emulator with Dracula theme
- **Dracula Everywhere** — Consistent Dracula theming across Ghostty, bat, and tmux
- **Terminal Multiplexer** — tmux with Ctrl+A prefix, mouse support, vi-mode, and Dracula status bar
- **Powerful Search** — ripgrep, fd, fzf, and eza for file operations
- **Language Runtimes** — Pre-configured for Python (uv), TypeScript (bun), Go, and Rust
- **Git Workflow** — git + lazygit + git-delta + GPG signing support
- **AI Agent Configs** — Claude Code setup with pre-setup automation
- **One-Command Setup** — `./setup.sh install --all` handles everything
- **Clean Symlinks** — Built-in symlink engine manages dotfiles without cluttering `$HOME`
- **Fully Tested** — 336 BATS tests verify all shell modules and setup scripts

## Installation

### Prerequisites

| Requirement | How to Check      | Auto-Installed? |
|-------------|-------------------|-----------------|
| macOS       | `uname -s`        | —               |
| Bash 3.2+   | `bash --version`  | —               |
| Xcode CLI   | `xcode-select -p` | Yes             |
| Homebrew    | `brew --version`  | Yes             |

### Full Installation

```bash
./setup.sh install --all
```

This command:
1. Installs Xcode Command Line Tools (prompts for confirmation)
2. Installs Homebrew (if not present)
3. Runs `brew bundle` to install all packages from `Brewfile`
4. Creates symlinks for all dotfile packages
5. Offers to switch your default shell to Zsh

### Partial Installation

Install specific packages only (prerequisites must already be installed):

```bash
# Link specific packages
./setup.sh install zsh git vim

# Preview changes without modifying files
./setup.sh install --dry-run zsh
```

### Updating

After adding new dotfiles to a package:

```bash
# Relink a specific package to pick up changes
./setup.sh install --force zsh

# Relink everything
./setup.sh install --force --all
```

### Uninstalling

```bash
# Remove all symlinks
./setup.sh uninstall --all

# Remove specific packages
./setup.sh uninstall zsh git
```

### Checking Status

```bash
./setup.sh status
```

Output shows:
- Prerequisites status (installed/missing)
- Which packages are linked
- Symlink paths for each linked package

## Directory Structure

```
oh-my-workspace/
├── setup.sh              # Main setup script
├── CLAUDE.md
├── LICENSE
├── README.md
│
├── agent/             # AI coding agent configs
│   └── claude/           # Claude Code setup (pre-setup.sh, setup.md)
│
├── tests/                # BATS test suite (336 tests)
│   ├── zsh-helper.bash   # Shared zsh test utilities
│   ├── mocks/            # Mock dirs (setup/, pre-setup/, zsh/)
│   └── *.bats           # Test files
│
├── shell/                # Shell configuration
│   └── zsh/              # ~/.config/zsh/, ~/.zshenv
│
├── editor/               # Text editors
│   ├── vim/              # ~/.config/vim/
│   └── emacs/            # ~/.config/emacs/
│
├── terminal/             # Terminal emulators
│   └── ghostty/          # ~/.config/ghostty/
│
├── tool/                 # CLI tools
│   ├── bat/              # ~/.config/bat/
│   ├── git/              # ~/.config/git/
│   ├── lazygit/          # ~/.config/lazygit/
│   ├── ripgrep/          # ~/.config/ripgrep/
│   ├── starship/         # ~/.config/starship.toml
│   ├── tmux/             # ~/.config/tmux/
│   └── yazi/             # ~/.config/yazi/
│
├── prog-lang/            # Language runtimes
│   ├── python/uv/        # ~/.config/uv/
│   └── typescript/bun/   # ~/.config/.bunfig.toml
│
├── platform/             # Platform-specific configs
│   └── darwin/           # Darwin/macOS preferences
│
└── pkg-manager/          # Package management
    └── homebrew/         # Brewfile
```

Each package directory maps directly to its target under `$XDG_CONFIG_HOME` (`~/.config/`). The built-in symlink engine handles the mapping — no external tools required.

## Shell Architecture

### Zsh Initialization Files

| File | When Loaded | Purpose |
|------|-------------|---------|
| `~/.zshenv` | Always (every shell) | Set `ZDOTDIR`, XDG directories |
| `~/.config/zsh/.zprofile` | Login shells only | Source `conf.d/` modules |
| `~/.config/zsh/.zshrc` | Interactive shells | Source `conf.d/` modules |

### Zsh Configuration Loading Order

All Zsh configuration lives under `shell/zsh/conf.d/`. Files load in numeric order:

| Range | File | Purpose |
|-------|------|---------|
| 00–09 | `00-env.zsh` | Environment variables, tool paths, FZF, Homebrew |
| 05 | `05-path.zsh` | PATH, FPATH, MANPATH, autoload functions |
| 10–19 | `10-options.zsh` | Shell options (`setopt`/`unsetopt`) |
| 15 | `15-history.zsh` | History size, dedup, sharing, safety options |
| 20–29 | `20-aliases.zsh` | Command aliases |
| 30–39 | `30-completion.zsh` | `compinit`, matcher list, completion styles |
| 40–49 | `40-plugins.zsh` | Zinit bootstrap, plugin loading, fzf-tab, direnv |
| 50–59 | `50-prompt.zsh` | Starship prompt (with vcs_info fallback) |
| 60–69 | `60-keybinds.zsh` | Key bindings (emacs keymap, word movement, sudo toggle) |
| 70–89 | `70-tools.zsh` | Tool integrations (bun, uv, carapace, fzf, zoxide, git) |
| 90–99 | `99-local.zsh` | Machine-specific overrides (gitignored) |

### Startup Cache System

Tool initialization commands are cached to `$XDG_CACHE_HOME/zsh/` (~`~/.cache/zsh/`) to avoid subprocess spawns on every shell start:

| Cache File | Source Command | Managed In |
|------------|---------------|------------|
| `gdircolors.zsh` | `gdircolors -b` | `00-env.zsh` |
| `uv-completion.zsh` | `uv generate-shell-completion zsh` | `70-tools.zsh` |
| `carapace-completion.zsh` | `carapace _carapace zsh` | `70-tools.zsh` |
| `direnv-hook.zsh` | `direnv hook zsh` | `40-plugins.zsh` |
| `starship-init.zsh` | `starship init zsh` | `50-prompt.zsh` |
| `zoxide-init.zsh` | `zoxide init zsh --cmd z` | `70-tools.zsh` |

**Cache invalidation:** Each cache auto-regenerates when its tool binary is newer than the cached file (e.g., after `brew upgrade`).

**Clear all caches manually:**
```bash
rm -f ~/.cache/zsh/*.zsh
# Caches will regenerate on next shell start
```

**Profile startup time:**
```bash
# Quick benchmark (3 runs)
for i in 1 2 3; do time zsh -i -c exit; done

# Detailed profiling (add to top of ~/.zshenv, remove after)
zmodload zsh/zprof    # add this line
# ... then at the end of .zshrc:
zprof                 # add this line
```

## Customization

### Fork and Adapt

1. **Fork this repository** on GitHub
2. **Clone your fork:**
   ```bash
   git clone https://github.com/YOUR_USERNAME/oh-my-workspace.git ~/oh-my-workspace
   ```
3. **Remove packages you don't need** — delete directories from `PKG_ALL` in `setup.sh`
4. **Add your own dotfiles** — create new package directories following the structure
5. **Customize the Brewfile** — edit `pkg-manager/homebrew/Brewfile` to add/remove packages

### Adding a New Package

```bash
# Create package directory structure
mkdir -p tool/mytool

# Add your config files
echo "my-setting = value" > tool/mytool/config.conf

# Register in setup.sh:
# 1. Add a _LINKS_mytool array entry in the registry section:
#    readonly -a _LINKS_mytool=("tool/mytool" "$XDG_CONFIG_HOME/mytool")
# 2. Add "tool/mytool" to PKG_ALL array

# Link the new package
./setup.sh install mytool
```

### Package Naming Convention

| Category    | Purpose            | Examples                  |
|-------------|--------------------|---------------------------|
| `shell/`    | Shell interpreters | zsh                       |
| `editor/`   | Text editors       | vim, emacs                |
| `terminal/`   | Terminal emulators | ghostty                   |
| `tool/`     | CLI utilities      | git, bat, tmux, ripgrep, starship, yazi |
| `prog-lang/`  | Language runtimes  | python/uv, typescript/bun |
| `platform/` | Platform-specific  | darwin                    |

### Overriding Defaults

To override a specific config without modifying tracked files:

```bash
# Edit the local override file (gitignored, sourced automatically)
cat >> ~/.config/zsh/conf.d/99-local.zsh << 'EOF'
alias mycmd='echo hello'
EOF
```

The `99-local.zsh` file is sourced last in the conf.d loading order and is listed in `.gitignore`, so local changes won't pollute the repository.

## Package Reference

### Shell Environment

| Package                                         | Description                                                   |
|-------------------------------------------------|---------------------------------------------------------------|
| [zsh](https://www.zsh.org/)                     | Powerful shell with advanced completion and scripting         |
| [starship](https://starship.rs/)                | Fast, customizable cross-shell prompt                         |
| [direnv](https://direnv.net/)                   | Automatically load/unload environment variables per directory |
| [zoxide](https://github.com/ajeetdsouza/zoxide) | Smart `cd` command with frecency tracking                     |
| [carapace](https://carapace.sh/)                | Multi-shell completion system                                 |

### Editors

| Package                                      | Description                          |
|----------------------------------------------|--------------------------------------|
| [vim](https://www.vim.org/)                  | Highly configurable text editor  |
| [emacs](https://www.gnu.org/software/emacs/) | Extensible, customizable text editor |

### Terminal

| Package                                          | Description                                   |
|--------------------------------------------------|-----------------------------------------------|
| [ghostty](https://ghostty.org/)                  | Fast, native terminal emulator                |
| [tmux](https://github.com/tmux/tmux)             | Terminal multiplexer with Dracula status bar   |

### File Operations

| Package                                          | Description                            |
|--------------------------------------------------|----------------------------------------|
| [ripgrep](https://github.com/BurntSushi/ripgrep) | Fast recursive grep (`rg`)             |
| [fd](https://github.com/sharkdp/fd)              | Fast, user-friendly `find` alternative |
| [fzf](https://github.com/junegunn/fzf)           | Command-line fuzzy finder              |
| [eza](https://github.com/eza-community/eza)      | Modern `ls` with icons and git status  |
| [bat](https://github.com/sharkdp/bat)            | `cat` clone with syntax highlighting   |
| [yazi](https://yazi-rs.github.io/)               | Terminal file manager                  |

### Development Tools

| Package                                             | Description                          |
|-----------------------------------------------------|--------------------------------------|
| [git](https://git-scm.com/)                         | Distributed version control          |
| [lazygit](https://github.com/jesseduffield/lazygit) | Simple terminal UI for git           |
| [git-delta](https://github.com/dandavison/delta)    | Syntax-highlighting pager for git    |
| [gnupg](https://www.gnupg.org/)                     | GNU Privacy Guard for commit signing |
| [pass](https://www.passwordstore.org/)              | Standard Unix password manager       |

### Language Runtimes

| Package                          | Description                                       |
|----------------------------------|---------------------------------------------------|
| [uv](https://docs.astral.sh/uv/) | Fast Python package manager (replaces pip/pipenv) |
| [bun](https://bun.sh/)           | JavaScript/TypeScript runtime and package manager |
| [node](https://nodejs.org/)      | Node.js runtime (plugin compatibility)            |
| [python](https://www.python.org/) | Python runtime (plugin compatibility)            |
| [go](https://go.dev/)            | Go programming language                           |
| [rustup](https://rustup.rs/)     | Rust toolchain installer                          |

### Utilities

| Package                                    | Description                  |
|--------------------------------------------|------------------------------|
| [jq](https://stedolan.github.io/jq/)       | Command-line JSON processor  |
| [yq](https://github.com/mikefarah/yq)      | Command-line YAML processor  |
| [wget](https://www.gnu.org/software/wget/) | Network downloader           |
| [coreutils](https://www.gnu.org/software/coreutils/) | GNU core utilities (gls, etc.) |
| [pandoc](https://pandoc.org/)              | Universal document converter |

### GUI Applications

| Package                                       | Description               |
|-----------------------------------------------|---------------------------|
| [Emacs](https://www.gnu.org/software/emacs/)  | Emacs as macOS application |
| [Rectangle](https://rectangleapp.com/)        | Window management          |

## Migration Notes

### Switching from Other Dotfiles

If you're migrating from another dotfiles setup:

1. **Backup existing configs:**
   ```bash
   # Create backup directory
   mkdir -p ~/.config/backup

   # Move conflicting files
   mv ~/.config/zsh ~/.config/backup/
   mv ~/.config/git ~/.config/backup/
   ```

2. **Run the installer:**
   ```bash
   ./setup.sh install --all
   ```

3. **Compare and merge:** Review backed-up configs and copy any personal customizations to the new setup.

### Adopting Specific Packages Only

You don't have to use everything. Install only what you need:

```bash
# Shell and prompt setup
./setup.sh install zsh starship

# Just git configuration
./setup.sh install git

# Preview before applying
./setup.sh install --dry-run zsh
```

### Preserving Existing Homebrew Packages

The installer runs `brew bundle`, which:
- Installs missing packages
- Skips already-installed packages
- Does NOT remove packages not in the Brewfile

Your existing Homebrew packages are safe.

## Troubleshooting

### Symlink Conflicts

**"Conflict: existing target is not a symlink"**

A real file or directory exists where the symlink engine wants to create a link. The engine resolves this automatically on any install (not only `--force`):

- Foreign symlinks are removed (logged as `[warn] Removing foreign symlink`)
- Real files and foreign directories are backed up to `<target>.pre-link-backup` (suffixes `.1`, `.2`, ... if that name is taken)

```bash
# 1. Preview exactly what would be backed up
./setup.sh install --dry-run zsh

# 2. Install — conflicting files are backed up automatically
./setup.sh install zsh

# 3. Review backups if needed
ls ~/.config/zsh*.pre-link-backup
```

`--force` is for a different purpose: relinking packages whose symlinks are already correct (e.g. after adding new dotfiles). It does not change backup behavior.

**"Changes not appearing after editing a linked file"**

Symlinks are directory-level, so changes in the repo are immediately reflected. If changes don't appear:

```bash
# Verify the symlink exists and points to the repo
ls -la ~/.config/zsh
# Should show: ... -> /path/to/oh-my-workspace/shell/zsh

# If the symlink is broken, relink
./setup.sh install --force zsh
```

### Shell Issues

**"Xcode CLI installation failed"**
```bash
# Manual installation
xcode-select --install
```

**"Homebrew not found after installation"**
```bash
# Add Homebrew to PATH (Apple Silicon)
eval "$(/opt/homebrew/bin/brew shellenv)"
```

**"Changes not appearing in new terminal"**
```bash
# Re-source without replacing the shell process
source "$ZDOTDIR/.zshrc"

# Or replace the entire shell (picks up .zshenv changes too)
exec zsh -l

# Or verify symlinks exist
./setup.sh status
```

**"Slow shell startup"**

See [Startup Cache System](#startup-cache-system). If startup is still slow:

```bash
# Clear all caches and let them regenerate
rm -f ~/.cache/zsh/*.zsh
exec zsh -l

# Profile to find the bottleneck
# Add 'zmodload zsh/zprof' to top of ~/.zshenv
# Add 'zprof' to bottom of .zshrc
# Open new shell — zprof output shows time per function
```

### Getting Help

```bash
# Check status of all packages
./setup.sh status

# View available commands
./setup.sh help
```

## Testing

The repository includes a comprehensive [BATS](https://github.com/bats-core/bats-core) test suite covering all shell modules, the setup script, and platform configuration.

### Running Tests

```bash
# Run the full test suite (347 tests)
bats tests/

# Run tests for a specific module
bats tests/zsh-00-env.bats

# Run with verbose output
bats --verbose-run tests/
```

### Test Architecture

Tests use BATS as the orchestrator with zsh subprocesses for zsh-specific modules. All tests run in isolation with:
- Temporary `$HOME` directory per test
- Mock scripts for external tools (brew, starship, fzf, etc.)
- No network access or real tool execution

### Test Files

| File | Tests | Module |
|------|-------|--------|
| `setup.bats` | 79 | `setup.sh` (symlink engine, commands, validation) |
| `pre-setup.bats` | 42 | `agent/claude/pre-setup.sh` (Claude Code setup) |
| `zsh-env.bats` | 6 | `.zshenv` (XDG bootstrap) |
| `zsh-00-env.bats` | 24 | `00-env.zsh` (environment variables) |
| `zsh-05-path.bats` | 13 | `05-path.zsh` (PATH/FPATH) |
| `zsh-10-options.bats` | 27 | `10-options.zsh` (shell options) |
| `zsh-15-history.bats` | 13 | `15-history.zsh` (history config) |
| `zsh-20-aliases.bats` | 26 | `20-aliases.zsh` (command aliases) |
| `zsh-30-completion.bats` | 14 | `30-completion.zsh` (compinit) |
| `zsh-40-plugins.bats` | 9 | `40-plugins.zsh` (zinit bootstrap) |
| `zsh-50-prompt.bats` | 9 | `50-prompt.zsh` (starship/vcs_info) |
| `zsh-60-keybinds.bats` | 21 | `60-keybinds.zsh` (key bindings) |
| `zsh-70-tools.bats` | 18 | `70-tools.zsh` (tool integrations, git wrapper) |
| `zsh-functions.bats` | 5 | `functions/` (brew-upgrade, jsonpp) |
| `darwin-defaults.bats` | 8 | `platform/darwin/defaults.sh` (macOS prefs) |
| `config-validation.bats` | 28 | All config files (TOML, YAML, git, ghostty, bat, tmux, editors, shell syntax) |
| `style.bats` | 5 | `bin/style-check` gate self-tests (clean tree, seeded fixtures, hook install) |

### Style Gate

Mechanical convention subset (headers, delimiter structure, blank lines,
end-of-line comments, trailing whitespace) is enforced by `bin/style-check`
and self-tested by `tests/style.bats`:

```bash
# Check all tracked TOML files
bin/style-check

# Install the pre-commit hook (style gate + .elc guard) — once per clone
bin/install-hooks
```

The conventions themselves live in `docs/rules/`; see AGENTS.md for the hub.

### Repository Tooling and Docs Layout

- `bin/` — repo maintenance tooling (`style-check`, `hooks/`, `install-hooks`)
- `docs/rules/` — agent-neutral convention library (tracked); `docs/superpowers/` = AI-session archives (gitignored)
- `specs/` — Spec Kit feature artifacts (spec/plan/tasks per feature). Durable knowledge → `docs/`; per-feature process artifacts → `specs/`

### Writing New Tests

```bash
# Install BATS (if not already installed)
brew install bats-core
```

Minimal test file template for a new zsh module:

```bash
#!/usr/bin/env bats
# zsh-<NN>-<name>.bats — tests for conf.d/<NN>-<name>.zsh

load zsh-helper

setup() { setup_zsh_env; }
teardown() { teardown_zsh_env; }

MODULE="${BATS_TEST_DIRNAME}/../shell/zsh/conf.d/<NN>-<name>.zsh"

@test "my feature works" {
  run_zsh "$MODULE" 'print $MY_VAR'
  [[ "$output" == "expected_value" ]]
}
```

See `tests/zsh-helper.bash` for shared utilities and `tests/mocks/zsh/` for mock scripts.

## Contributing

Contributions are welcome! Please feel free to submit a Pull Request.

1. Fork the repository
2. Create your feature branch (`git checkout -b feature/amazing-feature`)
3. Commit your changes (`git commit -m 'feat: add amazing feature'`)
4. Push to the branch (`git push origin feature/amazing-feature`)
5. Open a Pull Request

## License

This project is licensed under the MIT License — see the [LICENSE](LICENSE) file for details.
