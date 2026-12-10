# 20-aliases.zsh -*- mode: sh; -*-
# Time-stamp: <2026-04-07 07:12:22 Tuesday by zhengyu.li>
#
# =============================================================================
# Command Aliases - File, directory, editor, and utility shortcuts
#
# Author: zhengyu li <lizhengyu419@outlook.com>
# Keywords: aliases, ls, grep, editor, shortcuts
#
# Copyright (C) 2026 zhengyu li
#
# History:
#   2026-04-07 07:12 zhengyu li <lizhengyu419@outlook.com> created.
#
# Commentary:
#   Loaded by: .zshrc (interactive shells only)
#   Load order: 20 (after 15-history.zsh, before 30-completion.zsh)
#
#   Do NOT add: functions, environment variables, rarely used aliases
#               → Put functions in functions/ directory (autoloaded)
#               → Put env vars in 00-env.zsh
# =============================================================================

# -----------------------------------------------------------------------------
# File Listing
# -----------------------------------------------------------------------------

if command -v eza &>/dev/null; then
  alias ls='eza --icons --group-directories-first'
  alias la='eza -a --icons --group-directories-first'
  alias ll='eza -la --icons --group-directories-first --git'
  alias lt='eza --tree --level=2 --icons'
else
  # macOS BSD ls uses -G for color; GNU ls (Linux) uses --color=auto
  if [[ "$OSTYPE" == darwin* ]]; then
    alias ls='ls -G'
    alias la='ls -AG'
    alias ll='ls -lAhG'
  else
    alias ls='ls --color=auto'
    alias la='ls -A --color=auto'
    alias ll='ls -lAh --color=auto'
  fi
  alias lt='tree -L 2'
fi

# -----------------------------------------------------------------------------
# File Operations
# -----------------------------------------------------------------------------

alias cp='cp -iv'
alias mv='mv -iv'
alias rm='rm -iv'
alias mkdir='mkdir -pv'

# -----------------------------------------------------------------------------
# Directory Navigation
# -----------------------------------------------------------------------------

alias ..='cd ..'
alias ...='cd ../..'
alias -- -='cd -'

# -----------------------------------------------------------------------------
# Editor
# -----------------------------------------------------------------------------

# --- Vim ---
alias v='nvim'
alias vi='nvim'
alias vim='nvim'
alias vimdiff='nvim -d'

# --- Emacs ---
alias e='emacs -nw'

# -----------------------------------------------------------------------------
# Utilities
# -----------------------------------------------------------------------------

alias path='print -l "${path[@]}"'

if command -v bat &>/dev/null; then
  alias cat='bat --style=plain --paging=never'
  alias cats='bat --style=numbers,changes'
fi

# --- Grep ---
alias grep='grep --color=auto'
# grep -E/-F instead of egrep/fgrep — GNU grep >=3.8 deprecation warnings
alias egrep='grep -E --color=auto'
alias fgrep='grep -F --color=auto'

# --- Disk Usage ---
alias df='df -h'
alias du='du -sh'

# --- Shell Reload ---
alias reload-zsh='exec zsh -l'
alias reload-conf='source "$ZDOTDIR/.zshrc"'
