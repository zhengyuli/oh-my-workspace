#!/usr/bin/env bash
# defaults.sh -*- mode: sh; -*-
# Time-stamp: <2026-04-04 13:30:00 Saturday by zhengyu.li>
#
# =============================================================================
# macOS System Defaults - developer-optimized
#
# Author: zhengyu li <lizhengyu419@outlook.com>
# Keywords: macos, defaults, system-preferences
# Dependencies: bash 3.2+, macOS
#
# Copyright (C) 2026 zhengyu li
#
# History:
#   2026-03-28 00:00 zhengyu li <lizhengyu419@outlook.com> created.
#
# Commentary:
#   Set macOS system defaults optimized for developer workflows.
#   Some changes require logout or restart. Run as your normal user
#   (sudo is used only where required). Close System Settings before
#   running.
#
# Usage:       ./defaults.sh
#
# References:
#   1. mathiasbynens/dotfiles:
#      https://github.com/mathiasbynens/dotfiles/blob/main/.macos
#   2. macOS defaults list: https://macos-defaults.com
#   3. Apple defaults(1) man page: man defaults
#
# Customizations vs. standard mathiasbynens/dotfiles:
#   - Finder new window defaults to $HOME instead of Desktop
#   - Keyboard repeat set to fast (KeyRepeat=2, InitialKeyRepeat=15)
#   - Trackpad corner right-click removed (prone to accidental triggers)
#   - Added: window/QL animation speedup, CrashReporter silence,
#     spring loading
#   - App Store: kept security updates only, disabled auto-install
# =============================================================================

set -euo pipefail

# -----------------------------------------------------------------------------
# Error Handling
# -----------------------------------------------------------------------------

# ERR trap: log failing function, line number, and exit code.
_err_handler() {
  local -r code=$?
  printf '[error] %s() line %d: exit %d\n' \
    "${FUNCNAME[1]:-main}" "${BASH_LINENO[0]}" "${code}" >&2
}
trap '_err_handler' ERR

# -----------------------------------------------------------------------------
# Constants
# -----------------------------------------------------------------------------

# --- General UI ---
readonly SIDEBAR_ICON_SIZE_MEDIUM=2
readonly WINDOW_RESIZE_FAST=0.001
readonly STANDBY_DELAY_24H=86400
readonly STARTUP_SOUND_MUTED=1
readonly DISABLE_LINE_MARKS=0

# --- Keyboard ---
readonly KEYBOARD_ACCESS_FULL=3
readonly KEY_REPEAT_FAST=2
readonly INITIAL_KEY_REPEAT=15

# --- Trackpad ---
readonly TAP_TO_CLICK=1
readonly SPRING_LOAD_NO_DELAY=0

# --- Screen ---
readonly SCREENSAVER_PASSWORD_REQUIRED=1
readonly SCREENSAVER_PASSWORD_DELAY_IMMEDIATE=0
# Lock Screen app takes over screensaver-password settings on macOS 14+
readonly SCREEN_PASSWORD_LAST_MAJOR=13

# --- Dock ---
readonly EXPOSE_ANIMATION_FAST=0.1
readonly DOCK_AUTOHIDE_NO_DELAY=0
readonly DOCK_AUTOHIDE_NO_ANIMATION=0

# --- Terminal ---
readonly STRING_ENCODING_UTF8=4

# --- TextEdit ---
readonly TEXT_ENCODING_UTF8=4

# --- App Store ---
readonly AUTO_DOWNLOAD_DISABLED=0
readonly CRITICAL_UPDATES_AUTO=1

# --- Finder ---
readonly QUICK_LOOK_NO_ANIMATION=0

# -----------------------------------------------------------------------------
# General UI/UX
# -----------------------------------------------------------------------------

# Configure General UI/UX system preferences.
_general_ui() {
  printf 'Setting General UI/UX preferences...\n'

  # Set standby delay to 24 hours (AC power only - battery power left at system
  # default to avoid disk/system sleep timing conflicts)
  sudo pmset -c standbydelay "${STANDBY_DELAY_24H}"

  # Disable startup sound
  sudo nvram StartupMute="${STARTUP_SOUND_MUTED}"

  # Rebuild the Launch Services database to remove duplicate entries
  # from "Open With" menus across all applications.
  local _lsreg_base='/System/Library/Frameworks/CoreServices.framework'
  local -r _lsreg="${_lsreg_base}/Frameworks/LaunchServices.framework/Support/lsregister"
  if [[ -x "${_lsreg}" ]]; then
    "${_lsreg}" -r -domain local -domain system -domain user
  fi

  # Set sidebar icon size to medium (1=small, 2=medium, 3=large)
  defaults write NSGlobalDomain NSTableViewDefaultSizeMode -int "${SIDEBAR_ICON_SIZE_MEDIUM}"

  # Always show scrollbars
  defaults write NSGlobalDomain AppleShowScrollBars -string "Always"

  # Expand save panel by default
  defaults write NSGlobalDomain NSNavPanelExpandedStateForSaveMode -bool true
  defaults write NSGlobalDomain NSNavPanelExpandedStateForSaveMode2 -bool true

  # Expand print panel by default
  defaults write NSGlobalDomain PMPrintingExpandedStateForPrint -bool true
  defaults write NSGlobalDomain PMPrintingExpandedStateForPrint2 -bool true

  # Save to disk (not to iCloud) by default
  defaults write NSGlobalDomain NSDocumentSaveNewDocumentsToCloud -bool false

  # Automatically quit printer app once the print jobs complete
  defaults write com.apple.print.PrintingPrefs "Quit When Finished" -bool true

  # Speed up window resize animation
  defaults write NSGlobalDomain NSWindowResizeTime -float "${WINDOW_RESIZE_FAST}"

  # Silence crash reporter dialogs
  defaults write com.apple.CrashReporter DialogType -string "none"
}

# -----------------------------------------------------------------------------
# Keyboard
# -----------------------------------------------------------------------------

# Configure keyboard behavior and repeat rate.
_keyboard() {
  printf 'Setting Keyboard preferences...\n'

  # Enable full keyboard access for all controls (Tab through all UI elements)
  defaults write NSGlobalDomain AppleKeyboardUIMode -int "${KEYBOARD_ACCESS_FULL}"

  # Fast keyboard repeat (2 ≈ 33ms; 1 is max but causes accidental input)
  defaults write NSGlobalDomain KeyRepeat -int "${KEY_REPEAT_FAST}"
  defaults write NSGlobalDomain InitialKeyRepeat -int "${INITIAL_KEY_REPEAT}"

  # Disable press-and-hold in favor of key repeat
  defaults write NSGlobalDomain ApplePressAndHoldEnabled -bool false
}

# -----------------------------------------------------------------------------
# Trackpad & Mouse
# -----------------------------------------------------------------------------

# Configure trackpad tap behavior, right-click, and spring loading.
_trackpad_mouse() {
  printf 'Setting Trackpad/Mouse preferences...\n'

  # Enable tap to click
  defaults write com.apple.driver.AppleBluetoothMultitouch.trackpad Clicking -bool true
  defaults -currentHost write NSGlobalDomain com.apple.mouse.tapBehavior -int "${TAP_TO_CLICK}"
  defaults write NSGlobalDomain com.apple.mouse.tapBehavior -int "${TAP_TO_CLICK}"

  # Right-click via two-finger tap (corner mapping removed - avoids accidents)
  defaults write com.apple.driver.AppleBluetoothMultitouch.trackpad TrackpadRightClick -bool true
  defaults -currentHost write NSGlobalDomain com.apple.trackpad.enableSecondaryClick -bool true

  # Enable spring loading for directories (drag & hover to open)
  defaults write NSGlobalDomain com.apple.springing.enabled -bool true
  defaults write NSGlobalDomain com.apple.springing.delay -float "${SPRING_LOAD_NO_DELAY}"
}

# -----------------------------------------------------------------------------
# Screen
# -----------------------------------------------------------------------------

# Configure screen saver security and screenshot settings.
_screen() {
  printf 'Setting Screen preferences...\n'

  # Require password immediately after sleep or screen saver begins
  # (Ignored on macOS 14+ where Lock Screen manages this)
  local macos_major
  macos_major="$(sw_vers -productVersion | cut -d. -f1)"
  if (( macos_major <= SCREEN_PASSWORD_LAST_MAJOR )); then
    defaults write com.apple.screensaver askForPassword \
      -int "${SCREENSAVER_PASSWORD_REQUIRED}"
    defaults write com.apple.screensaver askForPasswordDelay \
      -int "${SCREENSAVER_PASSWORD_DELAY_IMMEDIATE}"
  fi

  # Save screenshots to Desktop in PNG format, without drop shadow
  defaults write com.apple.screencapture location -string "${HOME}/Desktop"
  defaults write com.apple.screencapture type -string "png"
  defaults write com.apple.screencapture disable-shadow -bool true
}

# -----------------------------------------------------------------------------
# Finder
# -----------------------------------------------------------------------------

# Configure Finder display, search, and window behavior.
_finder() {
  printf 'Setting Finder preferences...\n'

  # Set $HOME as default for new Finder windows (more useful than Desktop)
  defaults write com.apple.finder NewWindowTarget -string "PfHm"
  defaults write com.apple.finder NewWindowTargetPath -string "file://${HOME}/"

  # Show external drives and servers on desktop; hide internal drive
  defaults write com.apple.finder ShowExternalHardDrivesOnDesktop -bool true
  defaults write com.apple.finder ShowHardDrivesOnDesktop -bool false
  defaults write com.apple.finder ShowMountedServersOnDesktop -bool true
  defaults write com.apple.finder ShowRemovableMediaOnDesktop -bool true

  # Show all filename extensions, status bar, and path bar
  defaults write NSGlobalDomain AppleShowAllExtensions -bool true
  defaults write com.apple.finder ShowStatusBar -bool true
  defaults write com.apple.finder ShowPathbar -bool true

  # Display full POSIX path as Finder window title
  defaults write com.apple.finder _FXShowPosixPathInTitle -bool true

  # Keep folders on top when sorting by name
  defaults write com.apple.finder _FXSortFoldersFirst -bool true

  # Search the current folder by default
  defaults write com.apple.finder FXDefaultSearchScope -string "SCcf"

  # Avoid creating .DS_Store files on network or USB volumes
  defaults write com.apple.desktopservices DSDontWriteNetworkStores -bool true
  defaults write com.apple.desktopservices DSDontWriteUSBStores -bool true

  # Disable the warning when changing a file extension (dev workflow: renames
  # are intentional, not accidents)
  defaults write com.apple.finder FXEnableExtensionChangeWarning -bool false

  # Disable the warning before emptying the Trash
  defaults write com.apple.finder WarnOnEmptyTrash -bool false

  # Automatically open a new Finder window when a volume is mounted
  defaults write com.apple.frameworks.diskimages auto-open-ro-root -bool true
  defaults write com.apple.frameworks.diskimages auto-open-rw-root -bool true
  defaults write com.apple.finder OpenWindowForNewRemovableDisk -bool true

  # Use list view in all Finder windows by default
  defaults write com.apple.finder FXPreferredViewStyle -string "Nlsv"

  # Show the ${HOME}/Library and /Volumes folders
  chflags nohidden "${HOME}/Library"
  sudo chflags nohidden /Volumes

  # Expand "General", "Open with", and "Sharing & Permissions" in File Info
  defaults write com.apple.finder FXInfoPanesExpanded -dict \
    General -bool true \
    OpenWith -bool true \
    Privileges -bool true

  # Speed up Quick Look panel animation
  defaults write NSGlobalDomain QLPanelAnimationDuration -float "${QUICK_LOOK_NO_ANIMATION}"
}

# -----------------------------------------------------------------------------
# Dock
# -----------------------------------------------------------------------------

# Configure Dock auto-hide, animation speed, and appearance.
_dock() {
  printf 'Setting Dock preferences...\n'

  # Minimize windows into their application's icon
  defaults write com.apple.dock minimize-to-application -bool true

  # Show indicator lights for open applications
  defaults write com.apple.dock show-process-indicators -bool true

  # Speed up Mission Control animations
  defaults write com.apple.dock expose-animation-duration -float "${EXPOSE_ANIMATION_FAST}"

  # Auto-hide Dock instantly (no delay, no animation)
  defaults write com.apple.dock autohide -bool true
  defaults write com.apple.dock autohide-delay -float "${DOCK_AUTOHIDE_NO_DELAY}"
  defaults write com.apple.dock autohide-time-modifier -float "${DOCK_AUTOHIDE_NO_ANIMATION}"

  # Make Dock icons of hidden applications translucent
  defaults write com.apple.dock showhidden -bool true

  # Don't show recent applications in Dock
  defaults write com.apple.dock show-recents -bool false
}

# -----------------------------------------------------------------------------
# Mission Control & Spaces
# -----------------------------------------------------------------------------

# Configure Mission Control Spaces ordering and grouping.
_mission_control() {
  printf 'Setting Mission Control & Spaces preferences...\n'

  # Don't auto-rearrange Spaces based on most recent use - keeps Space order
  # stable and prevents fullscreen Spaces from being reshuffled after exit
  defaults write com.apple.dock mru-spaces -bool false

  # Each display has its own Space set (required for per-display fullscreen
  # Spaces to be isolated; prevents cross-display Space leakage)
  defaults write com.apple.spaces spans-displays -bool false

  # Group windows by application in Mission Control - makes it easier to spot
  # and close orphaned Spaces left behind by exited fullscreen windows
  defaults write com.apple.dock expose-group-apps -bool true
}

# -----------------------------------------------------------------------------
# Terminal
# -----------------------------------------------------------------------------

# Configure Terminal.app encoding and security settings.
_terminal() {
  printf 'Setting Terminal preferences...\n'

  # Only use UTF-8 (NSStringEncoding 4 = NSUTF8StringEncoding)
  defaults write com.apple.Terminal StringEncodings -array "${STRING_ENCODING_UTF8}"

  # Enable Secure Keyboard Entry; blocks other processes reading keystrokes
  # NOTE: may interfere with some tmux attach setups; disable if needed
  defaults write com.apple.Terminal SecureKeyboardEntry -bool true

  # Disable line marks
  defaults write com.apple.Terminal ShowLineMarks -int "${DISABLE_LINE_MARKS}"
}

# -----------------------------------------------------------------------------
# Time Machine
# -----------------------------------------------------------------------------

# Configure Time Machine backup prompts.
_time_machine() {
  printf 'Setting Time Machine preferences...\n'

  # Don't prompt to use new disks as backup volumes
  defaults write com.apple.TimeMachine DoNotOfferNewDisksForBackup -bool true
}

# -----------------------------------------------------------------------------
# TextEdit
# -----------------------------------------------------------------------------

# Configure TextEdit to default to plain text with UTF-8 encoding.
_textedit() {
  printf 'Setting TextEdit preferences...\n'

  # Plain text mode + UTF-8 by default (RichText is a boolean domain —
  # -int 0 stored an integer the pref may not honor; community canon
  # on macos-defaults.com and mathiasbynens uses -bool false)
  defaults write com.apple.TextEdit RichText -bool false
  defaults write com.apple.TextEdit PlainTextEncoding -int "${TEXT_ENCODING_UTF8}"
  defaults write com.apple.TextEdit PlainTextEncodingForWrite -int "${TEXT_ENCODING_UTF8}"
}

# -----------------------------------------------------------------------------
# Mac App Store
# -----------------------------------------------------------------------------

# Configure Mac App Store update schedule and auto-install policy.
_app_store() {
  printf 'Setting Mac App Store preferences...\n'

  # Enable automatic update checking
  defaults write com.apple.SoftwareUpdate AutomaticCheckEnabled -bool true

  # Auto-install security/critical updates only; leave regular updates manual
  defaults write com.apple.SoftwareUpdate AutomaticDownload \
    -int "${AUTO_DOWNLOAD_DISABLED}"
  defaults write com.apple.SoftwareUpdate CriticalUpdateInstall \
    -int "${CRITICAL_UPDATES_AUTO}"
  defaults write com.apple.commerce AutoUpdate -bool false
}

# -----------------------------------------------------------------------------
# Messages
# -----------------------------------------------------------------------------

# Disable smart quotes and spell checking in Messages.
_messages() {
  printf 'Setting Messages preferences...\n'

  # Disable smart quotes and continuous spell checking
  defaults write com.apple.messageshelper.MessageController \
    SOInputLineSettings -dict-add \
    "automaticQuoteSubstitutionEnabled" -bool false
  defaults write com.apple.messageshelper.MessageController \
    SOInputLineSettings -dict-add \
    "continuousSpellCheckingEnabled" -bool false
}

# -----------------------------------------------------------------------------
# App Restart
# -----------------------------------------------------------------------------

# Restart applications that need it to pick up changed defaults.
_restart_apps() {
  printf 'Restarting affected applications...\n'

  local app
  for app in \
    "cfprefsd" \
    "Dock" \
    "Finder" \
    "Messages" \
    "SystemUIServer" \
    "Terminal"; do
    if ! killall "${app}" 2>/dev/null; then
      # Application not running, skip
      :
    fi
  done
}

# -----------------------------------------------------------------------------
# Entry Point
# -----------------------------------------------------------------------------

# Apply all macOS system defaults and restart affected applications.
main() {
  # Platform guard: pmset/nvram/chflags are macOS-only — fail fast with a
  # clear message instead of tripping the ERR trap deep inside a domain.
  if [[ "$(uname -s)" != "Darwin" ]]; then
    printf 'error: this script is macOS-only (uname: %s)\n' "$(uname -s)" >&2
    return 1
  fi

  # Close System Preferences/Settings to avoid conflicts
  osascript -e 'tell application "System Preferences" to quit' 2>/dev/null
  osascript -e 'tell application "System Settings" to quit' 2>/dev/null

  _general_ui
  _keyboard
  _trackpad_mouse
  _screen
  _finder
  _dock
  _mission_control
  _terminal
  _time_machine
  _textedit
  _app_store
  _messages
  _restart_apps

  printf 'Done. Some changes require a logout/restart to take effect.\n'
}

if [[ "${BASH_SOURCE[0]}" == "$0" ]]; then
  main "$@"
fi
