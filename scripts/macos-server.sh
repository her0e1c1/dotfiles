#!/bin/bash

set -euo pipefail

if [[ "$(uname -s)" != Darwin ]]; then
  echo "macos-server requires macOS" >&2
  exit 1
fi

if (( EUID == 0 )); then
  echo "Run this script as the Mac user whose screen should lock." >&2
  exit 1
fi

script_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
server_user="$(id -un)"

sudo -v

# sysadminctl updates the current user's lock setting and prompts for their password if needed.
lock_status="$(LC_ALL=C sysadminctl -screenLock status 2>&1)"
if [[ "$lock_status" != *"screenLock delay is immediate"* ]]; then
  sysadminctl -screenLock immediate -password -
  lock_status="$(LC_ALL=C sysadminctl -screenLock status 2>&1)"
  if [[ "$lock_status" != *"screenLock delay is immediate"* ]]; then
    printf 'Could not configure immediate screen lock.\n%s\n' "$lock_status" >&2
    exit 1
  fi
fi

# Keep the system awake while letting the display turn off and trigger the lock.
sudo pmset -a sleep 0 displaysleep 10

# Restore access after an outage on Macs that support restarting when power returns.
power_capabilities="$(pmset -g cap)"
if awk '$1 == "autorestart" { found = 1 } END { exit !found }' <<< "$power_capabilities"; then
  sudo pmset -c autorestart 1
fi

enable_remote_access() {
  local group="$1" service="system/$2" plist="/System/Library/LaunchDaemons/$3"

  # The local service access group restricts logins before the listener starts.
  if ! sudo dseditgroup -o read -n /Local/Default "$group" >/dev/null 2>&1; then
    sudo dseditgroup -o create -q -n /Local/Default "$group"
  fi
  sudo dseditgroup -o edit -n /Local/Default -a "$server_user" -t user "$group"

  # Both services are socket-activated. Avoid reloading active remote sessions.
  sudo launchctl enable "$service"
  if ! sudo launchctl print "$service" >/dev/null 2>&1; then
    sudo launchctl bootstrap system "$plist"
  fi
}

enable_remote_access com.apple.access_screensharing com.apple.screensharing com.apple.screensharing.plist
# SSH supports remote dev tools, terminal sessions, and forwarding local model or app ports.
enable_remote_access com.apple.access_ssh com.openssh.sshd ssh.plist

# Enable Stage Manager for the current user.
defaults write com.apple.WindowManager GloballyEnabled -bool true

# Open Mission Control from the bottom-left hot corner without a modifier key.
defaults write com.apple.dock wvous-bl-corner -int 2
defaults write com.apple.dock wvous-bl-modifier -int 0

# shellcheck source=scripts/macos-dock.sh
source "$script_dir/macos-dock.sh"

for app in /Applications/Antigravity.app /Applications/Claude.app; do
  if [[ -d "$app" && "$(defaults read com.apple.dock persistent-apps 2>/dev/null)" != *"file://$app"* ]]; then
    defaults write com.apple.dock persistent-apps -array-add "$(dock_tile "$app")"
  fi
done

# Disable Spaces swipes. Preserve value 1 on the three-finger key for page navigation.
if [[ "$(defaults read com.apple.AppleMultitouchTrackpad TrackpadThreeFingerHorizSwipeGesture 2>/dev/null)" != 1 ]]; then
  defaults write com.apple.AppleMultitouchTrackpad TrackpadThreeFingerHorizSwipeGesture -int 0
fi
defaults write com.apple.AppleMultitouchTrackpad TrackpadFourFingerHorizSwipeGesture -int 0

# Reload the user's Dock if it is running. The next login picks up the settings otherwise.
killall -u "$server_user" Dock 2>/dev/null || true

echo "macOS server settings applied. Screen Sharing and SSH access granted to $server_user."

# macOS requires approval in System Settings to install a local configuration profile.
open "$script_dir/macos-server-icloud.mobileconfig"
echo "In System Settings > General > Device Management, install macOS Server iCloud Restrictions."
