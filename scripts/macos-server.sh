#!/bin/bash

set -euo pipefail

if ((EUID == 0)); then
  echo "Run this script as the Mac user whose screen should lock." >&2
  exit 1
fi

script_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
server_user="$USER"

sudo -v

lock_status="$(LC_ALL=C sysadminctl -screenLock status 2>&1)"
if [[ "$lock_status" != *"screenLock delay is immediate"* ]]; then
  sysadminctl -screenLock immediate -password -
fi

sudo pmset -a sleep 0 displaysleep 10

if [[ "$(pmset -g cap)" == *autorestart* ]]; then
  sudo pmset -c autorestart 1
fi

enable_remote_access() {
  local group="$1" service="system/$2" plist="/System/Library/LaunchDaemons/$3"

  if ! sudo dseditgroup -o read -n /Local/Default "$group" >/dev/null 2>&1; then
    sudo dseditgroup -o create -q -n /Local/Default "$group"
  fi
  sudo dseditgroup -o edit -n /Local/Default -a "$server_user" -t user "$group"

  sudo launchctl enable "$service"
  if ! sudo launchctl print "$service" >/dev/null 2>&1; then
    sudo launchctl bootstrap system "$plist"
  fi
}

enable_remote_access com.apple.access_screensharing com.apple.screensharing com.apple.screensharing.plist
enable_remote_access com.apple.access_ssh com.openssh.sshd ssh.plist

echo "macOS server settings applied. Screen Sharing and SSH access granted to $server_user."

open "$script_dir/macos-server-icloud.mobileconfig"
echo "In System Settings > General > Device Management, install macOS Server iCloud Restrictions."
