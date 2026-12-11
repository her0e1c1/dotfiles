#!/bin/bash

set -euo pipefail

script_dir="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"

# Open Mission Control from the bottom-left hot corner without a modifier key.
defaults write com.apple.dock wvous-bl-corner -int 2
defaults write com.apple.dock wvous-bl-modifier -int 0

# shellcheck source=scripts/lib/macos-dock.sh
source "$script_dir/lib/macos-dock.sh"

dock_add /Applications/Antigravity.app
dock_add /Applications/Claude.app

# Disable the four-finger Spaces swipe. macos.sh already clears the three-finger swipes.
defaults write com.apple.AppleMultitouchTrackpad TrackpadFourFingerHorizSwipeGesture -int 0

# Reload the user's Dock if it is running. The next login picks up the settings otherwise.
killall Dock 2>/dev/null || true
