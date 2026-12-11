#!/bin/bash

set -euo pipefail

echo "Configuring macOS settings..."

# shellcheck source=scripts/macos-dock.sh
source "$(dirname "${BASH_SOURCE[0]}")/macos-dock.sh"
dock_begin

defaults write -g AppleInterfaceStyle -string Dark
defaults write -g AppleInterfaceStyleSwitchesAutomatically -bool false
dock_write autohide bool true
dock_write tilesize float 128
# Keep Mission Control Spaces in their current order.
dock_write mru-spaces bool false
defaults write com.apple.WindowManager GloballyEnabled -bool true
# Finder uses Nlsv as the identifier for List view.
defaults write com.apple.finder FXPreferredViewStyle -string Nlsv
defaults write -g ApplePressAndHoldEnabled -bool false

# macOS stores gestures separately for built-in and Bluetooth trackpads.
for domain in com.apple.AppleMultitouchTrackpad com.apple.driver.AppleBluetoothMultitouch.trackpad; do
  defaults write "$domain" Clicking -bool true
  defaults write "$domain" TrackpadThreeFingerDrag -bool true
  # Clear tap-to-drag and swipes that compete with three-finger dragging.
  defaults write "$domain" Dragging -bool false
  defaults write "$domain" TrackpadThreeFingerHorizSwipeGesture -int 0
  defaults write "$domain" TrackpadThreeFingerVertSwipeGesture -int 0
  defaults write "$domain" TrackpadFourFingerVertSwipeGesture -int 2
done

# Keep the per-Mac gesture and tap preferences in sync with the trackpad domains.
defaults -currentHost write -g com.apple.mouse.tapBehavior -int 1
defaults -currentHost write -g com.apple.trackpad.threeFingerDragGesture -bool true
defaults -currentHost write -g com.apple.trackpad.threeFingerHorizSwipeGesture -int 0
defaults -currentHost write -g com.apple.trackpad.threeFingerVertSwipeGesture -int 0
# Use four fingers for App Exposé so three fingers remain available for dragging.
defaults -currentHost write -g com.apple.trackpad.fourFingerVertSwipeGesture -int 2
dock_write showAppExposeGestureEnabled bool true

defaults write -g com.apple.mouse.scaling -float 2.5
defaults write -g com.apple.trackpad.scaling -float 2.5

# Apply the mouse speed immediately. HID represents 2.5 as 2.5 × 65536.
hidutil property --set '{"HIDMouseAcceleration":163840}' >/dev/null

# Finder is supplied by macOS and stays ahead of the pinned apps.
apps=(/Applications/Safari.app /System/Applications/Utilities/Terminal.app
  /Applications/ChatGPT.app "/System/Applications/System Settings.app")
if [[ ${1:-} == macos-server ]]; then
  # Open Mission Control from the bottom-left hot corner without a modifier key.
  dock_write wvous-bl-corner int 2
  dock_write wvous-bl-modifier int 0
  apps+=(/Applications/Antigravity.app /Applications/Claude.app)
  # Disable the four-finger Spaces swipe. macos.sh clears the three-finger swipes above.
  defaults write com.apple.AppleMultitouchTrackpad TrackpadFourFingerHorizSwipeGesture -int 0
fi
dock_pin_apps "${apps[@]}"
dock_finish

echo "macOS settings saved. If needed, log out and back in to apply them."
