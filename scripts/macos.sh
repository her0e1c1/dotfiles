#!/bin/bash

set -euo pipefail

echo "Configuring macOS settings..."

defaults write -g AppleInterfaceStyle -string Dark
defaults write -g AppleInterfaceStyleSwitchesAutomatically -bool false
defaults write com.apple.dock autohide -bool true
defaults write com.apple.dock tilesize -float 128
# Keep Mission Control Spaces in their current order.
defaults write com.apple.dock mru-spaces -bool false
# Enable Stage Manager to group open windows.
defaults write com.apple.WindowManager GloballyEnabled -bool true
# Finder uses Nlsv as the identifier for List view.
defaults write com.apple.finder FXPreferredViewStyle -string Nlsv
# Repeat character keys instead of opening the accent menu.
defaults write -g ApplePressAndHoldEnabled -bool false

# macOS stores gestures separately for built-in and Bluetooth trackpads.
for domain in com.apple.AppleMultitouchTrackpad com.apple.driver.AppleBluetoothMultitouch.trackpad; do
  # Tap to click without physically pressing the trackpad.
  defaults write "$domain" Clicking -bool true
  defaults write "$domain" TrackpadThreeFingerDrag -bool true
  # Clear tap-to-drag and swipes that compete with three-finger dragging.
  defaults write "$domain" Dragging -bool false
  defaults write "$domain" TrackpadThreeFingerHorizSwipeGesture -int 0
  defaults write "$domain" TrackpadThreeFingerVertSwipeGesture -int 0
  # Use four fingers for App Exposé.
  defaults write "$domain" TrackpadFourFingerVertSwipeGesture -int 2
done

# Keep the per-Mac gesture and tap preferences in sync with the trackpad domains.
defaults -currentHost write -g com.apple.mouse.tapBehavior -int 1
defaults -currentHost write -g com.apple.trackpad.threeFingerDragGesture -bool true
defaults -currentHost write -g com.apple.trackpad.threeFingerHorizSwipeGesture -int 0
defaults -currentHost write -g com.apple.trackpad.threeFingerVertSwipeGesture -int 0
# Use four fingers for App Exposé so three fingers remain available for dragging.
defaults -currentHost write -g com.apple.trackpad.fourFingerVertSwipeGesture -int 2
defaults write com.apple.dock showAppExposeGestureEnabled -bool true

defaults write -g com.apple.mouse.scaling -float 2.5
defaults write -g com.apple.trackpad.scaling -float 2.5

# Apply the mouse speed immediately. HID represents 2.5 as 2.5 × 65536.
hidutil property --set '{"HIDMouseAcceleration":163840}' >/dev/null

# shellcheck source=scripts/macos-dock.sh
source "$(dirname "${BASH_SOURCE[0]}")/macos-dock.sh"

# Finder is supplied by macOS and stays ahead of the pinned apps.
defaults write com.apple.dock persistent-apps -array
for app in /Applications/Safari.app /System/Applications/Utilities/Terminal.app \
  /Applications/ChatGPT.app "/System/Applications/System Settings.app"; do
  dock_add "$app"
done
killall Dock 2>/dev/null || true

echo "macOS settings saved. If needed, log out and back in to apply them."
