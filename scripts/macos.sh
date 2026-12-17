#!/bin/bash

set -euo pipefail

echo "Configuring macOS settings..."

# The Dock reloads its settings only when it restarts, so restart it below only if they change.
dock_before=$(defaults export com.apple.dock - 2>/dev/null || true)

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

apps=(/Applications/Safari.app /System/Applications/Utilities/Terminal.app
  /Applications/ChatGPT.app "/System/Applications/System Settings.app")
if [[ ${1:-} == macos-server ]]; then
  # Open Mission Control from the bottom-left hot corner without a modifier key.
  defaults write com.apple.dock wvous-bl-corner -int 2
  defaults write com.apple.dock wvous-bl-modifier -int 0
  apps+=(/Applications/Antigravity.app /Applications/Claude.app)
  # Disable the four-finger Spaces swipe on built-in and Bluetooth trackpads, like the
  # three-finger swipes above.
  for domain in com.apple.AppleMultitouchTrackpad com.apple.driver.AppleBluetoothMultitouch.trackpad; do
    defaults write "$domain" TrackpadFourFingerHorizSwipeGesture -int 0
  done
  defaults -currentHost write -g com.apple.trackpad.fourFingerHorizSwipeGesture -int 0
fi

# Finder is supplied by macOS and stays ahead of the pinned apps.
urls=()
for app in "${apps[@]}"; do
  [[ ! -d "$app" ]] || urls+=("file://${app// /%20}")
done
# Rewrite the pinned apps only when they differ. The Dock drops the trailing slash of some URLs.
pinned=$(defaults read com.apple.dock persistent-apps 2>/dev/null |
  sed -n 's|.*"_CFURLString" = "\(.*[^/]\)/*";|\1|p' || true)
if [[ "$pinned" != "$(printf '%s\n' "${urls[@]}")" ]]; then
  defaults write com.apple.dock persistent-apps -array
  for url in "${urls[@]}"; do
    # Dock uses URL type 15 for file URLs to application bundles.
    defaults write com.apple.dock persistent-apps -array-add "<dict>
    <key>tile-type</key><string>file-tile</string>
    <key>tile-data</key><dict>
      <key>file-data</key><dict>
        <key>_CFURLString</key><string>$url/</string>
        <key>_CFURLStringType</key><integer>15</integer>
      </dict>
    </dict>
  </dict>"
  done
fi

if [[ "$(defaults export com.apple.dock - 2>/dev/null || true)" != "$dock_before" ]]; then
  killall Dock 2>/dev/null || true
fi

echo "macOS settings saved. If needed, log out and back in to apply them."
