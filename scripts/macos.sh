#!/bin/bash

set -euo pipefail

echo "Configuring macOS settings..."

dock_before=$(defaults export com.apple.dock - 2>/dev/null || true)

defaults write -g AppleInterfaceStyle -string Dark
defaults write -g AppleInterfaceStyleSwitchesAutomatically -bool false
defaults write com.apple.dock autohide -bool true
defaults write com.apple.dock tilesize -float 128
defaults write com.apple.dock mru-spaces -bool false
defaults write com.apple.WindowManager GloballyEnabled -bool true
defaults write com.apple.finder FXPreferredViewStyle -string Nlsv
defaults write -g ApplePressAndHoldEnabled -bool false

for domain in com.apple.AppleMultitouchTrackpad com.apple.driver.AppleBluetoothMultitouch.trackpad; do
  defaults write "$domain" Clicking -bool true
  defaults write "$domain" TrackpadThreeFingerDrag -bool true
  defaults write "$domain" Dragging -bool false
  defaults write "$domain" TrackpadThreeFingerHorizSwipeGesture -int 0
  defaults write "$domain" TrackpadThreeFingerVertSwipeGesture -int 0
  defaults write "$domain" TrackpadFourFingerVertSwipeGesture -int 2
done

defaults -currentHost write -g com.apple.mouse.tapBehavior -int 1
defaults -currentHost write -g com.apple.trackpad.threeFingerDragGesture -bool true
defaults -currentHost write -g com.apple.trackpad.threeFingerHorizSwipeGesture -int 0
defaults -currentHost write -g com.apple.trackpad.threeFingerVertSwipeGesture -int 0
defaults -currentHost write -g com.apple.trackpad.fourFingerVertSwipeGesture -int 2
defaults write com.apple.dock showAppExposeGestureEnabled -bool true

defaults write -g com.apple.mouse.scaling -float 2.5
defaults write -g com.apple.trackpad.scaling -float 2.5

hidutil property --set '{"HIDMouseAcceleration":163840}' >/dev/null

apps=(/Applications/Safari.app /System/Applications/Utilities/Terminal.app
  /Applications/ChatGPT.app "/System/Applications/System Settings.app")
if [[ ${1:-} == macos-server ]]; then
  defaults write com.apple.dock wvous-bl-corner -int 2
  defaults write com.apple.dock wvous-bl-modifier -int 0
  apps+=(/Applications/Antigravity.app /Applications/Claude.app)
fi

urls=()
for app in "${apps[@]}"; do
  [[ ! -d "$app" ]] || urls+=("file://${app// /%20}")
done
pinned=$(defaults read com.apple.dock persistent-apps 2>/dev/null |
  sed -n 's|.*"_CFURLString" = "\(.*[^/]\)/*";|\1|p' || true)
if [[ "$pinned" != "$(printf '%s\n' "${urls[@]}")" ]]; then
  defaults write com.apple.dock persistent-apps -array
  for url in "${urls[@]}"; do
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
