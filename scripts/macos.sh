#!/bin/bash

set -euo pipefail

if [[ "$OSTYPE" != darwin* ]]; then
  echo "Skipping macOS settings on $OSTYPE"
  exit 0
fi

env_file="$(CDPATH='' cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)/.env"

validate_hostname() {
  local LC_ALL=C
  if [[ ! "$1" =~ ^[a-zA-Z0-9]([a-zA-Z0-9-]{0,61}[a-zA-Z0-9])?\.local$ ]]; then
    printf 'Set MACOS_HOSTNAME to a name such as mini.local in %s.\n' "$env_file" >&2
    exit 1
  fi
}

if [[ -e "$env_file" || -L "$env_file" ]]; then
  macos_hostname="$(sed -n 's/^MACOS_HOSTNAME=//p' "$env_file")"
  validate_hostname "$macos_hostname"
else
  default_hostname="$(id -un).local"
  if ! IFS= read -r -p "macOS hostname [$default_hostname]: " macos_hostname </dev/tty; then
    printf 'Run setup from a terminal or create %s with MACOS_HOSTNAME=mini.local.\n' "$env_file" >&2
    exit 1
  fi
  macos_hostname="${macos_hostname:-$default_hostname}"
  validate_hostname "$macos_hostname"
  (set -o noclobber; printf 'MACOS_HOSTNAME=%s\n' "$macos_hostname" > "$env_file")
fi

if [[ "${1:-}" == --prepare-env ]]; then
  exit 0
fi

echo "Configuring macOS settings..."

sudo scutil --set HostName "$macos_hostname"
# Bonjour appends .local to the LocalHostName.
sudo scutil --set LocalHostName "${macos_hostname%.local}"

defaults write -g AppleInterfaceStyle -string Dark
defaults write -g AppleInterfaceStyleSwitchesAutomatically -bool false
defaults write com.apple.dock autohide -bool true
defaults write com.apple.dock tilesize -float 128
# Keep Mission Control Spaces in their current order.
defaults write com.apple.dock mru-spaces -bool false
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
defaults write com.apple.dock showAppExposeGestureEnabled -bool true

defaults write -g com.apple.mouse.scaling -float 2.5
defaults write -g com.apple.trackpad.scaling -float 2.5

# Apply the mouse speed immediately. HID represents 2.5 as 2.5 × 65536.
if command -v hidutil >/dev/null 2>&1; then
  hidutil property --set '{"HIDMouseAcceleration":163840}'
fi

# Use Foundation to update the nested Terminal profiles while preserving their other settings.
osascript -l JavaScript <<'JXA'
ObjC.import("Foundation");

const prefs = $.NSUserDefaults.alloc.initWithSuiteName("com.apple.Terminal");
const terminal = $.NSBundle.bundleWithPath("/System/Applications/Utilities/Terminal.app");
const profilesKey = "Window Settings";
const builtInDirectory = "Initial Settings";
let profiles = prefs.dictionaryForKey(profilesKey).mutableCopy;

// Keep the full set of bundled profiles when Terminal has no saved profiles yet.
if (!profiles) {
  profiles = $.NSMutableDictionary.alloc.init;
  const paths = terminal.pathsForResourcesOfTypeInDirectory("terminal", builtInDirectory);
  for (const path of ObjC.deepUnwrap(paths)) {
    const name = ObjC.unwrap($(path).lastPathComponent.stringByDeletingPathExtension);
    profiles.setObjectForKey($.NSDictionary.dictionaryWithContentsOfFile(path), name);
  }
}

if (ObjC.unwrap(profiles.objectForKey("Basic")) === undefined) {
  const path = terminal.pathForResourceOfTypeInDirectory("Basic", "terminal", builtInDirectory);
  profiles.setObjectForKey($.NSDictionary.dictionaryWithContentsOfFile(path), "Basic");
}

// macOS 27's menu uses integer tag 1 for Both Option keys. Older Terminal versions use a checkbox.
const optionAsMeta = $.NSProcessInfo.processInfo.operatingSystemVersion.majorVersion >= 27
  ? $.NSNumber.numberWithInt(1)
  : $.NSNumber.numberWithBool(true);

for (const name of ObjC.deepUnwrap(profiles.allKeys)) {
  const profile = profiles.objectForKey(name).mutableCopy;
  profile.setObjectForKey(optionAsMeta, "useOptionAsMetaKey");
  profiles.setObjectForKey(profile, name);
}
prefs.setObjectForKey(profiles, profilesKey);
prefs.setObjectForKey($("Basic"), "Default Window Settings");
prefs.setObjectForKey($("Basic"), "Startup Window Settings");
if (!prefs.synchronize) {
  throw new Error("Could not save Terminal preferences");
}
JXA

# Terminal loads saved profiles on launch, so an open window can retain the old keyboard setting.
echo "If Terminal is open, quit it with Command-Q and reopen it to apply Option as Meta."

echo "Configuring macOS Dock..."

# shellcheck source=scripts/macos-dock.sh
source "$(dirname "${BASH_SOURCE[0]}")/macos-dock.sh"

dock_apps=(
  /Applications/Safari.app
  /System/Applications/Utilities/Terminal.app
)

if [[ -d /Applications/ChatGPT.app ]]; then
  dock_apps+=(/Applications/ChatGPT.app)
fi

dock_apps+=("/System/Applications/System Settings.app")

dock_tiles=()
for app in "${dock_apps[@]}"; do
  if [[ ! -d "$app" ]]; then
    printf 'Cannot configure Dock: application not found at %s\n' "$app" >&2
    exit 1
  fi
  dock_tiles+=("$(dock_tile "$app")")
done

# Finder is supplied by macOS and stays ahead of the pinned apps.
defaults write com.apple.dock persistent-apps -array "${dock_tiles[@]}"

# Without a running Dock, the saved preferences apply at the next login.
if pgrep -u "$UID" -x Dock >/dev/null; then
  killall Dock
fi

echo "macOS system, input, Dock, and Terminal settings saved. If needed, log out and back in to apply them."
