# shellcheck shell=bash

# Append an app to the Dock unless it is missing or already pinned.
dock_add() {
  local app="$1"
  [[ -d "$app" ]] || return 0
  [[ "$(defaults read com.apple.dock persistent-apps 2>/dev/null)" != *"file://${app// /%20}/"* ]] || return 0
  # Dock uses URL type 15 for file URLs to application bundles.
  defaults write com.apple.dock persistent-apps -array-add "<dict>
    <key>tile-type</key><string>file-tile</string>
    <key>tile-data</key><dict>
      <key>file-data</key><dict>
        <key>_CFURLString</key><string>file://${app// /%20}/</string>
        <key>_CFURLStringType</key><integer>15</integer>
      </dict>
    </dict>
  </dict>"
}
