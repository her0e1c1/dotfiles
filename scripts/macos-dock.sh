# shellcheck shell=bash

dock_tile() {
  # Dock uses URL type 15 for file URLs to application bundles.
  printf '<dict>
    <key>tile-type</key><string>file-tile</string>
    <key>tile-data</key><dict>
      <key>file-data</key><dict>
        <key>_CFURLString</key><string>file://%s/</string>
        <key>_CFURLStringType</key><integer>15</integer>
      </dict>
    </dict>
  </dict>' "${1// /%20}"
}
