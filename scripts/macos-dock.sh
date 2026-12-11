# shellcheck shell=bash

dock_begin() {
  dock_before=$(defaults export com.apple.dock - 2>/dev/null || true)
  dock_changed=false
}

dock_finish() {
  if [[ $dock_changed == true ]]; then
    killall Dock 2>/dev/null || true
  fi
}

# Compare the managed keys, not volatile Dock metadata.
dock_read() {
  printf '%s' "$dock_before" | plutil -extract "$1" raw -expect "$2" -o - - 2>/dev/null
}

dock_write() {
  local key=$1 type=$2 value=$3 plist_type=$2 expected=$3
  [[ $type != int ]] || plist_type=integer
  # plutil renders raw floats with six decimal places.
  [[ $type != float ]] || printf -v expected "%.6f" "$value"
  if [[ "$(dock_read "$key" "$plist_type")" != "$expected" ]]; then
    defaults write com.apple.dock "$key" "-$type" "$value"
    dock_changed=true
  fi
}

# Keep existing tiles when the installed apps are already pinned in the desired order.
dock_pin_apps() {
  local app i count unchanged=true
  local urls=()
  for app in "$@"; do
    [[ ! -d "$app" ]] || urls+=("file://${app// /%20}/")
  done
  count=$(dock_read persistent-apps array) || count=-1
  if [[ $count == "${#urls[@]}" ]]; then
    for ((i = 0; i < count; i++)); do
      if [[ "$(dock_read "persistent-apps.$i.tile-data.file-data._CFURLString" string)" != "${urls[i]}" ||
        "$(dock_read "persistent-apps.$i.tile-type" string)" != file-tile ]]; then
        unchanged=false
        break
      fi
    done
  else
    unchanged=false
  fi
  [[ $unchanged == false ]] || return 0

  defaults write com.apple.dock persistent-apps -array
  for app in "${urls[@]}"; do
    # Dock uses URL type 15 for file URLs to application bundles.
    defaults write com.apple.dock persistent-apps -array-add "<dict>
    <key>tile-type</key><string>file-tile</string>
    <key>tile-data</key><dict>
      <key>file-data</key><dict>
        <key>_CFURLString</key><string>$app</string>
        <key>_CFURLStringType</key><integer>15</integer>
      </dict>
    </dict>
  </dict>"
  done
  dock_changed=true
}
