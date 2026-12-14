# shellcheck shell=bash

# The launchd agent that runs scripts/auto-update.sh every hour, which AUTO_UPDATE=on in $ENV_FILE
# turns on. Shared by the auto-update sync step and doctor.sh. Runs under macOS /bin/bash 3.2.

AUTO_UPDATE_LABEL=com.github.her0e1c1.dotfiles.auto-update
AUTO_UPDATE_PLIST="$HOME/Library/LaunchAgents/$AUTO_UPDATE_LABEL.plist"

auto_update_enabled() {
  [[ -f "$ENV_FILE" && "$(sed -n 's/^AUTO_UPDATE=//p' "$ENV_FILE")" == on ]]
}

# The first run comes an hour after loading, so turning it on never resets ~/dotfiles mid-sync.
auto_update_plist() {
  cat <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key>
  <string>$AUTO_UPDATE_LABEL</string>
  <key>ProgramArguments</key>
  <array>
    <string>/bin/bash</string>
    <string>$DOTFILES_DIR/scripts/auto-update.sh</string>
  </array>
  <key>StartInterval</key>
  <integer>3600</integer>
</dict>
</plist>
EOF
}

auto_update_loaded() {
  launchctl print "gui/$(id -u)/$AUTO_UPDATE_LABEL" >/dev/null 2>&1
}

# Succeed when the agent on disk matches auto_update_plist and launchd has it loaded.
auto_update_installed() {
  [[ "$(cat "$AUTO_UPDATE_PLIST" 2>/dev/null)" == "$(auto_update_plist)" ]] && auto_update_loaded
}

# The auto-update sync step. Install and load the agent when it is on, and remove it when it is off.
sync_auto_update() {
  local domain
  domain="gui/$(id -u)"
  if ! auto_update_enabled; then
    if [[ -e "$AUTO_UPDATE_PLIST" ]]; then
      launchctl bootout "$domain" "$AUTO_UPDATE_PLIST" 2>/dev/null || true
      rm "$AUTO_UPDATE_PLIST"
      echo "  removed: the hourly auto-update agent"
    else
      echo "Skipping the hourly auto-update: AUTO_UPDATE=on is not set in .env"
    fi
    return
  fi
  auto_update_installed && return 0
  info "Installing the hourly auto-update agent..."
  # launchd keeps the old definition until the agent is unloaded.
  auto_update_loaded && launchctl bootout "$domain/$AUTO_UPDATE_LABEL"
  mkdir -p "$(dirname "$AUTO_UPDATE_PLIST")"
  auto_update_plist >"$AUTO_UPDATE_PLIST"
  launchctl bootstrap "$domain" "$AUTO_UPDATE_PLIST" || error "Failed to load $AUTO_UPDATE_PLIST"
}
