# shellcheck shell=bash

# The launchd agent that runs scripts/auto-sync.sh every hour, which AUTO_SYNC=1 in $ENV_FILE
# turns on. Shared by the auto-sync sync step and doctor.sh. Runs under macOS /bin/bash 3.2.

AUTO_SYNC_LABEL=com.github.her0e1c1.dotfiles.auto-sync
AUTO_SYNC_PLIST="$HOME/Library/LaunchAgents/$AUTO_SYNC_LABEL.plist"

# The first run comes an hour after loading, so turning it on never resets ~/dotfiles mid-sync.
auto_sync_plist() {
  cat <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key>
  <string>$AUTO_SYNC_LABEL</string>
  <key>ProgramArguments</key>
  <array>
    <string>/bin/bash</string>
    <string>$DOTFILES_DIR/scripts/auto-sync.sh</string>
  </array>
  <key>StartInterval</key>
  <integer>3600</integer>
</dict>
</plist>
EOF
}

auto_sync_loaded() {
  launchctl print "gui/$(id -u)/$AUTO_SYNC_LABEL" >/dev/null 2>&1
}

# Succeed when the agent on disk matches auto_sync_plist and launchd has it loaded.
auto_sync_installed() {
  [[ "$(cat "$AUTO_SYNC_PLIST" 2>/dev/null)" == "$(auto_sync_plist)" ]] && auto_sync_loaded
}

# The auto-sync sync step. Install and load the agent when it is on, and remove it when it is off.
sync_auto_sync() {
  local domain
  domain="gui/$(id -u)"
  if ! env_set AUTO_SYNC; then
    if [[ ! -e "$AUTO_SYNC_PLIST" ]] && ! auto_sync_loaded; then
      echo "Skipping the hourly auto-sync: AUTO_SYNC is not set in .env"
      return
    fi
    rm -f "$AUTO_SYNC_PLIST"
    # bootout can succeed while the job is still stopping, so ask launchd what is left.
    ! auto_sync_loaded || launchctl bootout "$domain/$AUTO_SYNC_LABEL" || true
    ! auto_sync_loaded || error "Failed to stop the hourly auto-sync agent: launchd still has $AUTO_SYNC_LABEL loaded"
    echo "  removed: the hourly auto-sync agent"
    return
  fi
  auto_sync_installed && return 0
  info "Installing the hourly auto-sync agent..."
  # launchd keeps the old definition until the agent is unloaded.
  auto_sync_loaded && launchctl bootout "$domain/$AUTO_SYNC_LABEL"
  mkdir -p "$(dirname "$AUTO_SYNC_PLIST")"
  auto_sync_plist >"$AUTO_SYNC_PLIST"
  launchctl bootstrap "$domain" "$AUTO_SYNC_PLIST" || error "Failed to load $AUTO_SYNC_PLIST"
}
