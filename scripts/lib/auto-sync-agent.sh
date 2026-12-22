# shellcheck shell=bash

# The launchd agent that runs scripts/auto-sync.sh every hour, which AUTO_SYNC=1 in $ENV_FILE
# turns on. Shared by the auto-sync sync step and doctor.sh. Runs under macOS /bin/bash 3.2.

AUTO_SYNC_LABEL=com.github.her0e1c1.dotfiles.auto-sync
AUTO_SYNC_PLIST="$HOME/Library/LaunchAgents/$AUTO_SYNC_LABEL.plist"
# The log of the last run, which exists only when that run failed.
AUTO_SYNC_FAILED_LOG="$HOME/Library/Logs/dotfiles-auto-sync.failed.log"
# Exists while launchd may run an older definition than the plist. It does not follow XDG_STATE_HOME,
# because the job does not see what the shell profile exports.
AUTO_SYNC_RELOAD="$HOME/.local/state/dotfiles/auto-sync-reload"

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

auto_sync_failed() {
  [[ -e "$AUTO_SYNC_FAILED_LOG" ]]
}

# Succeed when the agent on disk matches auto_sync_plist and launchd has it loaded. The hourly job
# cannot reload itself, so a pending reload must not make it fail.
auto_sync_installed() {
  [[ "$(cat "$AUTO_SYNC_PLIST" 2>/dev/null)" == "$(auto_sync_plist)" ]] && auto_sync_loaded &&
    [[ -n "${AUTO_SYNC_JOB:-}" || ! -e "$AUTO_SYNC_RELOAD" ]]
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
    # In the hourly job, bootout also kills this script, so it comes last.
    rm -f "$AUTO_SYNC_PLIST" "$AUTO_SYNC_RELOAD"
    # bootout can succeed while the job is still stopping, so ask launchd what is left.
    ! auto_sync_loaded || launchctl bootout "$domain/$AUTO_SYNC_LABEL" || true
    ! auto_sync_loaded || error "Failed to stop the hourly auto-sync agent: launchd still has $AUTO_SYNC_LABEL loaded"
    echo "  removed: the hourly auto-sync agent"
    return
  fi
  auto_sync_installed && return 0
  info "Installing the hourly auto-sync agent..."
  mkdir -p "$(dirname "$AUTO_SYNC_PLIST")" "$(dirname "$AUTO_SYNC_RELOAD")"
  # launchd keeps the old definition until the agent is unloaded, and unloading it kills the job.
  if [[ -n "${AUTO_SYNC_JOB:-}" ]] && auto_sync_loaded; then
    touch "$AUTO_SYNC_RELOAD"
    auto_sync_plist >"$AUTO_SYNC_PLIST"
    echo "  The new definition takes effect at the next login, or when you run mise run sync"
    return
  fi
  auto_sync_loaded && launchctl bootout "$domain/$AUTO_SYNC_LABEL"
  auto_sync_plist >"$AUTO_SYNC_PLIST"
  launchctl bootstrap "$domain" "$AUTO_SYNC_PLIST" || error "Failed to load $AUTO_SYNC_PLIST"
  rm -f "$AUTO_SYNC_RELOAD"
}
