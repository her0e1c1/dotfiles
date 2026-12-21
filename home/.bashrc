# shellcheck shell=bash
# ble.sh highlights the command line as you type. Its README loads it first without attaching and
# attaches last, so it sees the profile's bindings and hooks. It needs a terminal, so a shell that
# reads commands from a pipe, such as the CI completion test, skips it.
if [[ $- == *i* && -t 0 && -t 1 ]] && blesh=$(mise where github:akinomyoga/ble.sh 2>/dev/null); then
  # shellcheck source=/dev/null
  source -- "$blesh/ble.sh" --noattach
fi
# shellcheck source=.config/shell/profile
source ~/.config/shell/profile
if [[ -n ${BLE_VERSION-} ]]; then
  # Color file names on the command line and in the completion menu from LS_COLORS, as ls does.
  bleopt filename_ls_colors="$LS_COLORS"
  # Share history across shells after each command, which the profile does by hand without ble.sh.
  bleopt history_share=1
  # The default suggestion and completed text sit on a light gray background. Use Tokyo Night's
  # comment gray and selection blue, the colors nvim shows, instead.
  ble-face auto_complete=fg=#565f89 region_insert=bg=#283457
  # Up, Down and Ctrl-x r start a history search mode, where Enter only leaves the search. Run the
  # line on Enter, as Readline does.
  ble-bind -m nsearch -f C-m nsearch/accept-line -f RET nsearch/accept-line
  ble-bind -m isearch -f C-m isearch/accept-line -f RET isearch/accept-line
  ble-attach
fi
