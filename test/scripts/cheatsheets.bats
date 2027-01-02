#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  script=$BATS_TEST_DIRNAME/../../scripts/generate-cheatsheets.sh
  cd "$BATS_TEST_TMPDIR" || return
  git init -q
  mkdir -p gcp home/.config/shell home/.config/karabiner neovim/nvim/lua/plugins neovim/nvim/lua/custom \
    neovim/nvim/after/ftplugin
  touch gcp/shell.bash home/.config/shell/profile home/.config/shell/completion.sh home/.inputrc home/.tigrc \
    home/.tmux.conf neovim/nvim/lua/plugins/snacks.lua neovim/nvim/lua/plugins/flash.lua \
    neovim/nvim/after/ftplugin/netrw.lua neovim/nvim/after/ftplugin/markdown.lua \
    neovim/nvim/lua/custom/dashboard.lua
  echo '{"profiles": []}' >home/.config/karabiner/karabiner.json
}

rows() {
  local keys description
  while IFS='|' read -r keys description; do
    grep -qxE "\| $keys +\| $description +\|" "docs/cheatsheets/$1" || {
      echo "docs/cheatsheets/$1 has no row: $keys | $description"
      return 1
    }
  done
}

@test "writes one row per CHEATS: comment with the distinct keys of the bindings below it" {
  cat >home/.tmux.conf <<'EOF'
set-option -g prefix M-u
# CHEATS: Resize the pane
bind -r Up resize-pane -U 5
bind -r Down resize-pane -D 5
# CHEATS: Toggle zoom
bind -n M-j resize-pane -Z
EOF
  cat >home/.tigrc <<'EOF'
# CHEATS: Commit
bind generic C !git commit -v
bind main C !git commit -v
bind generic d none
EOF

  run "$script"

  [[ $status -eq 0 ]]
  rows tmux.md <<'EOF'
`M-u Up`, `M-u Down`|Resize the pane
`M-j`|Toggle zoom
EOF
  rows tig.md <<'EOF'
`generic:C`, `main:C`|Commit
EOF
  rows README.md <<'EOF'
\[tmux.md\]\(tmux.md\)|`home/.tmux.conf`
EOF
}

@test "names readline keys as they are typed" {
  cat >home/.config/shell/profile <<'EOF'
bind -s | grep "shortcuts"
# CHEATS: Edit the command
bind '"\ei": edit-and-execute-command'
# CHEATS: Show shortcuts
__bind_command "\em?" 'shortcuts'
# CHEATS: Search history
bind -x '"\C-xr": search'
  # CHEATS: Insert paths
  bind -x '"\C-t": my open list --insert'
EOF
  cat >home/.inputrc <<'EOF'
# CHEATS: History
"\e[A": history-search-backward
"\eOA": history-search-backward
# CHEATS: Complete
TAB: menu-complete
EOF

  run "$script"

  [[ $status -eq 0 ]]
  rows shell-cli.md <<'EOF'
`Alt-i`|Edit the command
`Alt-m \?`|Show shortcuts
`Ctrl-x r`|Search history
`Ctrl-t`|Insert paths
`Up`|History
`Tab`|Complete
EOF
}

@test "fails naming each binding with no CHEATS: comment and each comment with no binding" {
  printf 'bind h split-window\n' >home/.tmux.conf
  printf 'bind generic d none\nbind refs dd !git branch -D %%(branch)\n' >home/.tigrc
  cat >home/.config/shell/profile <<'EOF'
helper() { :; }
alias g=git
__bind_command "\ed" 'my hd go'
# CHEATS: Nothing
echo
EOF
  printf '"\\e[A": history-search-backward\n' >home/.inputrc

  run "$script"

  [[ $status -eq 1 ]]
  [[ $output == *"home/.tmux.conf:1: binding with no CHEATS: comment above it"* ]]
  [[ $output == *"home/.tigrc:2: binding with no CHEATS: comment above it"* ]]
  [[ $output != *"home/.tigrc:1:"* ]]
  [[ $output != *"profile:1:"* ]]
  [[ $output == *"home/.config/shell/profile:2: binding with no CHEATS: comment above it"* ]]
  [[ $output == *"home/.config/shell/profile:3: binding with no CHEATS: comment above it"* ]]
  [[ $output == *"home/.config/shell/profile:4: CHEATS: comment above no binding"* ]]
  [[ $output == *"home/.inputrc:1: binding with no CHEATS: comment above it"* ]]
  [[ ! -e docs/cheatsheets ]]
}

@test "lists shell functions and Neovim keymaps only when they have a CHEATS: comment" {
  cat >home/.config/shell/profile <<'EOF'
# CHEATS: Unpack an archive
extract() {
  :
}
helper() { :; }
EOF
  cat >neovim/nvim/lua/plugins/snacks.lua <<'EOF'
local keys = {
  -- CHEATS: Pick a line
  { "<leader>sb", buffer_lines, desc = "Buffer Lines" },

  { "<leader>z", zen, desc = "Zen" },
}
-- CHEATS: Find files
pair("ff", "fF", "Find Files", function(dir)
  Snacks.picker.files({ cwd = dir })
end)
EOF
  cat >neovim/nvim/after/ftplugin/netrw.lua <<'EOF'
-- CHEATS: Show keymaps
vim.keymap.set("n", "?", function()
  require("which-key").show({ global = false })
end)
EOF
  cat >neovim/nvim/lua/custom/dashboard.lua <<'EOF'
-- CHEATS: Quit
{ icon = " ", key = "q", desc = "Quit", action = ":qa" },
EOF

  run "$script"

  [[ $status -eq 0 ]]
  rows shell-cli.md <<'EOF'
`extract`|Unpack an archive
EOF
  run ! grep -q helper docs/cheatsheets/shell-cli.md
  rows nvim.md <<'EOF'
`<leader>sb`|Pick a line
`<leader>ff`, `<leader>fF`|Find files
`\?`|Show keymaps
`q`|Quit
EOF
  run ! grep -q '<leader>z' docs/cheatsheets/nvim.md
  run ! grep -q which-key docs/cheatsheets/nvim.md
}

@test "lists Karabiner remaps and rule descriptions" {
  cat >home/.config/karabiner/karabiner.json <<'EOF'
{"profiles": [{
  "simple_modifications": [{"from": {"key_code": "japanese_kana"}, "to": [{"key_code": "left_control"}]}],
  "complex_modifications": {"rules": [{"description": "Arrows", "manipulators": [
    {"from": {"key_code": "h", "modifiers": {"mandatory": ["right_command"]}}},
    {"from": {"key_code": "j", "modifiers": {"mandatory": ["right_command"]}}}
  ]}]}
}]}
EOF

  run "$script"

  [[ $status -eq 0 ]]
  rows karabiner.md <<'EOF'
`japanese_kana`|`left_control`
`right_command\+h`, `right_command\+j`|Arrows
EOF
}

@test "--check fails on a changed page or an unexpected file, and passes on generated pages" {
  printf '# CHEATS: Split\nbind h split-window\n' >home/.tmux.conf
  "$script"

  run "$script" --check
  [[ $status -eq 0 ]]

  printf '# CHEATS: Split the pane\nbind h split-window\n' >home/.tmux.conf
  run "$script" --check
  [[ $status -eq 1 ]]
  [[ $output == *"+| \`C-b h\` | Split the pane |"* ]]

  "$script"
  touch docs/cheatsheets/notes.md
  run "$script" --check
  [[ $status -eq 1 ]]
  [[ $output == *"Only in docs/cheatsheets: notes.md"* ]]

  "$script"
  [[ ! -e docs/cheatsheets/notes.md ]]
}
