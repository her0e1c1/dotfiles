#!/usr/bin/env bats

setup() {
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)
  nvim="$BATS_TEST_DIRNAME/../../home/.local/bin/nvim"

  mkdir -p "$tmp/bin" "$tmp/proj/child" "$tmp/other/sub"
  cat >"$tmp/bin/docker" <<'DOCKER'
#!/usr/bin/env bash
[[ $1 == image ]] || printf '<%s>' "$@"
DOCKER
  chmod +x "$tmp/bin/docker"
  PATH="$tmp/bin:$PATH"

  touch "$tmp/proj/file" "$tmp/proj/child/deep" "$tmp/other/file"
  ln -s proj "$tmp/link"
  cd -- "$tmp/proj" || return
}

expect_opens() {
  echo "argument: $1"
  run "$nvim" "$1"
  echo "$output"
  [[ $status -eq 0 && $output == *"<-v><$tmp/proj:$tmp/proj>"*"<nvim:stable><nvim><$2>" ]]
}

expect_rejects() {
  echo "argument: $1"
  run "$nvim" "$1"
  echo "$output"
  [[ $status -eq 1 && $output == "nvim: $2 is outside "*" from ${2%/*}." ]]
}

@test "a link that leads outside the directory is rejected" {
  ln -s ../other/file out.txt
  ln -s out.txt chain.txt
  ln -s ../other/new out-new
  ln -s ../other/sub sub
  expect_rejects out.txt "$tmp/other/file"
  expect_rejects chain.txt "$tmp/other/file"
  expect_rejects out-new "$tmp/other/new"
  expect_rejects sub/new "$tmp/other/sub/new"
  expect_rejects sub/../file "$tmp/other/file"
}

@test "a link inside the directory opens its target" {
  ln -s child/deep in.txt
  ln -s child in
  expect_opens in.txt "$tmp/proj/child/deep"
  expect_opens in/new "$tmp/proj/child/new"
}

@test "a path that leaves the directory is rejected and one that returns opens" {
  expect_rejects ../other/file "$tmp/other/file"
  expect_rejects "$tmp/other/file" "$tmp/other/file"
  expect_rejects ../proj-other "$tmp/proj-other"
  expect_opens child/../file "$tmp/proj/file"
  expect_opens ../proj/file "$tmp/proj/file"
  expect_opens . "$tmp/proj"
}

@test "a file that does not exist yet opens" {
  expect_opens new "$tmp/proj/new"
  expect_opens new-dir/sub/new "$tmp/proj/new-dir/sub/new"
}

@test "a directory reached through a link opens its files" {
  cd -- "$tmp/link"
  expect_opens file "$tmp/proj/file"
  expect_opens "$tmp/link/file" "$tmp/proj/file"
}

@test "option values are not files" {
  run "$nvim" --listen /tmp/nvim.sock -c "edit ../x" --cmd "/x" -t ../tag +3 file
  echo "$output"
  [[ $status -eq 0 ]]
  [[ $output == *"<nvim:stable><nvim><--listen></tmp/nvim.sock><-c><edit ../x><--cmd></x><-t><../tag><+3><$tmp/proj/file>" ]]
}

@test "NONE and NORC are not files but another config is" {
  run "$nvim" -u NONE -i NONE file
  echo "$output"
  [[ $output == *"<nvim:stable><nvim><-u><NONE><-i><NONE><$tmp/proj/file>" ]]
  run "$nvim" -u NORC NONE
  echo "$output"
  [[ $output == *"<nvim:stable><nvim><-u><NORC><$tmp/proj/NONE>" ]]
  run "$nvim" -u child/deep file
  echo "$output"
  [[ $output == *"<nvim:stable><nvim><-u><$tmp/proj/child/deep><$tmp/proj/file>" ]]
}

@test "arguments of a Lua script reach it unchanged" {
  run "$nvim" -l child/deep --flag x ../y
  echo "$output"
  [[ $output == *"<nvim:stable><nvim><-l><$tmp/proj/child/deep><--flag><x><../y>" ]]
}

@test "every argument after -- is a file" {
  run "$nvim" -- -c +3
  echo "$output"
  [[ $output == *"<nvim:stable><nvim><--><$tmp/proj/-c><$tmp/proj/+3>" ]]
  run "$nvim" -- -c ../other/file
  echo "$output"
  [[ $status -eq 1 && $output == "nvim: $tmp/other/file is outside "* ]]
}

in_terminal() {
  run python3 -c 'import pty, sys; sys.exit(pty.spawn(["bash", "-c", sys.argv[1]]) >> 8)' "$1"
  echo "$output"
}

@test "piped text reaches Neovim's screen through a file that is deleted afterward" {
  export TMPDIR=$tmp
  in_terminal "echo one | '$nvim' -"
  [[ $status -eq 0 && $output == *"<-it><-v><$tmp/nvim."*":/tmp/stdin>"*'<nvim:stable><sh><-c><exec "$@" </tmp/stdin><sh><nvim><->' ]]
  run compgen -G "$tmp/nvim.*"
  [[ $status -eq 1 ]]
}

@test "piped text goes straight to Neovim when it draws no screen" {
  for args in "--headless -" "-es" "-l file"; do
    in_terminal "echo one | '$nvim' $args"
    [[ $status -eq 0 && $output == *"<--rm><-i><--name>"* && $output != *"/tmp/stdin"* ]]
  done
}

@test "no arguments start Neovim alone" {
  run "$nvim"
  echo "$output"
  [[ $status -eq 0 && $output == *"<nvim:stable><nvim>" ]]
}
