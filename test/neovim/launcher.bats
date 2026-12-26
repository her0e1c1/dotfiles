#!/usr/bin/env bats

# Run the nvim launcher with a stub docker. The container sees only the mounted directory, so a file
# outside it would open empty, and its edits would not reach the host.

setup() {
  # The launcher prints resolved paths, and the macOS temporary directory is behind a link.
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)
  nvim="$BATS_TEST_DIRNAME/../../home/.local/bin/nvim"

  mkdir -p "$tmp/bin" "$tmp/proj/child" "$tmp/other/sub"
  cat >"$tmp/bin/docker" <<'DOCKER'
#!/usr/bin/env bash
# The launcher finds the image, and docker run prints its arguments.
[[ $1 == image ]] || printf '<%s>' "$@"
DOCKER
  chmod +x "$tmp/bin/docker"
  PATH="$tmp/bin:$PATH"

  touch "$tmp/proj/file" "$tmp/proj/child/deep" "$tmp/other/file"
  ln -s proj "$tmp/link"
  cd -- "$tmp/proj" || return
}

# Expects the argument $1 to open the path $2 of the mounted directory.
expect_opens() {
  echo "argument: $1"
  run "$nvim" "$1"
  echo "$output"
  [[ $status -eq 0 && $output == *"<-v><$tmp/proj:$tmp/proj>"*"<nvim:stable><nvim><$2>" ]]
}

# Expects the launcher to reject $1 before docker run, and to name the path $2 and its directory.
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
  # The parent of the link's target, not the current directory.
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

@test "no arguments start Neovim alone" {
  run "$nvim"
  echo "$output"
  [[ $status -eq 0 && $output == *"<nvim:stable><nvim>" ]]
}
