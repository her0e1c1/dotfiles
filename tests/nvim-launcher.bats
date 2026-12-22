#!/usr/bin/env bats

# Run the nvim launcher with a stub docker. The container sees only the mounted directory, so a file
# outside it would open empty, and its edits would not reach the host.

setup() {
  # The launcher prints resolved paths, and the macOS temporary directory is behind a link.
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)
  nvim="$BATS_TEST_DIRNAME/../home/.local/bin/nvim"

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

# Expects each argument to reach Neovim unchanged.
expect_opens() {
  local arg
  for arg in "$@"; do
    echo "argument: $arg"
    run "$nvim" "$arg"
    echo "$output"
    [[ $status -eq 0 && $output == *"<nvim:stable><nvim><$arg>" ]] || return 1
  done
}

# Expects the launcher to reject $1 before docker run, and to name the path $2 and its directory.
expect_rejects() {
  echo "argument: $1"
  run "$nvim" "$1"
  echo "$output"
  [[ $status -eq 1 && $output != *"<run>"* ]] &&
    [[ $output == *" $1. "*" not $2. "*" from ${2%/*}." ]]
}

@test "a link to a file outside the directory is rejected" {
  ln -s ../other/file out.txt
  ln -s "$tmp/other/file" absolute.txt
  ln -s out.txt chain.txt
  expect_rejects out.txt "$tmp/other/file"
  expect_rejects absolute.txt "$tmp/other/file"
  expect_rejects chain.txt "$tmp/other/file"
  expect_rejects "$PWD/out.txt" "$tmp/other/file"
}

@test "a link to a directory outside the directory is rejected" {
  ln -s ../other out
  ln -s ../other/sub sub
  expect_rejects out "$tmp/other"
  expect_rejects out/file "$tmp/other/file"
  # The parent of the link's target, not the current directory.
  expect_rejects sub/../file "$tmp/other/sub/../file"
}

@test "a link to a file that does not exist yet follows the link" {
  ln -s ../other/new out-new
  ln -s ../missing/new out-missing
  ln -s child/new in-new
  ln -s ../other out
  expect_rejects out-new "$tmp/other/new"
  expect_rejects out-missing "$tmp/missing/new"
  expect_rejects out/new "$tmp/other/new"
  expect_opens in-new
}

@test "a link inside the directory opens" {
  ln -s child/deep in.txt
  ln -s "$PWD/file" absolute.txt
  ln -s child in
  expect_opens in.txt absolute.txt in in/deep in/../file
}

@test "a path that leaves the directory is rejected and one that returns opens" {
  expect_rejects ../other/file "$tmp/other/file"
  expect_rejects child/../../other/file "$tmp/other/file"
  expect_rejects "$tmp/other/file" "$tmp/other/file"
  expect_rejects ../proj-other "$tmp/proj-other"
  expect_rejects new-dir/../../other/file "$tmp/other/file"
  expect_rejects .. "$tmp"
  expect_opens child/../file ../proj/file "$PWD/child/../file" . "$PWD"
}

@test "a file that does not exist yet opens" {
  expect_opens new child/new new-dir/new new-dir/sub/new "$PWD/new"
}

@test "a loop of links ends" {
  ln -s loop loop
  expect_opens loop
}

@test "a directory reached through a link mounts under both of its paths" {
  cd -- "$tmp/link"
  ln -s ../other/file out.txt
  expect_opens file new child/../file ../proj/file "$tmp/link/file" "$tmp/proj/file"
  [[ $output == *"<-v><$tmp/link:$tmp/link>"* && $output == *"<-v><$tmp/proj:$tmp/proj>"* ]]
  expect_rejects out.txt "$tmp/other/file"
  expect_rejects ../other/file "$tmp/other/file"
}

@test "a link to the directory that the container lacks is rejected" {
  ln -s "$tmp/link/file" absolute.txt
  expect_rejects "$tmp/link/file" "$tmp/link/file"
  expect_rejects ../link/file "$tmp/link/file"
  expect_rejects absolute.txt "$tmp/link/file"
}

@test "option values are not files" {
  run "$nvim" --listen /tmp/nvim.sock -c "edit ../x" --cmd "/x" -t ../tag +3 file
  echo "$output"
  [[ $status -eq 0 && $output == *"<nvim:stable><nvim><--listen></tmp/nvim.sock><-c>"*"<+3><file>" ]]
}
