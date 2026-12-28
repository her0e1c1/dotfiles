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

@test "Neovim gets the host's time zone" {
  local target
  printf '#!/usr/bin/env bash\nprintenv LOCALTIME\n' >"$tmp/bin/readlink"
  chmod +x "$tmp/bin/readlink"
  for target in /usr/share/zoneinfo/Asia/Tokyo /var/db/timezone/zoneinfo/Asia/Tokyo; do
    LOCALTIME=$target run "$nvim"
    echo "$output"
    [[ $status -eq 0 && $output == *"<-e><TZ=Asia/Tokyo>"* ]]
  done
}

@test "Neovim uses UTC when the host's time zone is not a link" {
  printf '#!/usr/bin/env bash\nexit 1\n' >"$tmp/bin/readlink"
  chmod +x "$tmp/bin/readlink"
  run "$nvim"
  echo "$output"
  [[ $status -eq 0 && $output == *"<-e><TZ=>"* ]]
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

repository() {
  git init -q "$tmp/proj"
  git -C "$tmp/proj" -c user.name=t -c user.email=t@example.com commit -q --allow-empty -m init
}

@test "a subdirectory mounts the whole repository and stays the working directory" {
  repository
  cd child
  expect_opens deep "$tmp/proj/child/deep"
  expect_opens ../file "$tmp/proj/file"
  expect_rejects ../../other/file "$tmp/other/file"
  run "$nvim"
  echo "$output"
  [[ $output == *"<-w><$tmp/proj/child>"* && $output != *"$tmp/proj/.git"* ]]
}

@test "a linked worktree also mounts the Git directory of its repository" {
  repository
  git worktree add -q "$tmp/wt"
  mkdir "$tmp/wt/sub"
  cd "$tmp/wt/sub"
  run "$nvim"
  echo "$output"
  [[ $output == *"<-v><$tmp/wt:$tmp/wt><-v><$tmp/proj/.git:$tmp/proj/.git>"*"<-w><$tmp/wt/sub>"* ]]
}

@test "a Git directory is mounted once" {
  repository
  cd .git
  run "$nvim"
  echo "$output"
  [[ $(grep -o "<-v><$tmp/proj/.git:" <<<"$output" | wc -l) -eq 1 ]]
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
