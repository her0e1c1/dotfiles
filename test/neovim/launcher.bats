#!/usr/bin/env bats

setup() {
  tmp=$(cd -- "$BATS_TEST_TMPDIR" && pwd -P)

  mkdir -p "$tmp/bin" "$tmp/home" "$tmp/proj/child" "$tmp/other/sub"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../.." && pwd -P)" "$tmp/home/dotfiles"
  export HOME=$tmp/home
  nvim=$HOME/dotfiles/neovim/bin/nvim
  BUILT_VERSION=$("$HOME/dotfiles/neovim/version.sh")
  export BUILT_VERSION
  cat >"$tmp/bin/docker" <<'DOCKER'
#!/usr/bin/env bash
case "$1 $2" in
"image inspect") echo "$BUILT_VERSION" ;;
"image prune") ;;
build*)
  printf 'build %s\n' "$*" >>"$HOME/builds"
  exit "${BUILD_STATUS:-0}"
  ;;
*) printf '<%s>' "$@" ;;
esac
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
  [[ $output != *NVIM_HERE* ]]
}

@test "the container records the directory Neovim started in" {
  repository
  cd child
  run "$nvim"
  echo "$output"
  [[ $status -eq 0 && $output == *"<--label><com.github.her0e1c1.dotfiles.pwd=$tmp/proj/child>"* ]]
}

@test "--here uses the current directory as the project root and keeps the repository mounted" {
  repository
  cd child
  run "$nvim" --here
  echo "$output"
  [[ $status -eq 0 && $output == *"<-e><NVIM_HERE=1>"* ]]
  [[ $output == *"<-v><$tmp/proj:$tmp/proj>"*"<-w><$tmp/proj/child><nvim:stable><nvim>" ]]
  run "$nvim" --here ../file
  echo "$output"
  [[ $status -eq 0 && $output == *"<-e><NVIM_HERE=1>"* ]]
  [[ $output == *"<-v><$tmp/proj:$tmp/proj>"*"<-w><$tmp/proj/child><nvim:stable><nvim><$tmp/proj/file>" ]]
}

@test "the vi fallback receives the arguments after --here" {
  printf '#!/usr/bin/env bash\nexit 1\n' >"$tmp/bin/docker"
  printf '%s\n' '#!/usr/bin/env bash' 'printf "<%s>" "$@"' >"$tmp/bin/vi"
  chmod +x "$tmp/bin/vi"
  run "$nvim" --here -R "a file"
  echo "$output"
  [[ $status -eq 0 && $output == "<-R><a file>" ]]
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

@test "Neovim gets the global Git ignore rules" {
  run "$nvim"
  echo "$output"
  [[ $status -eq 0 && $output == *"<-v><$HOME/dotfiles/home/.config/git:/root/.config/git>"* ]]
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
  run "$nvim" -- --here -c +3
  echo "$output"
  [[ $output == *"<nvim:stable><nvim><--><$tmp/proj/--here><$tmp/proj/-c><$tmp/proj/+3>" ]]
  [[ $output != *NVIM_HERE* ]]
  run "$nvim" -- -c ../other/file
  echo "$output"
  [[ $status -eq 1 && $output == "nvim: $tmp/other/file is outside "* ]]
}

in_terminal() {
  run python3 -c '
import os, pty, sys

pid, terminal = pty.fork()
if not pid:
    os.execvp("bash", ["bash", "-c", sys.argv[1]])
try:
    while data := os.read(terminal, 4096):
        os.write(1, data)
except OSError:
    pass
sys.exit(os.waitpid(pid, 0)[1] >> 8)
' "$1"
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

@test "an image of the pinned versions starts without a build" {
  run "$nvim" file
  echo "$output"
  [[ $status -eq 0 && $output == *"<nvim:stable><nvim><$tmp/proj/file>" && ! -e $HOME/builds ]]
}

@test "an image of other versions is rebuilt before Neovim starts" {
  local pinned=$BUILT_VERSION
  for BUILT_VERSION in "" other; do
    rm -f "$HOME/builds"
    run "$nvim" file
    echo "$output"
    [[ $status -eq 0 && $output == *"rebuilding nvim:stable"*"<nvim:stable><nvim><$tmp/proj/file>" ]]
    [[ $(<"$HOME/builds") == *"-t nvim:stable --label com.github.her0e1c1.dotfiles.nvim=$pinned ." ]]
  done
}

@test "the old image starts when the rebuild fails" {
  BUILT_VERSION=other BUILD_STATUS=1 run "$nvim" file
  echo "$output"
  [[ $status -eq 0 && $output == *"the build failed, so the old image starts"*"<nvim:stable><nvim><$tmp/proj/file>" ]]
}
