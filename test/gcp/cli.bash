copy_cli() {
  local gcp="$BATS_TEST_DIRNAME/../../gcp"
  cp -R "$gcp"/{cli.sh,commands,lib,src,container,.env.example} "$1/"
  ln -sfn "$gcp/.venv" "$1/.venv"
}

setup_cli() {
  cd "$BATS_TEST_TMPDIR" || return
  copy_cli .
}
