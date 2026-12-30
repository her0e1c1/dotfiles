setup_cli() {
  local gcp="$BATS_TEST_DIRNAME/../../gcp"
  cd "$BATS_TEST_TMPDIR" || return
  cp -R "$gcp"/{cli.sh,commands,lib,container,.env.example} .
}
