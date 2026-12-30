copy_cli() {
  local gcp="$BATS_TEST_DIRNAME/../../gcp"
  cp -R "$gcp"/{cli.sh,lib,src,container,.env.example} "$1/"
  ln -sfn "$gcp/.venv" "$1/.venv"
}
