#!/usr/bin/env bats

# Test Tab completion of the container-backed gcloud and bq. A stub launcher runs stubs of gcloud
# and bq on the host, so no test starts a container.

# `run` takes an expected exit code since this version.
bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/dotfiles/gcp" "$BATS_TEST_TMPDIR/bin"
  # Like the launcher, it reads standard input and warns without a target.
  cat >"$HOME/dotfiles/gcp/run.sh" <<'EOF'
#!/usr/bin/env bash
cat >>"$HOME/stdin"
echo "No target is selected. Choose one with gcp_use, or pass --project." >&2
exec "$@"
EOF
  # Answers as gcloud's static completion does: the words for the line up to the cursor, on file
  # descriptor 8, separated by vertical tabs.
  cat >"$BATS_TEST_TMPDIR/bin/gcloud" <<'EOF'
#!/usr/bin/env bash
[[ $_ARGCOMPLETE == 1 && $_ARGCOMPLETE_TRACE == static ]] || exit 1
echo "gcloud output"
echo "gcloud warning" >&2
case ${COMP_LINE:0:COMP_POINT} in
  "gcloud comp") printf 'components\vcompute' >&8 ;;
  "gcloud compute instances list --acc") printf -- '--account=' >&8 ;;
  *) exit 1 ;;
esac
EOF
  cat >"$BATS_TEST_TMPDIR/bin/bq" <<'EOF'
#!/usr/bin/env bash
[[ $1 == help ]] || exit 1
printf 'Python script for interacting with BigQuery.\n\n'
printf '  cancel, ls, load, query\n\n'
printf 'cancel     Request a cancel and waits for the job to be cancelled.\n\n'
printf '                           Usage: cancel [--sync] <job_id>\n'
printf 'load       Perform a load operation of source into destination_table.\n'
printf 'ls         List the objects contained in the named collection.\n'
printf 'query      Execute a query.\n'
EOF
  chmod +x "$HOME/dotfiles/gcp/run.sh" "$BATS_TEST_TMPDIR/bin/gcloud" "$BATS_TEST_TMPDIR/bin/bq"
  PATH="$BATS_TEST_TMPDIR/bin:$PATH"
}

# Prints one line for each word that Tab offers at the end of the command line $1, through the
# handler that completion.sh registers. compopt prints its options. Keys typed meanwhile wait on
# standard input.
complete_line() {
  # shellcheck disable=SC2016
  bash -c 'alias gc=gcloud; source "$0" 2>/dev/null
    compopt() { echo "compopt $*"; }
    COMP_LINE=$1 COMP_POINT=${2:-${#1}} COMP_KEY=9 COMP_TYPE=9
    read -r -a COMP_WORDS <<<"${1:0:COMP_POINT}"
    [[ ${1:0:COMP_POINT} != *" " ]] || COMP_WORDS+=("")
    COMP_CWORD=$((${#COMP_WORDS[@]} - 1))
    read -r -a spec <<<"$(complete -p -- "${COMP_WORDS[0]}")"
    "${spec[-2]}" "${COMP_WORDS[0]}" "${COMP_WORDS[COMP_CWORD]}" "${COMP_WORDS[COMP_CWORD - 1]}"
    printf "%s\n" "${COMPREPLY[@]}"' \
    "$BATS_TEST_DIRNAME/../../home/.config/shell/completion.sh" "$@" <<<"typed keys"
}

@test "Tab after gcloud offers the words of gcloud's completion and nothing it prints" {
  run -0 complete_line 'gcloud comp'
  diff -u <(printf '%s\n' components compute) <(echo "$output")
}

@test "Tab completes the gcloud of an alias up to the cursor" {
  run -0 complete_line 'gc comp --quiet' 7
  diff -u <(printf '%s\n' components compute) <(echo "$output")
}

@test "Tab adds no space after a gcloud flag that takes a value" {
  run -0 complete_line 'gcloud compute instances list --acc'
  diff -u <(printf '%s\n' 'compopt -o nospace' --account=) <(echo "$output")
}

@test "Tab offers nothing when gcloud cannot complete, so Bash completes file names" {
  run -0 complete_line 'gcloud compute instances describe '
  [[ $output == "" ]]
}

@test "Tab leaves the keys typed meanwhile to the shell" {
  run -0 complete_line 'gcloud comp'
  run -0 complete_line 'bq '
  [[ -f $HOME/stdin && ! -s $HOME/stdin ]]
}

@test "Tab after bq offers its commands" {
  run -0 complete_line 'bq '
  diff -u <(printf '%s\n' cancel load ls query) <(echo "$output")
  run -0 complete_line 'bq --quiet l'
  diff -u <(printf '%s\n' load ls) <(echo "$output")
}

@test "Tab after a bq command offers no command" {
  run -0 complete_line 'bq ls '
  [[ $output == "" ]]
}
