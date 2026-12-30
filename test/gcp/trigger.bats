#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

load cli

setup() {
  setup_cli
  export HOME="$PWD/home" PATH="$PWD/bin:$PATH" GCP_TARGET=dev
  unset CLOUDSDK_CORE_PROJECT
  mkdir -p "$HOME/.config/gcp" bin
  target="$HOME/.config/gcp/dev.env"
  printf '%s\n' GOOGLE_CLOUD_PROJECT=demo-project LOCATION=asia-northeast1 >"$target"
  cat >triggers <<'JSON'
[
  {"name":"deploy-api","github":{"name":"backend","push":{"branch":"^main$"}}},
  {"name":"old-job","disabled":true}
]
JSON
  cat >run.sh <<'SH'
#!/bin/bash
echo "$*" >>calls
case "$*" in
  "gcloud builds triggers list "*) cat triggers; exit "${LIST_EXIT:-0}" ;;
  "gcloud builds triggers describe "*) echo details ;;
  "bash container/cloudbuild.sh "*) printf '%s\n' "$@" >args ;;
  *) exit 99 ;;
esac
SH
  cat >bin/fzf <<'SH'
#!/bin/bash
cat >choices
[[ -z ${FZF_DEFAULT_OPTS-}${FZF_DEFAULT_OPTS_FILE-} ]] || exit 99
[[ " $* " == *' --no-select-1 '* && " $* " == *' --accept-nth=1 '* ]] || exit 99
[[ -n ${CHOICE:-} ]] || exit 130
awk -v name="$CHOICE" '$1 == name { print $1 }' choices
SH
  chmod +x bin/fzf run.sh
}

complete_names() {
  COMP_WORDS="gcp trigger $1 " COMP_CWORD=3 _GCP_COMPLETE=complete_bash ./cli.sh trigger
}

@test "trigger and trigger list show the selected project, region and all triggers" {
  run -0 --separate-stderr ./cli.sh trigger
  [[ $output == *demo-project*asia-northeast1* ]]
  grep -E 'NAME +REPOSITORY +REF +STATUS' <<<"$output"
  grep -E 'deploy-api +backend +\^main\$ +ENABLED' <<<"$output"
  grep -E 'old-job .*DISABLED' <<<"$output"
  expected=$output
  run -0 --separate-stderr ./cli.sh trigger list
  [[ $output == "$expected" ]]
  test "$(grep -c '^gcloud builds triggers list .*--project=demo-project .*--region=asia-northeast1' calls)" -eq 2
  test ! -e choices
}

@test "trigger list shortens repository paths and shows tag patterns and manual refs" {
  cat >triggers <<'JSON'
[
  {"name":"deploy-web","repositoryEventConfig":{
    "repository":"projects/demo-project/locations/asia-northeast1/connections/git/repositories/web",
    "push":{"tag":"^v.*$"}}},
  {"name":"manual","sourceToBuild":{"uri":"https://example.org/team/batch","ref":"refs/heads/test"}},
  {"name":"check","bitbucketServerTriggerConfig":{
    "repoSlug":"app","pullRequest":{"branch":"^prod$","invertRegex":true}}}
]
JSON
  run -0 --separate-stderr ./cli.sh trigger list
  grep -E 'deploy-web +web +\^v\.\*\$ +ENABLED' <<<"$output"
  grep -E 'manual +batch +refs/heads/test +ENABLED' <<<"$output"
  grep -E 'check +app +except \^prod\$ +ENABLED' <<<"$output"
}

@test "trigger rows preserve field precedence and keep control characters inside one cell" {
  cat >triggers <<'JSON'
[
  {"id":"id-1","developerConnectEventConfig":{
    "gitRepositoryLink":"links/my\trepo","push":{"branch":"","tag":"ignored"},
    "pullRequest":{"branch":"ignored"}}},
  {"name":"line\nbreak","repositoryEventConfig":{},"github":{"name":"ignored"},
    "triggerTemplate":{"repoName":"legacy","branchName":"main\u001b\u009b"}},
  {"name":"manual","sourceToBuild":{"repository":"repos/batch","uri":"ignored","ref":"v1"}}
]
JSON
  run -0 ./cli.sh trigger list
  grep -E '^id-1 +my repo +ENABLED$' <<<"$output"
  grep -E '^line break +legacy +main +ENABLED$' <<<"$output"
  grep -E '^manual +batch +v1 +ENABLED$' <<<"$output"
  run -0 complete_names show
  [[ $output == $'id-1\nline break\nmanual' ]]
}

@test "trigger show describes one trigger without listing or running it" {
  run -0 --separate-stderr ./cli.sh trigger show old-job
  [[ $output == *details* ]]
  [[ $(<calls) == 'gcloud builds triggers describe old-job '*--project=demo-project*--region=asia-northeast1* ]]
  test "$(wc -l <calls)" -eq 1
}

@test "trigger run offers only enabled triggers and passes the selection and overrides together" {
  CHOICE=deploy-api run -0 ./cli.sh trigger run --branch feature/test '--substitutions=_A=one,_B=two words'
  grep -F 'deploy-api' choices
  run ! grep -F old-job choices
  grep -Fx deploy-api args
  grep -Fx -- '--project=demo-project' args
  grep -Fx -- '--region=asia-northeast1' args
  grep -Fx -- '--branch=feature/test' args
  grep -Fx -- '--substitutions=_A=one,_B=two words' args
}

@test "trigger run lets Esc cancel even with one enabled trigger" {
  FZF_DEFAULT_OPTS=--filter=api FZF_DEFAULT_OPTS_FILE=opts run -130 ./cli.sh trigger run
  test -f choices
  test ! -e args
}

@test "trigger run never offers a partial or empty list" {
  LIST_EXIT=7 run ! ./cli.sh trigger run
  echo '[{"name":"old-job","disabled":true}]' >triggers
  run ! ./cli.sh trigger run
  test ! -e choices
  test ! -e args
}

@test "trigger listing keeps the gcloud exit status when there is no output" {
  : >triggers
  export LIST_EXIT=7
  run -7 ./cli.sh trigger list
  run -7 complete_names show
  run -7 ./cli.sh trigger run
  test ! -e choices
  test ! -e args
}

@test "trigger completion offers disabled triggers only for show" {
  run -0 complete_names run
  [[ $output == deploy-api ]]
  run -0 complete_names show
  [[ $output == $'deploy-api\nold-job' ]]
}

@test "trigger run previews a named trigger locally with the selected target and revision" {
  run -0 --separate-stderr ./cli.sh trigger run deploy-api --dry-run --tag v1
  [[ $output == *'gcloud builds triggers run deploy-api '*--project=demo-project*--region=asia-northeast1*--tag=v1* ]]
  run -0 --separate-stderr ./cli.sh trigger run deploy-api --sha abcd --dry-run
  [[ $output == *--sha=abcd* ]]
  test ! -e calls
}

@test "trigger selection and launch use the region of the target zone" {
  echo 'export LOCATION="us-central1-a"' >>"$target"
  LOCATION=global CHOICE=deploy-api run -0 ./cli.sh trigger run
  grep -F 'gcloud builds triggers list --project=demo-project --region=us-central1 ' calls
  grep -Fx -- '--region=us-central1' args
}

@test "trigger run accepts an ID without listing and preserves literal substitution values" {
  id=00000000-0000-0000-0000-000000000001
  substitutions="--substitutions=_NAME=\$(touch injected)"
  run -0 ./cli.sh trigger run "$id" --branch feature/test= "$substitutions"
  test "$(wc -l <calls)" -eq 1
  grep -Fx "$id" args
  grep -Fx -- '--branch=feature/test=' args
  grep -Fx -- "$substitutions" args
  test ! -e injected
  test ! -e choices
}

@test "trigger run distinguishes omitted options from explicitly empty values" {
  run -0 ./cli.sh trigger run deploy-api
  [[ $(<args) == $'bash\ncontainer/cloudbuild.sh\ndeploy-api\n--project=demo-project\n--region=asia-northeast1\n--quiet' ]]
  run -0 ./cli.sh trigger run deploy-api --substitutions ''
  grep -Fx -- '--substitutions=' args

  run -2 ./cli.sh trigger run deploy-api --tag ''
  [[ $output == 'Specify a non-empty branch, tag or commit.' ]]
  run -2 ./cli.sh trigger run deploy-api --branch=main --sha=
  [[ $output == 'Specify at most one of --branch, --tag and --sha.' ]]
  test "$(wc -l <calls)" -eq 2
}

@test "trigger run rejects conflicting revisions and names that could redirect gcloud" {
  run ! ./cli.sh trigger run --branch main --tag v1
  run ! ./cli.sh trigger run deploy-api --sha abcd --branch main
  run ! ./cli.sh trigger run deploy-api --branch ''
  run ! ./cli.sh trigger run ''
  run ! ./cli.sh trigger run -- --project=prod
  run ! ./cli.sh trigger run projects/prod/locations/global/triggers/deploy-api
  test ! -e calls
}

@test "trigger validates arguments before listing, selecting or running a build" {
  run -2 ./cli.sh trigger list extra
  run -2 ./cli.sh trigger show
  run -2 ./cli.sh trigger show old-job --dry-run
  run -2 ./cli.sh trigger run --branch
  run -2 ./cli.sh trigger run --branch --dry-run
  run -2 ./cli.sh trigger run --substitutions --dry-run
  run -2 ./cli.sh trigger run --project=other
  run -2 ./cli.sh trigger run deploy-api other
  run -0 ./cli.sh trigger run --tag=v1 --dry-run deploy-api --substitutions '_MESSAGE=two words'
  python3 -c 'import shlex,sys; assert shlex.split(sys.argv[1])[-2:] == ["--tag=v1", "--substitutions=_MESSAGE=two words"]' "$output"
  [[ ! -e calls && ! -e choices ]]
}

@test "trigger requires an unambiguous target project and region" {
  GCP_TARGET='' run ! ./cli.sh trigger run deploy-api
  CLOUDSDK_CORE_PROJECT=prod-project run ! ./cli.sh trigger run deploy-api
  echo GOOGLE_CLOUD_PROJECT=demo-project >"$target"
  LOCATION=global run ! ./cli.sh trigger run deploy-api
  grep -F LOCATION <<<"$output"
  test ! -e calls
}

@test "an option cannot consume a preview flag or silently replace another revision" {
  for option in --branch --tag --sha --substitutions; do
    run -2 ./cli.sh trigger run deploy-api "$option" --dry-run
    run -0 ./cli.sh trigger run deploy-api "$option" --help
    grep -F 'Usage: gcp trigger run' <<<"$output"
  done
  run -2 ./cli.sh trigger run deploy-api --tag v1 --tag v2
  test ! -e choices
  test ! -e calls
}
