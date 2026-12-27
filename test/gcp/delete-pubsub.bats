#!/usr/bin/env bats

bats_require_minimum_version 1.5.0
load terminal

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export GCP_TARGET=dev CLOUDSDK_CORE_PROJECT=demo-project DELETE_ENABLED=ON
  export CALLS="$BATS_TEST_TMPDIR/calls" SCOPE="--project=demo-project --account=user@example.com --quiet"
  export SUBSCRIPTIONS=$'projects/demo-project/subscriptions/inbox+1\nprojects/123456789/subscriptions/a.b'
  export TOPICS=$'projects/demo-project/topics/orders\nprojects/demo-project/topics/events'
  cat >"$BATS_TEST_TMPDIR/gcloud" <<'SH'
#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo user@example.com ;;
  "projects describe demo-project $SCOPE --format=value(projectId,projectNumber)") printf 'demo-project\t123456789\n' ;;
  "pubsub subscriptions list $SCOPE --format=get(name)") echo "$SUBSCRIPTIONS"; exit "${SUBSCRIPTION_STATUS:-0}" ;;
  "pubsub topics list $SCOPE --format=get(name)") echo "$TOPICS"; exit "${TOPIC_STATUS:-0}" ;;
  "pubsub subscriptions delete "* | "pubsub topics delete "*) exit "${DELETE_STATUS:-0}" ;;
  *) exit 64 ;;
esac
SH
  chmod +x "$BATS_TEST_TMPDIR/gcloud"
  export PATH="$BATS_TEST_TMPDIR:$PATH"
}

execute() {
  in_prompted_terminal "bash delete/pubsub.sh --execute"
}

@test "Pub/Sub previews both lists, their counts and the impact on external subscriptions" {
  run -0 bash delete/pubsub.sh
  [[ $output == *'Pub/Sub subscriptions: 2'*"$SUBSCRIPTIONS"*'Pub/Sub topics: 2'*"$TOPICS"* ]]
  [[ $output == *'backlog'*'other projects'*'Dry run'* && $output != *'[y/N]'* ]]
  run ! grep -F ' delete ' "$CALLS"
}

@test "one confirmation deletes subscriptions before topics under the displayed identity" {
  run -0 execute <<<y
  [[ $output == *'2 Pub/Sub subscriptions and 2 topics'*'demo-project? [y/N]'* ]]
  diff -u - <(grep -F ' delete ' "$CALLS") <<EOF
pubsub subscriptions delete inbox+1 $SCOPE
pubsub subscriptions delete a.b $SCOPE
pubsub topics delete orders $SCOPE
pubsub topics delete events $SCOPE
EOF
}

@test "an empty list skips that kind and two empty lists skip confirmation" {
  SUBSCRIPTIONS='' run -0 execute <<<y
  diff -u - <(grep -F ' delete ' "$CALLS") <<EOF
pubsub topics delete orders $SCOPE
pubsub topics delete events $SCOPE
EOF
  : >"$CALLS"
  SUBSCRIPTIONS='' TOPICS='' run -0 execute </dev/null
  [[ $output != *'[y/N]'* ]]
  run ! grep -F ' delete ' "$CALLS"
}

@test "partial results and invalid names in either list block the entire batch" {
  SUBSCRIPTION_STATUS=3 run -3 execute <<<y
  TOPIC_STATUS=4 run -4 execute <<<y
  for invalid in projects/other-project/topics/orders projects/123456780/topics/orders \
    projects/demo-project/subscriptions/orders projects/demo-project/topics/orders/extra \
    projects/demo-project/topics/--quiet; do
    TOPICS="$TOPICS"$'\n'"$invalid" run -1 execute <<<y
    [[ $output != *'[y/N]'* ]]
  done
  SUBSCRIPTIONS=projects/demo-project/topics/orders run -1 execute <<<y
  run ! grep -F ' delete ' "$CALLS"
}

@test "a failed subscription deletion stops before any other subscription or topic" {
  DELETE_STATUS=7 run -7 execute <<<y
  diff -u <(echo "pubsub subscriptions delete inbox+1 $SCOPE") <(grep -F ' delete ' "$CALLS")
}
