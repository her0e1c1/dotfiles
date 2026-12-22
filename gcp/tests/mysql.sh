#!/usr/bin/env bash
set -euo pipefail

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
trap 'echo "MySQL test failed at line $LINENO" >&2' ERR
export PATH="$tmp:$PATH" CALLS="$tmp/calls"
export CLOUDSDK_CORE_PROJECT=sample-project INSTANCE_NAME=source
unset BACKUP_INSTANCE

# Log argument boundaries so a description with spaces must stay one argument.
cat >"$tmp/gcloud" <<'EOF'
#!/usr/bin/env bash
set -eu
IFS='|'
echo "$*" >>"$CALLS"
case "$2 $3" in
  "backups create") echo "${OPERATION_ID-op-1}"; exit "${CREATE_EXIT:-0}" ;;
  "operations wait") exit "${WAIT_EXIT:-0}" ;;
  "operations describe") echo RUNNING ;;
  "backups restore" | "instances patch") ;;
  *) exit 1 ;;
esac
EOF
cat >"$tmp/mysqlsh" <<'EOF'
#!/usr/bin/env bash
set -eu
IFS= read -r password
[[ "$password" == "$MYSQL_PWD" ]]
echo "upgrade check: $*"
exit "${MYSQLSH_EXIT:-0}"
EOF
chmod +x "$tmp/gcloud" "$tmp/mysqlsh"

expect_failure() {
  if bash "scripts/mysql/$1.sh" "${@:2}" >"$tmp/out" 2>&1; then
    echo "Expected $* to fail" >&2
    exit 1
  fi
}

bash scripts/mysql/backup.sh '--description=pre release' --location=asia 2>"$tmp/out"
grep -Fq 'sample-project/source' "$tmp/out"
diff -u - "$CALLS" <<'EOF'
sql|backups|create|--project=sample-project|--instance=source|--async|--format=value(name)|--description=pre release|--location=asia
sql|operations|wait|op-1|--project=sample-project|--timeout=3600
EOF

: >"$CALLS"
CREATE_EXIT=1 expect_failure backup
OPERATION_ID='' expect_failure backup
grep -Fq 'No operation ID' "$tmp/out"
[[ $(wc -l <"$CALLS") -eq 2 ]]
WAIT_EXIT=1 expect_failure backup
grep -Fxq 'sql|operations|describe|op-1|--project=sample-project|--format=value(status)' "$CALLS"
grep -Fq 'RUNNING' "$tmp/out"

# Bad input must stop before the first cloud request.
: >"$CALLS"
CLOUDSDK_CORE_PROJECT='' expect_failure backup
expect_failure backup --project=another
expect_failure backup --format=json
expect_failure restore 42
grep -Fq 'gcloud sql backups list --project=sample-project --instance=source' "$tmp/out"
expect_failure restore 42 ''
expect_failure restore 42 --quiet
expect_failure restore 42 target --project=another
expect_failure patch-version MYSQL_8_4 --project=another
VERSION=MYSQL_8_4 expect_failure patch-version ''
expect_failure patch-machine-type --quiet
[[ ! -s "$CALLS" ]]

BACKUP_INSTANCE=archive bash scripts/mysql/restore.sh 42 target 2>"$tmp/out"
grep -Fq 'sample-project/archive to sample-project/target' "$tmp/out"
MACHINE_TYPE=db-custom-2-7680 bash scripts/mysql/patch-machine-type.sh 2>"$tmp/out"
grep -Fq 'sample-project/source' "$tmp/out"
bash scripts/mysql/patch-version.sh MYSQL_8_4 2>"$tmp/out"
grep -Fq 'sample-project/source' "$tmp/out"
diff -u - "$CALLS" <<'EOF'
sql|backups|restore|42|--project=sample-project|--restore-instance=target|--backup-instance=archive
sql|instances|patch|source|--project=sample-project|--tier=db-custom-2-7680
sql|instances|patch|source|--project=sample-project|--database-version=MYSQL_8_4
EOF

export MYSQL_USER=test MYSQL_PWD='test password' MYSQL_HOST=proxy-sql MYSQL_PORT=3306
export OUTPUT_FILE="$tmp/upgrade check.txt"
echo previous >"$OUTPUT_FILE"
MYSQLSH_EXIT=1 expect_failure check-for-server-upgrade
grep -Fxq previous "$OUTPUT_FILE"
bash scripts/mysql/check-for-server-upgrade.sh --target-version=8.4.0 >"$tmp/out"
grep -Fq 'check-for-server-upgrade --target-version=8.4.0' "$OUTPUT_FILE"
diff -u "$tmp/out" "$OUTPUT_FILE"
echo 'Cloud SQL backup, restore, patch and upgrade report tests passed'
