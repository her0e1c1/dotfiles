import re
from pathlib import Path

import pytest

from ..support import BIN, run, stub


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli, stub_cloud):
    Path("elsewhere").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "sample-project")
    stub(
        Path("bin/mise"),
        '#!/bin/sh\ntouch "$HOME/mise-called" "$HOME/unexpected"\nexit 99\n',
    )
    for tool in ["docker", "fzf"]:
        stub(Path(f"bin/{tool}"), '#!/bin/sh\ntouch "$HOME/unexpected"\nexit 99\n')
    stub(
        Path("cloud"),
        '#!/bin/sh\ntouch "$HOME/unexpected"\npwd -P\nprintf \'%s\\n\' "$@"\n',
    )
    monkeypatch.chdir("elsewhere")


def test_gcp_runs_from_its_own_directory_and_passes_each_argument_literally_without_mise(
    tmp_path,
):
    stub(
        tmp_path / "cloud",
        r"""#!/bin/sh
case "$*" in
  "printenv -0") printf 'CLOUDSDK_CORE_PROJECT=demo-project\0INSTANCE_NAME=source\0' ;;
  "gcloud sql backups create "*) pwd -P >cwd; printf '%s\n' "$@" >args; echo op-1 ;;
  "gcloud sql operations wait "*) echo done ;;
  *) exit 99 ;;
esac
""",
    )
    result = run(
        BIN / "gcp",
        "sql",
        "backup",
        "--description",
        "release * $v",
        "--location=asia",
        separate=True,
    )
    assert (tmp_path / "docker-pwd").read_text() == str(tmp_path)
    assert result.stdout == "done"
    assert (tmp_path / "cwd").read_text().strip() == str(tmp_path)
    assert (tmp_path / "args").read_text().splitlines()[-2:] == [
        "--description=release * $v",
        "--location=asia",
    ]
    assert not (Path.home() / "unexpected").exists()


def test_gcp_disables_docker_hints_and_preserves_errors_and_the_exit_code():
    stub(
        Path.home() / "dotfiles/gcp/cloud",
        r"""#!/bin/sh
if [ "$1" = printenv ]; then
  printf '%s\0' CLUSTER_NAME=cluster LOCATION=zone CLOUDSDK_CORE_PROJECT=demo-project CLOUDSDK_CONFIG=/config/gcloud
  exit
fi
printenv DOCKER_CLI_HINTS
echo "command failed" >&2
exit 7
""",
    )
    result = run(
        BIN / "gcp", "gke", "auth", code=7, separate=True, DOCKER_CLI_HINTS="true"
    )
    assert result.stdout == "false"
    assert "command failed" in result.stderr.splitlines()


def test_gcp_rejects_old_commands_internal_operations_task_runner_options_and_unrelated_tasks():
    for name in [
        "sql-proxy",
        "sql-backup",
        "sql-mysql-client",
        "sql-down",
        "sql-upgrade-check",
        "sql-adminer",
        "sql-schemaspy",
        "login_adc",
        "reset-credentials",
        "gke-network",
        "port-forward",
        "build-trigger",
        "pubsub-listen",
        "test-gcp",
        "sync",
        "-C",
    ]:
        run(BIN / "gcp", name, code=2)
    run(BIN / "gcp", "trigger", "names", "run", code=2)
    run(BIN / "gcp", "auth", "reset", "extra", code=2)
    run(BIN / "gcp", "dev", "extra", code=2)
    assert not (Path.home() / "unexpected").exists()


def test_gcp_without_arguments_lists_only_public_commands():
    result = run(BIN / "gcp", separate=True)
    names = sorted(re.findall("^  ([a-z][^ ]*) ", result.stdout, re.MULTILINE))
    assert names == [
        "audit",
        "auth",
        "billing",
        "dev",
        "gke",
        "login",
        "pubsub",
        "resources",
        "setup",
        "sql",
        "status",
        "target",
        "trigger",
        "use",
    ]
    assert not (Path.home() / "unexpected").exists()


def test_a_misplaced_option_terminator_cannot_start_a_session_or_reset_credentials():
    run(BIN / "gcp", "--", "dev", code=2)
    run(BIN / "gcp", "auth", "--", "reset", code=2)
    run(BIN / "gcp", "auth", "reset", "--", code=2)
    run(BIN / "gcp", "login", "--", code=2)
    assert not (Path.home() / "unexpected").exists()


def test_every_command_has_local_help_before_target_lookup_tool_invocation_or_sign_in(
    monkeypatch,
):
    monkeypatch.setenv("GCP_TARGET", "missing")
    for args in [
        "",
        "use",
        "target",
        "target list",
        "target add",
        "target copy",
        "target edit",
        "target rm",
        "status",
        "login",
        "auth",
        "auth reset",
        "setup",
        "setup billing",
        "setup resources",
        "audit",
        "billing",
        "resources",
        "gke",
        "gke auth",
        "gke network",
        "gke port-forward",
        "sql",
        "sql proxy",
        "sql mysql-client",
        "sql adminer",
        "sql schemaspy",
        "sql backup",
        "sql upgrade-check",
        "sql down",
        "trigger",
        "trigger list",
        "trigger show",
        "trigger run",
        "pubsub",
        "pubsub listen",
        "dev",
    ]:
        words = args.split()
        result = run(BIN / "gcp", *words, "--help", separate=True)
        assert result.stdout.startswith(f"Usage: gcp {args}".rstrip())
        assert not result.stderr
        long = result.stdout
        result = run(BIN / "gcp", *words, "-h")
        assert result.stdout == long
    assert not (Path.home() / "unexpected").exists()


def test_a_help_flag_consumed_as_a_missing_value_cannot_launch_an_external_command():
    for args in [
        "billing --month",
        "resources --service",
        "audit --since",
        "trigger run deploy --branch",
    ]:
        words = args.split()
        run(BIN / "gcp", *words, "--help", code=2)
    assert not (Path.home() / "unexpected").exists()


def test_missing_python_environment_gives_a_local_setup_command_without_invoking_a_tool():
    (Path.home() / "dotfiles/gcp/.venv").unlink()
    for tool in ("gcp", "google_cloud_platform_delete"):
        result = run(BIN / tool, "--help", code=1, separate=True)
        assert not result.stdout
        assert "mise run gcp:sync" in result.stderr
    assert not (Path.home() / "unexpected").exists()


@pytest.mark.parametrize("tool", ["gcloud", "bq", "kubectl", "k9s"])
def test_cloud_launchers_preserve_cwd_and_arguments_without_mise(tool, tmp_path):
    result = run(BIN / tool, "version", "two words", "*", separate=True)
    assert result.stdout.splitlines() == [
        str(tmp_path / "elsewhere"),
        tool,
        "version",
        "two words",
        "*",
    ]
    assert not (Path.home() / "mise-called").exists()


@pytest.mark.parametrize("tool", ["gcloud", "bq", "kubectl", "k9s"])
def test_cloud_tools_run_compose_without_python(tool, tmp_path):
    (tmp_path / ".venv").unlink()
    stub(tmp_path / "cloud-bin/docker", '#!/bin/sh\nprintf "%s\\n" "$@"\ncat\nexit 7\n')
    result = run(
        BIN / tool,
        "-p",
        "release * $v",
        "",
        stdin="input",
        separate=True,
        code=7,
        PATH=f"{tmp_path}/cloud-bin:/usr/bin:/bin",
    )
    args = result.stdout.splitlines()
    assert args[:3] == ["compose", "-p", "gcp"]
    assert args[args.index("run") :] == [
        "run",
        "--rm",
        "-q",
        "-T",
        "-v",
        f"{Path.cwd()}:{Path.cwd()}",
        "-w",
        str(Path.cwd()),
        "gcloud",
        tool,
        "-p",
        "release * $v",
        "",
        "input",
    ]
