import json
import os
import re
import sys

import pytest

from gcp_cli import fzf
from gcp_cli.commands import auth, sql, target, trigger
from gcp_cli.runner import ROOT

from .fake import Reply
from .support import BIN, run, stub

HELP = (
    "",
    "use",
    "target",
    "target list",
    "target add",
    "target copy",
    "target edit",
    "target rm",
    "status",
    "doctor",
    "login",
    "auth",
    "auth reset",
    "setup",
    "setup billing",
    "setup resources",
    "audit",
    "logs",
    "errors",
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
)


@pytest.fixture(autouse=True)
def launched(monkeypatch, write_target):
    write_target()
    monkeypatch.setenv("GCP_TARGET", "dev")
    programs = []

    def launch(*args, **options):
        programs.append(args)
        raise AssertionError(f"Program outside the fake: {args}")

    for module in (fzf, target, trigger):
        monkeypatch.setattr(module, "fzf", launch)
    for module in (auth, sql, target):
        monkeypatch.setattr(module, "execute", launch)
    yield programs
    assert not programs


def test_gcp_runs_from_its_own_directory_and_passes_each_argument_literally(
    fake_cloud, gcp, capsys, tmp_path, monkeypatch
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", INSTANCE_NAME="source")
    directories = []

    def create(args, options):
        directories.append(os.getcwd())
        return Reply("op-1\n")

    fake_cloud.on("gcloud", "sql", "backups", "create", handler=create)
    fake_cloud.reply("gcloud", "sql", "operations", "wait", stdout="done\n")
    monkeypatch.chdir(tmp_path)
    assert (
        gcp(
            "sql",
            "backup",
            "--description",
            "release * $v",
            "--location=asia",
        )
        == 0
    )
    assert capsys.readouterr().out == "done\n"
    assert directories == [str(ROOT)]
    create_call = fake_cloud.commands("create")
    assert create_call[0][-2:] == ("--description=release * $v", "--location=asia")


def test_gcp_preserves_errors_and_the_exit_code(fake_cloud, gcp, capsys):
    fake_cloud.settings(
        CLUSTER_NAME="cluster",
        LOCATION="zone",
        CLOUDSDK_CORE_PROJECT="demo-project",
        CLOUDSDK_CONFIG="/settings",
    )
    fake_cloud.reply(
        "gcloud", "container", stdout="output\n", stderr="command failed\n", code=7
    )
    assert gcp("gke", "auth") == 7
    output = capsys.readouterr()
    assert output.out == "output\n"
    assert "command failed" in output.err.splitlines()


@pytest.mark.parametrize(
    "args",
    (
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
        "trigger names run",
        "auth reset extra",
        "dev extra",
    ),
)
def test_gcp_rejects_old_commands_internal_operations_task_runner_options_and_unrelated_tasks(
    fake_cloud, gcp, args
):
    assert gcp(*args.split()) == 2
    assert not fake_cloud.calls


def test_gcp_without_arguments_lists_only_public_commands(fake_cloud, gcp, capsys):
    assert gcp() == 0
    assert not fake_cloud.calls
    names = re.findall("^  ([a-z][^ ]*) ", capsys.readouterr().out, re.MULTILINE)
    assert sorted(names) == [
        "audit",
        "auth",
        "billing",
        "dev",
        "doctor",
        "errors",
        "gke",
        "iam",
        "login",
        "logs",
        "pubsub",
        "resources",
        "setup",
        "sql",
        "status",
        "target",
        "trigger",
        "use",
    ]


@pytest.mark.parametrize(
    "args", ("-- dev", "auth -- reset", "auth reset --", "login --")
)
def test_a_misplaced_option_terminator_cannot_start_a_session_or_reset_credentials(
    fake_cloud, gcp, args
):
    assert gcp(*args.split()) == 2
    assert not fake_cloud.calls


@pytest.mark.parametrize("args", HELP)
def test_every_command_has_local_help_before_target_lookup_tool_invocation_or_sign_in(
    fake_cloud, gcp, capsys, monkeypatch, args
):
    monkeypatch.setenv("GCP_TARGET", "missing")
    words = args.split()
    assert gcp(*words, "--help") == 0
    long = capsys.readouterr()
    assert long.out.startswith(f"Usage: gcp {args}".rstrip())
    assert not long.err
    assert gcp(*words, "-h") == 0
    assert capsys.readouterr().out == long.out
    assert not fake_cloud.calls


@pytest.mark.parametrize(
    "args",
    (
        "billing --month",
        "resources --service",
        "audit --since",
        "trigger run deploy --branch",
    ),
)
def test_a_help_flag_consumed_as_a_missing_value_cannot_launch_an_external_command(
    fake_cloud, gcp, args
):
    assert gcp(*args.split(), "--help") == 2
    assert not fake_cloud.calls


@pytest.fixture
def launcher(tmp_path):
    home = tmp_path / "launcher-home"
    root = home / "dotfiles/gcp"
    (root / ".venv/bin").mkdir(parents=True)
    programs = tmp_path / "programs"
    programs.mkdir()
    record = f"""#!{sys.executable}
import json, os, sys
print(json.dumps({{"cwd": os.getcwd(), "argv": sys.argv}}))
"""
    stub(root / ".venv/bin/python", record)
    stub(programs / "mise", record)
    return home, root, programs


def test_the_launcher_runs_the_checkout_python_with_each_argument_literally_and_without_mise(
    launcher, tmp_path, monkeypatch
):
    home, root, programs = launcher
    monkeypatch.chdir(tmp_path)
    result = run(
        BIN / "gcp",
        "sql",
        "backup",
        "--description",
        "release * $v",
        separate=True,
        HOME=str(home),
        PATH=os.pathsep.join((str(programs), os.environ["PATH"])),
    )
    assert json.loads(result.stdout) == {
        "cwd": str(tmp_path),
        "argv": [
            str(root / ".venv/bin/python"),
            "-E",
            str(root / "src"),
            "sql",
            "backup",
            "--description",
            "release * $v",
        ],
    }


def test_missing_python_environment_gives_a_local_setup_command_without_invoking_a_tool(
    launcher,
):
    home, root, programs = launcher
    (root / ".venv/bin/python").unlink()
    result = run(
        BIN / "gcp",
        "--help",
        code=1,
        separate=True,
        HOME=str(home),
        PATH=os.pathsep.join((str(programs), os.environ["PATH"])),
    )
    assert not result.stdout
    assert "mise run gcp:sync" in result.stderr
