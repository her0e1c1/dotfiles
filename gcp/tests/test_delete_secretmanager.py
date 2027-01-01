import json
import sys

import pytest

from .fake import Reply
from .support import ROOT, assert_ordered, terminal

SCOPE = ("--project=demo-project", "--account=user@example.com", "--quiet")
AUTH = (
    "gcloud",
    "auth",
    "list",
    "--filter=status:ACTIVE",
    "--format=value(account)",
)
DESCRIBE = (
    "gcloud",
    "projects",
    "describe",
    "demo-project",
    *SCOPE,
    "--format=value(projectId,projectNumber)",
)
LISTED = ("ca", "eu", "global", "in", "us", "us-central1")
SECRETS = {
    "global": 'projects/123456789/secrets/api-key\t"global-etag"',
    "us-central1": 'projects/demo-project/locations/us-central1/secrets/api-key\t"regional-etag"',
    "eu": 'projects/123456789/locations/eu/secrets/--flag\t"eu-etag"',
}
CHILD = """
import json
import os
import sys

from gcp_cli import cli, compose, target_config
from gcp_cli.runner import handle_errors
from tests.conftest import load_target
from tests.fake import FakeCloud
from tests.test_delete_secretmanager import configure

fake = FakeCloud()
configure(fake)
compose.invoke = fake.invoke
compose.popen = fake.popen
compose.exec_cloud = fake.exec_cloud
target_config.load = load_target
os.environ["PATH"] = ""
sys.argv = ["gcp", *sys.argv[1:]]
try:
    with handle_errors():
        cli.main()
finally:
    with open(os.environ["CALLS"], "w") as calls:
        json.dump(fake.calls, calls)
"""


def endpoint(location):
    region = "" if location == "global" else f"{location}.rep."
    return (
        "env",
        f"CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER=https://secretmanager.{region}googleapis.com/",
        "gcloud",
        "secrets",
    )


def located(location):
    return () if location == "global" else (f"--location={location}",)


LOCATIONS = (
    *endpoint("global"),
    "locations",
    "list",
    *SCOPE,
    "--format=get(locationId)",
)


def listing(location):
    return (
        *endpoint(location),
        "list",
        *SCOPE,
        *located(location),
        "--format=get(name,etag)",
    )


def deletion(location, etag, identifier):
    return (
        *endpoint(location),
        "delete",
        *SCOPE,
        *located(location),
        f'--etag="{etag}"',
        "--",
        identifier,
    )


def configure(fake):
    fake.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="ON")
    fake.reply(*AUTH, stdout="user@example.com\n")
    fake.reply(*DESCRIBE, stdout="demo-project\t123456789\n")
    fake.reply(*LOCATIONS, stdout="global\nus\neurope-north1\nus-central1\n")
    for location in LISTED:
        fake.reply(*listing(location), stdout=SECRETS.get(location, ""))
    for location in SECRETS:
        fake.reply(*endpoint(location), "delete")


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    for name in ("dev", "prod", "staging", "stg"):
        write_target(name, DELETE_ENABLED="ON")
    configure(fake_cloud)


def test_secret_manager_lists_each_supported_location_once_without_accessing_values(
    fake_cloud, gcp, prompts, capsys, monkeypatch
):
    monkeypatch.setenv("GCP_TARGET", "prod")
    assert gcp("delete", "secretmanager") == 0
    out = capsys.readouterr().out
    assert "Target: prod   Project: demo-project   Account: user@example.com" in out
    assert_ordered(
        out,
        "Secret Manager secrets: 3",
        "locations/eu/secrets/--flag",
        "projects/123456789/secrets/api-key",
    )
    assert_ordered(
        out,
        "locations/us-central1/secrets/api-key",
        "all of its versions",
        "Dry run",
    )
    assert "etag" not in out
    assert not prompts
    assert fake_cloud.calls == [
        ("printenv", "-0"),
        AUTH,
        DESCRIBE,
        LOCATIONS,
        *map(listing, LISTED),
    ]


@pytest.mark.parametrize("answer", (b"y\n", b"Y\n"))
def test_one_confirmation_deletes_only_the_listed_secrets_using_the_original_locations_and_etags(
    fake_cloud, gcp, prompts, capsys, monkeypatch, answer
):
    monkeypatch.setenv("GCP_TARGET", "staging")
    prompts.answers.append(answer)
    assert gcp("delete", "secretmanager", "--execute", tty=True) == 0
    assert "will not be restored" in capsys.readouterr().out
    assert prompts == [
        "Delete 3 Secret Manager secrets and all their versions in demo-project? [y/N] "
    ]
    assert fake_cloud.commands("delete") == [
        deletion("eu", "eu-etag", "--flag"),
        deletion("global", "global-etag", "api-key"),
        deletion("us-central1", "regional-etag", "api-key"),
    ]


def test_no_secrets_means_no_confirmation_and_no_deletion(
    fake_cloud, gcp, prompts, capsys
):
    for location in SECRETS:
        fake_cloud.reply(*listing(location))
    assert gcp("delete", "secretmanager", "--execute", tty=True) == 0
    assert "Nothing to delete." in capsys.readouterr().out
    assert not prompts
    assert not fake_cloud.commands("delete")


@pytest.mark.parametrize(
    ("command", "reply", "code"),
    (
        (LOCATIONS, Reply("global\nus\neurope-north1\nus-central1\n", 3), 3),
        (LOCATIONS, Reply(), 1),
        (LOCATIONS, Reply("a.example.com\n"), 1),
        (listing("us-central1"), Reply(SECRETS["us-central1"], 4), 4),
        *(
            (listing("global"), Reply(f'{name}\t"tag"'), 1)
            for name in (
                "projects/987654321/secrets/api-key",
                "projects/other-project/secrets/api-key",
                "projects/demo-project/locations/us-central1/secrets/api-key",
                "projects/demo-project/secrets/api-key/versions/1",
            )
        ),
        (listing("us-central1"), Reply(SECRETS["global"]), 1),
    ),
)
def test_a_failed_or_invalid_location_or_secret_listing_prevents_even_partial_deletion(
    fake_cloud, gcp, prompts, command, reply, code
):
    fake_cloud.on(*command, handler=lambda args, options: reply)
    assert gcp("delete", "secretmanager", "--execute", tty=True) == code
    assert not prompts
    assert not fake_cloud.commands("delete")


def test_a_secret_without_an_etag_prevents_even_partial_deletion(
    fake_cloud, gcp, prompts, capsys
):
    name = SECRETS["us-central1"].split("\t")[0]
    fake_cloud.reply(*listing("us-central1"), stdout=name)
    assert gcp("delete", "secretmanager", "--execute", tty=True) == 1
    assert "ETag" in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.commands("delete")


def test_a_failed_delete_stops_the_batch_and_preserves_its_error_code(
    fake_cloud, gcp, prompts
):
    for location in SECRETS:
        fake_cloud.reply(*endpoint(location), "delete", code=7)
    assert gcp("delete", "secretmanager", "--execute", tty=True) == 7
    assert fake_cloud.commands("delete") == [deletion("eu", "eu-etag", "--flag")]


TASKS = ("artifacts", "pubsub", "secretmanager", "cloudrun")


@pytest.mark.parametrize("task", TASKS)
@pytest.mark.parametrize(
    ("project", "enabled"), (("demo-project", "OFF"), ("123456789", "ON"))
)
def test_bulk_deletion_verifies_opt_in_and_a_project_id_before_any_gcloud_call(
    fake_cloud, gcp, task, project, enabled
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT=project, DELETE_ENABLED=enabled)
    assert gcp("delete", task) == 1
    assert fake_cloud.calls == [("printenv", "-0")]


@pytest.mark.parametrize("task", TASKS)
def test_bulk_deletion_needs_a_selected_target(
    fake_cloud, gcp, capsys, monkeypatch, task
):
    monkeypatch.setenv("GCP_TARGET", "")
    assert gcp("delete", task, "--execute", tty=True) == 2
    assert "No such command 'delete'" in capsys.readouterr().err
    assert not fake_cloud.calls


@pytest.mark.parametrize("task", TASKS)
def test_bulk_deletion_needs_an_interactive_terminal_before_any_container_call(
    fake_cloud, gcp, prompts, capsys, task
):
    assert gcp("delete", task, "--execute") == 1
    assert "interactive terminal" in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.calls


@pytest.mark.parametrize(
    ("command", "stdout", "code"),
    (
        (AUTH, "", 0),
        (DESCRIBE, "demo-project\t123456789\n", 6),
        (DESCRIBE, "other-project\t123456789\n", 0),
        (DESCRIBE, "demo-project\tnot-a-number\n", 0),
    ),
)
def test_bulk_deletion_verifies_the_account_and_project_before_listing(
    fake_cloud, gcp, prompts, command, stdout, code
):
    fake_cloud.reply(*command, stdout=stdout, code=code)
    assert gcp("delete", "secretmanager", "--execute", tty=True) == (code or 1)
    assert not prompts
    assert not [call for call in fake_cloud.calls if "secrets" in call]


@pytest.mark.parametrize(
    "answer", (b"\n", b"n\n", b" y\n", b"yes\n", b"demo-project\n", b"y", b"")
)
def test_only_a_complete_y_or_y_line_approves_a_bulk_deletion(
    fake_cloud, gcp, prompts, capsys, monkeypatch, answer
):
    monkeypatch.setenv("GCP_TARGET", "stg")
    prompts.answers.append(answer)
    assert gcp("delete", "secretmanager", "--execute", tty=True) == 1
    (prompt,) = prompts
    assert prompt.endswith("[y/N] ")
    assert "Cancelled. Nothing deleted." in capsys.readouterr().err
    assert not fake_cloud.commands("delete")


def test_an_approval_typed_before_the_prompt_is_discarded(tmp_path):
    calls = tmp_path / "calls.json"
    output = terminal(
        sys.executable,
        "-B",
        "-c",
        CHILD,
        "delete",
        "secretmanager",
        "--execute",
        early=True,
        answers=[""],
        code=1,
        PYTHONPATH=f"{ROOT / 'src'}:{ROOT}",
        CALLS=str(calls),
    )
    assert_ordered(output, "[y/N] ", "Cancelled. Nothing deleted.")
    assert not [call for call in json.loads(calls.read_text()) if "delete" in call]
