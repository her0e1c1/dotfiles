import pytest

from gcp_cli.commands.delete import guard

from .support import assert_ordered

SCOPE = ("--project=demo-project", "--account=user@example.com", "--quiet")
AUTH = (
    "gcloud",
    "auth",
    "list",
    "--filter=status:ACTIVE",
    "--format=value(account)",
)
OWNER = (
    "gcloud",
    "storage",
    "buckets",
    "describe",
    "gs://my-bucket",
    "--raw",
    "--format=value(projectNumber)",
    *SCOPE,
)
NUMBER = (
    "gcloud",
    "projects",
    "describe",
    "demo-project",
    *SCOPE,
    "--format=value(projectId,projectNumber)",
)
MODES = (
    (
        "object",
        "gs://my-bucket/tmp/a",
        ("objects", "describe", "gs://my-bucket/tmp/a", "--format=value(storage_url)"),
        ("rm", "gs://my-bucket/tmp/a"),
    ),
    (
        "prefix",
        "gs://my-bucket/tmp/",
        ("ls", "gs://my-bucket/tmp/**"),
        ("rm", "gs://my-bucket/tmp/**"),
    ),
    (
        "bucket",
        "gs://my-bucket",
        ("ls", "--all-versions", "--recursive", "gs://my-bucket"),
        ("rm", "--recursive", "gs://my-bucket"),
    ),
    (
        "bucket",
        "gs://my-bucket/",
        ("ls", "--all-versions", "--recursive", "gs://my-bucket/"),
        ("rm", "--recursive", "gs://my-bucket/"),
    ),
)
PREFIX = ("gcs-prefix", "gs://my-bucket/tmp/")


def storage(*args):
    return ("gcloud", "storage", *args, *SCOPE)


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch, prompts):
    monkeypatch.setenv("GCP_TARGET", "dev")
    for name in ("dev", "prod"):
        write_target(name, DELETE_ENABLED="ON")
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="ON")
    fake_cloud.reply(*AUTH, stdout="user@example.com\n")
    fake_cloud.reply(*OWNER, stdout="123\n")
    fake_cloud.reply(*NUMBER, stdout="demo-project\t123\n")
    for _, _, listing, removal in MODES:
        fake_cloud.reply(*storage(*listing), stdout="listed-object\n")
        fake_cloud.reply(*storage(*removal))
    ask = guard.ask
    monkeypatch.setattr(
        guard, "ask", lambda prompt: print(prompt, end="") or ask(prompt)
    )


def removals(fake_cloud):
    return [
        call for call in fake_cloud.calls if call[:3] == ("gcloud", "storage", "rm")
    ]


@pytest.mark.parametrize("value", ("", "OFF", "on", "true", "1"))
@pytest.mark.parametrize("execute", ((), ("--execute",)))
def test_only_on_permits_a_preview_or_deletion_to_contact_cloud_storage(
    fake_cloud, gcp, prompts, capsys, value, execute
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED=value)
    assert gcp("delete", "gcs-object", "gs://my-bucket/key", *execute, tty=True) == 1
    assert "DELETE_ENABLED=ON" in capsys.readouterr().err
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0")]


@pytest.mark.parametrize("case", MODES)
def test_each_mode_previews_its_own_selection_and_deletes_nothing(
    fake_cloud, gcp, prompts, monkeypatch, capsys, case
):
    mode, uri, listing, _ = case
    monkeypatch.setenv("GCP_TARGET", "prod")
    assert gcp("delete", f"gcs-{mode}", uri) == 0
    assert_ordered(
        capsys.readouterr().out,
        "listed-object",
        "Target: prod   Project: demo-project   Account: user@example.com",
        "Dry run",
    )
    assert not prompts
    assert fake_cloud.calls == [
        ("printenv", "-0"),
        AUTH,
        OWNER,
        NUMBER,
        storage(*listing),
    ]


@pytest.mark.parametrize("case", MODES)
def test_each_mode_deletes_its_own_selection_after_y(fake_cloud, gcp, prompts, case):
    mode, uri, _, removal = case
    assert gcp("delete", f"gcs-{mode}", uri, "--execute", tty=True) == 0
    assert prompts == [f"Delete {mode} {uri}? [y/N] "]
    assert fake_cloud.calls[-3:] == [("printenv", "-0"), AUTH, storage(*removal)]
    assert removals(fake_cloud) == [storage(*removal)]


@pytest.mark.parametrize(
    ("mode", "path"),
    (
        *(
            ("prefix", path)
            for path in ("", "/", "//tmp/", "/tmp", "/*/", "/tmp?/", "/[x]/")
        ),
        *(("object", path) for path in ("", "/", "/tmp/", "/tmp/*", "/tmp/a#12")),
        *(("bucket", path) for path in ("//", "/tmp", "*", "#10")),
    ),
)
def test_a_uri_that_does_not_match_the_mode_is_refused_before_any_request(
    fake_cloud, gcp, mode, path
):
    assert gcp("delete", f"gcs-{mode}", f"gs://my-bucket{path}") == 1
    assert not fake_cloud.calls


def test_execution_requires_a_selected_target(
    fake_cloud, gcp, prompts, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "")
    assert gcp("delete", *PREFIX, "--execute", tty=True) == 2
    assert "No such command 'delete'" in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.calls


def test_execution_works_regardless_of_the_target_name(
    fake_cloud, gcp, prompts, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "prod")
    prompts.answers = [b"Y\n"]
    assert gcp("delete", *PREFIX, "--execute", tty=True) == 0
    assert_ordered(
        capsys.readouterr().out,
        "Target: prod",
        "Delete prefix gs://my-bucket/tmp/? [y/N]",
    )
    assert removals(fake_cloud) == [storage("rm", "gs://my-bucket/tmp/**")]


def test_a_bucket_of_another_project_is_refused_before_its_objects_are_listed(
    fake_cloud, gcp, prompts, capsys
):
    fake_cloud.reply(*OWNER, stdout="124\n")
    assert gcp("delete", *PREFIX, "--execute", tty=True) == 1
    assert "does not belong to project demo-project" in capsys.readouterr().err
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0"), AUTH, OWNER, NUMBER]


def test_a_failed_listing_deletes_nothing(fake_cloud, gcp, prompts):
    fake_cloud.reply(*storage("ls", "gs://my-bucket/tmp/**"), code=1)
    assert gcp("delete", *PREFIX, "--execute", tty=True) == 1
    assert not prompts
    assert not removals(fake_cloud)


@pytest.mark.parametrize("answer", ("", "n", "N", "yes", " y", "invalid"))
def test_a_wrong_confirmation_deletes_nothing(fake_cloud, gcp, prompts, capsys, answer):
    prompts.answers = [f"{answer}\n".encode()]
    assert gcp("delete", *PREFIX, "--execute", tty=True) == 1
    assert "Cancelled. Nothing deleted." in capsys.readouterr().err
    assert not removals(fake_cloud)


def test_execution_without_a_terminal_deletes_nothing(fake_cloud, gcp, capsys):
    assert gcp("delete", *PREFIX, "--execute") == 1
    assert "interactive terminal" in capsys.readouterr().err
    assert not fake_cloud.calls
