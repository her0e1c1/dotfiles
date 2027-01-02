import pytest

from gcp_cli.commands.delete import guard

from .support import assert_ordered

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
    "--account=user@example.com",
    "--format=value(projectId,projectNumber,lifecycleState,name)",
)
DELETE = (
    "gcloud",
    "projects",
    "delete",
    "demo-project",
    "--account=user@example.com",
    "--quiet",
)
ID_PROMPT = "Type the project ID to continue: "
FINAL_PROMPT = "Delete project demo-project? [y/N] "


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch, prompts):
    monkeypatch.setenv("GCP_TARGET", "dev")
    for name in ("dev", "prod", "foo-dev"):
        write_target(name, DELETE_ENABLED="ON")
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED="ON")
    fake_cloud.reply(*AUTH, stdout="user@example.com\n")
    fake_cloud.reply(
        *DESCRIBE, stdout="demo-project\t123456789\tACTIVE\tDemo Project\n"
    )
    fake_cloud.reply(*DELETE)
    ask = guard.ask
    monkeypatch.setattr(
        guard, "ask", lambda prompt: print(prompt, end="") or ask(prompt)
    )


@pytest.fixture
def execute(gcp, prompts):
    def run(*answers, code=0):
        prompts.answers = [f"{answer}\n".encode() for answer in answers]
        assert gcp("delete", "project", "--execute", tty=True) == code

    return run


def deletions(fake_cloud):
    return fake_cloud.commands("delete")


@pytest.mark.parametrize("value", ("", "OFF"))
@pytest.mark.parametrize("flags", ((), ("--execute",)))
def test_project_checks_the_opt_in_before_looking_up_the_active_account_or_project(
    fake_cloud, gcp, prompts, capsys, value, flags
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", DELETE_ENABLED=value)
    assert gcp("delete", "project", *flags, tty=True) == 1
    assert "DELETE_ENABLED=ON" in capsys.readouterr().err
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0")]


def test_project_previews_the_account_and_project_details_without_prompting_or_deleting(
    fake_cloud, gcp, prompts, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "prod")
    assert gcp("delete", "project") == 0
    out = capsys.readouterr().out
    assert "Target: prod   Account: user@example.com" in out
    assert (
        "Project ID: demo-project   Name: Demo Project   Number: 123456789   State: ACTIVE"
        in out
    )
    assert out.endswith("Dry run. Nothing deleted.\n")
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0"), AUTH, DESCRIBE]


def test_an_unnamed_project_is_previewed_as_unnamed(fake_cloud, gcp, capsys):
    fake_cloud.reply(*DESCRIBE, stdout="demo-project\t123456789\tACTIVE\t\n")
    assert gcp("delete", "project") == 0
    assert "Name: (unnamed)" in capsys.readouterr().out
    assert not deletions(fake_cloud)


def test_project_rejects_a_missing_target_before_any_request(
    fake_cloud, gcp, prompts, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "")
    assert gcp("delete", "project", "--execute", tty=True) == 2
    assert "No such command 'delete'" in capsys.readouterr().err
    assert not prompts
    assert not fake_cloud.calls


def test_project_rejects_piped_confirmation_before_any_request(fake_cloud, gcp, capsys):
    assert gcp("delete", "project", "--execute") == 1
    assert "interactive terminal" in capsys.readouterr().err
    assert not fake_cloud.calls


def test_project_rejects_a_project_number_before_any_gcloud_request(
    fake_cloud, execute, prompts
):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="123456789", DELETE_ENABLED="ON")
    execute("123456789", "y", code=1)
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0")]


def test_project_stops_before_confirmation_without_an_active_account(
    fake_cloud, execute, prompts, capsys
):
    fake_cloud.reply(*AUTH)
    execute("demo-project", "y", code=1)
    assert "No active account" in capsys.readouterr().err
    assert not prompts
    assert fake_cloud.calls == [("printenv", "-0"), AUTH]


def test_project_stops_before_confirmation_if_the_project_lookup_fails(
    fake_cloud, execute, prompts
):
    fake_cloud.reply(*DESCRIBE, code=3)
    execute("demo-project", "y", code=3)
    assert not prompts
    assert not deletions(fake_cloud)


@pytest.mark.parametrize(
    "details",
    (
        "",
        "other-project\t123\tACTIVE\tOther",
        "demo-project\t123\tDELETE_REQUESTED\tDemo",
    ),
)
def test_project_stops_before_confirmation_if_the_active_project_cannot_be_verified(
    fake_cloud, execute, prompts, details
):
    fake_cloud.reply(*DESCRIBE, stdout=f"{details}\n")
    execute("demo-project", "y", code=1)
    assert not prompts
    assert not deletions(fake_cloud)


@pytest.mark.parametrize(
    "project_id",
    ("", "dev", "123456789", "wrong-project", "demo-project ", " demo-project", "*"),
)
def test_only_an_exact_project_id_opens_the_final_y_n_prompt(
    fake_cloud, execute, prompts, capsys, project_id
):
    execute(project_id, "y", code=1)
    assert "Project ID did not match" in capsys.readouterr().err
    assert prompts == [ID_PROMPT]
    assert not deletions(fake_cloud)


@pytest.mark.parametrize("answer", ("", "n", "N", "yes", " y"))
def test_project_deletion_defaults_to_no_after_the_correct_id(
    fake_cloud, execute, prompts, capsys, answer
):
    execute("demo-project", answer, code=1)
    assert prompts == [ID_PROMPT, FINAL_PROMPT]
    assert "Cancelled. Nothing deleted." in capsys.readouterr().err
    assert not deletions(fake_cloud)


def test_project_deletes_once_as_the_displayed_account_after_both_confirmations(
    fake_cloud, execute, monkeypatch, capsys
):
    monkeypatch.setenv("GCP_TARGET", "foo-dev")
    execute("demo-project", "y")
    assert_ordered(
        capsys.readouterr().out,
        "Project ID: demo-project",
        "30-day recovery",
        ID_PROMPT,
        FINAL_PROMPT,
    )
    assert fake_cloud.calls == [
        ("printenv", "-0"),
        AUTH,
        DESCRIBE,
        ("printenv", "-0"),
        AUTH,
        DELETE,
    ]


def test_project_deletion_failure_is_propagated(fake_cloud, execute):
    fake_cloud.reply(*DELETE, code=7)
    execute("demo-project", "Y", code=7)
    assert deletions(fake_cloud) == [DELETE]
