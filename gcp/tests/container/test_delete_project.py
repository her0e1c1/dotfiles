import os
from pathlib import Path

import pytest

from ..support import assert_ordered, deletions, run, stub, terminal


@pytest.fixture(autouse=True)
def prepare(deletion, tmp_path, monkeypatch):
    monkeypatch.setenv("ACCOUNT", "user@example.com")
    monkeypatch.setenv("DETAILS", "demo-project\t123456789\tACTIVE\tDemo Project")
    stub(
        tmp_path / "gcloud",
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo "$ACCOUNT" ;;
  'projects describe demo-project --account=user@example.com --format=value(projectId,projectNumber,lifecycleState,name)')
    echo "$DETAILS"
    exit "${DESCRIBE_STATUS:-0}"
    ;;
  'projects delete demo-project --account=user@example.com --quiet') exit "${DELETE_STATUS:-0}" ;;
  *) exit 64 ;;
esac
""",
    )


def test_project_checks_the_opt_in_before_looking_up_the_active_account_or_project(
    monkeypatch,
):
    monkeypatch.delenv("DELETE_ENABLED", raising=False)
    result = run("src/delete/project.py", code=1)
    assert "DELETE_ENABLED=ON" in result.stdout
    output = terminal(
        "src/delete/project.py",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        DELETE_ENABLED="OFF",
    )
    assert "DELETE_ENABLED=ON" in output
    assert not Path(os.environ["CALLS"]).exists()


def test_a_signal_during_account_lookup_stops_the_preview(tmp_path):
    stub(tmp_path / "gcloud", '#!/bin/sh\nkill -TERM "$$"\n')
    result = run("src/delete/project.py", code=143)
    assert not result.stdout


def test_project_previews_the_account_and_project_details_without_prompting_or_deleting():
    result = run("src/delete/project.py", GCP_TARGET="prod")
    assert "Target: prod   Account: user@example.com" in result.stdout
    assert (
        "Project ID: demo-project   Name: Demo Project   Number: 123456789   State: ACTIVE"
        in result.stdout
    )
    assert result.stdout.endswith("Dry run. Nothing deleted.")
    result = run("src/delete/project.py", DETAILS="demo-project\t123456789\tACTIVE\t")
    assert "Name: (unnamed)" in result.stdout
    assert "projects delete" not in Path(os.environ["CALLS"]).read_text()


def test_project_rejects_missing_targets_piped_confirmation_and_invalid_project_ids_before_any_request():
    output = terminal(
        "src/delete/project.py",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        GCP_TARGET="",
    )
    assert "No target selected" in output
    result = run(
        "src/delete/project.py", "--execute", code=1, stdin="demo-project\ny\n"
    )
    assert "interactive terminal" in result.stdout
    terminal(
        "src/delete/project.py",
        "--execute",
        answers=["123456789", "y"],
        code=1,
        CLOUDSDK_CORE_PROJECT="123456789",
    )
    assert not Path(os.environ["CALLS"]).exists()


def test_project_stops_before_confirmation_if_the_account_or_active_project_cannot_be_verified():
    output = terminal(
        "src/delete/project.py",
        "--execute",
        answers=["demo-project", "y"],
        code=1,
        ACCOUNT="",
    )
    assert "No active account" in output
    output = terminal(
        "src/delete/project.py",
        "--execute",
        answers=["demo-project", "y"],
        code=3,
        DESCRIBE_STATUS="3",
    )
    for details in [
        "",
        "other-project\t123\tACTIVE\tOther",
        "demo-project\t123\tDELETE_REQUESTED\tDemo",
    ]:
        output = terminal(
            "src/delete/project.py",
            "--execute",
            answers=["demo-project", "y"],
            code=1,
            DETAILS=details,
        )
        assert "Type the project ID" not in output
    assert "projects delete" not in Path(os.environ["CALLS"]).read_text()


def test_only_an_exact_project_id_opens_the_final_y_n_prompt():
    for project_id in [
        "",
        "dev",
        "123456789",
        "wrong-project",
        "demo-project ",
        " demo-project",
        "*",
    ]:
        output = terminal(
            "src/delete/project.py", "--execute", answers=[project_id, "y"], code=1
        )
        assert "Project ID did not match" in output
        assert "[y/N]" not in output
    assert "projects delete" not in Path(os.environ["CALLS"]).read_text()


def test_project_deletion_defaults_to_no_after_the_correct_id():
    for answer in ["", "n", "N", "yes", " y"]:
        output = terminal(
            "src/delete/project.py",
            "--execute",
            answers=["demo-project", answer],
            code=1,
        )
        assert_ordered(
            output, "Delete project demo-project? [y/N]", "Cancelled. Nothing deleted."
        )
    assert "projects delete" not in Path(os.environ["CALLS"]).read_text()


def test_an_approval_pasted_with_the_project_id_cannot_answer_the_second_prompt():
    output = terminal(
        "src/delete/project.py",
        "--execute",
        answers=["demo-project\ny", "n"],
        code=1,
    )
    assert_ordered(output, "[y/N]", "Cancelled. Nothing deleted.")
    assert not deletions()


def test_project_deletes_once_as_the_displayed_account_after_both_confirmations_and_propagates_failures():
    output = terminal(
        "src/delete/project.py",
        "--execute",
        answers=["demo-project", "y"],
        GCP_TARGET="foo-dev",
    )
    assert_ordered(
        output,
        "Project ID: demo-project",
        "Type the project ID",
        "Delete project demo-project? [y/N]",
    )
    assert deletions() == [
        "projects delete demo-project --account=user@example.com --quiet"
    ]
    terminal(
        "src/delete/project.py",
        "--execute",
        answers=["demo-project", "Y"],
        code=7,
        DELETE_STATUS="7",
    )
