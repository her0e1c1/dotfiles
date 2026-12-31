import os
import re
from pathlib import Path

import pexpect
import pytest

from ..support import DELETE, assert_ordered, deletions, run, stub, terminal


@pytest.fixture(autouse=True)
def prepare(deletion, tmp_path, monkeypatch):
    monkeypatch.setenv("ACCOUNT", "user@example.com")
    monkeypatch.setenv(
        "SCOPE", f"--project=demo-project --account={os.environ['ACCOUNT']} --quiet"
    )
    monkeypatch.setenv("PROJECT", "demo-project\t123456789")
    monkeypatch.setenv("LOCATIONS", "global\nus\neurope-north1\nus-central1")
    monkeypatch.setenv("GLOBAL", 'projects/123456789/secrets/api-key\t"global-etag"')
    monkeypatch.setenv(
        "REGIONAL",
        'projects/demo-project/locations/us-central1/secrets/api-key\t"regional-etag"',
    )
    monkeypatch.setenv(
        "MULTI", 'projects/123456789/locations/eu/secrets/--flag\t"eu-etag"'
    )
    stub(
        tmp_path / "gcloud",
        r"""#!/bin/bash
echo "$*" >>"$CALLS"
case "$*" in
  'auth list --filter=status:ACTIVE --format=value(account)') echo "$ACCOUNT"; exit 0 ;;
  "projects describe demo-project $SCOPE --format=value(projectId,projectNumber)") echo "$PROJECT"; exit "${PROJECT_STATUS:-0}" ;;
esac
location=global
endpoint=https://secretmanager.googleapis.com/
for arg; do
  if [[ $arg == --location=* ]]; then
    location=${arg#*=}
    endpoint="https://secretmanager.$location.rep.googleapis.com/"
  fi
done
[[ $CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER == "$endpoint" ]] || exit 63
case "$*" in
  "secrets locations list $SCOPE --format=get(locationId)") echo "$LOCATIONS"; exit "${LOCATIONS_STATUS:-0}" ;;
  "secrets list $SCOPE --format=get(name,etag)") echo "$GLOBAL" ;;
  "secrets list $SCOPE --location=$location --format=get(name,etag)")
    case $location in
      ca | in | us) ;;
      eu) echo "$MULTI" ;;
      us-central1) echo "$REGIONAL"; exit "${LIST_STATUS:-0}" ;;
      *) exit 64 ;;
    esac
    ;;
  "secrets delete $SCOPE "*) exit "${DELETE_STATUS:-0}" ;;
  *) exit 65 ;;
esac
""",
    )


def test_secret_manager_lists_each_supported_location_once_without_accessing_values():
    result = run(*DELETE, "secretmanager", GCP_TARGET="prod")
    assert (
        "Target: prod   Project: demo-project   Account: user@example.com"
        in result.stdout
    )
    assert_ordered(
        result.stdout,
        "Secret Manager secrets: 3",
        "locations/eu/secrets/--flag",
        "projects/123456789/secrets/api-key",
    )
    assert_ordered(
        result.stdout,
        "locations/us-central1/secrets/api-key",
        "all of its versions",
        "Dry run",
    )
    assert "etag" not in result.stdout
    assert "[y/N]" not in result.stdout
    assert (
        len(
            re.findall(
                "^secrets list ", Path(os.environ["CALLS"]).read_text(), re.MULTILINE
            )
        )
        == 6
    )
    assert not re.search(
        " delete |versions access", Path(os.environ["CALLS"]).read_text(), re.MULTILINE
    )


def test_one_confirmation_deletes_only_the_listed_secrets_using_the_original_locations_and_etags():
    output = terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["Y"],
        GCP_TARGET="staging",
    )
    assert_ordered(
        output,
        "will not be restored",
        "3 Secret Manager secrets and all their versions in demo-project? [y/N]",
    )
    assert "Type the project ID" not in output
    assert (
        deletions()
        == f"""secrets delete {os.environ["SCOPE"]} --location=eu --etag="eu-etag" -- --flag\nsecrets delete {os.environ["SCOPE"]} --etag="global-etag" -- api-key\nsecrets delete {os.environ["SCOPE"]} --location=us-central1 --etag="regional-etag" -- api-key""".splitlines()
    )


def test_no_secrets_means_no_confirmation_and_no_deletion():
    output = terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        MULTI="",
        GLOBAL="",
        REGIONAL="",
    )
    assert "Nothing to delete." in output
    assert "[y/N]" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_a_failed_or_invalid_location_or_secret_listing_prevents_even_partial_deletion():
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=3,
        LOCATIONS_STATUS="3",
    )
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=1,
        LOCATIONS="",
    )
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=1,
        LOCATIONS="a.example.com",
    )
    output = terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=4,
        LIST_STATUS="4",
    )
    for invalid in [
        "projects/987654321/secrets/api-key",
        "projects/other-project/secrets/api-key",
        "projects/demo-project/locations/us-central1/secrets/api-key",
        "projects/demo-project/secrets/api-key/versions/1",
    ]:
        output = terminal(
            *DELETE,
            "secretmanager",
            "--execute",
            answers=["y"],
            code=1,
            GLOBAL=invalid + '\t"tag"',
        )
        assert "[y/N]" not in output
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=1,
        REGIONAL=os.environ["GLOBAL"],
    )
    output = terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=1,
        REGIONAL=os.environ["REGIONAL"].split("\t")[0],
    )
    assert "ETag" in output
    assert "[y/N]" not in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_a_failed_delete_stops_the_batch_and_preserves_its_error_code():
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=7,
        DELETE_STATUS="7",
    )
    assert (
        len(re.findall(" delete ", Path(os.environ["CALLS"]).read_text(), re.MULTILINE))
        == 1
    )


def test_bulk_deletion_verifies_opt_in_target_terminal_and_identity_before_listing():
    for task in ["artifacts", "pubsub", "secretmanager", "cloudrun"]:
        run(*DELETE, task, code=1, STUB_ENABLED="OFF")
        result = run(
            *DELETE,
            task,
            "--execute",
            code=2,
            GCP_TARGET="",
        )
        assert "No such command 'delete'" in result.stdout
        result = run(
            *DELETE,
            task,
            "--execute",
            code=1,
            stdin="y\n",
        )
        assert "interactive terminal" in result.stdout
        run(
            *DELETE,
            task,
            code=1,
            STUB_PROJECT="123456789",
        )
    assert not Path(os.environ["CALLS"]).exists()
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=1,
        ACCOUNT="",
    )
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=6,
        PROJECT_STATUS="6",
    )
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=1,
        PROJECT="other-project\t123456789",
    )
    terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        answers=["y"],
        code=1,
        PROJECT="demo-project\tnot-a-number",
    )
    assert "secrets " not in Path(os.environ["CALLS"]).read_text()


def test_only_y_or_y_approves_a_bulk_deletion():
    for answer in ["", "n", " y", "yes", "demo-project"]:
        output = terminal(
            *DELETE,
            "secretmanager",
            "--execute",
            answers=[answer],
            code=1,
            GCP_TARGET="stg",
        )
        assert_ordered(output, "[y/N]", "Cancelled. Nothing deleted.")
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_an_approval_typed_before_the_prompt_is_discarded():
    output = terminal(
        *DELETE,
        "secretmanager",
        "--execute",
        early=True,
        answers=[""],
        code=1,
    )
    assert "Cancelled. Nothing deleted." in output
    assert " delete " not in Path(os.environ["CALLS"]).read_text()


def test_approval_needs_a_complete_line():
    with pexpect.spawn(
        DELETE[0],
        [*DELETE[1:], "secretmanager", "--execute"],
        encoding="utf-8",
        timeout=10,
    ) as child:
        child.expect_exact("[y/N] ")
        child.send("y")
        child.sendeof()
        child.sendeof()
        child.expect_exact("Cancelled. Nothing deleted.")
        child.expect(pexpect.EOF)
    assert child.exitstatus == 1
    assert " delete " not in Path(os.environ["CALLS"]).read_text()
