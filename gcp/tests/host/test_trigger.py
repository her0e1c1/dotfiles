import re
import shlex
from pathlib import Path

import pytest

from ..support import assert_ordered, run, stub


@pytest.fixture(autouse=True)
def prepare(monkeypatch, cli):
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.delenv("CLOUDSDK_CORE_PROJECT", raising=False)
    (Path.home() / ".config/gcp").mkdir(parents=True, exist_ok=True)
    Path("bin").mkdir(parents=True, exist_ok=True)
    (Path.home() / ".config/gcp/dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=demo-project\nLOCATION=asia-northeast1\n"
    )
    Path("triggers").write_text(r"""[
  {"name":"deploy-api","github":{"name":"backend","push":{"branch":"^main$"}}},
  {"name":"old-job","disabled":true}
]
""")
    stub(
        Path("run.sh"),
        r"""#!/bin/bash
echo "$*" >>calls
case "$*" in
  "gcloud builds triggers list "*) cat triggers; exit "${LIST_EXIT:-0}" ;;
  "gcloud builds triggers describe "*) echo details ;;
  "printenv -0") printf 'CLOUDSDK_CORE_PROJECT=demo-project\0LOCATION=%s\0' "${TARGET_LOCATION:-asia-northeast1}" ;;
  "gcloud builds triggers run "*) printf '%s\n' "$@" >args; echo build-1 ;;
  "gcloud beta builds log build-1 "*) echo "build log" ;;
  "gcloud builds describe build-1 "*) echo SUCCESS ;;
  *) exit 99 ;;
esac
""",
    )
    stub(
        Path("bin/fzf"),
        r"""#!/bin/bash
cat >choices
[[ -z ${FZF_DEFAULT_OPTS-}${FZF_DEFAULT_OPTS_FILE-} ]] || exit 99
[[ " $* " == *' --no-select-1 '* && " $* " == *' --accept-nth=1 '* ]] || exit 99
[[ -n ${CHOICE:-} ]] || exit 130
awk -v name="$CHOICE" '$1 == name { print $1 }' choices
""",
    )


def test_trigger_and_trigger_list_show_the_selected_project_region_and_all_triggers():
    result = run("./cli.sh", "trigger", separate=True)
    assert_ordered(result.stdout, "demo-project", "asia-northeast1")
    assert re.search("NAME +REPOSITORY +REF +STATUS", result.stdout, re.MULTILINE)
    assert re.search(
        "deploy-api +backend +\\^main\\$ +ENABLED", result.stdout, re.MULTILINE
    )
    assert re.search("old-job .*DISABLED", result.stdout, re.MULTILINE)
    expected = result.stdout
    result = run("./cli.sh", "trigger", "list", separate=True)
    assert result.stdout == expected
    assert (
        len(
            re.findall(
                "^gcloud builds triggers list .*--project=demo-project .*--region=asia-northeast1",
                Path("calls").read_text(),
                re.MULTILINE,
            )
        )
        == 2
    )
    assert not Path("choices").exists()


def test_trigger_list_shortens_repository_paths_and_shows_tag_patterns_and_manual_refs():
    Path("triggers").write_text(r"""[
  {"name":"deploy-web","repositoryEventConfig":{
    "repository":"projects/demo-project/locations/asia-northeast1/connections/git/repositories/web",
    "push":{"tag":"^v.*$"}}},
  {"name":"manual","sourceToBuild":{"uri":"https://example.org/team/batch","ref":"refs/heads/test"}},
  {"name":"check","bitbucketServerTriggerConfig":{
    "repoSlug":"app","pullRequest":{"branch":"^prod$","invertRegex":true}}}
]
""")
    result = run("./cli.sh", "trigger", "list", separate=True)
    assert re.search(
        "deploy-web +web +\\^v\\.\\*\\$ +ENABLED", result.stdout, re.MULTILINE
    )
    assert re.search(
        "manual +batch +refs/heads/test +ENABLED", result.stdout, re.MULTILINE
    )
    assert re.search(
        "check +app +except \\^prod\\$ +ENABLED", result.stdout, re.MULTILINE
    )


def test_trigger_rows_preserve_field_precedence_and_keep_control_characters_inside_one_cell():
    Path("triggers").write_text(r"""[
  {"id":"id-1","developerConnectEventConfig":{
    "gitRepositoryLink":"links/my\trepo","push":{"branch":"","tag":"ignored"},
    "pullRequest":{"branch":"ignored"}}},
  {"name":"line\nbreak","repositoryEventConfig":{},"github":{"name":"ignored"},
    "triggerTemplate":{"repoName":"legacy","branchName":"main\u001b\u009b"}},
  {"name":"manual","sourceToBuild":{"repository":"repos/batch","uri":"ignored","ref":"v1"}}
]
""")
    result = run("./cli.sh", "trigger", "list")
    assert re.search("^id-1 +my repo +ENABLED$", result.stdout, re.MULTILINE)
    assert re.search("^line break +legacy +main +ENABLED$", result.stdout, re.MULTILINE)
    assert re.search("^manual +batch +v1 +ENABLED$", result.stdout, re.MULTILINE)
    result = run(
        "./cli.sh",
        "trigger",
        COMP_WORDS="gcp trigger show ",
        COMP_CWORD="3",
        _GCP_COMPLETE="complete_bash",
    )
    assert result.stdout == "id-1\nline break\nmanual"


def test_trigger_show_describes_one_trigger_without_listing_or_running_it():
    result = run("./cli.sh", "trigger", "show", "old-job", separate=True)
    assert "details" in result.stdout
    assert_ordered(
        Path("calls").read_text().rstrip("\n"),
        "gcloud builds triggers describe old-job ",
        "--project=demo-project",
        "--region=asia-northeast1",
    )
    assert (
        Path("calls")
        .read_text()
        .rstrip("\n")
        .startswith("gcloud builds triggers describe old-job ")
    )
    assert len(Path("calls").read_text().splitlines()) == 1


def test_trigger_run_offers_only_enabled_triggers_and_passes_the_selection_and_overrides_together():
    run(
        "./cli.sh",
        "trigger",
        "run",
        "--branch",
        "feature/test",
        "--substitutions=_A=one,_B=two words",
        CHOICE="deploy-api",
    )
    assert "deploy-api" in Path("choices").read_text()
    assert "old-job" not in Path("choices").read_text()
    assert "deploy-api" in Path("args").read_text().splitlines()
    assert "--project=demo-project" in Path("args").read_text().splitlines()
    assert "--region=asia-northeast1" in Path("args").read_text().splitlines()
    assert "--branch=feature/test" in Path("args").read_text().splitlines()
    assert (
        "--substitutions=_A=one,_B=two words" in Path("args").read_text().splitlines()
    )


def test_trigger_run_lets_esc_cancel_even_with_one_enabled_trigger():
    run(
        "./cli.sh",
        "trigger",
        "run",
        code=130,
        FZF_DEFAULT_OPTS="--filter=api",
        FZF_DEFAULT_OPTS_FILE="opts",
    )
    assert Path("choices").is_file()
    assert not Path("args").exists()


def test_trigger_run_never_offers_a_partial_or_empty_list():
    run("./cli.sh", "trigger", "run", code=None, LIST_EXIT="7")
    Path("triggers").write_text('[{"name":"old-job","disabled":true}]\n')
    run("./cli.sh", "trigger", "run", code=None)
    assert not Path("choices").exists()
    assert not Path("args").exists()


def test_trigger_listing_keeps_the_gcloud_exit_status_when_there_is_no_output(
    monkeypatch,
):
    Path("triggers").write_text("")
    monkeypatch.setenv("LIST_EXIT", "7")
    run("./cli.sh", "trigger", "list", code=7)
    run(
        "./cli.sh",
        "trigger",
        code=7,
        COMP_WORDS="gcp trigger show ",
        COMP_CWORD="3",
        _GCP_COMPLETE="complete_bash",
    )
    run("./cli.sh", "trigger", "run", code=7)
    assert not Path("choices").exists()
    assert not Path("args").exists()


def test_trigger_completion_offers_disabled_triggers_only_for_show():
    result = run(
        "./cli.sh",
        "trigger",
        COMP_WORDS="gcp trigger run ",
        COMP_CWORD="3",
        _GCP_COMPLETE="complete_bash",
    )
    assert result.stdout == "deploy-api"
    result = run(
        "./cli.sh",
        "trigger",
        COMP_WORDS="gcp trigger show ",
        COMP_CWORD="3",
        _GCP_COMPLETE="complete_bash",
    )
    assert result.stdout == "deploy-api\nold-job"


def test_trigger_run_previews_a_named_trigger_locally_with_the_selected_target_and_revision():
    result = run(
        "./cli.sh",
        "trigger",
        "run",
        "deploy-api",
        "--dry-run",
        "--tag",
        "v1",
        separate=True,
    )
    assert_ordered(
        result.stdout,
        "gcloud builds triggers run deploy-api ",
        "--project=demo-project",
        "--region=asia-northeast1",
        "--tag=v1",
    )
    result = run(
        "./cli.sh",
        "trigger",
        "run",
        "deploy-api",
        "--sha",
        "abcd",
        "--dry-run",
        separate=True,
    )
    assert "--sha=abcd" in result.stdout
    assert not Path("calls").exists()


def test_trigger_selection_and_launch_use_the_region_of_the_target_zone():
    with (Path.home() / ".config/gcp/dev.env").open("a") as stream:
        stream.write('export LOCATION="us-central1-a"\n')
    run(
        "./cli.sh",
        "trigger",
        "run",
        LOCATION="global",
        TARGET_LOCATION="us-central1-a",
        CHOICE="deploy-api",
    )
    assert (
        "gcloud builds triggers list --project=demo-project --region=us-central1 "
        in Path("calls").read_text()
    )
    assert "--region=us-central1" in Path("args").read_text().splitlines()


def test_trigger_run_accepts_an_id_without_listing_and_preserves_literal_substitution_values():
    trigger_id = "00000000-0000-0000-0000-000000000001"
    substitutions = "--substitutions=_NAME=$(touch injected)"
    run(
        "./cli.sh",
        "trigger",
        "run",
        trigger_id,
        "--branch",
        "feature/test=",
        substitutions,
    )
    calls = Path("calls").read_text().splitlines()
    assert len(calls) == 4
    assert calls[0] == "printenv -0"
    assert calls[1].startswith("gcloud builds triggers run ")
    assert calls[2].startswith("gcloud beta builds log ")
    assert calls[3].startswith("gcloud builds describe ")
    assert trigger_id in Path("args").read_text().splitlines()
    assert "--branch=feature/test=" in Path("args").read_text().splitlines()
    assert substitutions in Path("args").read_text().splitlines()
    assert not Path("injected").exists()
    assert not Path("choices").exists()


def test_trigger_run_leaves_out_optional_arguments_that_were_not_passed():
    run("./cli.sh", "trigger", "run", "deploy-api")
    assert (
        Path("args").read_text().rstrip("\n")
        == r"""gcloud
builds
triggers
run
deploy-api
--project=demo-project
--region=asia-northeast1
--quiet
--format=value(metadata.build.id)"""
    )


def test_trigger_run_rejects_conflicting_revisions_and_names_that_could_redirect_gcloud():
    run("./cli.sh", "trigger", "run", "--branch", "main", "--tag", "v1", code=None)
    run(
        "./cli.sh",
        "trigger",
        "run",
        "deploy-api",
        "--sha",
        "abcd",
        "--branch",
        "main",
        code=None,
    )
    run("./cli.sh", "trigger", "run", "deploy-api", "--branch", "", code=None)
    run("./cli.sh", "trigger", "run", "", code=None)
    run("./cli.sh", "trigger", "run", "--", "--project=prod", code=None)
    run(
        "./cli.sh",
        "trigger",
        "run",
        "projects/prod/locations/global/triggers/deploy-api",
        code=None,
    )
    assert not Path("calls").exists()


def test_trigger_validates_arguments_before_listing_selecting_or_running_a_build():
    run("./cli.sh", "trigger", "list", "extra", code=2)
    run("./cli.sh", "trigger", "show", code=2)
    run("./cli.sh", "trigger", "show", "old-job", "--dry-run", code=2)
    run("./cli.sh", "trigger", "run", "--project=other", code=2)
    run("./cli.sh", "trigger", "run", "deploy-api", "other", code=2)
    result = run(
        "./cli.sh",
        "trigger",
        "run",
        "--tag=v1",
        "--dry-run",
        "deploy-api",
        "--substitutions",
        "_MESSAGE=two words",
    )
    assert shlex.split(result.stdout)[-2:] == [
        "--tag=v1",
        "--substitutions=_MESSAGE=two words",
    ]
    assert not Path("calls").exists()
    assert not Path("choices").exists()


def test_trigger_requires_an_unambiguous_target_project_and_region():
    run("./cli.sh", "trigger", "run", "deploy-api", code=None, GCP_TARGET="")
    run(
        "./cli.sh",
        "trigger",
        "run",
        "deploy-api",
        code=None,
        CLOUDSDK_CORE_PROJECT="prod-project",
    )
    (Path.home() / ".config/gcp/dev.env").write_text(
        "GOOGLE_CLOUD_PROJECT=demo-project\n"
    )
    result = run(
        "./cli.sh", "trigger", "run", "deploy-api", code=None, LOCATION="global"
    )
    assert "LOCATION" in result.stdout
    assert not Path("calls").exists()


def test_missing_trigger_values_cannot_swallow_dry_run_or_start_external_commands():
    for option in ["--branch", "--tag", "--sha", "--substitutions"]:
        run("./cli.sh", "trigger", "run", "deploy-api", option, code=2)
        run("./cli.sh", "trigger", "run", "deploy-api", f"{option}=", code=2)
        run("./cli.sh", "trigger", "run", "deploy-api", option, "--dry-run", code=2)
        run("./cli.sh", "trigger", "run", "deploy-api", option, "--help", code=2)
        run("./cli.sh", "trigger", "run", option, "--dry-run", code=2)
    run(
        "./cli.sh",
        "trigger",
        "run",
        "deploy-api",
        "--substitutions",
        "--dry-run",
        "--substitutions",
        "_KEY=value",
        code=2,
    )
    run(
        "./cli.sh", "trigger", "run", "deploy-api", "--tag", "v1", "--tag", "v2", code=2
    )
    assert not Path("choices").exists()
    assert not Path("calls").exists()
