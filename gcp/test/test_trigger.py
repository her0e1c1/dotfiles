import json
import os
import shlex
import subprocess
from pathlib import Path
from types import SimpleNamespace

import pytest

from gcp_cli.runner import PYTHON, ROOT
from gcp_cli.trigger import complete_name

SCOPE = ("--project=demo-project", "--region=asia-northeast1", "--quiet")
TRIGGERS = (ROOT / "run.sh", "gcloud", "builds", "triggers")
BUILD = (ROOT / "run.sh", PYTHON, "-B", "-m", "src.gcp_cli.workers.build", "run")
ENABLED = {"name": "deploy-api", "github": {"name": "backend", "push": {"branch": "^main$"}}}
DISABLED = {"name": "old-job", "disabled": True}


@pytest.fixture(autouse=True)
def settings(target_env):
    target_env.write_text("GOOGLE_CLOUD_PROJECT=demo-project\nDEFAULT_LOCATION=asia-northeast1\n")
    return target_env


@pytest.fixture
def listing():
    return subprocess.CompletedProcess([], 0, json.dumps([ENABLED, DISABLED]))


def test_default_and_list_include_project_region_and_disabled_triggers(cli, commands, listing):
    commands.return_value = listing
    output = cli("trigger").stdout
    assert cli("trigger", "list").stdout == output
    assert [" ".join(line.split()) for line in output.splitlines()] == [
        "Project demo-project",
        "Region asia-northeast1",
        "",
        "NAME REPOSITORY REF STATUS",
        "deploy-api backend ^main$ ENABLED",
        "old-job - - DISABLED",
    ]
    assert commands.call_count == 2
    for call in commands.call_args_list:
        assert call.args[0] == (*TRIGGERS, "list", *SCOPE, "--sort-by=name", "--format=json")
        assert call.kwargs["stdin"] == subprocess.DEVNULL


def test_repository_tags_manual_refs_and_inverted_filters(cli, commands):
    commands.return_value.stdout = json.dumps(
        [
            {
                "name": "deploy-web",
                "repositoryEventConfig": {
                    "repository": "projects/demo-project/locations/asia-northeast1/connections/git/repositories/web",
                    "push": {"tag": "^v.*$"},
                },
            },
            {
                "name": "manual",
                "sourceToBuild": {
                    "uri": "https://example.org/team/batch",
                    "ref": "refs/heads/test",
                },
            },
            {
                "name": "check",
                "bitbucketServerTriggerConfig": {
                    "repoSlug": "app",
                    "pullRequest": {"branch": "^prod$", "invertRegex": True},
                },
            },
        ]
    )
    output = cli("trigger", "list").stdout
    assert [" ".join(line.split()) for line in output.splitlines()[-3:]] == [
        "deploy-web web ^v.*$ ENABLED",
        "manual batch refs/heads/test ENABLED",
        "check app except ^prod$ ENABLED",
    ]


def test_show_describes_one_trigger_without_listing_or_running(cli, commands):
    cli("trigger", "show", "old-job")
    commands.assert_called_once()
    assert commands.call_args.args[0] == (*TRIGGERS, "describe", "old-job", *SCOPE)
    assert "stdout" not in commands.call_args.kwargs


def test_picker_offers_only_enabled_triggers_and_forwards_overrides(cli, commands, listing):
    commands.side_effect = [
        listing,
        subprocess.CompletedProcess([], 0, "deploy-api\n"),
        subprocess.CompletedProcess([], 0),
    ]
    substitutions = "--substitutions=_A=one,_B=two words"
    cli("trigger", "run", "--branch", "feature/test", substitutions)
    _, picker, build = commands.call_args_list
    assert picker.args[0][0] == "fzf"
    assert "deploy-api" in picker.kwargs["input"] and "old-job" not in picker.kwargs["input"]
    assert build.args[0] == (*BUILD, "deploy-api", *SCOPE, "--branch=feature/test", substitutions)


def test_escape_cancels_even_with_only_one_enabled_trigger(cli, commands, listing, monkeypatch):
    monkeypatch.setenv("FZF_DEFAULT_OPTS", "--filter=api")
    monkeypatch.setenv("FZF_DEFAULT_OPTS_FILE", "opts")
    commands.side_effect = [listing, subprocess.CompletedProcess([], 130)]
    cli("trigger", "run", code=130)
    _, picker = commands.call_args_list
    assert "--no-select-1" in picker.args[0] and "--accept-nth=1" in picker.args[0]
    assert not {"FZF_DEFAULT_OPTS", "FZF_DEFAULT_OPTS_FILE"}.intersection(picker.kwargs["env"])


def test_matching_shell_project_does_not_mask_target_change_during_selection(
    cli, commands, listing, settings, monkeypatch
):
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "demo-project")

    def invoke(args, **kwargs):
        if args[0] == "fzf":
            settings.write_text(
                "GOOGLE_CLOUD_PROJECT=other-project\nDEFAULT_LOCATION=asia-northeast1\n"
            )
            return subprocess.CompletedProcess(args, 0, "deploy-api")
        if args[:5] == (*TRIGGERS, "list"):
            return listing
        assert args == (*BUILD, "deploy-api", *SCOPE)
        project = kwargs.get("env", os.environ).get("CLOUDSDK_CORE_PROJECT")
        assert not project
        return subprocess.CompletedProcess(args, 0)

    commands.side_effect = invoke
    cli("trigger", "run")
    assert commands.call_count == 3


@pytest.mark.parametrize(
    "status,triggers,code", [(7, [ENABLED], 7), (0, [DISABLED], 2), (0, [], 2)]
)
def test_run_never_offers_partial_or_empty_list(cli, commands, status, triggers, code):
    commands.return_value = subprocess.CompletedProcess([], status, json.dumps(triggers))
    cli("trigger", "run", code=code)
    commands.assert_called_once()
    assert commands.call_args.args[0][:5] == (*TRIGGERS, "list")


def test_disabled_names_only_available_for_show_completion(commands, listing):
    commands.return_value = listing
    assert complete_name(SimpleNamespace(info_name="run"), "") == ["deploy-api"]
    show = SimpleNamespace(info_name="show")
    assert complete_name(show, "") == ["deploy-api", "old-job"]
    assert complete_name(show, "old") == ["old-job"]


@pytest.mark.parametrize("revision", ["--tag=v1", "--sha=abcd"])
def test_named_dry_run_is_local_and_shell_quoted(cli, commands, revision):
    substitutions = "--substitutions=_NAME=two words"
    result = cli("trigger", "run", "deploy-api", "--dry-run", revision, substitutions)
    assert shlex.split(result.stdout) == [
        "gcloud",
        "builds",
        "triggers",
        "run",
        "deploy-api",
        *SCOPE,
        revision,
        substitutions,
    ]
    commands.assert_not_called()


def test_direct_id_skips_listing_and_passes_literal_substitutions(cli, commands):
    name = "00000000-0000-0000-0000-000000000001"
    substitutions = "--substitutions=_NAME=$(touch injected)"
    cli("trigger", "run", name, "--branch", "feature/test=", substitutions)
    commands.assert_called_once()
    assert commands.call_args.args[0] == (
        *BUILD,
        name,
        *SCOPE,
        "--branch=feature/test=",
        substitutions,
    )
    assert not Path("injected").exists()


@pytest.mark.parametrize(
    "args",
    [
        ("--branch", "main", "--tag", "v1"),
        ("deploy-api", "--sha", "abcd", "--branch", "main"),
        ("deploy-api", "--branch", ""),
        ("",),
        ("--", "--project=prod"),
        ("projects/prod/locations/global/triggers/deploy-api",),
    ],
)
def test_reject_conflicting_revisions_or_unsafe_names(cli, commands, args):
    cli("trigger", "run", *args, code=2)
    commands.assert_not_called()


@pytest.mark.parametrize(
    "key,value", [("GCP_TARGET", ""), ("CLOUDSDK_CORE_PROJECT", "prod-project")]
)
def test_missing_or_conflicting_target_stops_before_running(cli, commands, monkeypatch, key, value):
    monkeypatch.setenv(key, value)
    cli("trigger", "run", "deploy-api", code=2)
    commands.assert_not_called()


def test_requires_region_from_target_file(cli, commands, settings, monkeypatch):
    settings.write_text("GOOGLE_CLOUD_PROJECT=demo-project\n")
    monkeypatch.setenv("DEFAULT_LOCATION", "global")
    assert "DEFAULT_LOCATION" in cli("trigger", "run", "deploy-api", code=2).stderr
    commands.assert_not_called()
