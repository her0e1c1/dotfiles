import json
import re
import shlex
import subprocess

import pytest

from gcp_cli.commands import trigger

from .support import assert_ordered

SCOPE = ("--project=demo-project", "--region=asia-northeast1", "--quiet")
LIST = ("gcloud", "builds", "triggers", "list")
RUN = ("gcloud", "builds", "triggers", "run")
TRIGGERS = [
    {"name": "deploy-api", "github": {"name": "backend", "push": {"branch": "^main$"}}},
    {"name": "old-job", "disabled": True},
]


class Picker:
    def __init__(self):
        self.calls = []
        self.choice = None

    def __call__(self, rows, *options, env=None):
        self.calls.append(rows)
        assert env is not None
        assert "FZF_DEFAULT_OPTS" not in env
        assert "FZF_DEFAULT_OPTS_FILE" not in env
        assert "--no-select-1" in options
        assert "--accept-nth=1" in options
        if not self.choice:
            raise subprocess.CalledProcessError(130, ["fzf"])
        names = [line.split()[0] for line in rows.splitlines()]
        return self.choice if self.choice in names else ""


@pytest.fixture
def picker(monkeypatch):
    fake = Picker()
    monkeypatch.setattr(trigger, "fzf", fake)
    return fake


@pytest.fixture(autouse=True)
def prepare(fake_cloud, write_target, monkeypatch, picker):
    monkeypatch.setenv("GCP_TARGET", "dev")
    write_target(LOCATION="asia-northeast1")
    fake_cloud.settings(
        CLOUDSDK_CORE_PROJECT="demo-project", LOCATION="asia-northeast1"
    )
    listing(fake_cloud, TRIGGERS)
    fake_cloud.reply("gcloud", "builds", "triggers", "describe", stdout="details\n")
    fake_cloud.reply(*RUN, stdout="build-1\n")
    fake_cloud.reply("gcloud", "beta", "builds", "log", "build-1", stdout="build log\n")
    fake_cloud.reply("gcloud", "builds", "describe", "build-1", stdout="SUCCESS\n")


def listing(fake_cloud, triggers, code=0):
    stdout = json.dumps(triggers) if triggers is not None else ""
    fake_cloud.reply(*LIST, stdout=stdout, code=code)


@pytest.fixture
def complete(gcp, monkeypatch, capsys):
    def run(line, code=0):
        with monkeypatch.context() as patch:
            patch.setenv("COMP_WORDS", line)
            patch.setenv("COMP_CWORD", str(len(line.split())))
            patch.setenv("_GCP_COMPLETE", "complete_bash")
            capsys.readouterr()
            assert gcp("trigger") == code
        return capsys.readouterr().out.rstrip("\n")

    return run


def listed(fake_cloud):
    return [call for call in fake_cloud.calls if call[:4] == LIST]


def test_trigger_and_trigger_list_show_the_selected_project_region_and_all_triggers(
    fake_cloud, gcp, picker, capsys
):
    assert gcp("trigger") == 0
    output = capsys.readouterr().out
    assert_ordered(output, "demo-project", "asia-northeast1")
    assert re.search("NAME +REPOSITORY +REF +STATUS", output)
    assert re.search("deploy-api +backend +\\^main\\$ +ENABLED", output)
    assert re.search("old-job .*DISABLED", output)
    assert gcp("trigger", "list") == 0
    assert capsys.readouterr().out == output
    assert (
        fake_cloud.calls
        == [
            (*LIST, *SCOPE, "--sort-by=name", "--format=json"),
        ]
        * 2
    )
    assert not picker.calls


def test_trigger_list_shortens_repository_paths_and_shows_tag_patterns_and_manual_refs(
    fake_cloud, gcp, capsys
):
    listing(
        fake_cloud,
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
        ],
    )
    assert gcp("trigger", "list") == 0
    output = capsys.readouterr().out
    assert re.search("deploy-web +web +\\^v\\.\\*\\$ +ENABLED", output)
    assert re.search("manual +batch +refs/heads/test +ENABLED", output)
    assert re.search("check +app +except \\^prod\\$ +ENABLED", output)


def test_trigger_rows_preserve_field_precedence_and_keep_control_characters_inside_one_cell(
    fake_cloud, gcp, capsys, complete
):
    listing(
        fake_cloud,
        [
            {
                "id": "id-1",
                "developerConnectEventConfig": {
                    "gitRepositoryLink": "links/my\trepo",
                    "push": {"branch": "", "tag": "ignored"},
                    "pullRequest": {"branch": "ignored"},
                },
            },
            {
                "name": "line\nbreak",
                "repositoryEventConfig": {},
                "github": {"name": "ignored"},
                "triggerTemplate": {"repoName": "legacy", "branchName": "main\x1b\x9b"},
            },
            {
                "name": "manual",
                "sourceToBuild": {
                    "repository": "repos/batch",
                    "uri": "ignored",
                    "ref": "v1",
                },
            },
        ],
    )
    assert gcp("trigger", "list") == 0
    output = capsys.readouterr().out
    assert re.search("^id-1 +my repo +ENABLED$", output, re.MULTILINE)
    assert re.search("^line break +legacy +main +ENABLED$", output, re.MULTILINE)
    assert re.search("^manual +batch +v1 +ENABLED$", output, re.MULTILINE)
    assert complete("gcp trigger show ") == "id-1\nline break\nmanual"


def test_trigger_show_describes_one_trigger_without_listing_or_running_it(
    fake_cloud, gcp, capsys
):
    assert gcp("trigger", "show", "old-job") == 0
    assert "details" in capsys.readouterr().out
    assert fake_cloud.calls == [
        ("gcloud", "builds", "triggers", "describe", "old-job", *SCOPE)
    ]


def test_trigger_run_offers_only_enabled_triggers_and_passes_the_selection_and_overrides_together(
    fake_cloud, gcp, picker
):
    picker.choice = "deploy-api"
    assert (
        gcp(
            "trigger",
            "run",
            "--branch",
            "feature/test",
            "--substitutions=_A=one,_B=two words",
        )
        == 0
    )
    (rows,) = picker.calls
    assert "deploy-api" in rows
    assert "old-job" not in rows
    (started,) = fake_cloud.commands("run")
    assert "deploy-api" in started
    assert "--project=demo-project" in started
    assert "--region=asia-northeast1" in started
    assert "--branch=feature/test" in started
    assert "--substitutions=_A=one,_B=two words" in started


def test_trigger_run_lets_esc_cancel_even_with_one_enabled_trigger(
    fake_cloud, gcp, picker, monkeypatch
):
    monkeypatch.setenv("FZF_DEFAULT_OPTS", "--filter=api")
    monkeypatch.setenv("FZF_DEFAULT_OPTS_FILE", "opts")
    assert gcp("trigger", "run") == 130
    assert picker.calls
    assert not fake_cloud.commands("run")


def test_trigger_run_never_offers_a_partial_or_empty_list(fake_cloud, gcp, picker):
    listing(fake_cloud, TRIGGERS, code=7)
    assert gcp("trigger", "run") != 0
    listing(fake_cloud, [{"name": "old-job", "disabled": True}])
    assert gcp("trigger", "run") != 0
    assert not picker.calls
    assert not fake_cloud.commands("run")


def test_trigger_listing_keeps_the_gcloud_exit_status_when_there_is_no_output(
    fake_cloud, gcp, picker, complete
):
    listing(fake_cloud, None, code=7)
    assert gcp("trigger", "list") == 7
    complete("gcp trigger show ", code=7)
    assert gcp("trigger", "run") == 7
    assert not picker.calls
    assert not fake_cloud.commands("run")


def test_trigger_completion_offers_disabled_triggers_only_for_show(complete):
    assert complete("gcp trigger run ") == "deploy-api"
    assert complete("gcp trigger show ") == "deploy-api\nold-job"


def test_trigger_run_previews_a_named_trigger_locally_with_the_selected_target_and_revision(
    fake_cloud, gcp, capsys
):
    assert gcp("trigger", "run", "deploy-api", "--dry-run", "--tag", "v1") == 0
    assert_ordered(
        capsys.readouterr().out,
        "gcloud builds triggers run deploy-api ",
        "--project=demo-project",
        "--region=asia-northeast1",
        "--tag=v1",
    )
    assert gcp("trigger", "run", "deploy-api", "--sha", "abcd", "--dry-run") == 0
    assert "--sha=abcd" in capsys.readouterr().out
    assert not fake_cloud.calls


def test_trigger_selection_and_launch_use_the_region_of_the_target_zone(
    fake_cloud, gcp, picker, write_target, monkeypatch
):
    write_target(LOCATION="us-central1-a")
    monkeypatch.setenv("LOCATION", "global")
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="demo-project", LOCATION="us-central1-a")
    picker.choice = "deploy-api"
    assert gcp("trigger", "run") == 0
    (selection,) = listed(fake_cloud)
    assert selection[4:6] == ("--project=demo-project", "--region=us-central1")
    (started,) = fake_cloud.commands("run")
    assert "--region=us-central1" in started


def test_trigger_run_accepts_an_id_without_listing_and_preserves_literal_substitution_values(
    fake_cloud, gcp, picker
):
    trigger_id = "00000000-0000-0000-0000-000000000001"
    substitutions = "--substitutions=_NAME=$(touch injected)"
    assert (
        gcp("trigger", "run", trigger_id, "--branch", "feature/test=", substitutions)
        == 0
    )
    printenv, started, log, described = fake_cloud.calls
    assert printenv == ("printenv", "-0")
    assert started[:4] == RUN
    assert log[:4] == ("gcloud", "beta", "builds", "log")
    assert described[:3] == ("gcloud", "builds", "describe")
    assert trigger_id in started
    assert "--branch=feature/test=" in started
    assert substitutions in started
    assert not picker.calls


def test_trigger_run_leaves_out_optional_arguments_that_were_not_passed(
    fake_cloud, gcp
):
    assert gcp("trigger", "run", "deploy-api") == 0
    assert fake_cloud.commands("run") == [
        (*RUN, "deploy-api", *SCOPE, "--format=value(metadata.build.id)")
    ]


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
def test_trigger_run_rejects_conflicting_revisions_and_names_that_could_redirect_gcloud(
    fake_cloud, gcp, picker, args
):
    assert gcp("trigger", "run", *args) != 0
    assert not fake_cloud.calls
    assert not picker.calls


@pytest.mark.parametrize(
    "args",
    [
        ("list", "extra"),
        ("show",),
        ("show", "old-job", "--dry-run"),
        ("run", "--project=other"),
        ("run", "deploy-api", "other"),
    ],
)
def test_trigger_validates_arguments_before_listing_selecting_or_running_a_build(
    fake_cloud, gcp, picker, args
):
    assert gcp("trigger", *args) == 2
    assert not fake_cloud.calls
    assert not picker.calls


def test_trigger_run_dry_run_accepts_options_around_the_name(
    fake_cloud, gcp, picker, capsys
):
    assert (
        gcp(
            "trigger",
            "run",
            "--tag=v1",
            "--dry-run",
            "deploy-api",
            "--substitutions",
            "_MESSAGE=two words",
        )
        == 0
    )
    assert shlex.split(capsys.readouterr().out)[-2:] == [
        "--tag=v1",
        "--substitutions=_MESSAGE=two words",
    ]
    assert not fake_cloud.calls
    assert not picker.calls


def test_trigger_requires_an_unambiguous_target_project_and_region(
    fake_cloud, gcp, write_target, monkeypatch, capsys
):
    with monkeypatch.context() as patch:
        patch.setenv("GCP_TARGET", "")
        assert gcp("trigger", "run", "deploy-api") != 0
    with monkeypatch.context() as patch:
        patch.setenv("CLOUDSDK_CORE_PROJECT", "prod-project")
        assert gcp("trigger", "run", "deploy-api", "--dry-run") == 0
    assert "--project=demo-project" in capsys.readouterr().out
    write_target()
    monkeypatch.setenv("LOCATION", "global")
    assert gcp("trigger", "run", "deploy-api") != 0
    assert "LOCATION" in capsys.readouterr().err
    assert not fake_cloud.calls


@pytest.mark.parametrize(
    "args",
    [
        *(
            args
            for option in ["--branch", "--tag", "--sha", "--substitutions"]
            for args in (
                ("deploy-api", option),
                ("deploy-api", f"{option}="),
                ("deploy-api", option, "--dry-run"),
                ("deploy-api", option, "--help"),
                (option, "--dry-run"),
            )
        ),
        (
            "deploy-api",
            "--substitutions",
            "--dry-run",
            "--substitutions",
            "_KEY=value",
        ),
        ("deploy-api", "--tag", "v1", "--tag", "v2"),
    ],
)
def test_missing_trigger_values_cannot_swallow_dry_run_or_start_external_commands(
    fake_cloud, gcp, picker, args
):
    assert gcp("trigger", "run", *args) == 2
    assert not fake_cloud.calls
    assert not picker.calls
