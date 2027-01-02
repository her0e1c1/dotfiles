import json
import subprocess

import pytest

POLICY = ("gcloud", "projects", "get-iam-policy")
ACCOUNTS = ("gcloud", "iam", "service-accounts")
TROUBLESHOOT = ("gcloud", "policy-intelligence", "troubleshoot-policy", "iam")


@pytest.fixture(autouse=True)
def prepare(fake_cloud):
    fake_cloud.settings(CLOUDSDK_CORE_PROJECT="sample-dev")


def policy(fake_cloud, project, *bindings):
    fake_cloud.reply(*POLICY, project, stdout=json.dumps({"bindings": bindings}))


def test_risks(gcp, fake_cloud, capsys):
    policy(
        fake_cloud,
        "sample-dev",
        {
            "role": "roles/viewer",
            "members": ["allUsers", "allAuthenticatedUsers", "user:skip@example.com"],
        },
        {"role": "roles/owner", "members": ["group:ops"]},
        {"role": "roles/editor", "members": ["user:dev"]},
        {"role": "roles/resourcemanager.projectIamAdmin", "members": ["user:admin"]},
        {
            "role": "roles/iam.serviceAccountTokenCreator",
            "members": ["user:ci"],
            "condition": {"expression": "limited"},
        },
    )
    fake_cloud.reply(
        *ACCOUNTS,
        "list",
        stdout='[{"email":"a@example.com"},{"email":"b@example.com"}]',
    )
    fake_cloud.reply(
        *ACCOUNTS,
        "keys",
        "list",
        "--iam-account=a@example.com",
        "--managed-by=user",
        stdout='[{"name":"keys/key1"},{"name":"keys/key2","disabled":true}]',
    )
    fake_cloud.reply(
        *ACCOUNTS,
        "keys",
        "list",
        "--iam-account=b@example.com",
        "--managed-by=user",
        stdout="[]",
    )
    assert gcp("iam", "risks") == 0
    out = capsys.readouterr().out
    assert out.count("Public access") == 2
    assert "skip" not in out
    for text in [
        "Basic owner",
        "Basic editor",
        "Project IAM admin",
        "SA impersonation",
        "limited",
        "key1",
        "key2",
        "disabled",
        "a@example.com",
    ]:
        assert text in out
    assert "--iam-account=b@example.com" in fake_cloud.calls[-1]


def test_incomplete_scan_is_not_reported_as_clean(gcp, fake_cloud, capsys):
    policy(fake_cloud, "sample-dev")
    fake_cloud.reply(*ACCOUNTS, "list", code=1, stderr="Access denied")
    assert gcp("iam", "risks") == 1
    captured = capsys.readouterr()
    assert "No matching" not in captured.out
    assert "Access denied" in captured.err


def test_diff_compares_members_and_conditions(gcp, write_target, fake_cloud, capsys):
    write_target("prod", GOOGLE_CLOUD_PROJECT="sample-prod")
    shared = {"role": "roles/viewer", "members": ["group:ops"]}
    grant = {"role": "roles/editor", "members": ["user:ci"]}
    policy(
        fake_cloud,
        "sample-dev",
        shared,
        grant | {"condition": {"expression": "dev-only"}},
    )
    policy(
        fake_cloud,
        "sample-prod",
        grant | {"condition": {"expression": "prod-only"}},
        shared | {"members": ["group:ops", "user:extra"]},
    )
    assert gcp("iam", "diff", "prod") == 0
    out = capsys.readouterr().out
    assert "group:ops" not in out
    assert [
        line.split()[:2] for line in out.splitlines() if line.startswith("sample-")
    ] == [
        ["sample-dev", "user:ci"],
        ["sample-prod", "user:ci"],
        ["sample-prod", "user:extra"],
    ]
    assert "dev-only" in out and "prod-only" in out


def test_diff_empty(gcp, write_target, fake_cloud, capsys):
    write_target("prod", GOOGLE_CLOUD_PROJECT="sample-prod")
    fake_cloud.reply(*POLICY, stdout="{}")
    assert gcp("iam", "diff", "prod") == 0
    assert "No differences" in capsys.readouterr().out


def test_check_defaults(gcp, fake_cloud, capsys):
    fake_cloud.reply(
        "gcloud",
        "auth",
        "list",
        "--filter=status:ACTIVE",
        "--format=value(account)",
        stdout="me@example.com\n",
    )
    fake_cloud.reply(*TROUBLESHOOT, stdout="overallAccessState: DENIED\n")
    assert gcp("iam", "check", "resourcemanager.projects.get") == 0
    assert fake_cloud.calls[-1] == (
        *TROUBLESHOOT,
        "//cloudresourcemanager.googleapis.com/projects/sample-dev",
        "--permission=resourcemanager.projects.get",
        "--principal-email=me@example.com",
        "--project=sample-dev",
        "--quiet",
    )
    assert "DENIED" in capsys.readouterr().out


def test_check_explicit(gcp, fake_cloud):
    resource = "//storage.googleapis.com/projects/_/buckets/demo"
    fake_cloud.reply(*TROUBLESHOOT, code=1)
    assert (
        gcp(
            "iam",
            "check",
            "storage.buckets.get",
            "--resource",
            resource,
            "--member",
            "ci@example.com",
        )
        == 1
    )
    assert fake_cloud.calls[-1][4:7] == (
        resource,
        "--permission=storage.buckets.get",
        "--principal-email=ci@example.com",
    )


def test_check_without_account(gcp, fake_cloud, capsys):
    fake_cloud.reply("gcloud", "auth", "list", stdout="")
    assert gcp("iam", "check", "run.services.update") == 2
    assert "gcp login" in capsys.readouterr().err


def test_me_lists_only_direct_roles_with_conditions(gcp, fake_cloud, capsys):
    fake_cloud.reply(
        "gcloud",
        "auth",
        "list",
        "--filter=status:ACTIVE",
        "--format=value(account)",
        stdout="me@example.com\n",
    )
    policy(
        fake_cloud,
        "sample-dev",
        {
            "role": "roles/editor",
            "members": ["user:Me@example.com"],
            "condition": {"expression": "limited"},
        },
        {
            "role": "projects/sample-dev/roles/custom",
            "members": ["user:me@example.com"],
        },
        {
            "role": "roles/owner",
            "members": ["group:me@example.com", "user:otherme@example.com", "allUsers"],
        },
    )
    assert gcp("iam", "--me") == 0
    out = capsys.readouterr().out
    assert "me@example.com" in out and "sample-dev" in out
    assert "roles/editor" in out and "limited" in out
    assert "projects/sample-dev/roles/custom" in out
    assert "roles/owner" not in out


@pytest.mark.parametrize("kind", ["user", "serviceAccount"])
def test_member_uses_supplied_email(gcp, fake_cloud, capsys, kind):
    policy(
        fake_cloud,
        "sample-dev",
        {"role": "roles/viewer", "members": [f"{kind}:other@example.com"]},
    )
    assert gcp("iam", "--member", "other@example.com") == 0
    assert "roles/viewer" in capsys.readouterr().out


def test_missing_member_does_not_imply_no_access(gcp, fake_cloud, capsys):
    policy(fake_cloud, "sample-dev")
    assert gcp("iam", "--member", "other@example.com") == 0
    out = capsys.readouterr().out
    assert "No direct project roles" in out and "inherited" in out


@pytest.mark.parametrize(
    "args", [("--me", "--member", "other@example.com"), ("--me", "risks")]
)
def test_conflicting_member_selection(gcp, fake_cloud, args):
    assert gcp("iam", *args) == 2
    assert not fake_cloud.calls


@pytest.fixture
def directory(fake_cloud):
    policy(
        fake_cloud,
        "sample-dev",
        {
            "role": "roles/viewer",
            "members": [
                "user:alice@example.com",
                "group:deploy@example.com",
                "serviceAccount:deploy-api@example.com",
                "allUsers",
                "principal://example/team",
            ],
        },
        {
            "role": "roles/viewer",
            "members": ["user:alice@example.com"],
            "condition": {"expression": "limited"},
        },
        {"role": "roles/editor", "members": ["user:alice@example.com"]},
        {"role": "roles/owner", "members": ["group:deploy@example.com"]},
    )


def test_list_counts_distinct_roles_by_member(gcp, directory, capsys):
    assert gcp("iam", "list") == 0
    assert [line.split() for line in capsys.readouterr().out.splitlines() if line] == [
        ["Project", "sample-dev"],
        ["TYPE", "MEMBER", "ROLES"],
        ["group", "deploy@example.com", "2"],
        ["other", "principal://example/team", "1"],
        ["public", "allUsers", "1"],
        ["serviceAccount", "deploy-api@example.com", "1"],
        ["user", "alice@example.com", "2"],
        ["5", "members"],
    ]


def test_empty_list(gcp, fake_cloud, capsys):
    policy(fake_cloud, "sample-dev")
    assert gcp("iam", "list") == 0
    assert "0 members" in capsys.readouterr().out


@pytest.mark.parametrize("query", ["LIC", "alice@example.com"])
def test_unique_member_reuses_policy(gcp, directory, query, fake_cloud, capsys):
    assert gcp("iam", "--member", query) == 0
    out = capsys.readouterr().out
    assert "alice@example.com" in out and "limited" in out
    assert sum(call[:3] == POLICY for call in fake_cloud.calls) == 1


def test_pick_group(gcp, directory, monkeypatch, capsys):
    def choose(rows, *options):
        assert rows == "0\tdeploy-api@example.com\n1\tdeploy@example.com\n"
        return "1"

    monkeypatch.setattr("gcp_cli.fzf.fzf", choose)
    assert gcp("iam", "--member", "deploy", tty=True) == 0
    out = capsys.readouterr().out
    assert "deploy@example.com" in out and "roles/owner" in out


def test_cancel_member(gcp, directory, monkeypatch):
    def cancel(rows, *options):
        raise subprocess.CalledProcessError(130, ["fzf"])

    monkeypatch.setattr("gcp_cli.fzf.fzf", cancel)
    assert (
        gcp("iam", "check", "run.services.get", "--member", "example", tty=True) == 130
    )


def test_ambiguous_member_without_terminal(gcp, directory, capsys):
    assert gcp("iam", "--member", "deploy") == 2
    err = capsys.readouterr().err
    assert "deploy@example.com" in err and "deploy-api@example.com" in err


def test_missing_partial_member(gcp, directory, capsys):
    assert gcp("iam", "--member", "nobody") == 1
    assert "gcp iam list" in capsys.readouterr().err


def test_check_partial_member_excludes_groups(gcp, directory, fake_cloud):
    fake_cloud.reply(*TROUBLESHOOT)
    assert gcp("iam", "check", "run.services.get", "--member", "deploy") == 0
    assert "--principal-email=deploy-api@example.com" in fake_cloud.calls[-1]
