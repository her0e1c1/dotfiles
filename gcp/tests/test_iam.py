import json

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
