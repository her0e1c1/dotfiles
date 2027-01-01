from types import SimpleNamespace

import pytest

from gcp_cli.commands import auth

USERS = [
    "docker",
    "ps",
    "--all",
    "--quiet",
    "--filter",
    "volume=gcloud_config",
    "--filter",
    "volume=kube_config",
]
DOWN = ("docker", "compose", "-p", "gcp", "-f", "compose.yaml", "down", "-v")


@pytest.fixture
def docker(monkeypatch):
    fake = SimpleNamespace(users=b"", queries=[], executed=[])

    def check_output(command):
        fake.queries.append(command)
        return fake.users

    def execute(*command):
        fake.executed.append(command)
        raise SystemExit(0)

    monkeypatch.setattr(auth.subprocess, "check_output", check_output)
    monkeypatch.setattr(auth, "execute", execute)
    return fake


def test_auth_reset_keeps_the_credentials_while_a_container_uses_them(
    gcp, docker, capsys
):
    docker.users = b"0123456789ab\n"
    assert gcp("auth", "reset") == 1
    assert "Credentials are in use" in capsys.readouterr().err
    assert docker.queries == [USERS]
    assert not docker.executed


def test_auth_reset_deletes_the_credential_volumes_when_nothing_uses_them(gcp, docker):
    assert gcp("auth", "reset") == 0
    assert docker.executed == [DOWN]
