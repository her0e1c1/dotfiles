import os
from pathlib import Path

import pytest

from ..support import CLOUD, run, stub


@pytest.fixture(autouse=True)
def prepare(scratch_docker, tmp_path, monkeypatch):
    monkeypatch.setenv("HOME", str(tmp_path))
    monkeypatch.delenv("GCP_TARGET", raising=False)
    monkeypatch.delenv("KUBECONFIG", raising=False)
    (Path.home() / "work").mkdir(parents=True, exist_ok=True)
    monkeypatch.chdir(f"{Path.home()}/work")


def test_port_forward_publishes_the_local_port_and_passes_the_rest_to_kubectl(
    monkeypatch, cli, stub_cloud
):
    monkeypatch.chdir(cli)
    stub("cloud", '#!/bin/sh\nprintf "%s\\n" "$@"\n')
    result = run(
        "gcp",
        "gke",
        "port-forward",
        "-n",
        "staging",
        "--context=gke_demo",
        "svc/web",
        "8080:80",
        separate=True,
    )
    assert result.returncode == 0
    assert "127.0.0.1:8080:8080" in Path("compose-args").read_text().splitlines()
    assert (
        result.stdout
        == r"""kubectl
port-forward
--address
0.0.0.0
--namespace
staging
--context
gke_demo
svc/web
8080:80"""
    )


def test_port_forward_also_accepts_options_after_the_resource_and_a_single_port(
    monkeypatch, cli, stub_cloud
):
    monkeypatch.chdir(cli)
    stub("cloud", '#!/bin/sh\nprintf "%s\\n" "$@"\n')
    result = run(
        "gcp",
        "gke",
        "port-forward",
        "svc/web",
        "--namespace=dev",
        "5432",
        "--context",
        "test context",
        separate=True,
    )
    assert result.returncode == 0
    assert "127.0.0.1:5432:5432" in Path("compose-args").read_text().splitlines()
    assert (
        result.stdout
        == r"""kubectl
port-forward
--address
0.0.0.0
--namespace
dev
--context
test context
svc/web
5432"""
    )


def test_port_forward_rejects_missing_values_extra_arguments_and_address_overrides_before_docker(
    monkeypatch, cli, stub_cloud
):
    monkeypatch.chdir(cli)
    stub("cloud", '#!/bin/sh\nprintf "%s\\n" "$@"\n')
    for args in [
        "svc/web 80 --namespace",
        "svc/web 80 --address 0.0.0.0",
        "svc/web",
        "svc/web 80 81",
    ]:
        words = args.split()
        result = run("gcp", "gke", "port-forward", *words, code=2, separate=True)
        assert result.returncode == 2
        assert not result.stdout
        assert "Error:" in result.stderr


def test_port_forward_rejects_every_empty_or_repeated_context_and_namespace_before_kubectl(
    monkeypatch, cli, stub_cloud
):
    monkeypatch.chdir(cli)
    stub(Path("cloud"), "#!/bin/sh\ntouch launched\n")
    for option in ["--context", "--namespace"]:
        run(
            "gcp",
            "gke",
            "port-forward",
            f"{option}=",
            "svc/web",
            "8080:80",
            code=2,
        )
        run(
            "gcp",
            "gke",
            "port-forward",
            option,
            "--help",
            "svc/web",
            "8080:80",
            code=2,
        )
        run(
            "gcp",
            "gke",
            "port-forward",
            f"{option}=",
            option,
            "dev",
            "svc/web",
            "8080:80",
            code=2,
        )
        run(
            "gcp",
            "gke",
            "port-forward",
            option,
            "dev",
            option,
            "prod",
            "svc/web",
            "8080:80",
            code=2,
        )
    run(
        "gcp",
        "gke",
        "port-forward",
        "-n",
        "dev",
        "--namespace",
        "prod",
        "svc/web",
        "8080:80",
        code=2,
    )
    assert not Path("launched").exists()


def test_the_launcher_does_not_publish_a_port_for_ordinary_commands():
    Path("bin").mkdir(parents=True, exist_ok=True)
    stub(Path("bin/docker"), '#!/bin/sh\necho "$*"\n')
    result = run(
        *CLOUD,
        "kubectl",
        "version",
        separate=True,
        PATH=f"{Path.cwd()}/bin:{os.environ['PATH']}",
    )
    assert f"run --rm -q -T -v {Path.cwd()}:{Path.cwd()}" in result.stdout
