import pytest

from gcp_cli.compose import cloud
from gcp_cli.runner import ROOT

FORWARD = ("kubectl", "port-forward", "--address", "0.0.0.0")


@pytest.fixture(autouse=True)
def prepare(fake_cloud):
    fake_cloud.reply("kubectl", "port-forward")


def test_port_forward_publishes_the_local_port_and_passes_the_rest_to_kubectl(
    fake_cloud, gcp, capsys
):
    assert (
        gcp(
            "gke",
            "port-forward",
            "-n",
            "staging",
            "--context=gke_demo",
            "svc/web",
            "8080:80",
        )
        == 0
    )
    assert fake_cloud.calls == [
        (
            *FORWARD,
            "--namespace",
            "staging",
            "--context",
            "gke_demo",
            "svc/web",
            "8080:80",
        )
    ]
    assert fake_cloud.published == ["8080"]
    assert "open 127.0.0.1:8080 on the host" in capsys.readouterr().err


def test_port_forward_also_accepts_options_after_the_resource_and_a_single_port(
    fake_cloud, gcp
):
    assert (
        gcp(
            "gke",
            "port-forward",
            "svc/web",
            "--namespace=dev",
            "5432",
            "--context",
            "test context",
        )
        == 0
    )
    assert fake_cloud.calls == [
        (*FORWARD, "--namespace", "dev", "--context", "test context", "svc/web", "5432")
    ]
    assert fake_cloud.published == ["5432"]


def test_a_published_port_binds_only_the_host_loopback():
    assert cloud("kubectl", publish="8080") == [
        str(ROOT / "bin/gcloud.sh"),
        "-p",
        "127.0.0.1:8080:8080",
        "kubectl",
    ]


@pytest.mark.parametrize(
    "args",
    (
        "svc/web 80 --namespace",
        "svc/web 80 --address 0.0.0.0",
        "svc/web",
        "svc/web 80 81",
    ),
)
def test_port_forward_rejects_missing_values_extra_arguments_and_address_overrides_before_kubectl(
    fake_cloud, gcp, capsys, args
):
    assert gcp("gke", "port-forward", *args.split()) == 2
    output = capsys.readouterr()
    assert not output.out
    assert "Error:" in output.err
    assert not fake_cloud.calls


@pytest.mark.parametrize("option", ("--context", "--namespace"))
@pytest.mark.parametrize(
    "args",
    (
        ("{option}=",),
        ("{option}", "--help"),
        ("{option}=", "{option}", "dev"),
        ("{option}", "dev", "{option}", "prod"),
    ),
)
def test_port_forward_rejects_every_empty_or_repeated_context_and_namespace_before_kubectl(
    fake_cloud, gcp, option, args
):
    options = [arg.format(option=option) for arg in args]
    assert gcp("gke", "port-forward", *options, "svc/web", "8080:80") == 2
    assert not fake_cloud.calls


def test_port_forward_rejects_a_namespace_given_by_both_spellings(fake_cloud, gcp):
    assert (
        gcp(
            "gke",
            "port-forward",
            "-n",
            "dev",
            "--namespace",
            "prod",
            "svc/web",
            "8080:80",
        )
        == 2
    )
    assert not fake_cloud.calls
