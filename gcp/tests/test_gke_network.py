import json
from typing import Any

import pytest

from gcp_cli import target
from gcp_cli.commands import gke
from gcp_cli.runner import handle_errors

from .fake import Reply
from .support import assert_ordered

TARGET = ".config/gcp/dev.env"
RECORDED = "AUTHORIZED_CIDR=192.0.2.1/32\n"
URL = "https://container.googleapis.com/v1/projects/test-project/locations/test-zone/clusters/test-cluster"
SCOPE = ("--project", "test-project", "--location", "test-zone")
DESCRIBE = ("gcloud", "container", "clusters", "describe", "test-cluster", *SCOPE)
WAIT = ("gcloud", "container", "operations", "wait", "operation-1", *SCOPE)


def cluster(settings, etag="1"):
    networks = json.loads("{" + settings + "}")
    endpoints = {"ipEndpointsConfig": {"authorizedNetworksConfig": networks}}
    return {"etag": etag, "controlPlaneEndpointsConfig": endpoints}


def failing(action):
    def handler(args, options):
        try:
            return Reply(action(*args[1:]) or "")
        except OSError as error:
            return Reply(code=1, stderr=f"{error}\n")

    return handler


class Container:
    def __init__(self, root, fake_cloud):
        self.root = root
        self.public_ip = "192.0.2.10\n"
        self.token = "stub-token\n"
        self.cluster: Any = cluster(
            '"enabled": true, "cidrBlocks": [{"cidrBlock": "198.51.100.0/24", "displayName": "tokyo office"}, {"cidrBlock": "192.0.2.1/32"}]'
        )
        self.changed = None
        self.update_error = ""
        self.operation_response = '{"name": "operation-1", "status": "RUNNING"}'
        self.operation_code = 0
        self.break_record = False
        self.updates = []
        fake_cloud.on("printenv", "-0", handler=self.printenv)
        fake_cloud.on("curl", "-fsSL", "https://api.ipify.org", handler=self.ipify)
        fake_cloud.on("curl", "-sS", handler=self.put)
        fake_cloud.on(*DESCRIBE, handler=self.describe)
        fake_cloud.on(
            "gcloud", "auth", "print-access-token", handler=lambda *_: Reply(self.token)
        )
        fake_cloud.on(*WAIT, handler=self.wait)
        fake_cloud.reply("gcloud", "container", "clusters", "get-credentials")

    def printenv(self, args, options):
        values = {
            "CLUSTER_NAME": "test-cluster",
            "LOCATION": "test-zone",
            "CLOUDSDK_CORE_PROJECT": "test-project",
            "AUTHORIZED_CIDR": record(self.root),
        }
        return Reply("\0".join(f"{key}={value}" for key, value in values.items()))

    def ipify(self, args, options):
        return Reply(self.public_ip)

    def describe(self, args, options):
        if self.cluster is None:
            return Reply(code=1)
        text = json.dumps(self.cluster)
        if self.changed is not None:
            self.cluster, self.changed = self.changed, None
        return Reply(text)

    def put(self, args, options):
        assert args[1:6] == ("-sS", "--fail-with-body", "-X", "PUT", "--json")
        assert args[-3:] == ("-H", "@-", URL)
        assert options["input"] == "Authorization: Bearer stub-token\n"
        self.updates.append(args)
        if self.update_error:
            return Reply(self.update_error, 22)
        update = json.loads(args[6])["update"]
        if update["etag"] != self.cluster["etag"]:
            return Reply(json.dumps({"error": {"code": 409, "status": "ABORTED"}}), 22)
        self.cluster = {
            "etag": "2",
            "controlPlaneEndpointsConfig": update["desiredControlPlaneEndpointsConfig"],
        }
        if self.break_record:
            (self.root / TARGET).unlink()
            (self.root / TARGET).mkdir()
        return Reply(self.operation_response)

    def wait(self, args, options):
        return Reply("name: operation-1\n", self.operation_code)

    def networks(self):
        config = self.cluster["controlPlaneEndpointsConfig"]["ipEndpointsConfig"][
            "authorizedNetworksConfig"
        ]
        return "\n".join(
            " ".join(block[key] for key in ("cidrBlock", "displayName") if key in block)
            for block in config["cidrBlocks"]
        )


def network(*args):
    try:
        with handle_errors():
            gke.authorize_public_ip(*args)
    except SystemExit as error:
        return error.code
    return 0


@pytest.fixture(autouse=True)
def container(home, fake_cloud, monkeypatch):
    monkeypatch.setenv("GCP_TARGET", "dev")
    (home / TARGET).write_text(RECORDED)
    return Container(home, fake_cloud)


def record(home):
    lines = (home / TARGET).read_text().splitlines()
    return next(
        (line.partition("=")[2] for line in lines if line.startswith("AUTHORIZED")), ""
    )


def test_gke_gets_credentials_in_the_exact_region_or_zone_of_the_target(fake_cloud):
    for location in ["asia-northeast1", "asia-northeast1-a"]:
        fake_cloud.settings(
            CLUSTER_NAME="test-cluster",
            LOCATION=location,
            CLOUDSDK_CORE_PROJECT="test-project",
        )
        with handle_errors():
            gke.auth()
        assert fake_cloud.calls[-1] == (
            "gcloud",
            "container",
            "clusters",
            "get-credentials",
            "test-cluster",
            "--project",
            "test-project",
            "--location",
            location,
        )


def only_the_target(home):
    return list((home / TARGET).parent.iterdir()) == [home / TARGET]


def test_dry_run_shows_the_change_without_making_it(home, container, capsys):
    assert network(True) == 0
    preview = capsys.readouterr().out
    assert "test-project/test-zone/test-cluster" in preview
    assert "Add 192.0.2.10/32" in preview
    assert "Remove 192.0.2.1/32" in preview
    assert not container.updates
    assert record(home) == "192.0.2.1/32"


def test_invalid_public_ip_leaves_the_cluster_and_record_alone(home, container, capsys):
    container.public_ip = "999.0.2.10\n"
    assert network() == 1
    assert "valid IPv4" in capsys.readouterr().err
    assert not container.updates
    assert (home / TARGET).read_text() == RECORDED


def test_a_failed_read_changes_nothing(home, container):
    container.cluster = None
    assert network() == 1
    assert not container.updates
    assert record(home) == "192.0.2.1/32"


def test_a_list_that_changed_before_the_update_is_left_alone(home, container, capsys):
    container.changed = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "203.0.113.0/24", "displayName": "new office"}]',
        "2",
    )
    assert network() == 1
    assert "Run again with --dry-run" in capsys.readouterr().err
    assert container.networks() == "203.0.113.0/24 new office"
    assert record(home) == "192.0.2.1/32"
    assert only_the_target(home)


def test_the_current_ip_replaces_the_previous_one_and_other_networks_keep_their_names(
    home, container
):
    assert network() == 0
    assert container.networks() == "198.51.100.0/24 tokyo office\n192.0.2.10/32"
    assert record(home) == "192.0.2.10/32"
    assert only_the_target(home)


def test_the_update_preserves_japanese_characters_quotes_and_backslashes_in_a_display_name(
    container,
):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "198.51.100.0/24", "displayName": "東京 \\"本社\\"\\\\営業"}]',
    )
    assert network() == 0
    assert container.networks() == '198.51.100.0/24 東京 "本社"\\営業\n192.0.2.10/32'


def test_the_update_keeps_the_other_settings_of_the_authorized_networks(container):
    container.cluster = cluster(
        '"enabled": true, "gcpPublicCidrsAccessEnabled": false, "privateEndpointEnforcementEnabled": true',
    )
    assert network() == 0
    config = container.cluster["controlPlaneEndpointsConfig"]["ipEndpointsConfig"][
        "authorizedNetworksConfig"
    ]
    assert config["gcpPublicCidrsAccessEnabled"] is False
    assert config["privateEndpointEnforcementEnabled"] is True


def test_an_empty_token_stops_before_the_update_and_cleans_up(home, container, capsys):
    container.token = ""
    assert network() == 1
    assert "Run gcp auth" in capsys.readouterr().err
    assert not container.updates
    assert (home / TARGET).read_text() == RECORDED
    assert only_the_target(home)


def test_the_access_token_stays_out_of_the_output_and_the_arguments_of_curl(
    container, capsys
):
    assert network() == 0
    captured = capsys.readouterr()
    assert "stub-token" not in captured.out + captured.err
    (update,) = container.updates
    assert not any("stub-token" in arg for arg in update)


def test_an_authorized_current_ip_keeps_our_own_record(home, container):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
    )
    (home / TARGET).write_text("AUTHORIZED_CIDR=192.0.2.10/32\n")
    assert network() == 0
    assert not container.updates
    assert record(home) == "192.0.2.10/32"


def test_an_authorized_current_ip_forgets_a_stale_record(home, container):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
    )
    assert network() == 0
    assert record(home) == ""
    assert not container.updates


def test_when_both_ips_are_authorized_remove_only_our_previous_ip_and_forget_the_record(
    home, container, capsys
):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.1/32"}, {"cidrBlock": "192.0.2.10/32", "displayName": "shared"}]',
    )
    assert network(True) == 0
    out = capsys.readouterr().out
    assert "Remove 192.0.2.1/32" in out
    assert "Add" not in out
    assert not container.updates
    assert record(home) == "192.0.2.1/32"
    assert network() == 0
    assert container.networks() == "192.0.2.10/32 shared"
    assert record(home) == ""
    assert only_the_target(home)


def test_the_plan_needs_the_cluster_etag_before_it_can_change_the_record_or_send_an_update(
    home, container, capsys
):
    container.cluster = {
        "controlPlaneEndpointsConfig": {
            "ipEndpointsConfig": {"authorizedNetworksConfig": {"enabled": True}}
        }
    }
    assert network() == 1
    assert "The cluster has no etag" in capsys.readouterr().err
    assert not container.updates
    assert record(home) == "192.0.2.1/32"


def test_dry_run_keeps_a_stale_record(home, container):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
    )
    assert network(True) == 0
    assert not container.updates
    assert record(home) == "192.0.2.1/32"


def test_the_old_cidr_stays_when_it_now_belongs_to_another_user(home, container):
    (home / TARGET).write_text("")
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.1/32"}]'
    )
    assert network() == 0
    assert container.networks() == "192.0.2.1/32\n192.0.2.10/32"


def test_an_empty_list_gets_just_the_current_ip(container):
    container.cluster = cluster('"enabled": true')
    assert network() == 0
    assert container.networks() == "192.0.2.10/32"


def test_a_cluster_that_restricts_no_network_is_left_alone(home, container, capsys):
    for config in ["", '"enabled": false']:
        container.cluster = cluster(config)
        assert network(True) == 0
        out = capsys.readouterr().out
        assert "disabled on cluster test-project/test-zone/test-cluster" in out
        assert "Add" not in out
        assert not container.updates
        assert record(home) == "192.0.2.1/32"
    assert network() == 0
    assert (
        "disabled on cluster test-project/test-zone/test-cluster"
        in capsys.readouterr().out
    )
    assert not container.updates
    assert record(home) == ""


def test_a_record_that_cannot_be_written_stops_before_the_update(
    home, container, capsys, monkeypatch
):
    def full(**options):
        raise OSError("No space left on device")

    monkeypatch.setattr(target, "NamedTemporaryFile", full)
    assert network() == 1
    assert_ordered(capsys.readouterr().err, str(home / TARGET), "was not changed")
    assert not container.updates
    assert record(home) == "192.0.2.1/32"


def test_a_rejected_update_keeps_the_record(home, container, capsys):
    container.update_error = '{"error": {"code": 403, "status": "PERMISSION_DENIED"}}'
    assert network() == 1
    assert_ordered(
        capsys.readouterr().err,
        "PERMISSION_DENIED",
        "test-project/test-zone/test-cluster",
    )
    assert record(home) == "192.0.2.1/32"
    assert only_the_target(home)


@pytest.mark.parametrize(
    "failure", [{"operation_code": 1}, {"operation_response": "[]"}]
)
def test_an_update_that_fails_after_gke_accepts_it_keeps_the_record_and_shows_how_to_correct_it(
    home, container, capsys, failure
):
    for name, value in failure.items():
        setattr(container, name, value)
    assert network() == 1
    assert_ordered(
        capsys.readouterr().err,
        "test-project/test-zone/test-cluster",
        f"set AUTHORIZED_CIDR=192.0.2.10/32 in {home / TARGET}",
    )
    assert record(home) == "192.0.2.1/32"
    assert only_the_target(home)


def test_a_failed_save_after_the_update_shows_how_to_correct_the_record(
    home, container, capsys
):
    container.break_record = True
    assert network() == 1
    assert container.networks().endswith("192.0.2.10/32")
    assert_ordered(
        capsys.readouterr().err,
        "test-project/test-zone/test-cluster",
        f"set AUTHORIZED_CIDR=192.0.2.10/32 in {home / TARGET}",
    )


def test_saving_the_record_leaves_the_other_lines_of_the_target_alone(home):
    (home / TARGET).write_text(f"LOCATION=test-zone\n{RECORDED}MYSQL_PWD=a=b")
    assert network() == 0
    assert (home / TARGET).read_text() == (
        "LOCATION=test-zone\nMYSQL_PWD=a=b\nAUTHORIZED_CIDR=192.0.2.10/32\n"
    )
    assert only_the_target(home)


def test_a_symlinked_target_file_stays_a_symlink(home):
    real = home / "dotfiles.env"
    real.write_text(RECORDED)
    (home / TARGET).unlink()
    (home / TARGET).symlink_to(real)
    assert network() == 0
    assert (home / TARGET).is_symlink()
    assert real.read_text() == "AUTHORIZED_CIDR=192.0.2.10/32\n"
