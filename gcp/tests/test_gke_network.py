import json
import os
import shutil
import tempfile
from pathlib import Path
from typing import Any

import pytest

from gcp_cli import gke
from gcp_cli.runner import handle_errors

from .fake import Reply
from .support import assert_ordered

RECORD = "authorized-cidr/test-project_test-zone_test-cluster"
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
        fake_cloud.settings(
            CLUSTER_NAME="test-cluster",
            LOCATION="test-zone",
            CLOUDSDK_CORE_PROJECT="test-project",
            CLOUDSDK_CONFIG=str(root),
        )
        fake_cloud.on("curl", "-fsSL", "https://api.ipify.org", handler=self.ipify)
        fake_cloud.on("curl", "-sS", handler=self.put)
        fake_cloud.on(*DESCRIBE, handler=self.describe)
        fake_cloud.on(
            "gcloud", "auth", "print-access-token", handler=lambda *_: Reply(self.token)
        )
        fake_cloud.on(*WAIT, handler=self.wait)
        fake_cloud.reply("gcloud", "container", "clusters", "get-credentials")
        fake_cloud.on("test", handler=failing(self.test))
        fake_cloud.on("cat", handler=failing(lambda path: Path(path).read_text()))
        fake_cloud.on(
            "mkdir",
            "-p",
            handler=failing(
                lambda _, path: Path(path).mkdir(parents=True, exist_ok=True)
            ),
        )
        fake_cloud.on("mktemp", handler=failing(self.mktemp))
        fake_cloud.on("tee", handler=self.tee)
        fake_cloud.on(
            "mv",
            "-fT",
            handler=failing(lambda _, source, target: os.replace(source, target)),
        )
        fake_cloud.on(
            "rm",
            "-f",
            handler=failing(lambda _, path: Path(path).unlink(missing_ok=True)),
        )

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
            (self.root / RECORD).unlink()
            (self.root / RECORD).mkdir()
        return Reply(self.operation_response)

    def wait(self, args, options):
        return Reply("name: operation-1\n", self.operation_code)

    def test(self, negate, flag, path):
        assert negate == "!"
        found = {"-f": os.path.isfile, "-d": os.path.isdir}[flag](path)
        if found:
            raise OSError(f"{path} exists")

    def tee(self, args, options):
        Path(args[1]).write_text(options["input"])
        return Reply()

    def mktemp(self, template):
        directory, name = os.path.split(template)
        descriptor, path = tempfile.mkstemp(
            prefix=name.removesuffix("XXXXXX"), dir=directory
        )
        os.close(descriptor)
        return f"{path}\n"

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
            gke.network(*args)
    except SystemExit as error:
        return error.code
    return 0


@pytest.fixture(autouse=True)
def container(tmp_path, fake_cloud):
    (tmp_path / "authorized-cidr").mkdir()
    (tmp_path / RECORD).write_text("192.0.2.1/32\n")
    return Container(tmp_path, fake_cloud)


def record(tmp_path):
    return (tmp_path / RECORD).read_text().rstrip("\n")


def test_gke_gets_credentials_in_the_exact_region_or_zone_of_the_target(fake_cloud):
    for location in ["asia-northeast1", "asia-northeast1-a"]:
        fake_cloud.settings(
            CLUSTER_NAME="test-cluster",
            LOCATION=location,
            CLOUDSDK_CORE_PROJECT="test-project",
            CLOUDSDK_CONFIG="/config",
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


def test_dry_run_shows_the_change_without_making_it(tmp_path, container, capsys):
    assert network(True) == 0
    preview = capsys.readouterr().out
    assert "test-project/test-zone/test-cluster" in preview
    assert "Add 192.0.2.10/32" in preview
    assert "Remove 192.0.2.1/32" in preview
    assert not container.updates
    assert record(tmp_path) == "192.0.2.1/32"


def test_invalid_public_ip_leaves_the_cluster_and_record_alone(
    tmp_path, container, capsys
):
    container.public_ip = "999.0.2.10\n"
    assert network() == 1
    assert "valid IPv4" in capsys.readouterr().err
    assert not container.updates
    assert (tmp_path / RECORD).read_text() == "192.0.2.1/32\n"


def test_a_failed_read_changes_nothing(tmp_path, container):
    container.cluster = None
    assert network() == 1
    assert not container.updates
    assert record(tmp_path) == "192.0.2.1/32"


def test_a_list_that_changed_before_the_update_is_left_alone(
    tmp_path, container, capsys
):
    container.changed = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "203.0.113.0/24", "displayName": "new office"}]',
        "2",
    )
    assert network() == 1
    assert "Run again with --dry-run" in capsys.readouterr().err
    assert container.networks() == "203.0.113.0/24 new office"
    assert record(tmp_path) == "192.0.2.1/32"
    assert list((tmp_path / "authorized-cidr").iterdir()) == [tmp_path / RECORD]


def test_the_current_ip_replaces_the_previous_one_and_other_networks_keep_their_names(
    tmp_path, container
):
    assert network() == 0
    assert container.networks() == "198.51.100.0/24 tokyo office\n192.0.2.10/32"
    assert record(tmp_path) == "192.0.2.10/32"
    assert list((tmp_path / "authorized-cidr").iterdir()) == [tmp_path / RECORD]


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


def test_an_empty_token_stops_before_the_update_and_cleans_up(
    tmp_path, container, capsys
):
    container.token = ""
    assert network() == 1
    assert "Run gcp auth" in capsys.readouterr().err
    assert not container.updates
    assert (tmp_path / RECORD).read_text() == "192.0.2.1/32\n"
    assert list((tmp_path / "authorized-cidr").iterdir()) == [tmp_path / RECORD]


def test_the_access_token_stays_out_of_the_output_and_the_arguments_of_curl(
    container, capsys
):
    assert network() == 0
    captured = capsys.readouterr()
    assert "stub-token" not in captured.out + captured.err
    (update,) = container.updates
    assert not any("stub-token" in arg for arg in update)


def test_an_authorized_current_ip_keeps_our_own_record(tmp_path, container):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
    )
    (tmp_path / RECORD).write_text("192.0.2.10/32\n")
    assert network() == 0
    assert not container.updates
    assert record(tmp_path) == "192.0.2.10/32"


def test_an_authorized_current_ip_forgets_a_stale_record(tmp_path, container):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
    )
    assert network() == 0
    assert not (tmp_path / RECORD).is_file()
    assert not container.updates


def test_when_both_ips_are_authorized_remove_only_our_previous_ip_and_forget_the_record(
    tmp_path, container, capsys
):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.1/32"}, {"cidrBlock": "192.0.2.10/32", "displayName": "shared"}]',
    )
    assert network(True) == 0
    out = capsys.readouterr().out
    assert "Remove 192.0.2.1/32" in out
    assert "Add" not in out
    assert not container.updates
    assert record(tmp_path) == "192.0.2.1/32"
    assert network() == 0
    assert container.networks() == "192.0.2.10/32 shared"
    assert not (tmp_path / RECORD).is_file()
    assert list((tmp_path / "authorized-cidr").iterdir()) == []


def test_the_plan_needs_the_cluster_etag_before_it_can_change_the_record_or_send_an_update(
    tmp_path, container, capsys
):
    container.cluster = {
        "controlPlaneEndpointsConfig": {
            "ipEndpointsConfig": {"authorizedNetworksConfig": {"enabled": True}}
        }
    }
    assert network() == 1
    assert "The cluster has no etag" in capsys.readouterr().err
    assert not container.updates
    assert record(tmp_path) == "192.0.2.1/32"


def test_dry_run_keeps_a_stale_record(tmp_path, container):
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]'
    )
    assert network(True) == 0
    assert not container.updates
    assert record(tmp_path) == "192.0.2.1/32"


def test_the_old_cidr_stays_when_it_now_belongs_to_another_user(tmp_path, container):
    (tmp_path / RECORD).unlink()
    container.cluster = cluster(
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.1/32"}]'
    )
    assert network() == 0
    assert container.networks() == "192.0.2.1/32\n192.0.2.10/32"


def test_an_empty_list_gets_just_the_current_ip(container):
    container.cluster = cluster('"enabled": true')
    assert network() == 0
    assert container.networks() == "192.0.2.10/32"


def test_a_cluster_that_restricts_no_network_is_left_alone(tmp_path, container, capsys):
    for config in ["", '"enabled": false']:
        container.cluster = cluster(config)
        assert network(True) == 0
        out = capsys.readouterr().out
        assert "disabled on cluster test-project/test-zone/test-cluster" in out
        assert "Add" not in out
        assert not container.updates
        assert record(tmp_path) == "192.0.2.1/32"
    assert network() == 0
    assert (
        "disabled on cluster test-project/test-zone/test-cluster"
        in capsys.readouterr().out
    )
    assert not container.updates
    assert not (tmp_path / RECORD).is_file()


def test_a_record_that_cannot_be_written_stops_before_the_update(
    tmp_path, container, capsys
):
    shutil.rmtree(tmp_path / "authorized-cidr")
    (tmp_path / "authorized-cidr").write_text("keep\n")
    assert network() == 1
    assert_ordered(capsys.readouterr().err, str(tmp_path / RECORD), "was not changed")
    assert not container.updates
    assert (tmp_path / "authorized-cidr").read_text().rstrip("\n") == "keep"
    (tmp_path / "authorized-cidr").unlink()
    (tmp_path / RECORD).mkdir(parents=True)
    assert network() == 1
    assert_ordered(capsys.readouterr().err, str(tmp_path / RECORD), "was not changed")
    assert not container.updates


def test_dry_run_writes_no_record(tmp_path, container, capsys):
    shutil.rmtree(tmp_path / "authorized-cidr")
    assert network(True) == 0
    assert "Add 192.0.2.10/32" in capsys.readouterr().out
    assert not (tmp_path / "authorized-cidr").exists()


def test_a_rejected_update_keeps_the_record(tmp_path, container, capsys):
    container.update_error = '{"error": {"code": 403, "status": "PERMISSION_DENIED"}}'
    assert network() == 1
    assert_ordered(
        capsys.readouterr().err,
        "PERMISSION_DENIED",
        "test-project/test-zone/test-cluster",
    )
    assert record(tmp_path) == "192.0.2.1/32"
    assert list((tmp_path / "authorized-cidr").iterdir()) == [tmp_path / RECORD]


@pytest.mark.parametrize(
    "failure", [{"operation_code": 1}, {"operation_response": "[]"}]
)
def test_an_update_that_fails_after_gke_accepts_it_keeps_the_record_and_shows_how_to_correct_it(
    tmp_path, container, capsys, failure
):
    for name, value in failure.items():
        setattr(container, name, value)
    assert network() == 1
    assert_ordered(
        capsys.readouterr().err,
        "test-project/test-zone/test-cluster",
        f"echo 192.0.2.10/32 >{tmp_path / RECORD}",
    )
    assert record(tmp_path) == "192.0.2.1/32"
    assert list((tmp_path / "authorized-cidr").iterdir()) == [tmp_path / RECORD]


def test_a_failed_save_after_the_update_shows_how_to_correct_the_record(
    tmp_path, container, capsys
):
    container.break_record = True
    assert network() == 1
    assert container.networks().endswith("192.0.2.10/32")
    assert_ordered(
        capsys.readouterr().err,
        "test-project/test-zone/test-cluster",
        f"echo 192.0.2.10/32 >{tmp_path / RECORD}",
    )


def test_a_saved_record_leaves_no_temporary_file_to_remove(container, fake_cloud):
    assert network() == 0
    ((_, temp),) = fake_cloud.commands("tee")
    assert fake_cloud.commands(temp)[-1][:2] == ("mv", "-fT")


def test_a_rejected_update_removes_the_temporary_file(container, fake_cloud):
    container.update_error = "denied"
    assert network() == 1
    ((_, temp),) = fake_cloud.commands("tee")
    assert fake_cloud.commands(temp)[-1] == ("rm", "-f", temp)
