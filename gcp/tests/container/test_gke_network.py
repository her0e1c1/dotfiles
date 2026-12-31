import json
import os
import shutil
import sys
from pathlib import Path

import pytest

from ..support import assert_ordered, run, stub, workflow

RECORD = "authorized-cidr/test-project_test-zone_test-cluster"


def cluster(tmp_path, settings, etag="1", name="cluster.json"):
    networks = json.loads("{" + settings + "}")
    endpoints = {"ipEndpointsConfig": {"authorizedNetworksConfig": networks}}
    (tmp_path / name).write_text(
        json.dumps({"etag": etag, "controlPlaneEndpointsConfig": endpoints})
    )


def networks(tmp_path):
    config = json.loads((tmp_path / "cluster.json").read_text())[
        "controlPlaneEndpointsConfig"
    ]["ipEndpointsConfig"]["authorizedNetworksConfig"]
    return "\n".join(
        " ".join(block[key] for key in ("cidrBlock", "displayName") if key in block)
        for block in config["cidrBlocks"]
    )


@pytest.fixture(autouse=True)
def prepare(tmp_path, monkeypatch):
    monkeypatch.setenv("CLOUDSDK_CONFIG", str(tmp_path))
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "test-project")
    monkeypatch.setenv("STUB_LOCATION", "test-zone")
    monkeypatch.setenv("STUB_CLUSTER_NAME", "test-cluster")
    monkeypatch.setenv("python", sys.executable)
    stub(
        tmp_path / "curl",
        r"""#!/usr/bin/env bash
set -euo pipefail
cd "$CLOUDSDK_CONFIG"
if [[ $* == *https://api.ipify.org* ]]; then
  echo "${PUBLIC_IP-192.0.2.10}"
  exit
fi
echo "$*" >curl-args
[[ $* == *"-X PUT"*" https://container.googleapis.com/v1/projects/test-project/locations/test-zone/clusters/test-cluster" ]]
grep -Fxq 'Authorization: Bearer stub-token'
if [[ -n ${update_error:-} ]]; then
  echo "$update_error"
  exit 22
fi
"$python" - "$@" <<'PY'
import json
import sys

args = sys.argv[1:]
update = json.loads(args[args.index("--json") + 1])["update"]
with open("cluster.json", encoding="utf-8") as file:
    cluster = json.load(file)
if update["etag"] != cluster["etag"]:
    print(json.dumps({"error": {"code": 409, "status": "ABORTED"}}))
    sys.exit(22)

cluster["etag"] = "2"
cluster["controlPlaneEndpointsConfig"] = update["desiredControlPlaneEndpointsConfig"]
with open("cluster.json", "w", encoding="utf-8") as file:
    json.dump(cluster, file)
PY
touch update
[[ -z ${break_record:-} ]] || { rm -f "$state" && mkdir "$state"; }
if [[ -n ${operation_response:-} ]]; then
  echo "$operation_response"
else
  echo '{"name": "operation-1", "status": "RUNNING"}'
fi
""",
    )
    stub(
        tmp_path / "gcloud",
        r"""#!/usr/bin/env bash
set -euo pipefail
cd "$CLOUDSDK_CONFIG"
case "$*" in
  "container clusters get-credentials "*) echo "$*" ;;
  "container clusters describe test-cluster --project test-project --location test-zone --format=json"*)
    cat cluster.json
    [[ ! -f changed.json ]] || mv changed.json cluster.json
    ;;
  "auth print-access-token") echo "${token-stub-token}" ;;
  "container operations wait operation-1 --project test-project --location test-zone")
    echo 'name: operation-1'
    [[ -z ${operation_error:-} ]] || exit 1
    ;;
  *) exit 1 ;;
esac
""",
    )
    monkeypatch.setenv(
        "state",
        f"{os.environ['CLOUDSDK_CONFIG']}/authorized-cidr/test-project_test-zone_test-cluster",
    )
    Path(f"{os.environ['CLOUDSDK_CONFIG']}/authorized-cidr").mkdir(
        parents=True, exist_ok=True
    )
    (tmp_path / RECORD).write_text("192.0.2.1/32\n")
    cluster(
        tmp_path,
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "198.51.100.0/24", "displayName": "tokyo office"}, {"cidrBlock": "192.0.2.1/32"}]',
    )


def test_gke_gets_credentials_in_the_exact_region_or_zone_of_the_target():
    for location in ["asia-northeast1", "asia-northeast1-a"]:
        result = run(*workflow("gke.auth"), STUB_LOCATION=location)
        assert (
            result.stdout
            == f"container clusters get-credentials test-cluster --project test-project --location {location}"
        )


def test_dry_run_shows_the_change_without_making_it(tmp_path):
    preview = run(*workflow("gke.network", "--dry-run")).stdout
    assert "test-project/test-zone/test-cluster" in preview
    assert "Add 192.0.2.10/32" in preview
    assert "Remove 192.0.2.1/32" in preview
    assert not (tmp_path / "update").is_file()
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"


def test_invalid_public_ip_leaves_the_cluster_and_record_alone(tmp_path):
    result = run(*workflow("gke.network"), code=1, PUBLIC_IP="999.0.2.10")
    assert "valid IPv4" in result.stdout
    assert not (tmp_path / "curl-args").exists()
    assert (tmp_path / RECORD).read_text() == "192.0.2.1/32\n"


def test_a_failed_read_changes_nothing(tmp_path):
    Path(f"{os.environ['CLOUDSDK_CONFIG']}/cluster.json").unlink()
    run(*workflow("gke.network"), code=None)
    assert not (tmp_path / "update").is_file()
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"


def test_a_list_that_changed_before_the_update_is_left_alone(tmp_path):
    cluster(
        tmp_path,
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "203.0.113.0/24", "displayName": "new office"}]',
        "2",
        "changed.json",
    )
    result = run(*workflow("gke.network"), code=None)
    assert "Run again with --dry-run" in result.stdout
    assert networks(tmp_path) == "203.0.113.0/24 new office"
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"


def test_the_current_ip_replaces_the_previous_one_and_other_networks_keep_their_names(
    tmp_path,
):
    run(*workflow("gke.network"))
    assert networks(tmp_path) == "198.51.100.0/24 tokyo office\n192.0.2.10/32"
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.10/32"


def test_the_update_preserves_japanese_characters_quotes_and_backslashes_in_a_display_name(
    tmp_path,
):
    cluster(
        tmp_path,
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "198.51.100.0/24", "displayName": "東京 \\"本社\\"\\\\営業"}]',
    )
    run(*workflow("gke.network"))
    assert networks(tmp_path) == '198.51.100.0/24 東京 "本社"\\営業\n192.0.2.10/32'


def test_the_update_keeps_the_other_settings_of_the_authorized_networks(tmp_path):
    cluster(
        tmp_path,
        '"enabled": true, "gcpPublicCidrsAccessEnabled": false, "privateEndpointEnforcementEnabled": true',
    )
    run(*workflow("gke.network"))
    import json

    with open(tmp_path / "cluster.json", encoding="utf-8") as file:
        endpoints = json.load(file)["controlPlaneEndpointsConfig"]["ipEndpointsConfig"]
    config = endpoints["authorizedNetworksConfig"]
    assert config["gcpPublicCidrsAccessEnabled"] is False
    assert config["privateEndpointEnforcementEnabled"] is True


def test_an_empty_token_stops_before_the_update_and_cleans_up(tmp_path):
    result = run(*workflow("gke.network"), token="", code=1)
    assert "Run gcp auth" in result.stdout
    assert not (tmp_path / "curl-args").exists()
    assert (tmp_path / RECORD).read_text() == "192.0.2.1/32\n"
    assert list((tmp_path / "authorized-cidr").iterdir()) == [tmp_path / RECORD]


def test_the_access_token_stays_out_of_the_output_and_the_arguments_of_curl():
    result = run(*workflow("gke.network"))
    assert "stub-token" not in result.stdout
    assert (
        "stub-token"
        not in Path(f"{os.environ['CLOUDSDK_CONFIG']}/curl-args").read_text()
    )


def test_an_authorized_current_ip_keeps_our_own_record(tmp_path):
    cluster(tmp_path, '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]')
    (tmp_path / RECORD).write_text("192.0.2.10/32\n")
    run(*workflow("gke.network"))
    assert not (tmp_path / "update").is_file()
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.10/32"


def test_an_authorized_current_ip_forgets_a_stale_record(tmp_path):
    cluster(tmp_path, '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]')
    run(*workflow("gke.network"))
    assert not (tmp_path / RECORD).is_file()
    assert not (tmp_path / "update").is_file()


def test_when_both_ips_are_authorized_remove_only_our_previous_ip_and_forget_the_record(
    tmp_path,
):
    cluster(
        tmp_path,
        '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.1/32"}, {"cidrBlock": "192.0.2.10/32", "displayName": "shared"}]',
    )
    result = run(*workflow("gke.network", "--dry-run"))
    assert "Remove 192.0.2.1/32" in result.stdout
    assert "Add" not in result.stdout
    assert not (tmp_path / "update").is_file()
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"
    run(*workflow("gke.network"))
    assert networks(tmp_path) == "192.0.2.10/32 shared"
    assert not (tmp_path / RECORD).is_file()


def test_the_plan_needs_the_cluster_etag_before_it_can_change_the_record_or_send_an_update(
    tmp_path,
):
    Path(f"{os.environ['CLOUDSDK_CONFIG']}/cluster.json").write_text(
        '{"controlPlaneEndpointsConfig":{"ipEndpointsConfig":{"authorizedNetworksConfig":{"enabled":true}}}}\n'
    )
    result = run(*workflow("gke.network"), code=None)
    assert "The cluster has no etag" in result.stdout
    assert not Path(f"{os.environ['CLOUDSDK_CONFIG']}/curl-args").is_file()
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"


def test_dry_run_keeps_a_stale_record(tmp_path):
    cluster(tmp_path, '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.10/32"}]')
    run(*workflow("gke.network", "--dry-run"))
    assert not (tmp_path / "update").is_file()
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"


def test_the_old_cidr_stays_when_it_now_belongs_to_another_user(tmp_path):
    (tmp_path / RECORD).unlink()
    cluster(tmp_path, '"enabled": true, "cidrBlocks": [{"cidrBlock": "192.0.2.1/32"}]')
    run(*workflow("gke.network"))
    assert networks(tmp_path) == "192.0.2.1/32\n192.0.2.10/32"


def test_an_empty_list_gets_just_the_current_ip(tmp_path):
    cluster(tmp_path, '"enabled": true')
    run(*workflow("gke.network"))
    assert networks(tmp_path) == "192.0.2.10/32"


def test_a_cluster_that_restricts_no_network_is_left_alone(tmp_path):
    for config in ["", '"enabled": false']:
        cluster(tmp_path, config)
        result = run(*workflow("gke.network", "--dry-run"))
        assert (
            "disabled on cluster test-project/test-zone/test-cluster" in result.stdout
        )
        assert "Add" not in result.stdout
        assert not (tmp_path / "update").is_file()
        assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"
    result = run(*workflow("gke.network"))
    assert "disabled on cluster test-project/test-zone/test-cluster" in result.stdout
    assert not (tmp_path / "update").is_file()
    assert not (tmp_path / RECORD).is_file()


def test_a_record_that_cannot_be_written_stops_before_the_update(tmp_path):
    shutil.rmtree(f"{os.environ['CLOUDSDK_CONFIG']}/authorized-cidr")
    Path(f"{os.environ['CLOUDSDK_CONFIG']}/authorized-cidr").write_text("keep\n")
    result = run(*workflow("gke.network"), code=None)
    assert_ordered(result.stdout, str(tmp_path / RECORD), "was not changed")
    assert not (tmp_path / "update").is_file()
    assert (
        Path(f"{os.environ['CLOUDSDK_CONFIG']}/authorized-cidr")
        .read_text()
        .rstrip("\n")
        == "keep"
    )
    Path(f"{os.environ['CLOUDSDK_CONFIG']}/authorized-cidr").unlink()
    (tmp_path / RECORD).mkdir(parents=True, exist_ok=True)
    result = run(*workflow("gke.network"), code=None)
    assert_ordered(result.stdout, str(tmp_path / RECORD), "was not changed")
    assert not (tmp_path / "update").is_file()


def test_dry_run_writes_no_record():
    shutil.rmtree(f"{os.environ['CLOUDSDK_CONFIG']}/authorized-cidr")
    result = run(*workflow("gke.network", "--dry-run"))
    assert "Add 192.0.2.10/32" in result.stdout
    assert not Path(f"{os.environ['CLOUDSDK_CONFIG']}/authorized-cidr").exists()


def test_a_rejected_update_keeps_the_record(tmp_path):
    result = run(
        *workflow("gke.network"),
        code=None,
        update_error='{"error": {"code": 403, "status": "PERMISSION_DENIED"}}',
    )
    assert_ordered(
        result.stdout, "PERMISSION_DENIED", "test-project/test-zone/test-cluster"
    )
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"
    assert list((tmp_path / "authorized-cidr").iterdir()) == [tmp_path / RECORD]


@pytest.mark.parametrize(
    "failure", [{"operation_error": "1"}, {"operation_response": "[]"}]
)
def test_an_update_that_fails_after_gke_accepts_it_keeps_the_record_and_shows_how_to_correct_it(
    tmp_path,
    failure,
):
    result = run(*workflow("gke.network"), code=1, **failure)
    assert_ordered(
        result.stdout,
        "test-project/test-zone/test-cluster",
        f"echo 192.0.2.10/32 >{tmp_path / RECORD}",
    )
    assert (tmp_path / RECORD).read_text().rstrip("\n") == "192.0.2.1/32"
    assert list((tmp_path / "authorized-cidr").iterdir()) == [tmp_path / RECORD]


def test_a_failed_save_after_the_update_shows_how_to_correct_the_record(tmp_path):
    result = run(*workflow("gke.network"), code=None, break_record="1")
    assert networks(tmp_path).endswith("192.0.2.10/32")
    assert_ordered(
        result.stdout,
        "test-project/test-zone/test-cluster",
        f"echo 192.0.2.10/32 >{tmp_path / RECORD}",
    )
