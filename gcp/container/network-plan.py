import json
import sys


def main() -> None:
    current, previous = sys.argv[1:]
    cluster = json.load(sys.stdin)
    if cluster.get("etag") is None:
        raise SystemExit("The cluster has no etag")

    endpoints = cluster.get("controlPlaneEndpointsConfig") or {}
    ip_endpoints = endpoints.get("ipEndpointsConfig") or {}
    networks = ip_endpoints.get("authorizedNetworksConfig") or {}
    if not networks.get("enabled"):
        print("disabled")
        return

    blocks: list[dict[str, str]] = networks.get("cidrBlocks") or []
    authorized = {block["cidrBlock"] for block in blocks}
    add = "" if current in authorized else current
    remove = previous if previous != current and previous in authorized else ""
    if remove:
        blocks = [block for block in blocks if block["cidrBlock"] != remove]
    if add:
        blocks.append({"cidrBlock": add})

    networks["cidrBlocks"] = blocks
    update = {
        "etag": cluster["etag"],
        "desiredControlPlaneEndpointsConfig": {
            "ipEndpointsConfig": {"authorizedNetworksConfig": networks},
        },
    }
    print(add)
    print(remove)
    print(json.dumps({"update": update}, separators=(",", ":")))


if __name__ == "__main__":
    main()
