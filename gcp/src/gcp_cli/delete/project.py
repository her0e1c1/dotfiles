import re

from .guard import Scope, gcloud


def project(scope: Scope):
    account = f"--account={scope.account}"
    details = gcloud(
        "projects",
        "describe",
        scope.project,
        account,
        "--format=value(projectId,projectNumber,lifecycleState,name)",
    )
    fields = details.split("\t", 3)
    if (
        len(fields) < 3
        or fields[0] != scope.project
        or not re.fullmatch("[0-9]+", fields[1])
        or not fields[2]
    ):
        raise SystemExit(f"Could not verify the project for target {scope.target}.")
    project_id, number, state = fields[:3]
    name = fields[3] if len(fields) == 4 else ""
    print(f"Target: {scope.target}   Account: {scope.account}")
    print(
        f"Project ID: {project_id}   Name: {name or '(unnamed)'}   Number: {number}   State: {state}"
    )
    if scope.preview():
        return
    if state != "ACTIVE":
        raise SystemExit("Only an active project can be deleted.")
    print(
        "This shuts down the entire project immediately. Some resources may be lost before the 30-day recovery period ends."
    )
    scope.confirm(f"project {project_id}", require_id=True)
    gcloud("projects", "delete", project_id, account, "--quiet", stream=True)


def default_network(scope: Scope):
    path = f"/projects/{scope.project}/global/networks/default"
    details = gcloud(
        "compute",
        "networks",
        "describe",
        "default",
        *scope.flags,
        "--format=value(selfLink,autoCreateSubnetworks,peerings[].name.list())",
    )
    network, _, rest = details.partition("\t")
    auto, _, peerings = rest.partition("\t")
    if not network.endswith(path):
        raise SystemExit(f"Could not verify the default network in {scope.project}.")
    scope.describe()
    print(f"Network: {network}")
    if auto != "True":
        raise SystemExit("The default network is not in auto mode. Nothing deleted.")
    if peerings:
        raise SystemExit(f"The default network has peerings: {peerings}. Nothing deleted.")
    xpn = gcloud(
        "compute", "project-info", "describe", *scope.flags, "--format=value(xpnProjectStatus)"
    )
    if xpn == "HOST":
        raise SystemExit(
            f"{scope.project} is a Shared VPC host project, so VMs in service projects cannot be checked. Nothing deleted."
        )
    instances = gcloud(
        "compute",
        "instances",
        "list",
        *scope.flags,
        "--flatten=networkInterfaces[]",
        f"--filter=networkInterfaces.network~{path}$",
        "--format=value(name)",
        listing=True,
        CLOUDSDK_COMPUTE_ALLOW_PARTIAL_ERROR="false",
    )
    if instances:
        raise SystemExit(f"VMs still use the default network: {instances}. Nothing deleted.")
    rules = gcloud(
        "compute",
        "firewall-rules",
        "list",
        *scope.flags,
        f"--filter=network~{path}$",
        "--format=value(name)",
        listing=True,
    ).splitlines()
    for rule in rules:
        if not re.fullmatch("default-allow-(icmp|internal|rdp|ssh)", rule):
            raise SystemExit(
                f"Unexpected firewall rule on the default network: {rule}. Nothing deleted."
            )
    if rules:
        print("Rules are selected by name, including rules you have modified.")
    print(f"Firewall rules: {' '.join(rules) or '(none)'}")
    print("Deleting the default VPC also removes its automatically created subnets.")
    if scope.preview():
        return
    print("Other dependencies can block VPC deletion. Deleted firewall rules will not be restored.")
    scope.confirm(
        f"the listed firewall rules and default network in {scope.project}", require_id=True
    )
    if rules:
        gcloud("compute", "firewall-rules", "delete", *rules, *scope.flags, stream=True)
    gcloud("compute", "networks", "delete", "default", *scope.flags, stream=True)
