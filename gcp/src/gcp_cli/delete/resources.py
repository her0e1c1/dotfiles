import re

from gcp_cli.compose import output, run
from gcp_cli.delete.guard import Scope, stop


def project(scope: Scope) -> None:
    details = output(
        "gcloud",
        "projects",
        "describe",
        scope.project,
        f"--account={scope.account}",
        "--format=value(projectId,projectNumber,lifecycleState,name)",
    )
    fields = details.split("\t", 3)
    if (
        len(fields) < 3
        or fields[0] != scope.project
        or not re.fullmatch("[0-9]+", fields[1])
        or not fields[2]
    ):
        stop(f"Could not verify the project for target {scope.target}.")
    state = fields[2]
    name = fields[3] if len(fields) == 4 and fields[3] else "(unnamed)"
    print(f"Target: {scope.target}   Account: {scope.account}")
    print(
        f"Project ID: {scope.project}   Name: {name}   Number: {fields[1]}   State: {state}"
    )
    scope.preview()
    if state != "ACTIVE":
        stop("Only an active project can be deleted.")
    print(
        "This shuts down the entire project immediately. Some resources may be lost before the 30-day recovery period ends."
    )
    scope.approve(f"project {scope.project}", require_id=True)
    run(
        "gcloud",
        "projects",
        "delete",
        scope.project,
        f"--account={scope.account}",
        "--quiet",
    )


def default_network(scope: Scope) -> None:
    path = f"/projects/{scope.project}/global/networks/default"
    details = output(
        "gcloud",
        "compute",
        "networks",
        "describe",
        "default",
        *scope.flags,
        "--format=value(selfLink,autoCreateSubnetworks,peerings[].name.list())",
    )
    network, _, settings_text = details.partition("\t")
    auto, _, peerings = settings_text.partition("\t")
    if not network.endswith(path):
        stop(f"Could not verify the default network in {scope.project}.")
    scope.describe()
    print(f"Network: {network}")
    if auto != "True":
        stop("The default network is not in auto mode. Nothing deleted.")
    if peerings:
        stop(f"The default network has peerings: {peerings}. Nothing deleted.")
    shared = output(
        "gcloud",
        "compute",
        "project-info",
        "describe",
        *scope.flags,
        "--format=value(xpnProjectStatus)",
    )
    if shared == "HOST":
        stop(
            f"{scope.project} is a Shared VPC host project, so VMs in service projects cannot be checked. Nothing deleted."
        )
    instances = output(
        "env",
        "CLOUDSDK_COMPUTE_ALLOW_PARTIAL_ERROR=false",
        "gcloud",
        "compute",
        "instances",
        "list",
        *scope.flags,
        "--flatten=networkInterfaces[]",
        f"--filter=networkInterfaces.network~{path}$",
        "--format=value(name)",
    )
    if instances:
        stop(f"VMs still use the default network: {instances}. Nothing deleted.")
    rules = output(
        "gcloud",
        "compute",
        "firewall-rules",
        "list",
        *scope.flags,
        f"--filter=network~{path}$",
        "--format=value(name)",
    ).splitlines()
    for rule in rules:
        if not re.fullmatch("default-allow-(icmp|internal|rdp|ssh)", rule):
            stop(
                f"Unexpected firewall rule on the default network: {rule}. Nothing deleted."
            )
    if rules:
        print("Rules are selected by name, including rules you have modified.")
    print(f"Firewall rules: {' '.join(rules) or '(none)'}")
    print("Deleting the default VPC also removes its automatically created subnets.")
    scope.preview()
    print(
        "Other dependencies can block VPC deletion. Deleted firewall rules will not be restored."
    )
    scope.approve(
        f"the listed firewall rules and default network in {scope.project}",
        require_id=True,
    )
    if rules:
        run("gcloud", "compute", "firewall-rules", "delete", *rules, *scope.flags)
    run("gcloud", "compute", "networks", "delete", "default", *scope.flags)


def gcs(scope: Scope, mode: str, uri: str) -> None:
    if mode == "object":
        listing = ("objects", "describe", uri, "--format=value(storage_url)")
        removal = ("rm", uri)
    elif mode == "prefix":
        listing = ("ls", f"{uri}**")
        removal = ("rm", f"{uri}**")
    else:
        listing = ("ls", "--all-versions", "--recursive", uri)
        removal = ("rm", "--recursive", uri)
    bucket = uri.removeprefix("gs://").split("/")[0]
    owner = output(
        "gcloud",
        "storage",
        "buckets",
        "describe",
        f"gs://{bucket}",
        "--raw",
        "--format=value(projectNumber)",
        *scope.flags,
    )
    if owner != scope.project_number():
        stop(f"The bucket of {uri} does not belong to project {scope.project}.")
    run("gcloud", "storage", *listing, *scope.flags)
    scope.describe()
    scope.preview()
    print(
        "Deletion may be permanent and includes objects added after this listing. A failure stops the batch without rollback."
    )
    scope.approve(f"{mode} {uri}")
    run("gcloud", "storage", *removal, *scope.flags)
