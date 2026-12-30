#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import sys

from guard import Target, confirm_deletion, die, gcloud

target = Target.check(sys.argv[1:])
project = target.project
account = target.account()
scope = [f"--project={project}", f"--account={account}", "--quiet"]
network_path = f"/projects/{project}/global/networks/default"
details = gcloud(
    "compute",
    "networks",
    "describe",
    "default",
    *scope,
    "--format=value(selfLink,autoCreateSubnetworks,peerings[].name.list())",
)
network, _, rest = details.partition("\t")
auto, _, peerings = rest.partition("\t")
if not network.endswith(network_path):
    die(f"Could not verify the default network in {project}.")
target.show(account)
print(f"Network: {network}")
if auto != "True":
    die("The default network is not in auto mode. Nothing deleted.")
if peerings:
    die(f"The default network has peerings: {peerings}. Nothing deleted.")
xpn = gcloud(
    "compute", "project-info", "describe", *scope, "--format=value(xpnProjectStatus)"
)
if xpn == "HOST":
    die(
        f"{project} is a Shared VPC host project, so VMs in service projects cannot be checked. Nothing deleted."
    )

instances = gcloud(
    "compute",
    "instances",
    "list",
    *scope,
    "--flatten=networkInterfaces[]",
    f"--filter=networkInterfaces.network~{network_path}$",
    "--format=value(name)",
    env={"CLOUDSDK_COMPUTE_ALLOW_PARTIAL_ERROR": "false"},
)
if instances:
    die(f"VMs still use the default network: {instances}. Nothing deleted.")

rules = gcloud(
    "compute",
    "firewall-rules",
    "list",
    *scope,
    f"--filter=network~{network_path}$",
    "--format=value(name)",
).splitlines()
for rule in rules:
    if rule not in {
        "default-allow-icmp",
        "default-allow-internal",
        "default-allow-rdp",
        "default-allow-ssh",
    }:
        die(
            f"Unexpected firewall rule on the default network: {rule}. Nothing deleted."
        )
if rules:
    print("Rules are selected by name, including rules you have modified.")
print(f"Firewall rules: {' '.join(rules) or '(none)'}")
print("Deleting the default VPC also removes its automatically created subnets.")
target.require_execution()

print(
    "Other dependencies can block VPC deletion. Deleted firewall rules will not be restored."
)
target.confirm_project()
confirm_deletion(f"the listed firewall rules and default network in {project}")
if rules:
    gcloud("compute", "firewall-rules", "delete", *rules, *scope, capture=False)
gcloud("compute", "networks", "delete", "default", *scope, capture=False)
