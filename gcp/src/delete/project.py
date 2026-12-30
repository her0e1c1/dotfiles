#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import re
import sys

from guard import Target, confirm_deletion, die, gcloud

target = Target.check(sys.argv[1:])
account = target.account()
details = gcloud(
    "projects",
    "describe",
    target.project,
    f"--account={account}",
    "--format=value(projectId,projectNumber,lifecycleState,name)",
)
project, _, rest = details.partition("\t")
number, _, rest = rest.partition("\t")
state, _, name = rest.partition("\t")
if project != target.project or not re.fullmatch(r"[0-9]+", number) or not state:
    die(f"Could not verify the project for target {target.name}.")

print(f"Target: {target.name}   Account: {account}")
print(
    f"Project ID: {project}   Name: {name or '(unnamed)'}   Number: {number}   State: {state}"
)
target.require_execution()
if state != "ACTIVE":
    die("Only an active project can be deleted.")
print(
    "This shuts down the entire project immediately. Some resources may be lost before the 30-day recovery period ends."
)
target.confirm_project()
confirm_deletion(f"project {project}")
gcloud("projects", "delete", project, f"--account={account}", "--quiet", capture=False)
