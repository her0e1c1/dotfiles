import os
import re
import subprocess
import sys
import termios
from dataclasses import dataclass


def gcloud(*args, stream=False, listing=False, **env):
    if listing:
        env["CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS"] = "never"
        env["CLOUDSDK_CORE_VERBOSITY"] = "warning"
    result = subprocess.run(
        ["gcloud", *args],
        check=False,
        env=os.environ | env,
        stdin=subprocess.DEVNULL,
        stdout=None if stream else subprocess.PIPE,
        stderr=subprocess.PIPE if listing else None,
        text=True,
    )
    if result.stderr:
        sys.stderr.write(result.stderr)
    if result.returncode:
        raise SystemExit(128 - result.returncode if result.returncode < 0 else result.returncode)
    if listing and re.search(r"^WARNING:", result.stderr, re.MULTILINE):
        raise SystemExit("The listing may be incomplete. Nothing deleted.")
    if not stream:
        return result.stdout.rstrip("\n")


def interactive():
    return sys.stdin.isatty() and sys.stdout.isatty()


def prompt(message):
    termios.tcflush(sys.stdin, termios.TCIFLUSH)
    try:
        return input(message)
    except EOFError:
        return ""


@dataclass(frozen=True)
class Scope:
    target: str
    project: str
    account: str
    execute: bool

    @classmethod
    def load(cls, execute):
        target = os.getenv("GCP_TARGET")
        project = os.getenv("CLOUDSDK_CORE_PROJECT", "")
        if not target:
            raise SystemExit("No target selected.")
        if not re.fullmatch(r"[a-z][a-z0-9-]{4,28}[a-z0-9]", project):
            raise SystemExit("The target must specify a project ID.")
        if os.getenv("DELETE_ENABLED") != "ON":
            raise SystemExit(
                f"Deletion is disabled for {target} ({project}). "
                f"To preview or delete, set DELETE_ENABLED=ON with 'gcp target edit {target}'."
            )
        if execute and not interactive():
            raise SystemExit("--execute requires an interactive terminal.")
        account = gcloud("auth", "list", "--filter=status:ACTIVE", "--format=value(account)")
        if not account or "\n" in account:
            raise SystemExit("No active account. Sign in with gcp login.")
        return cls(target, project, account, execute)

    @property
    def flags(self):
        return (f"--project={self.project}", f"--account={self.account}", "--quiet")

    def describe(self):
        print(f"Target: {self.target}   Project: {self.project}   Account: {self.account}")

    def project_number(self):
        details = gcloud(
            "projects",
            "describe",
            self.project,
            *self.flags,
            "--format=value(projectId,projectNumber)",
        )
        project, _, number = details.partition("\t")
        if project != self.project or not re.fullmatch("[0-9]+", number):
            raise SystemExit(f"Could not verify the project for target {self.target}.")
        return number

    def confirm(self, description, *, require_id=False):
        if require_id and prompt("Type the project ID to continue: ") != self.project:
            raise SystemExit("Project ID did not match. Nothing deleted.")
        if prompt(f"Delete {description}? [y/N] ") not in ("y", "Y"):
            raise SystemExit("Cancelled. Nothing deleted.")

    def preview(self):
        if not self.execute:
            print("Dry run. Nothing deleted.")
        return not self.execute

    def confirm_batch(self, count, description):
        if not count:
            print("Nothing to delete.")
            return False
        if self.preview():
            return False
        print("Deletion stops at the first failure. Items already deleted will not be restored.")
        self.confirm(f"{description} in {self.project}")
        return True

    def resource_id(self, number, name, collection):
        patterns = {
            "secrets": r"[a-zA-Z0-9_-]+",
            "subscriptions": r"[a-zA-Z][a-zA-Z0-9._~%+-]*",
            "topics": r"[a-zA-Z][a-zA-Z0-9._~%+-]*",
            "repositories": r"[a-z0-9][a-z0-9._-]*",
        }
        resource = name.split("/")[-1]
        prefix = (f"projects/{self.project}", f"projects/{number}")
        if name not in (f"{p}/{collection}/{resource}" for p in prefix) or not re.fullmatch(
            patterns[collection.split("/")[-1]], resource
        ):
            raise SystemExit(
                f"Unexpected resource in {collection} for {self.project}: {name}. Nothing deleted."
            )
        return resource
