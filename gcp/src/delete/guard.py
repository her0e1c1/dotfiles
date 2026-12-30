import os
import re
import select
import subprocess
import sys
import termios
from dataclasses import dataclass
from typing import NoReturn


def die(message: str) -> NoReturn:
    print(message, file=sys.stderr)
    raise SystemExit(1)


def gcloud(
    *args: str,
    capture: bool = True,
    env: dict[str, str] | None = None,
    all_locations: str = "",
) -> str:
    if not capture:
        sys.stdout.flush()
    result = subprocess.run(
        ["gcloud", *args],
        stdout=subprocess.PIPE if capture else None,
        stderr=subprocess.PIPE if all_locations else None,
        env={**os.environ, **env} if env else None,
        check=False,
    )
    if result.stderr:
        sys.stderr.buffer.write(result.stderr)
        sys.stderr.buffer.flush()
    if code := result.returncode:
        raise SystemExit(code if code > 0 else 128 - code)
    if all_locations and any(
        line.startswith(b"WARNING:") for line in result.stderr.splitlines()
    ):
        die(f"Could not list every {all_locations} location. Nothing deleted.")
    return result.stdout.decode().rstrip("\n") if capture else ""


def confirm(prompt: str) -> bytes:
    sys.stdout.flush()
    fd = sys.stdin.fileno()
    while select.select([fd], [], [], 0.1)[0]:
        if not os.read(fd, 4096):
            return b""
        termios.tcflush(fd, termios.TCIFLUSH)
    termios.tcflush(fd, termios.TCIFLUSH)
    print(prompt, end="", file=sys.stderr, flush=True)
    return os.read(fd, 4096)


@dataclass(frozen=True)
class Target:
    name: str
    project: str
    execute: bool

    @classmethod
    def check(cls, args: list[str]) -> "Target":
        name = os.getenv("GCP_TARGET")
        project = os.getenv("CLOUDSDK_CORE_PROJECT")
        if not name:
            die("No target selected.")
        if not project:
            die("The target has no project ID.")
        if os.getenv("DELETE_ENABLED") != "ON":
            die(
                f"Deletion is disabled for {name} ({project}). To preview or delete, "
                f"set DELETE_ENABLED=ON with 'gcp target edit {name}'."
            )
        if args and args != ["--execute"]:
            die("Expected only the optional --execute flag.")
        if args and not (sys.stdin.isatty() and sys.stdout.isatty()):
            die("--execute requires an interactive terminal.")
        return cls(name, project, bool(args))

    def account(self) -> str:
        if not re.fullmatch(r"[a-z][a-z0-9-]{4,28}[a-z0-9]", self.project):
            die("The target must specify a project ID.")
        account = gcloud(
            "auth", "list", "--filter=status:ACTIVE", "--format=value(account)"
        )
        if not account:
            die("No active account. Sign in with gcp login.")
        return account

    def show(self, account: str) -> None:
        print(f"Target: {self.name}   Project: {self.project}   Account: {account}")

    def require_execution(self) -> None:
        if not self.execute:
            print("Dry run. Nothing deleted.")
            raise SystemExit(0)

    def confirm_project(self) -> None:
        if (
            confirm("Type the project ID to continue: ")
            != self.project.encode() + b"\n"
        ):
            die("Project ID did not match. Nothing deleted.")


def confirm_deletion(description: str) -> None:
    if confirm(f"Delete {description}? [y/N] ") not in (b"y\n", b"Y\n"):
        die("Cancelled. Nothing deleted.")


@dataclass(frozen=True)
class Batch:
    target: Target
    number: str
    scope: list[str]

    @classmethod
    def start(cls) -> "Batch":
        target = Target.check(sys.argv[1:])
        account = target.account()
        scope = [f"--project={target.project}", f"--account={account}", "--quiet"]
        details = gcloud(
            "projects",
            "describe",
            target.project,
            *scope,
            "--format=value(projectId,projectNumber)",
        )
        project, _, number = details.partition("\t")
        if project != target.project or not re.fullmatch(r"[0-9]+", number):
            die(f"Could not verify the project for target {target.name}.")
        target.show(account)
        return cls(target, number, scope)

    def list_all_locations(self, product: str, fields: str, *args: str) -> list[str]:
        return gcloud(
            *args,
            "--verbosity=warning",
            *self.scope,
            f"--format={fields}",
            env={"CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS": "never"},
            all_locations=product,
        ).splitlines()

    def validate(self, name: str, collection: str, pattern: str) -> str:
        path, _, resource_id = name.rpartition("/")
        project = self.target.project
        if path not in (
            f"projects/{project}/{collection}",
            f"projects/{self.number}/{collection}",
        ) or not re.fullmatch(pattern, resource_id):
            die(
                f"Unexpected resource in {collection} for {project}: {name}. Nothing deleted."
            )
        return resource_id

    def confirm(self, count: int, description: str) -> None:
        if not count:
            print("Nothing to delete.")
            raise SystemExit(0)
        self.target.require_execution()
        print(
            "Deletion stops at the first failure. Items already deleted will not be restored."
        )
        confirm_deletion(f"{description} in {self.target.project}")
