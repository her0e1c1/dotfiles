from __future__ import annotations

import os
import re
import select
import subprocess
import sys
import termios
from dataclasses import dataclass
from typing import Never

from gcp_cli.compose import cloud, output, settings
from gcp_cli.runner import fail
from gcp_cli.target import PROJECT_ID


def stop(message: str) -> Never:
    fail(message, 1)


def ask(prompt: str) -> bytes:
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
class Scope:
    target: str
    project: str
    account: str
    execute: bool

    @classmethod
    def resolve(cls, execute: bool) -> Scope:
        target = os.getenv("GCP_TARGET")
        if not target:
            fail("No target selected. Choose one with gcp use.")
        if os.getenv("CLOUDSDK_CORE_PROJECT") or os.getenv(
            "CLOUDSDK_ACTIVE_CONFIG_NAME"
        ):
            fail(
                "Unset CLOUDSDK_CORE_PROJECT and CLOUDSDK_ACTIVE_CONFIG_NAME before deleting."
            )
        if execute and not (sys.stdin.isatty() and sys.stdout.isatty()):
            stop(
                "--execute requires an interactive terminal for both input and output."
            )
        values = settings(
            "CLOUDSDK_CORE_PROJECT", "DELETE_ENABLED", "CLOUDSDK_ACTIVE_CONFIG_NAME"
        )
        project = values["CLOUDSDK_CORE_PROJECT"]
        if values["CLOUDSDK_ACTIVE_CONFIG_NAME"]:
            stop("Unset CLOUDSDK_ACTIVE_CONFIG_NAME before deleting.")
        if values["DELETE_ENABLED"] != "ON":
            stop(
                f"Deletion is disabled for {target} ({project}). To preview or delete, set DELETE_ENABLED=ON with 'gcp target edit {target}'."
            )
        if not PROJECT_ID.fullmatch(project):
            stop("The target must specify a project ID.")
        account = output(
            "gcloud",
            "auth",
            "list",
            "--filter=status:ACTIVE",
            "--format=value(account)",
        )
        if not account or len(account.splitlines()) != 1:
            stop("No active account. Sign in with gcp login.")
        return cls(target, project, account, execute)

    @property
    def flags(self) -> tuple[str, ...]:
        return (f"--project={self.project}", f"--account={self.account}", "--quiet")

    def describe(self) -> None:
        print(
            f"Target: {self.target}   Project: {self.project}   Account: {self.account}"
        )

    def project_number(self) -> str:
        details = output(
            "gcloud",
            "projects",
            "describe",
            self.project,
            *self.flags,
            "--format=value(projectId,projectNumber)",
        )
        identifier, _, number = details.partition("\t")
        if identifier != self.project or not re.fullmatch(r"[0-9]+", number):
            stop(f"Could not verify the project for target {self.target}.")
        return number

    def locations(self, product: str, fields: str, *args: str) -> list[str]:
        cmd, env = cloud(
            "env",
            "CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS=never",
            *args,
            "--verbosity=warning",
            *self.flags,
            f"--format={fields}",
            capture=True,
        )
        result = subprocess.run(
            cmd,
            env=env,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            check=False,
        )
        sys.stderr.write(result.stderr)
        result.check_returncode()
        if any(line.startswith("WARNING:") for line in result.stderr.splitlines()):
            stop(f"Could not list every {product} location. Nothing deleted.")
        return result.stdout.rstrip("\n").splitlines()

    def approve(self, description: str, *, require_id: bool = False) -> None:
        if (
            require_id
            and ask("Type the project ID to continue: ")
            != self.project.encode() + b"\n"
        ):
            stop("Project ID did not match. Nothing deleted.")
        if ask(f"Delete {description}? [y/N] ") not in {b"y\n", b"Y\n"}:
            stop("Cancelled. Nothing deleted.")
        if Scope.resolve(True) != self:
            stop("The target or account changed. Nothing deleted.")

    def preview(self) -> None:
        if not self.execute:
            print("Dry run. Nothing deleted.")
            raise SystemExit(0)

    def batch(self, count: int, description: str) -> None:
        if not count:
            print("Nothing to delete.")
            raise SystemExit(0)
        self.preview()
        print(
            "Deletion stops at the first failure. Items already deleted will not be restored."
        )
        self.approve(f"{description} in {self.project}")

    def resource(self, name: str, number: str, collection: str, pattern: str) -> str:
        identifier = name.rsplit("/", 1)[-1]
        if not re.fullmatch(pattern, identifier) or name not in {
            f"projects/{self.project}/{collection}/{identifier}",
            f"projects/{number}/{collection}/{identifier}",
        }:
            stop(
                f"Unexpected resource in {collection} for {self.project}: {name}. Nothing deleted."
            )
        return identifier
