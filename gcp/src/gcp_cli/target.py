import os
import re
import subprocess
from dataclasses import dataclass
from pathlib import Path

from gcp_cli.compose import compose_services
from gcp_cli.runner import fail

TARGET_NAME = re.compile(r"[a-z0-9][a-z0-9_-]*")
PROJECT_ID = re.compile(r"[a-z][a-z0-9-]{4,28}[a-z0-9]")


def target_file(name: str) -> Path:
    if not TARGET_NAME.fullmatch(name):
        fail(
            "A target needs a name like dev (lowercase letters, digits, '-' and '_', starting with a letter or digit).\n"
            "Choose the target to use with gcp use or GCP_TARGET. 'gcp target add' adds one."
        )
    return Path.home() / ".config/gcp" / f"{name}.env"


def target_files() -> list[Path]:
    files = (
        path
        for path in (Path.home() / ".config/gcp").glob("*.env")
        if path.is_file()
        and not path.name.startswith(".")
        and not any(c.isspace() for c in path.name)
    )
    return sorted(files, key=lambda path: path.stem)


def target_names() -> list[str]:
    return [path.stem for path in target_files() if TARGET_NAME.fullmatch(path.stem)]


@dataclass(frozen=True)
class Target:
    project: str
    location: str
    cluster: str
    keys: frozenset[str]
    delete_enabled: bool

    @property
    def region(self) -> str:
        return region_for_location(self.location)


def region_for_location(location: str) -> str:
    return re.sub(r"(?<=[0-9])-[a-z]\Z", "", location)


TARGET_CONFIG = """
services:
  target:
    image: scratch
    environment:
      GOOGLE_CLOUD_PROJECT: ${GOOGLE_CLOUD_PROJECT-}
      DELETE_ENABLED: ${DELETE_ENABLED-}
      LOCATION: ${LOCATION-}
      CLUSTER_NAME: ${CLUSTER_NAME-}
      INSTANCE_NAME: ${INSTANCE_NAME:+set}
      MYSQL_USER: ${MYSQL_USER:+set}
      MYSQL_PWD: ${MYSQL_PWD:+set}
"""


class InvalidTargetError(OSError):
    pass


def target_environment() -> dict[str, str]:
    env = os.environ.copy()
    for key in (
        "GOOGLE_CLOUD_PROJECT",
        "LOCATION",
        "CLUSTER_NAME",
        "INSTANCE_NAME",
        "MYSQL_USER",
        "MYSQL_PWD",
        "MYSQL_DATABASE",
        "DELETE_ENABLED",
        "BILLING_TABLE",
        "CLOUDSDK_CORE_PROJECT",
        "CLOUDSDK_ACTIVE_CONFIG_NAME",
    ):
        env.pop(key, None)
    return env


def read_target(path: Path) -> Target:
    shown = f"~/.config/gcp/{path.name}"
    try:
        path.read_text(encoding="utf-8")
    except UnicodeDecodeError:
        raise InvalidTargetError(
            f"cannot decode {shown}. Save the file as UTF-8."
        ) from None
    result = subprocess.run(
        [
            "docker",
            "compose",
            "-p",
            "gcp",
            "--env-file",
            str(path),
            "-f",
            "-",
            "config",
            "--format",
            "json",
        ],
        input=TARGET_CONFIG.encode(),
        env=target_environment(),
        capture_output=True,
        check=False,
    )
    if result.returncode:
        raise InvalidTargetError(
            f"Cannot load {shown} with Docker Compose. Check the file and Compose installation."
        )
    values = compose_services(result.stdout)["target"]["environment"]
    return Target(
        project=values["GOOGLE_CLOUD_PROJECT"],
        location=values["LOCATION"],
        cluster=values["CLUSTER_NAME"],
        delete_enabled=values["DELETE_ENABLED"] == "ON",
        keys=frozenset(key for key, value in values.items() if value),
    )
