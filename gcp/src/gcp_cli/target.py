import os
import re
import subprocess
from dataclasses import dataclass
from pathlib import Path
from tempfile import NamedTemporaryFile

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


def without_setting(content: bytes, key: str) -> bytes:
    pattern = rb"(?m)^[ \t]*(?:export[ \t]+)?%s[ \t]*=.*(?:\n|$)" % key.encode()
    return re.sub(pattern, b"", content)


def save_setting(path: Path, key: str, value: str) -> None:
    path = path.resolve()
    content = without_setting(path.read_bytes(), key)
    if value:
        if content and not content.endswith(b"\n"):
            content += b"\n"
        content += f"{key}={value}\n".encode()
    with NamedTemporaryFile(dir=path.parent, delete=False) as temp:
        replacement = Path(temp.name)
        try:
            temp.write(content)
            temp.flush()
            replacement.replace(path)
        finally:
            replacement.unlink(missing_ok=True)


@dataclass(frozen=True)
class Target:
    project: str
    location: str
    cluster: str
    service_account: str
    keys: frozenset[str]
    delete_enabled: bool

    @property
    def region(self) -> str:
        return region_for_location(self.location)


def region_for_location(location: str) -> str:
    return re.sub(r"(?<=[0-9])-[a-z]\Z", "", location)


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
        "AUTHORIZED_CIDR",
        "CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT",
        "CLOUDSDK_CORE_PROJECT",
        "CLOUDSDK_ACTIVE_CONFIG_NAME",
    ):
        env.pop(key, None)
    return env


TARGET_CONFIG = """
services:
  target:
    image: scratch
    environment:
      GOOGLE_CLOUD_PROJECT: ${GOOGLE_CLOUD_PROJECT-}
      DELETE_ENABLED: ${DELETE_ENABLED-}
      LOCATION: ${LOCATION-}
      CLUSTER_NAME: ${CLUSTER_NAME-}
      CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT: ${CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT-}
      INSTANCE_NAME: ${INSTANCE_NAME:+set}
      MYSQL_USER: ${MYSQL_USER:+set}
      MYSQL_PWD: ${MYSQL_PWD:+set}
"""


def load(path: Path, env: dict[str, str]) -> dict[str, str]:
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
        env=env,
        capture_output=True,
        check=True,
    )
    return compose_services(result.stdout)["target"]["environment"]


def read_target(path: Path) -> Target:
    shown = f"~/.config/gcp/{path.name}"
    try:
        path.read_text(encoding="utf-8")
    except UnicodeDecodeError:
        raise InvalidTargetError(
            f"cannot decode {shown}. Save the file as UTF-8."
        ) from None
    try:
        values = load(path, target_environment())
    except subprocess.CalledProcessError:
        raise InvalidTargetError(
            f"Cannot load {shown} with Docker Compose. Check the file and Compose installation."
        ) from None
    return Target(
        project=values["GOOGLE_CLOUD_PROJECT"],
        location=values["LOCATION"],
        cluster=values["CLUSTER_NAME"],
        service_account=values["CLOUDSDK_AUTH_IMPERSONATE_SERVICE_ACCOUNT"],
        delete_enabled=values["DELETE_ENABLED"] == "ON",
        keys=frozenset(key for key, value in values.items() if value),
    )
