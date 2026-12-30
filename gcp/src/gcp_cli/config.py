import logging
import os
import re
from dataclasses import dataclass
from pathlib import Path

from dotenv import dotenv_values

from .runner import fail

TARGET_NAME = re.compile(r"[a-z0-9][a-z0-9_-]*")

logging.getLogger("dotenv.main").setLevel(logging.ERROR)


def directory() -> Path:
    return Path.home() / ".config/gcp"


def target_path(name: str) -> Path:
    if not TARGET_NAME.fullmatch(name):
        fail(
            "A target needs a name like dev (lowercase letters, digits, '-' and '_', "
            "starting with a letter or digit)."
        )
    return directory() / f"{name}.env"


def target_file(name: str | None = None) -> Path:
    if name is None:
        name = os.getenv("GCP_TARGET")
        if not name:
            fail("No target is selected. Choose one with gcp use.")
    path = target_path(name)
    if not path.is_file():
        fail(f"Missing {path}. Create it with: gcp target add {name}")
    return path


def names() -> list[str]:
    return sorted(
        path.stem
        for path in directory().glob("*.env")
        if TARGET_NAME.fullmatch(path.stem) and path.is_file()
    )


def values(path: Path) -> dict[str, str]:
    return {key: value or "" for key, value in dotenv_values(path, interpolate=False).items()}


@dataclass(frozen=True)
class Target:
    path: Path
    project: str
    region: str
    billing_table: str

    @classmethod
    def load(cls) -> "Target":
        path = target_file()
        env = values(path)
        if not (project := env.get("GOOGLE_CLOUD_PROJECT")):
            fail("GOOGLE_CLOUD_PROJECT is required. Set it with gcp target edit.")
        return cls(path, project, env.get("DEFAULT_LOCATION", ""), env.get("BILLING_TABLE", ""))


def current_project() -> str:
    return os.getenv("CLOUDSDK_CORE_PROJECT") or Target.load().project
