import re
from dataclasses import dataclass
from pathlib import Path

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


def read_target(path: Path) -> Target:
    values: dict[str, str] = {}
    with path.open(encoding="utf-8") as source:
        for line in source:
            assignment = re.match(r"\s*(?:export\s+)?(\w+)\s*=\s*(.*)", line)
            if not assignment:
                continue
            key, value = assignment.groups()
            value = re.sub(r"\s+#.*", "", value).rstrip()
            if len(value) >= 2 and value[0] in "\"'" and value[-1] == value[0]:
                value = value[1:-1]
            values[key] = value
    return Target(
        project=values.get("GOOGLE_CLOUD_PROJECT", ""),
        location=values.get("LOCATION", ""),
        cluster=values.get("CLUSTER_NAME", ""),
        delete_enabled=values.get("DELETE_ENABLED") == "ON",
        keys=frozenset(key for key, value in values.items() if value),
    )
