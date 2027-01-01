from collections import defaultdict
from pathlib import Path


def load(path: Path, env: dict[str, str]) -> dict[str, str]:
    values: dict[str, str] = defaultdict(str)
    for line in path.read_text().splitlines():
        if line and not line.startswith("#"):
            key, _, value = line.partition("=")
            values[key] = value
    return values
