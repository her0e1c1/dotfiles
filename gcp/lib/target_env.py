from __future__ import annotations

import re
import sys
from pathlib import Path


def read_target(path: str | Path) -> dict[str, str]:
    values = {}
    with open(path, encoding="utf-8") as source:
        for line in source:
            assignment = re.match(r"\s*(?:export\s+)?(\w+)\s*=\s*(.*)", line)
            if not assignment:
                continue
            key, value = assignment.groups()
            value = re.sub(r"\s+#.*", "", value).rstrip()
            if len(value) >= 2 and value[0] in "\"'" and value[-1] == value[0]:
                value = value[1:-1]
            values[key] = value
    return values


if __name__ == "__main__":
    filename, *keys = sys.argv[1:]
    values = read_target(filename)
    for key in keys:
        if key == "--keys":
            print(" ".join(name for name, value in values.items() if value))
        else:
            print(values.get(key, ""))
