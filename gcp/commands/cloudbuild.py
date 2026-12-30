from __future__ import annotations

import json
import re
import sys
from typing import Any, TypeVar

CONTROL = re.compile(r"[\x00-\x1f\x7f-\x9f]")


T = TypeVar("T")


def first_defined(*values: T | None) -> T:
    for value in values:
        if value is not None and value is not False:
            return value
    raise SystemExit("Missing trigger name and ID.")


def row(trigger: dict[str, Any]) -> tuple[str, str, str, str]:
    event = first_defined(
        trigger.get("repositoryEventConfig"),
        trigger.get("github"),
        trigger.get("developerConnectEventConfig"),
        trigger.get("bitbucketServerTriggerConfig"),
        {},
    )
    template = trigger.get("triggerTemplate") or {}
    source = trigger.get("sourceToBuild") or {}
    repository = first_defined(
        event.get("repository"),
        event.get("gitRepositoryLink"),
        event.get("name"),
        event.get("repoSlug"),
        template.get("repoName"),
        source.get("repository"),
        source.get("uri"),
        "-",
    )
    revision = first_defined(event.get("push"), event.get("pullRequest"), template)
    ref = first_defined(
        revision.get("branch"),
        revision.get("tag"),
        revision.get("branchName"),
        revision.get("tagName"),
        source.get("ref"),
        "-",
    )
    if revision.get("invertRegex"):
        ref = "except " + ref
    name = first_defined(trigger.get("name"), trigger.get("id"))
    status = "DISABLED" if trigger.get("disabled") else "ENABLED"
    return name, repository.rsplit("/", 1)[-1], ref, status


def main() -> None:
    mode = sys.argv[1]
    data = sys.stdin.read()
    if not data.strip():
        return
    for trigger in json.loads(data):
        if mode == "run" and trigger.get("disabled") is True:
            continue
        print("\t".join(CONTROL.sub(" ", field) for field in row(trigger)))


if __name__ == "__main__":
    main()
