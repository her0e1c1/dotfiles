import re

from .guard import Scope, gcloud


def cloudrun(scope: Scope, number: str):
    run_env = {"CLOUDSDK_RUN_PLATFORM": "managed", "CLOUDSDK_RUN_NAMESPACE": scope.project}
    region = re.compile(r"[a-z]+(-[a-z]+)+[0-9]+")
    service_id = r"[a-z]([a-z0-9-]{0,47}[a-z0-9])?"
    job_id = r"[a-z0-9]([a-z0-9-]{0,61}[a-z0-9])?"
    multi_regions = {}

    def listing(kind, fields):
        rows = gcloud(
            "run",
            kind,
            "list",
            "--verbosity=warning",
            *scope.flags,
            f'--format=get[separator="|"](metadata.namespace,metadata.name,{fields})',
            listing=True,
            **run_env,
        )
        targets = []
        seen = set()
        for row in rows.splitlines():
            parts = row.split("|")
            if len(parts) not in (3, 4):
                raise SystemExit(f"Invalid Cloud Run resource: {row}. Nothing deleted.")
            namespace, name, location = parts[:3]
            if namespace not in (number, scope.project) or not re.fullmatch(
                job_id if kind == "jobs" else service_id, name
            ):
                raise SystemExit(
                    f"Unexpected Cloud Run resource in {kind} for {scope.project}: {namespace}/{name}. Nothing deleted."
                )
            if kind == "multi-region-services":
                regions = location.split(",")
                if not all(map(region.fullmatch, regions)):
                    raise SystemExit(f"Invalid Cloud Run regions for {name}: {location}.")
                multi_regions[name] = regions
                key = name
            else:
                if (
                    kind == "services"
                    and name in multi_regions
                    and (location == "global" or location in multi_regions[name])
                ):
                    continue
                if not region.fullmatch(location):
                    raise SystemExit(f"Invalid Cloud Run region for {name}: {location}.")
                if len(parts) == 4 and parts[3]:
                    raise SystemExit(
                        f"Could not verify the multi-region service for {location}/{name}. Nothing deleted."
                    )
                key = f"{location}/{name}"
            if key in seen:
                raise SystemExit(f"Duplicate Cloud Run resource in {kind}: {key}. Nothing deleted.")
            seen.add(key)
            targets.append((location, name))
        return targets

    multi = listing("multi-region-services", 'metadata.annotations."run.googleapis.com/regions"')
    services = listing("services", 'region,metadata.labels."run.googleapis.com/multi-region-id"')
    jobs = listing("jobs", "region")
    count = len(multi) + len(services)
    print(f"Cloud Run services: {count}")
    for location, name in multi:
        print(f"{location}/{name} (multi-region)")
    for location, name in services:
        print(f"{location}/{name}")
    print(f"Cloud Run jobs: {len(jobs)}")
    for location, name in jobs:
        print(f"{location}/{name}")
    print("Deleting services removes all revisions. Deleting jobs stops all running executions.")
    if not scope.confirm_batch(
        count + len(jobs), f"{count} Cloud Run services and {len(jobs)} jobs"
    ):
        return
    for _, name in multi:
        gcloud("run", "multi-region-services", "delete", name, *scope.flags, stream=True, **run_env)
    for kind, items in (("services", services), ("jobs", jobs)):
        for location, name in items:
            gcloud(
                "run",
                kind,
                "delete",
                name,
                f"--region={location}",
                *scope.flags,
                stream=True,
                **run_env,
            )
