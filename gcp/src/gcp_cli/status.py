import json
import os
import subprocess

import typer

from .config import TARGET_NAME, names, target_path, values
from .runner import worker

KEY_GROUPS = [
    ("Cluster keys", ("CLUSTER_NAME", "GKE_LOCATION"), "gcp gke and gke-network"),
    ("Cloud SQL keys", ("DEFAULT_LOCATION", "INSTANCE_NAME"), "the sql- tasks"),
    ("MySQL keys", ("MYSQL_USER", "MYSQL_PWD"), "the sql- tasks"),
]


class Report:
    def __init__(self):
        self.rows: list[tuple[str, str, str]] = []
        self.target = ""
        self.cluster = False

    def add(self, label: str, value: str, fix: str = ""):
        self.rows.append((label, value, fix))

    def check_target(self):
        name = os.getenv("GCP_TARGET")
        if not name:
            if names():
                self.add("Target", "none selected", "Run gcp use")
            else:
                self.add("Target", "none exists", "Run gcp target add")
            return
        if not TARGET_NAME.fullmatch(name):
            self.add("Target", f"{name} is not a valid name", "Run gcp use")
            return
        path = target_path(name)
        display = f"~/.config/gcp/{path.name}"
        if not path.is_file():
            self.add("Target", f"{name}, but {display} is missing", f"Run gcp target add {name}")
            return
        self.target = name
        self.add("Target", name)
        env = values(path)
        if project := os.getenv("CLOUDSDK_CORE_PROJECT"):
            self.add("Project", f"{project}, from CLOUDSDK_CORE_PROJECT in this shell")
        elif project := env.get("GOOGLE_CLOUD_PROJECT"):
            self.add("Project", project)
        else:
            self.add("Project", "GOOGLE_CLOUD_PROJECT is not set", f"Edit {display}")
        self.cluster = bool(env.get("CLUSTER_NAME") and env.get("GKE_LOCATION"))
        for label, keys, needed_by in KEY_GROUPS:
            missing = [key for key in keys if not env.get(key)]
            if not missing:
                self.add(label, f"{' '.join(keys)} set")
            elif len(missing) == len(keys):
                self.add(label, f"not set, which only {needed_by} need")
            else:
                self.add(label, f"{' '.join(missing)} missing", f"Edit {display}")

    def check_docker(self):
        labels = '{{.Label "com.docker.compose.project"}} {{.Label "com.docker.compose.service"}}'
        try:
            containers = subprocess.check_output(["docker", "ps", "--format", labels], text=True)
        except (OSError, subprocess.CalledProcessError):
            self.add(
                "Docker",
                "unreachable, so the sign-in, kubectl and SQL services are unknown",
                "Start Docker",
            )
            return
        env = os.environ.copy()
        env.pop("KUBECONFIG", None)
        env["GCP_TARGET"] = ""
        probe = worker(
            "status",
            self.target,
            env=env,
            stdin=subprocess.DEVNULL,
            stderr=subprocess.PIPE,
            capture=True,
            check=False,
        )
        if probe.returncode:
            error = probe.stderr.strip().rpartition("\n")[2]
            self.add("Docker", f"running, but the gcloud container failed: {error}")
            return
        data = json.loads(probe.stdout)
        self.add("Docker", "running")
        if data["account"]:
            self.add("Sign-in", data["account"])
        else:
            self.add("Sign-in", "nobody is signed in", "Run gcp login")
        if data["adc"]:
            self.add("ADC", "application default credentials exist")
        else:
            self.add(
                "ADC",
                "no application default credentials, which the Cloud SQL proxy needs",
                "Run gcp login_adc",
            )
        if not self.target:
            return
        context = data["context"] or "no context"
        if os.getenv("KUBECONFIG"):
            self.add(
                "kubectl",
                f"{context}, but KUBECONFIG is set, so kubectl stops",
                "Run unset KUBECONFIG",
            )
        else:
            self.add(
                "kubectl", context, "Run gcp gke" if self.cluster and not data["context"] else ""
            )
        prefix = f"dev-gcp-{self.target} "
        services = sorted(
            line.removeprefix(prefix) for line in containers.splitlines() if line.startswith(prefix)
        )
        self.add("SQL services", " ".join(services) or "none running")


def status():
    """Show target, project, keys, sign-in and kubectl context. Exit 0 when a report is printed."""
    report = Report()
    report.check_target()
    report.check_docker()
    width = max(len(label) for label, _, _ in report.rows)
    for label, value, fix in report.rows:
        marker = "❌" if fix else "  "
        typer.echo(f"{marker} {label:<{width}}  {value}" + (f". {fix}" if fix else ""))
