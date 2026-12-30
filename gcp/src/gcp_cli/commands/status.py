import os
import subprocess
import sys

from gcp_cli.compose import cloud
from gcp_cli.target import TARGET_NAME, read_target, target_file, target_names


def probe(target: str) -> tuple[str, bool, str]:
    env = os.environ.copy()
    env.pop("KUBECONFIG", None)

    def check(*args: str, optional: bool = False) -> subprocess.CompletedProcess[str]:
        command, environment = cloud(*args, env=env, capture=True, use_target=False)
        result = subprocess.run(
            command,
            env=environment,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            text=True,
            check=False,
        )
        if not optional or result.returncode != 1:
            result.check_returncode()
        return result

    account = check(
        "gcloud", "auth", "list", "--filter=status:ACTIVE", "--format=value(account)"
    )
    home, credentials = check(
        "printenv", "HOME", "GOOGLE_APPLICATION_CREDENTIALS"
    ).stdout.splitlines()
    adc = check("test", "-s", credentials, optional=True)
    context = ""
    if target:
        result = check(
            "kubectl",
            "config",
            "current-context",
            f"--kubeconfig={home}/.kube/targets/{target}",
            optional=True,
        )
        if not result.returncode:
            context = result.stdout.strip()
    return account.stdout.strip(), adc.returncode == 0, context


class Report:
    def __init__(self) -> None:
        self.rows: list[tuple[str, str, str]] = []

    def check(self, label: str, value: str, fix: str = "") -> None:
        if fix:
            self.rows.append(("❌", label, f"{value}. {fix}"))
        else:
            self.rows.append(("  ", label, value))

    def check_project(self, project: str, shown: str) -> None:
        if override := os.getenv("CLOUDSDK_CORE_PROJECT"):
            self.check(
                "Project", f"{override}, from CLOUDSDK_CORE_PROJECT in this shell"
            )
        elif project:
            self.check("Project", project)
        else:
            self.check("Project", "GOOGLE_CLOUD_PROJECT is not set", f"Edit {shown}")

    def check_target(self) -> tuple[str, bool]:
        name = os.getenv("GCP_TARGET")
        if not name:
            if target_names():
                self.check("Target", "none selected", "Run gcp use")
            else:
                self.check("Target", "none exists", "Run gcp target add")
            return "", False
        if not TARGET_NAME.fullmatch(name):
            self.check("Target", f"{name} is not a valid name", "Run gcp use")
            return "", False
        path = target_file(name)
        shown = f"~/.config/gcp/{name}.env"
        if not path.is_file():
            self.check(
                "Target",
                f"{name}, but {shown} is missing",
                f"Run gcp target add {name}",
            )
            return "", False

        try:
            values = read_target(path)
        except UnicodeDecodeError:
            self.check("Target", f"cannot decode {shown}", "Save the file as UTF-8")
            return "", False
        except OSError:
            self.check("Target", f"cannot read {shown}", "Check file permissions")
            return "", False

        self.check("Target", name)
        self.check_project(values.project, shown)

        def check_keys(label: str, needed_by: str, *keys: str) -> bool:
            missing = [key for key in keys if key not in values.keys]
            if not missing:
                self.check(label, f"{' '.join(keys)} set")
                return True
            if not any(key in values.keys for key in keys if key != "LOCATION"):
                self.check(label, f"not set, which only {needed_by} need")
            else:
                self.check(label, f"{' '.join(missing)} missing", f"Edit {shown}")
            return False

        cluster = check_keys(
            "Cluster keys",
            "gcp gke auth and gcp gke network",
            "CLUSTER_NAME",
            "LOCATION",
        )
        check_keys("Cloud SQL keys", "gcp sql commands", "LOCATION", "INSTANCE_NAME")
        check_keys("MySQL keys", "gcp sql commands", "MYSQL_USER", "MYSQL_PWD")
        return name, cluster

    def check_docker(self, target: str, cluster: bool) -> None:
        try:
            containers = subprocess.run(
                [
                    "docker",
                    "ps",
                    "--format",
                    '{{.Label "com.docker.compose.project"}} {{.Label "com.docker.compose.service"}}',
                ],
                stdout=subprocess.PIPE,
                text=True,
                check=True,
            )
        except (OSError, subprocess.CalledProcessError) as error:
            if isinstance(error, OSError):
                print(error, file=sys.stderr)
            self.check(
                "Docker",
                "unreachable, so the sign-in, kubectl and SQL services are unknown",
                "Start Docker",
            )
            return
        try:
            account, adc, context = probe(target)
        except subprocess.CalledProcessError as error:
            error_line = error.stderr.rstrip("\n").rpartition("\n")[2]
            self.check(
                "Docker", f"running, but the gcloud container failed: {error_line}"
            )
            return
        self.check("Docker", "running")
        if account:
            self.check("Sign-in", account)
        else:
            self.check("Sign-in", "nobody is signed in", "Run gcp login")
        if adc:
            self.check("ADC", "application default credentials exist")
        else:
            self.check(
                "ADC",
                "no application default credentials, which the Cloud SQL proxy needs",
                "Run gcp login --adc-only",
            )
        if not target:
            return

        shown = context or "no context"
        if os.getenv("KUBECONFIG"):
            self.check(
                "kubectl",
                f"{shown}, but KUBECONFIG is set, so kubectl stops",
                "Run unset KUBECONFIG",
            )
        else:
            self.check(
                "kubectl",
                shown,
                "Run gcp gke auth" if cluster and not context else "",
            )
        services = sorted(
            fields[1]
            for line in containers.stdout.splitlines()
            if len(fields := line.split()) == 2 and fields[0] == f"dev-gcp-{target}"
        )
        self.check("SQL services", " ".join(services) or "none running")


def status() -> None:
    """Show the target, project, keys, sign-in and kubectl context, with fixes for missing settings.

    Returns success whenever it prints the report.
    """
    report = Report()
    target, cluster = report.check_target()
    report.check_docker(target, cluster)
    width = max(len(label) for _, label, _ in report.rows)
    for marker, label, value in report.rows:
        print(f"{marker} {label:<{width}}  {value}")
