import os
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
from dataclasses import dataclass

from gcp_cli import compose
from gcp_cli.compose import gcloud
from gcp_cli.target import (
    TARGET_NAME,
    InvalidTargetError,
    Target,
    read_target,
    target_file,
    target_names,
)

TOKEN = "gcloud auth print-access-token 2>&1 >/dev/null"
ADC = (
    'test -s "$GOOGLE_APPLICATION_CREDENTIALS" || exit 1; '
    "gcloud auth application-default print-access-token 2>&1 >/dev/null"
)
CONTEXT = 'kubectl config current-context --kubeconfig="$HOME/.kube/targets/$1"'

KEY_GROUPS = (
    ("cluster", ("CLUSTER_NAME", "LOCATION")),
    ("Cloud SQL", ("LOCATION", "INSTANCE_NAME")),
    ("MySQL", ("MYSQL_USER", "MYSQL_PWD")),
)


@dataclass(frozen=True)
class Probe:
    account: str
    token_error: str | None
    adc_error: str | None
    context: str


def probe(target: str) -> Probe:
    env = os.environ.copy()
    env.pop("GCP_TARGET", None)
    env.pop("KUBECONFIG", None)

    def check(
        *args: str, codes: tuple[int, ...] = (0, 1)
    ) -> subprocess.CompletedProcess[str]:
        result = compose.invoke(
            *args,
            env=env,
            stdin=subprocess.DEVNULL,
            capture_output=True,
            check=False,
        )
        if result.returncode not in codes:
            result.check_returncode()
        return result

    def account() -> str:
        return check(
            *gcloud.command(
                "auth", "list", "--filter=status:ACTIVE", "--format=value(account)"
            ),
            codes=(0,),
        ).stdout.strip()

    def error(script: str) -> str | None:
        result = check("sh", "-c", script)
        return result.stdout.strip() if result.returncode else None

    def context() -> str:
        if not target:
            return ""
        result = check("sh", "-c", CONTEXT, "sh", target)
        return "" if result.returncode else result.stdout.strip()

    with ThreadPoolExecutor() as pool:
        found = pool.submit(account)
        token = pool.submit(error, TOKEN)
        adc = pool.submit(error, ADC)
        current = pool.submit(context)
    return Probe(found.result(), token.result(), adc.result(), current.result())


class Report:
    def __init__(self) -> None:
        self.rows: list[tuple[str, str, str]] = []

    def check(self, label: str, value: str, fix: str = "") -> None:
        if fix:
            self.rows.append(("❌", label, f"{value}. {fix}"))
        else:
            self.rows.append(("  ", label, value))

    def check_project(self, project: str, shown: str) -> None:
        if project:
            self.check("Project", project)
        else:
            self.check("Project", "GOOGLE_CLOUD_PROJECT is not set", f"Edit {shown}")

    def check_keys(self, keys: frozenset[str], shown: str) -> None:
        used = {
            name: group
            for name, group in KEY_GROUPS
            if any(key in keys for key in group if key != "LOCATION")
        }
        missing = dict.fromkeys(
            key for group in used.values() for key in group if key not in keys
        )
        if missing:
            self.check("Keys", f"{', '.join(missing)} missing", f"Edit {shown}")
            return
        unset = [name for name, _ in KEY_GROUPS if name not in used]
        value = ", ".join(used) or "none set"
        if used and unset:
            value += f". Not set: {', '.join(unset)}"
        self.check("Keys", value)

    def check_target(self) -> tuple[str, Target] | None:
        name = os.getenv("GCP_TARGET")
        if not name:
            if target_names():
                self.check("Target", "none selected", "Run gcp use")
            else:
                self.check("Target", "none exists", "Run gcp target add")
            return None
        if not TARGET_NAME.fullmatch(name):
            self.check("Target", f"{name} is not a valid name", "Run gcp use")
            return None
        path = target_file(name)
        shown = f"~/.config/gcp/{name}.env"
        if not path.is_file():
            self.check(
                "Target",
                f"{name}, but {shown} is missing",
                f"Run gcp target add {name}",
            )
            return None

        try:
            values = read_target(path)
        except InvalidTargetError as error:
            self.check("Target", str(error).rstrip("."), "Run gcp target edit")
            return None
        except OSError:
            self.check("Target", f"cannot read {shown}", "Check file permissions")
            return None

        self.check("Target", name)
        self.check_project(values.project, shown)
        self.check("Delete", "enabled" if values.delete_enabled else "disabled")
        self.check_keys(values.keys, shown)
        if values.service_account:
            self.check("Acts as", values.service_account)
        return name, values

    def check_sign_in(self, result: Probe) -> None:
        if not result.account:
            self.check("Sign-in", "nobody is signed in", "Run gcp login")
        elif result.token_error is not None:
            if result.token_error:
                print(result.token_error, file=sys.stderr)
            self.check(
                "Sign-in",
                f"{result.account}, but its token cannot be refreshed",
                "Run gcp login",
            )
        else:
            self.check("Sign-in", result.account)

    def check_adc(self, result: Probe, instance: bool) -> None:
        if result.adc_error is None:
            self.check("ADC", "application default credentials work")
            return
        if result.adc_error:
            print(result.adc_error, file=sys.stderr)
            value = "application default credentials cannot be refreshed"
        else:
            value = "no application default credentials"
        if instance:
            self.check(
                "ADC",
                f"{value}, which gcp sql commands need",
                "Run gcp login --adc-only",
            )
        else:
            self.check("ADC", f"{value}, which only gcp sql commands need")

    def check_kubectl(self, context: str, values: Target) -> None:
        cluster = bool(values.cluster and values.location)
        expected = f"gke_{values.project}_{values.location}_{values.cluster}"
        if os.getenv("KUBECONFIG"):
            self.check(
                "kubectl",
                f"{context or 'no context'}, but KUBECONFIG is set, so kubectl stops",
                "Run unset KUBECONFIG",
            )
        elif not context:
            self.check("kubectl", "no context", "Run gcp gke auth" if cluster else "")
        elif cluster and values.project and context != expected:
            self.check(
                "kubectl",
                f"{context}, not this target's cluster",
                "Run gcp gke auth",
            )
        else:
            self.check("kubectl", context)

    def check_docker(self, selected: tuple[str, Target] | None) -> None:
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
            result = probe(selected[0] if selected else "")
        except subprocess.CalledProcessError as error:
            error_line = error.stderr.rstrip("\n").rpartition("\n")[2]
            self.check(
                "Docker", f"running, but the gcloud container failed: {error_line}"
            )
            return
        self.check("Docker", "running")
        self.check_sign_in(result)
        self.check_adc(result, bool(selected and "INSTANCE_NAME" in selected[1].keys))
        if not selected:
            return
        target, values = selected
        self.check_kubectl(result.context, values)
        services = sorted(
            fields[1]
            for line in containers.stdout.splitlines()
            if len(fields := line.split()) == 2 and fields[0] == f"dev-gcp-{target}"
        )
        self.check("SQL services", " ".join(services) or "none running")


def status() -> None:
    """Show the target, its project, delete switch, keys and the service account it acts as, then check the sign-in, application default credentials and kubectl context.

    Sign-in and application default credentials pass only when gcloud can
    refresh their tokens, and kubectl passes only when its context is this
    target's cluster. Each problem shows its fix. Missing application default
    credentials are a problem only for a target with INSTANCE_NAME. Tokens and
    key values other than the service account are never printed.

    Returns success whenever it prints the report.
    """
    report = Report()
    report.check_docker(report.check_target())
    width = max(len(label) for _, label, _ in report.rows)
    for marker, label, value in report.rows:
        print(f"{marker} {label:<{width}}  {value}")
