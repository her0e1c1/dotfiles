import subprocess
import sys
from pathlib import Path
from typing import NamedTuple


class Reply(NamedTuple):
    stdout: str = ""
    code: int = 0
    stderr: str = ""


def emit(text, destination, default):
    if destination is None:
        default.write(text)
    elif hasattr(destination, "write"):
        destination.write(text)


class FakeProcess:
    def __init__(self, cloud, args, options):
        self.cloud = cloud
        self.args = args
        self.options = options
        self.returncode = None
        self.pid = self

    def __enter__(self):
        return self

    def __exit__(self, *error):
        return False

    def communicate(self, timeout=None):
        reply = self.cloud.answer(self.args, self.options | {"timeout": timeout})
        self.returncode = reply.code
        captured = self.options.get("stdout") == subprocess.PIPE
        if not captured:
            emit(reply.stdout, self.options.get("stdout"), sys.stdout)
        emit(reply.stderr, self.options.get("stderr"), sys.stderr)
        return reply.stdout if captured else None, None

    def poll(self):
        return self.returncode

    def terminate(self):
        self.returncode = -15

    kill = terminate

    def wait(self, timeout=None):
        return self.returncode


class FakeCloud:
    def __init__(self):
        self.calls = []
        self.options = []
        self.published = []
        self.handlers = {}

    def on(self, *command, handler):
        self.handlers[command] = handler

    def reply(self, *command, stdout="", code=0, stderr=""):
        self.on(*command, handler=lambda args, options: Reply(stdout, code, stderr))

    def settings(self, **values):
        stdout = "\0".join(f"{key}={value}" for key, value in values.items())
        self.reply("printenv", "-0", stdout=stdout)

    def answer(self, args, options):
        self.calls.append(args)
        self.options.append(options)
        matches = [prefix for prefix in self.handlers if args[: len(prefix)] == prefix]
        assert matches, f"Unexpected container command: {args}"
        return self.handlers[max(matches, key=len)](args, options)

    def invoke(self, *args, check=True, **options):
        reply = self.answer(args, options)
        capture = options.get("capture_output", False)
        stdout = capture or options.get("stdout") == subprocess.PIPE
        stderr = capture or options.get("stderr") == subprocess.PIPE
        if not stdout:
            emit(reply.stdout, options.get("stdout"), sys.stdout)
        if not stderr:
            emit(reply.stderr, options.get("stderr"), sys.stderr)
        result = subprocess.CompletedProcess(
            args,
            reply.code,
            reply.stdout if stdout else None,
            reply.stderr if stderr else None,
        )
        if check:
            result.check_returncode()
        return result

    def popen(self, *args, **options):
        return FakeProcess(self, args, options)

    def exec_cloud(self, *args, publish=None):
        self.published.append(publish)
        reply = self.answer(args, {})
        sys.stdout.write(reply.stdout)
        sys.stderr.write(reply.stderr)
        raise SystemExit(reply.code)

    def commands(self, action):
        return [call for call in self.calls if action in call]


GCLOUD = """
import os
import sys

args = sys.argv[1:]
with open(os.environ["FAKE_LOG"], "a") as log:
    log.write(" ".join(args) + "\\n")
if args[:2] == ["auth", "list"]:
    print(os.environ["FAKE_ACCOUNT"])
    sys.exit()
token = os.environ["FAKE_ADC_TOKEN" if "application-default" in args else "FAKE_TOKEN"]
if token:
    print(token)
    print("WARNING: no quota project is set", file=sys.stderr)
    sys.exit()
print(f"ERROR: (gcloud.{'.'.join(args)}) cannot refresh the token", file=sys.stderr)
sys.exit(1)
"""

KUBECTL = """
import sys
from pathlib import Path

path = Path(sys.argv[3].removeprefix("--kubeconfig="))
if not path.is_file():
    print("error: current-context is not set", file=sys.stderr)
    sys.exit(1)
print(path.read_text().strip())
"""


class Container:
    def __init__(self, root: Path):
        self.home = root / "root"
        self.bin = root / "bin"
        self.log = root / "gcloud.log"
        self.adc = self.home / ".config/gcloud/application_default_credentials.json"
        self.account = ""
        self.token = ""
        self.adc_token = ""
        self.replies: list[Reply] = []
        self.adc.parent.mkdir(parents=True)
        self.bin.mkdir(parents=True)
        self.log.touch()
        for name, source in (("gcloud", GCLOUD), ("kubectl", KUBECTL)):
            program = self.bin / name
            program.write_text(f"#!{sys.executable} -I\n{source}")
            program.chmod(0o755)

    def kubeconfig(self, target: str, context: str) -> None:
        path = self.home / ".kube/targets" / target
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(f"{context}\n")

    def gcloud_calls(self) -> list[str]:
        return self.log.read_text().splitlines()

    def __call__(self, args, options) -> Reply:
        result = subprocess.run(
            args,
            env={
                "PATH": f"{self.bin}:/usr/bin:/bin",
                "HOME": str(self.home),
                "GOOGLE_APPLICATION_CREDENTIALS": str(self.adc),
                "FAKE_LOG": str(self.log),
                "FAKE_ACCOUNT": self.account,
                "FAKE_TOKEN": self.token,
                "FAKE_ADC_TOKEN": self.adc_token,
            },
            capture_output=True,
            text=True,
            check=False,
        )
        reply = Reply(result.stdout, result.returncode, result.stderr)
        self.replies.append(reply)
        return reply
