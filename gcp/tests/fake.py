import subprocess
import sys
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
