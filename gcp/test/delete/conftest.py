import subprocess

import pytest

from gcp_cli.delete import guard
from gcp_cli.delete.__main__ import main


class Cloud:
    scope = "--project=demo-project --account=user@example.com --quiet"
    auth = "auth list --filter=status:ACTIVE --format=value(account)"
    project = f"projects describe demo-project {scope} --format=value(projectId,projectNumber)"

    def __init__(self):
        self.responses = {self.auth: "user@example.com", self.project: "demo-project\t123456789"}
        self.calls = []
        self.deletes = []
        self.prompts = []
        self.diagnostics = {}
        self.failures = {}
        self.tty = True

    def run(self, argv, *, env, stdin, stdout, stderr, **kwargs):
        assert argv[0] == "gcloud" and stdin == subprocess.DEVNULL
        command = " ".join(argv[1:])
        self.calls.append(command)
        if "--verbosity=warning" in argv:
            assert env["CLOUDSDK_CORE_SHOW_STRUCTURED_LOGS"] == "never"
        if command.startswith("run "):
            assert env["CLOUDSDK_RUN_PLATFORM"] == "managed"
            assert env["CLOUDSDK_RUN_NAMESPACE"] == "demo-project"
        if command.startswith("compute instances list "):
            assert env["CLOUDSDK_COMPUTE_ALLOW_PARTIAL_ERROR"] == "false"
        if command.startswith("secrets "):
            location = next((a.split("=")[1] for a in argv if a.startswith("--location=")), None)
            host = f"secretmanager.{location}.rep" if location else "secretmanager"
            assert (
                env["CLOUDSDK_API_ENDPOINT_OVERRIDES_SECRETMANAGER"]
                == f"https://{host}.googleapis.com/"
            )
        if "delete" in argv or "rm" in argv:
            assert self.prompts and "[y/N]" in self.prompts[-1]
            self.deletes.append(command)
            result = ""
        else:
            result = self.responses[command]
        error = self.diagnostics.get(command, "")
        if error and stderr is None:
            print(error)
        if stdout is None and result:
            print(result)
        return subprocess.CompletedProcess(
            argv, self.failures.get(command, 0), result, error if stderr else None
        )

    def invoke(self, *args, answers=None, code=0):
        self.answers = iter(answers or [])
        argv = list(args)
        if answers is not None:
            argv.append("--execute")
        try:
            main(argv)
        except SystemExit as exc:
            if isinstance(exc.code, int):
                actual = exc.code
            else:
                print(exc.code)
                actual = 1
        else:
            actual = 0
        captured = self.capture.readouterr()
        output = captured.out + captured.err
        assert code == actual, output
        if answers is None:
            assert not self.deletes and not self.prompts
        return output + "".join(self.prompts)

    def answer(self, prompt):
        self.prompts.append(prompt)
        return next(self.answers)


@pytest.fixture
def cloud(monkeypatch, capsys, commands):
    cloud = Cloud()
    cloud.capture = capsys
    commands.side_effect = cloud.run
    monkeypatch.setenv("GCP_TARGET", "dev")
    monkeypatch.setenv("CLOUDSDK_CORE_PROJECT", "demo-project")
    monkeypatch.setenv("DELETE_ENABLED", "ON")
    monkeypatch.setattr(guard, "interactive", lambda: cloud.tty)
    monkeypatch.setattr(guard, "prompt", cloud.answer)
    return cloud
