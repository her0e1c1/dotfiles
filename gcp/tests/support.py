import io
import os
import subprocess
import sys
from pathlib import Path

import pexpect

ROOT = Path(__file__).resolve().parents[1]
CLOUD = (str(ROOT / ".venv/bin/python"), "-E", str(ROOT / "src"))
DELETE = (sys.executable, "-B", str(ROOT / "src"), "google_cloud_platform_delete")
BIN = ROOT.parent / "home/.local/bin"
PYTHON = "/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3"


def run(*args, code=0, separate=False, stdin="", **env):
    result = subprocess.run(
        args,
        input=stdin,
        check=False,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE if separate else subprocess.STDOUT,
        text=True,
        env=os.environ | env,
        timeout=60,
    )
    if code is None:
        assert result.returncode != 0, result
    else:
        assert result.returncode == code, result
    result.stdout = result.stdout.rstrip("\n")
    result.stderr = (result.stderr or "").rstrip("\n")
    return result


def terminal(*args, answers=(), code=0, early=False, **env):
    log = io.StringIO()
    if early:
        args = ("sh", "-c", 'read -r start && exec "$@"', "_", *args)
    with pexpect.spawn(
        str(args[0]),
        list(map(str, args[1:])),
        encoding="utf-8",
        timeout=10,
        env=os.environ | env,
    ) as child:
        child.logfile_read = log
        if early:
            child.send("start\ny\n")
        for answer in answers:
            if child.expect_exact(["[y/N] ", "continue: ", pexpect.EOF]) == 2:
                break
            child.sendline(answer)
        child.expect(pexpect.EOF)
    output = log.getvalue().replace("\r\n", "\n")
    assert child.exitstatus is not None, output
    if code is None:
        assert child.exitstatus != 0, output
    else:
        assert child.exitstatus == code, output
    return output


def stub(path, text):
    path = Path(path)
    path.write_text(text)
    path.chmod(0o755)


def assert_ordered(text, *parts):
    for part in parts:
        assert part in text
        text = text.split(part, 1)[1]


def deletions():
    return [
        line
        for line in Path(os.environ["CALLS"]).read_text().splitlines()
        if " delete " in line
    ]


def workflow(name: str, *args: str) -> list[str]:
    module, _, function = name.rpartition(".")
    code = f"""import sys
from gcp_cli.{module} import {function}
from gcp_cli.runner import handle_errors
with handle_errors():
    {function}(*sys.argv[1:])
"""
    return [sys.executable, "-B", "-c", code, *args]
