import sys

import pexpect

from .support import ROOT

CHILD = """
import os

from gcp_cli.commands.delete import guard

print("ready", flush=True)
os.read(0, 4096)
print(repr(guard.ask("continue? ")))
"""


def test_keys_typed_without_enter_before_the_prompt_cannot_approve_it():
    with pexpect.spawn(
        sys.executable,
        ["-B", "-c", CHILD],
        encoding="utf-8",
        timeout=10,
        env={"PYTHONPATH": str(ROOT / "src")},
    ) as child:
        child.expect_exact("ready")
        child.send("go\ny")
        child.expect_exact("continue? ")
        child.send("\n")
        child.expect(r"b'.*'")
        assert child.after == r"b'\n'"
