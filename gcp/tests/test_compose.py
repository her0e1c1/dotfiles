import subprocess
import sys

import pytest

from gcp_cli import compose


def test_output_returns_stdout_and_leaves_stderr_and_the_exit_code_to_the_caller(
    monkeypatch, capfd
):
    monkeypatch.setattr(compose, "cloud", lambda *args: [sys.executable, "-c", *args])

    assert compose.output("print('one'); print('two')") == "one\ntwo"
    with pytest.raises(subprocess.CalledProcessError) as error:
        compose.output("import sys; sys.stderr.write('denied'); sys.exit(3)")

    assert error.value.returncode == 3
    assert capfd.readouterr().err == "denied"
