import subprocess

from gcp_cli import fzf


def test_fzf_offers_a_single_choice_and_returns_it_without_the_newline(monkeypatch):
    calls = []

    def run(command, **options):
        calls.append((command, options["input"]))
        return subprocess.CompletedProcess(command, 0, "dev\n", "")

    monkeypatch.setattr(fzf.subprocess, "run", run)

    assert fzf.fzf("dev\nprod\n", "--prompt", "target> ") == "dev"
    assert calls == [(["fzf", "--no-multi", "--prompt", "target> "], "dev\nprod\n")]
