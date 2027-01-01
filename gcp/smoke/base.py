import json
import os
import shutil
from contextlib import chdir
from functools import cache
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest import TestCase
from unittest.mock import patch

from gcp_cli import compose
from tests.support import ROOT, run


@cache
def isolated_config() -> str:
    config = json.loads(
        run(
            "docker",
            "compose",
            "--env-file",
            "/dev/null",
            "-f",
            ROOT / "compose.yaml",
            "config",
            "--no-interpolate",
            "--no-normalize",
            "--format",
            "json",
            separate=True,
        ).stdout
    )
    mounts = config["services"]["gcloud"]["volumes"]
    for mount in mounts:
        if mount["type"] == "volume":
            assert mount["source"] in {"gcloud_config", "kube_config"}
            mount.pop("source")
            mount.pop("volume", None)
            mount["type"] = "tmpfs"
    del config["volumes"]
    return json.dumps(config)


class SmokeCase(TestCase):
    def setUp(self):
        self.enterContext(patch.dict(os.environ))
        docker = shutil.which("docker")
        assert docker
        os.environ["REAL_DOCKER"] = docker
        os.environ.setdefault("DOCKER_CONFIG", str(Path.home() / ".docker"))
        for key in (
            "GCP_TARGET",
            "CLOUDSDK_CORE_PROJECT",
            "CLOUDSDK_ACTIVE_CONFIG_NAME",
            "KUBECONFIG",
        ):
            os.environ.pop(key, None)
        home = Path(self.enterContext(TemporaryDirectory())).resolve()
        self.root = home / "dotfiles/gcp"
        self.root.mkdir(parents=True)
        self.enterContext(chdir(self.root))
        self.enterContext(patch.object(compose, "ROOT", self.root))
        self.bin = self.root / "bin"
        shutil.copytree(ROOT / "bin", self.bin, symlinks=True)
        shutil.copytree(
            ROOT / "src", "src", ignore=shutil.ignore_patterns("__pycache__")
        )
        shutil.copy2(ROOT / ".env.example", ".")
        Path(".venv").symlink_to(ROOT / ".venv")
        os.environ["HOME"] = str(home)
        os.environ["PATH"] = os.pathsep.join(
            (str(self.bin), str(ROOT / ".venv/bin"), os.environ["PATH"])
        )
        Path("compose.yaml").write_text(isolated_config())
