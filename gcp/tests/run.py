import os
import subprocess
import sys
from pathlib import Path
from tempfile import TemporaryDirectory


def main() -> None:
    root = Path(__file__).resolve().parents[1]
    os.chdir(root)
    subprocess.run([sys.executable, "-m", "pytest", "tests/host"], check=True)
    requirements = subprocess.check_output(
        [
            "uv",
            "export",
            "--project",
            ".",
            "--locked",
            "--only-group",
            "test",
            "--no-emit-project",
        ]
    )
    with TemporaryDirectory() as deps:
        subprocess.run(
            [
                "uv",
                "pip",
                "install",
                "--target",
                deps,
                "--require-hashes",
                "--no-deps",
                "--only-binary",
                ":all:",
                "-r",
                "-",
            ],
            input=requirements,
            check=True,
        )
        env = os.environ.copy()
        for key in (
            "CLOUDSDK_CORE_PROJECT",
            "CLOUDSDK_ACTIVE_CONFIG_NAME",
            "GCP_TARGET",
        ):
            env.pop(key, None)
        subprocess.run(
            [
                "docker",
                "compose",
                "-p",
                "gcp",
                "-f",
                "compose.yaml",
                "-f",
                "tests/compose.scratch.yaml",
                "run",
                "--rm",
                "-q",
                "-T",
                "-v",
                f"{root}:/workspace/gcp:ro",
                "-v",
                f"{deps}:/opt/tests:ro",
                "-w",
                "/workspace/gcp",
                "-e",
                "PYTHONPATH=/opt/tests",
                "gcloud",
                "/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3",
                "-B",
                "-m",
                "pytest",
                "-p",
                "no:cacheprovider",
                "tests/container",
            ],
            env=env,
            check=True,
        )


if __name__ == "__main__":
    try:
        main()
    except subprocess.CalledProcessError as error:
        raise SystemExit(error.returncode) from None
