import subprocess
from pathlib import Path

from gcp_cli.compose import compose_services

TARGET_CONFIG = """
services:
  target:
    image: scratch
    environment:
      GOOGLE_CLOUD_PROJECT: ${GOOGLE_CLOUD_PROJECT-}
      DELETE_ENABLED: ${DELETE_ENABLED-}
      LOCATION: ${LOCATION-}
      CLUSTER_NAME: ${CLUSTER_NAME-}
      INSTANCE_NAME: ${INSTANCE_NAME:+set}
      MYSQL_USER: ${MYSQL_USER:+set}
      MYSQL_PWD: ${MYSQL_PWD:+set}
"""


def load(path: Path, env: dict[str, str]) -> dict[str, str]:
    result = subprocess.run(
        [
            "docker",
            "compose",
            "-p",
            "gcp",
            "--env-file",
            str(path),
            "-f",
            "-",
            "config",
            "--format",
            "json",
        ],
        input=TARGET_CONFIG.encode(),
        env=env,
        capture_output=True,
        check=True,
    )
    return compose_services(result.stdout)["target"]["environment"]
