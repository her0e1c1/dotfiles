#!/usr/lib/google-cloud-sdk/platform/bundledpythonunix/bin/python3
import secrets
import signal
import subprocess
import sys
import time
from types import FrameType

from common import check


def stop(signum: int, frame: FrameType | None) -> None:
    raise SystemExit(128 + signum)


def listen(topic: str) -> None:
    name = topic.rsplit("/", 1)[-1][:200]
    subscription = f"listen-{name}-{secrets.token_hex(16)}"
    command = ["gcloud", "pubsub", "subscriptions"]
    check(
        subprocess.run(
            [
                *command,
                "create",
                subscription,
                "--topic",
                topic,
                "--expiration-period=1d",
                "--message-retention-duration=10m",
            ],
            check=False,
        )
    )

    try:
        signal.signal(signal.SIGINT, stop)
        signal.signal(signal.SIGTERM, stop)
        while True:
            check(
                subprocess.run(
                    [
                        *command,
                        "pull",
                        subscription,
                        "--auto-ack",
                        "--limit=100",
                        "--format=value(message.data.decode(base64).decode(utf-8))",
                    ],
                    check=False,
                )
            )
            time.sleep(1)
    finally:
        signal.signal(signal.SIGINT, signal.SIG_IGN)
        signal.signal(signal.SIGTERM, signal.SIG_IGN)
        result = subprocess.run(
            [*command, "delete", subscription, "--quiet"],
            check=False,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        if result.returncode:
            print(
                f"Warning: could not delete subscription {subscription}",
                file=sys.stderr,
            )


if __name__ == "__main__":
    if len(sys.argv) != 2 or not sys.argv[1]:
        raise SystemExit("usage: gcp pubsub listen <topic>")
    listen(sys.argv[1])
