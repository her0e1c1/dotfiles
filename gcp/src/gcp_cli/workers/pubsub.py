import secrets
import signal
import subprocess
import sys
import time


def stop(signum, frame):
    raise SystemExit(128 + signum)


def listen(topic):
    if not topic:
        raise SystemExit("A Pub/Sub topic is required")
    name = topic.rsplit("/", 1)[-1][:200]
    subscription = f"listen-{name}-{secrets.token_hex(16)}"
    command = ["gcloud", "pubsub", "subscriptions"]
    created = subprocess.run(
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
    if created.returncode:
        raise SystemExit(created.returncode)
    try:
        for sig in (signal.SIGINT, signal.SIGTERM, signal.SIGHUP):
            signal.signal(sig, stop)
        while True:
            pulled = subprocess.run(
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
            if pulled.returncode:
                raise SystemExit(pulled.returncode)
            time.sleep(1)
    finally:
        removed = subprocess.run(
            [*command, "delete", subscription, "--quiet"],
            check=False,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        if removed.returncode:
            print(f"Warning: could not delete subscription {subscription}", file=sys.stderr)


if __name__ == "__main__":
    listen(sys.argv[1])
