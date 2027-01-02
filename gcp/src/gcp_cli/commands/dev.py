from gcp_cli import compose


def dev() -> None:
    """Open Bash in the gcloud container in the current directory."""
    compose.exec_cloud("bash")
