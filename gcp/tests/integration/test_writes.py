from ..support import BIN, CLOUD, run


def test_a_command_that_saves_to_the_container_s_home_fails():
    run(
        BIN / "gcloud",
        "auth",
        "configure-docker",
        "asia-northeast1-docker.pkg.dev",
        "--quiet",
        code=1,
    )


def test_a_save_outside_the_mounted_directories_fails():
    for directory in ["/tmp", "/root", "/root/.config"]:
        run(CLOUD, "touch", f"{directory}/key.json", code=1)
