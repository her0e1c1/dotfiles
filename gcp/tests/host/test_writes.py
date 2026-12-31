from ..support import run


def test_a_command_that_saves_to_the_container_s_home_fails(gcloud_container):
    run(
        *gcloud_container,
        "gcloud",
        "auth",
        "configure-docker",
        "asia-northeast1-docker.pkg.dev",
        "--quiet",
        code=None,
    )


def test_a_save_outside_the_mounted_directories_fails(gcloud_container):
    for directory in ["/tmp", "/root", "/root/.config"]:
        run(*gcloud_container, "touch", f"{directory}/key.json", code=None)
