from ..support import run


def test_the_tests_run_with_scratch_space_in_place_of_the_sign_in_and_kubeconfig(
    gcloud_container,
):
    result = run(*gcloud_container, "cat", "/proc/mounts")
    mounts = {
        fields[1]: fields[2] for fields in map(str.split, result.stdout.splitlines())
    }
    assert mounts["/config/gcloud"] == mounts["/root/.kube"] == "tmpfs"
