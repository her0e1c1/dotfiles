from ..support import CLOUD, run


def test_the_tests_run_with_scratch_space_in_place_of_the_sign_in_and_kubeconfig():
    result = run(CLOUD, "cat", "/proc/mounts", separate=True)
    mounts = {
        fields[1]: fields[2] for fields in map(str.split, result.stdout.splitlines())
    }
    assert mounts["/config/gcloud"] == mounts["/root/.kube"] == "tmpfs"
