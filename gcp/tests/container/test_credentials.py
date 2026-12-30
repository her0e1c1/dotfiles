from ..support import run


def test_the_tests_run_with_scratch_space_in_place_of_the_sign_in_and_kubeconfig():
    result = run(
        "awk",
        "$2 ~ /^\\/(config\\/gcloud|root\\/\\.kube)$/ { print $2, $3 }",
        "/proc/mounts",
    )
    assert sorted(result.stdout.splitlines()) == [
        "/config/gcloud tmpfs",
        "/root/.kube tmpfs",
    ]
