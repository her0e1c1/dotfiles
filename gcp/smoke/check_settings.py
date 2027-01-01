import os
import re
from pathlib import Path

from tests.support import run, stub

from .base import SmokeCase


class Settings(SmokeCase):
    def setUp(self):
        super().setUp()
        (Path.home() / ".config/gcp").mkdir(parents=True)

    def test_delete_visibility_uses_compose_interpolation_and_rejects_malformed_files(
        self,
    ):
        os.environ["GCP_TARGET"] = "dev"
        path = Path.home() / ".config/gcp/dev.env"
        path.write_text('SWITCH=ON\nDELETE_ENABLED="${SWITCH}" # enabled\n')
        assert re.search(
            r"^  delete\s",
            run("gcp", "--help", DELETE_ENABLED="OFF").stdout,
            re.MULTILINE,
        )
        path.write_text('DELETE_ENABLED=ON\nMYSQL_PWD="unclosed\n')
        result = run("gcp", "--help", DELETE_ENABLED="ON")
        assert not re.search(r"^  delete\s", result.stdout, re.MULTILINE)
        for args in [[], ["--help"], ["project"], ["project", "--execute"]]:
            result = run("gcp", "delete", *args, code=2, DELETE_ENABLED="ON")
            assert "No such command 'delete'" in result.stdout

    def test_target_list_accepts_spaced_assignments_with_crlf_and_skips_hidden_or_spaced_file_names(
        self,
    ):
        (Path.home() / ".config/gcp/dev.env").write_text(
            '  export GOOGLE_CLOUD_PROJECT = "alpha-project"  # selected\r\n'
        )
        (Path.home() / ".config/gcp/.hidden.env").touch()
        (Path.home() / ".config/gcp/two words.env").touch()
        result = run("gcp", "target", "list", separate=True)
        assert (
            result.stdout
            == "  NAME  PROJECT        LOCATION  CLUSTER\n  dev   alpha-project  -         -"
        )

    def test_invalid_target_is_isolated_without_a_docker_daemon_or_secret_output(self):
        os.environ["DOCKER_HOST"] = "unix:///nonexistent/docker.sock"
        targets = Path.home() / ".config/gcp"
        (targets / "broken.env").write_text('MYSQL_PWD="private\n')
        (targets / "dev.env").write_text("GOOGLE_CLOUD_PROJECT=demo-project\n")
        result = run("gcp", "target", "list", separate=True)
        assert re.search(r"broken +<invalid>", result.stdout)
        assert re.search(r"dev +demo-project", result.stdout)
        assert not result.stderr
        assert "private" not in result.stdout

    def test_the_report_treats_empty_values_as_missing_and_checks_exact_key_names(self):
        (Path.home() / ".config/gcp/foo-dev.env").write_text(
            'MYSQL_USER=me\nMYSQL_PWD=old\nMYSQL_PWD=""\nOLD_MYSQL_PWD=secret\n'
        )
        result = run("gcp", "status", separate=True, GCP_TARGET="foo-dev")
        assert "MYSQL_PWD missing. Edit ~/.config/gcp/foo-dev.env" in result.stdout
        assert "secret" not in f"{result.stdout}{result.stderr}"

    def test_the_report_reads_the_last_project_assignment_without_running_the_target_file(
        self,
    ):
        (
            Path.home() / ".config/gcp/foo-dev.env"
        ).write_text(r"""GOOGLE_CLOUD_PROJECT=old-project
export GOOGLE_CLOUD_PROJECT='new-project' # selected
UNUSED="$(touch executed)"
""")
        result = run("gcp", "status", separate=True, GCP_TARGET="foo-dev")
        assert re.search(r"Project +new-project$", result.stdout, re.MULTILINE)
        assert not Path("executed").exists()

    def test_gcp_disables_docker_hints_and_preserves_errors_and_the_exit_code(self):
        stub(
            self.bin / "gcloud.sh",
            r"""#!/bin/sh
if [ "$1" = printenv ]; then
  printf '%s\0' CLUSTER_NAME=cluster LOCATION=zone CLOUDSDK_CORE_PROJECT=demo-project CLOUDSDK_CONFIG=/config/gcloud
  exit
fi
printenv DOCKER_CLI_HINTS
echo "command failed" >&2
exit 7
""",
        )
        result = run(
            self.bin / "gcp",
            "gke",
            "auth",
            code=7,
            separate=True,
            DOCKER_CLI_HINTS="true",
        )
        assert result.stdout == "false"
        assert "command failed" in result.stderr.splitlines()
