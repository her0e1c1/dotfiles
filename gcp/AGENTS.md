# Google Cloud operations

- Use the container-backed `gcloud` launcher in `home/.local/bin/`. Pass `--project` explicitly when targeting the project in `gcp/.env`.
- The sign-in is done by the user with `mise run login` and `mise run auth`. Do not run them.
- From `gcp/`, run Google Cloud scripts with `mise run sh scripts/<path>.sh`. Their variables come from `.env`. Use the MySQL tasks for the SQL client and upgrade check.
