# dev/gcp agent instructions

- Run gcloud through the dev container, not on the host: `mise run gcloud -- <args>`. Run it from dev/gcp or any directory below it.
- The sign-in is done by the user with `mise run login` and `mise run auth`. Do not run them.
- Run the scripts under `scripts/` with `mise run sh scripts/<path>.sh`. Their variables come from `.env`.
