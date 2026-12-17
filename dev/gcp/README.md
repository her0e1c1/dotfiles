# GCP development container

From a new checkout, open a shell in `dev/gcp`:

```bash
mise run bash
```

When `.env` is missing, `bash` runs `mise run env` to create it with example
values. When the local `dev-gcp:latest` image is missing, it runs
`mise run build` first.

The example values are enough for Compose to interpolate its configuration.
Replace them with your project and service settings before using Google Cloud.
The shell itself does not need a Google Cloud sign-in. Sign in separately
using `mise run login` and `mise run auth` when you need cloud access.
