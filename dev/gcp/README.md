# GCP development container

From a new checkout, run these tasks in `dev/gcp`:

```bash
mise run env
mise run build
mise run bash
```

`env` creates `.env` with example values. `build` prepares the local
`dev-gcp:latest` image. If either is missing, repeat the corresponding task
before opening the shell.

The example values are enough for Compose to interpolate its configuration.
Replace them with your project and service settings before using Google Cloud.
The shell itself does not need a Google Cloud sign-in. Sign in separately
using `mise run login` and `mise run auth` when you need cloud access.
