# GCP development container

From a new checkout, open a shell in `dev/gcp`:

```bash
mise run bash
```

`bash` first creates a missing `.env` with example values (`mise run env`) and
builds a missing local `dev-gcp:latest` image (`mise run build`).

The example values are enough for Compose to interpolate its configuration.
Replace them with your project and service settings before using Google Cloud.
The shell itself does not need a Google Cloud sign-in. Sign in separately
using `mise run login` and `mise run auth` when you need cloud access.
