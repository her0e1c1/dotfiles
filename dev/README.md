# Standalone development environments

Use either directory on its own. Both need GNU Make and Docker with Compose. You can skip the dotfiles installer, `mise run sync`, and the repository's top-level `.env`.

## Google Cloud

Install the [Dev Container CLI](https://github.com/devcontainers/cli) to build the image with Terraform and Copilot CLI. From the repository root, run:

```bash
cd dev/gcp
make setup
```

Setup copies `.env.example` to `.env` if missing and builds `dev-gcp:latest`. Edit `dev/gcp/.env` with your project, location, and connection details. Keep the MySQL placeholders if you only need a shell. Then run `make bash` in this directory.

- If you already have credentials in `~/.config/gcloud`, run `make copy` to copy them into the Docker volume.
- To sign in, use `make login` for the CLI and `make auth` for Application Default Credentials. Both update the host's gcloud configuration and copy it into the volume.
- Use `make gke` to fetch cluster credentials or `make mysql` to start the Cloud SQL proxy and connect to MySQL.

## Playwright

The Compose commands run Node.js and npm inside the container. From the repository root, run:

```bash
cd dev/playwright
make setup
make test
```

Setup runs `npm ci` in a Docker volume. Run it again after a lockfile change. Keep the image tag in `compose.yaml` aligned with the locked `@playwright/test` version.

- Run one test file with `make tests/example.spec.ts`. The TodoMVC tests need access to [the demo site](https://demo.playwright.dev/todomvc).
- Run `make test-ui` and open [the test UI](http://127.0.0.1:9323).
- For a local installation with [mise](https://mise.jdx.dev/), run `mise run test` inside `dev/playwright`.

## Container lifecycle

In either directory, `make bash` opens a temporary shell. For a persistent Dev Container, use the Dev Container CLI with `make up` and then `make dev`.

Use `make down` to stop the environment and keep its volumes. `make clean` also deletes the project's Compose volumes, including copied GCP credentials or Playwright dependencies.
