# Playwright

## Start a browser

With Docker Compose and mise installed, run these commands from `dev/playwright`.
The first `pw` command starts the container and installs the locked npm packages.

```bash
mise run pw -- open https://demo.playwright.dev/todomvc/
mise run pw -- fill "getByRole('textbox')" 'Check mobile layout' --submit
mise run pw -- snapshot
mise run pw -- resize 390 844
mise run pw -- screenshot --full-page --filename=.playwright-cli/mobile.png
mise run pw -- close
```

## Tasks

| Command                                                | What it does                                                         |
| ------------------------------------------------------ | -------------------------------------------------------------------- |
| `mise run pw -- open http://host.docker.internal:3000` | Open a host app reachable from Docker                                |
| `mise run pw -- goto URL`                              | Navigate in the open browser                                         |
| `mise run pw -- snapshot`                              | List page elements and their references                              |
| `mise run pw -- click e5`                              | Click a reference from the latest snapshot                           |
| `mise run pw -- screenshot`                            | Save a timestamped PNG in `.playwright-cli/`                         |
| `mise run pw -- console`                               | Inspect browser console messages                                     |
| `mise run pw -- network`                               | Inspect network requests                                             |
| `mise run pw -- -s=work open URL`                      | Start a separate session. Repeat `-s=work` on each command           |
| `mise run pw -- close`                                 | Close the default browser                                            |
| `mise run down`                                        | End all sessions and stop the container                              |
| `mise run install`                                     | Install dependencies before running tests or after a lockfile change |
| `mise run test`                                        | Run the tests in `tests/`                                            |
| `mise run ui`                                          | Serve the test runner at <http://127.0.0.1:9323>                     |
| `mise run clean`                                       | Stop containers and delete volumes and generated files               |

## From another project

```bash
alias pw="$HOME/dotfiles/dev/playwright/scripts/pw.sh"
pw open http://host.docker.internal:3000
pw snapshot
pw screenshot
pw close
```

Paths are relative to `dev/playwright/`. Keep private screenshots and snapshots
in `.playwright-cli/`, which Git ignores. On Linux, a host server listening only
on `127.0.0.1` may be unreachable from the container.

[Playwright CLI](https://github.com/microsoft/playwright-cli) · [Chromium settings](.playwright/README.md)
