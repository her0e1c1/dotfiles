# playwright-cli configuration

`playwright-cli` reads `cli.config.json` from this directory with `JSON.parse`,
so the file cannot hold comments. The reasons for its settings live here.

- `browserName: "chromium"`: without a browser name, the CLI uses the `chrome`
  channel (Google Chrome), which the Playwright image does not include.
- `channel: "chromium"`: the CLI runs headless by default, and without a
  channel Playwright then launches `chromium-headless-shell`. This channel
  makes headless sessions use the same full Chromium build as headed ones.
