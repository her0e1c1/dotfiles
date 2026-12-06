# The image tag must match @playwright/test in package-lock.json, so its bundled browsers fit the test runner.
FROM mcr.microsoft.com/playwright:v1.65.1-noble

# The Copilot CLI release names its x86-64 build x64.
RUN arch="$(dpkg --print-architecture | sed s/amd64/x64/)" \
    && curl -fsSL "https://github.com/github/copilot-cli/releases/latest/download/copilot-linux-${arch}.tar.gz" \
    | tar -xz -C /usr/local/bin copilot
