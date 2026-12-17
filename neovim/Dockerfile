FROM ubuntu:26.10

# Ensure UTF-8 locale in the container (important for glyph rendering)
ENV LANG=C.UTF-8 \
    LC_ALL=C.UTF-8

RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y \
    # Clones lazy.nvim and the plugins at build time, and backs the snacks git pickers
    git \
    # Downloads the Neovim release below, and blink.cmp's fuzzy matcher when it first loads
    curl \
    # Searches file contents for the snacks grep pickers
    ripgrep \
    # Lists files for the snacks file pickers and subdirectories for custom/dir_pickers.lua
    fd-find \
    # Reads the locked lazy.nvim commit from lazy-lock.json below
    jq \
    # Renders the current Markdown buffer for <leader>m
    glow \
    # Lets curl and git verify HTTPS certificates
    ca-certificates \
    && rm -rf /var/lib/apt/lists

# Install Neovim. update.sh rewrites these pins.
ARG NVIM_VERSION=v0.12.6
ARG NVIM_SHA256_ARM64=8f1f64a0bdb97247034038c3823c6cbad5bdf9ecd5751b85494b71c3ee04c815
ARG NVIM_SHA256_X86_64=474430d53e6264f6d6dd18db42d6dc9df3a1b56ca9e88a325bbf860e1a811d87
RUN arch="$(uname -m | sed 's/aarch64/arm64/')" \
    && case "$arch" in \
      arm64) sha256=$NVIM_SHA256_ARM64 ;; \
      x86_64) sha256=$NVIM_SHA256_X86_64 ;; \
      *) echo "Unsupported architecture: $arch" >&2; exit 1 ;; \
    esac \
    && curl -fsSL -o nvim.tar.gz "https://github.com/neovim/neovim/releases/download/${NVIM_VERSION}/nvim-linux-${arch}.tar.gz" \
    && echo "${sha256}  nvim.tar.gz" | sha256sum -c - \
    && tar -xzf nvim.tar.gz \
    && mv "nvim-linux-${arch}" /opt/nvim \
    && ln -sf /opt/nvim/bin/nvim /usr/local/bin/nvim \
    && rm nvim.tar.gz

# Clone the LazyVim starter. update.sh rewrites this pin.
ARG LAZYVIM_STARTER_COMMIT=803bc181d7c0d6d5eeba9274d9be49b287294d99
RUN git clone -q https://github.com/LazyVim/starter ~/.config/nvim \
    && git -C ~/.config/nvim checkout -q "$LAZYVIM_STARTER_COMMIT" \
    && rm -rf ~/.config/nvim/.git

COPY lua/ /root/.config/nvim/lua/

COPY lazy-lock.json /root/.config/nvim/

# Clone lazy.nvim at its locked commit. Otherwise the starter's bootstrap clones the newest release
# and runs it before the lockfile is read.
RUN dir=/root/.local/share/nvim/lazy/lazy.nvim \
    && git clone -q --filter=blob:none https://github.com/folke/lazy.nvim.git "$dir" \
    && git -C "$dir" checkout -q "$(jq -r '."lazy.nvim".commit' /root/.config/nvim/lazy-lock.json)"

# Install every plugin at the commit in lazy-lock.json. restore.lua fails the build when a plugin
# could not be installed.
RUN --mount=type=bind,source=restore.lua,target=/tmp/restore.lua \
    nvim --headless -c "luafile /tmp/restore.lua"

CMD ["nvim"]
