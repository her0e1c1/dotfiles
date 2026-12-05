FROM ubuntu:25.10

# Ensure UTF-8 locale in the container (important for glyph rendering)
ENV LANG=C.UTF-8 \
    LC_ALL=C.UTF-8

# Install editor utilities and download dependencies
RUN apt-get update && DEBIAN_FRONTEND=noninteractive apt-get install -y \
    git \
    curl \
    unzip \
    tar \
    ripgrep \
    fd-find \
    fzf \
    bat \
    git-delta \
    universal-ctags \
    jq \
    eza \
    # LazyVim's <leader>gg opens lazygit, which runs this binary.
    lazygit \
    ca-certificates \
    && rm -rf /var/lib/apt/lists

# Install Neovim (stable)
ARG TARGETARCH=arm64
RUN curl -fsSL -o nvim.tar.gz "https://github.com/neovim/neovim/releases/download/stable/nvim-linux-${TARGETARCH}.tar.gz" \
    && tar -xzf nvim.tar.gz \
    && mv "nvim-linux-${TARGETARCH}" /opt/nvim \
    && ln -sf /opt/nvim/bin/nvim /usr/local/bin/nvim \
    && rm nvim.tar.gz

# Create a user (use root to avoid permission errors on WSL)
# RUN useradd -ms /bin/bash dev
# USER dev
# WORKDIR /home/dev

# Clone the LazyVim starter
RUN git clone https://github.com/LazyVim/starter ~/.config/nvim \
    && rm -rf ~/.config/nvim/.git

COPY lua/ /root/.config/nvim/lua/

# Initial plugin install
RUN nvim --headless \
  "+Lazy! sync" \
  +qa

CMD ["nvim"]
