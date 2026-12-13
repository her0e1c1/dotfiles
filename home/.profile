# shellcheck shell=sh
# Environment for every login shell, sh included, and for every Bash through ~/.bashrc. Keep this file
# POSIX sh: functions, aliases, and other Bash-only settings belong in ~/.bashrc.

# Core shell environment
export LANG=C.UTF-8
export LC_ALL=C.UTF-8
export LANGUAGE=C.UTF-8
export PAGER=less
export CLICOLOR=1
export LSCOLORS=DxGxcxdxCxegedabagacad
export FZF_DEFAULT_OPTS="--reverse --height 40%"

# A nested shell, such as one in tmux, inherits PATH and reads this file again. Skip a directory that
# PATH already has, so that PATH does not grow and keeps the order the outer shell set.
__path_prepend() {
  case ":$PATH:" in
  *":$1:"*) ;;
  *) PATH="$1:$PATH" ;;
  esac
}

# Include user-installed CLI tools such as pipx shims.
__path_prepend "$HOME/.local/bin"

# Run Homebrew's GNU Make as `make` instead of the old one that macOS ships.
__path_prepend /opt/homebrew/opt/make/libexec/gnubin

# WSL sets WSL_DISTRO_NAME. wslview (from wslu) opens URLs in the Windows default browser,
# so CLIs that read BROWSER, such as gh and xdg-open, can open pages from WSL.
if [ -n "${WSL_DISTRO_NAME-}" ]; then
  export BROWSER=wslview
fi

# Custom environment variables
export MYDIRS_HISTORY=~/.mydirs
export RECENT_FILES=~/.recent_files

# Supply chain guard: npm skips package versions published less than this many days ago.
export NPM_CONFIG_MIN_RELEASE_AGE=7
# npm runs no install scripts, so a compromised dependency cannot run code at install.
# This also skips the pre and post scripts around `npm run`.
export NPM_CONFIG_IGNORE_SCRIPTS=true
# uv skips package files uploaded within this window.
export UV_EXCLUDE_NEWER="7 days"

# Tool shims must come last so they win on PATH. brew shellenv exports HOMEBREW_PREFIX, so a nested
# shell, which already has Homebrew on PATH, skips it.
if [ -z "${HOMEBREW_PREFIX-}" ] && command -v brew >/dev/null; then
  eval "$(brew shellenv)"
fi
# Required so that shells without `mise activate`, such as scripts and tmux popups, find the mise tools.
__path_prepend "$HOME/.local/share/mise/shims"

export PATH
unset -f __path_prepend

# On macOS with NEOVIM_IMAGE=on, nvim is the Docker launcher that the neovim sync step links into
# ~/.local/bin. WSL installs Neovim with apt.
if command -v nvim >/dev/null; then
  export EDITOR=nvim
else
  export EDITOR=vi
fi
