# Initialize the Homebrew PATH when a login shell starts on macOS.
[ -x /opt/homebrew/bin/brew ] && eval "$(/opt/homebrew/bin/brew shellenv bash)"
source ~/.bashrc
