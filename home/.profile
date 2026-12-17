# bash stops reading this file at a syntax error, so the last line never runs.
# Warn once at the first prompt when it did not, and stay silent otherwise.
__PROFILE_LOADED=0
__profile_check() {
  [ "$__PROFILE_LOADED" = 1 ] || echo "⚠️ .profile stopped before the end. Run: bash -n ~/.profile"
  PROMPT_COMMAND=${PROMPT_COMMAND//__profile_check;/}
  PROMPT_COMMAND=${PROMPT_COMMAND//__profile_check/}
}
# Preserve the hooks added by Terminal.app or other tools before this file is sourced.
PROMPT_COMMAND="__profile_check${PROMPT_COMMAND:+;$PROMPT_COMMAND}"

#==============================================================================
# ENVIRONMENT
#==============================================================================

# Core shell environment
export LANG=C.UTF-8
export LC_ALL=C.UTF-8
export LANGUAGE=C.UTF-8
export PAGER=less
export CLICOLOR=1
export LSCOLORS=DxGxcxdxCxegedabagacad
export FZF_DEFAULT_OPTS="--reverse --height 40%"

# A nested shell, such as one in tmux, reads this file again with the PATH it inherited, so each
# directory below is added only when PATH lacks it.

# Include user-installed CLI tools such as pipx shims.
[[ ":$PATH:" == *":$HOME/.local/bin:"* ]] || export PATH="$HOME/.local/bin:$PATH"

# Run Homebrew's GNU Make as `make` instead of the old one that macOS ships.
[[ ":$PATH:" == *":/opt/homebrew/opt/make/libexec/gnubin:"* ]] || export PATH="/opt/homebrew/opt/make/libexec/gnubin:$PATH"

# Editor configuration
if command -v nvim >/dev/null; then
  export EDITOR=nvim
else
  export EDITOR=vi
fi

# wslview (from wslu) opens URLs from WSL in the Windows default browser, so CLIs that read BROWSER,
# such as gh and xdg-open, can open pages. Debian WSL can lack it, so check that it is installed.
if command -v wslview >/dev/null; then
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

# Tool shims must come last so they win on PATH.
# brew shellenv prepends its paths on every run, so a nested shell that inherits HOMEBREW_PREFIX skips it.
[[ -n "$HOMEBREW_PREFIX" ]] || { command -v brew >/dev/null && eval "$(brew shellenv)"; }
# Required so that shells without `mise activate`, such as scripts and tmux popups, find the mise tools.
[[ ":$PATH:" == *":$HOME/.local/share/mise/shims:"* ]] || export PATH="$HOME/.local/share/mise/shims:$PATH"

#==============================================================================
# UTILITIES
#==============================================================================

# Basic utilities
debug() {
  set -x
  "$@"
  set +x
}
exists() { test -e "$(which "$1")"; }
watch_time() {
  local t=$1
  shift
  while true; do
    clear
    "$@"
    sleep "$t"
  done
}
watch() { watch_time 1 "$@"; }
color() { perl -E 'print qq/\x1b[38;5;${_}mC$_ / for 0..255; say'; }

# Path utilities
abspath() {
  if [ $# -eq 1 ]; then
    python3 -c "import os, sys; print(os.path.abspath(sys.argv[1]))" "$1"
  else
    echo "Usage: abspath <path>"
    return 1
  fi
}

make_rec() {
  if [ -f Makefile ]; then
    make -f Makefile "$@"
    return $?
  fi

  local search_dir=$(dirname "$(pwd)")
  while :; do
    local makefile="$search_dir/Makefile"
    if [ -f "$makefile" ]; then
      local make_dir=$(dirname "$makefile")
      local wrapper_file=$(mktemp "${TMPDIR:-/tmp}/make_rec.XXXXXX") || return 1
      printf 'include %s\n' "$makefile" >"$wrapper_file"
      make -I "$make_dir" -f "$wrapper_file" "$@"
      local status=$?
      rm -f "$wrapper_file"
      return $status
    fi

    if [ "$search_dir" = "/" ]; then
      break
    fi
    search_dir=$(dirname "$search_dir")
  done

  echo "make_rec: Makefile not found under $(pwd) or its parents" >&2
  return 1
}

# Color utilities
RED='\033[0;31m'
GREEN='\033[0;32m'
NOCOLOR='\033[0m'
red() { echo -e "${RED}$1${NOCOLOR}"; }
green() { echo -e "${GREEN}$1${NOCOLOR}"; }

# Number base conversion
d2h() { printf '%x\n' "$1"; }
h2d() {
  if [ "$#" -ne 1 ] || ! [[ "$1" =~ ^(0[xX])?[0-9A-Fa-f]+$ ]]; then
    echo "Usage: h2d HEX" >&2
    return 1
  fi
  local hex="$1"
  hex=${hex#0x}
  hex=${hex#0X}
  printf 'ibase=16; %s\n' "$(printf '%s' "$hex" | tr 'abcdef' 'ABCDEF')" | bc
}
esc() { perl -plE "s#'#'\\''# "; }

# perl instead of python3, which on macOS needs the Xcode Command Line Tools.
# The URL codec follows Python's urllib.parse quote_plus and unquote_plus.
urlencode() { perl -e '$_ = shift; s/([^A-Za-z0-9_.~ -])/sprintf "%%%02X", ord $1/ge; tr/ /+/; print "$_\n"' -- "$1"; }
urldecode() { perl -e '$_ = shift; tr/+/ /; s/%([0-9A-Fa-f]{2})/chr hex $1/ge; print "$_\n"' -- "$1"; }
# Print a Unix timestamp as a UTC date and time, with microseconds when it has a fraction.
timestamp() {
  perl -MPOSIX=floor,strftime -e '
    my $t = shift;
    my $s = floor $t;
    my $us = sprintf "%.0f", ($t - $s) * 1e6;
    ($s, $us) = ($s + 1, 0) if $us == 1e6;
    print strftime("%Y-%m-%d %H:%M:%S", gmtime $s), $us ? sprintf(".%06d", $us) : "", "\n";
  ' -- "$1"
}

# Use the platform clipboard command when available.
copy() {
  if exists pbcopy; then
    pbcopy "$@"
  elif exists clip.exe; then
    clip.exe "$@"
  else
    echo "copy: pbcopy or clip.exe not found" >&2
    return 1
  fi
}

#==============================================================================
# FILES AND DIRECTORIES
#==============================================================================

# GNU ls uses -G to hide the group column, unlike BSD ls.
ls_color() {
  if [[ "$OSTYPE" == linux* ]]; then
    command ls --color=auto "$@"
  else
    command ls -G "$@"
  fi
}

# Enhanced cd with ls and git status
cdls() {
  if [ $# -eq 0 ]; then
    \cd && ls_color
  elif [ "$1" = "-" ]; then
    \cd - >/dev/null || return
    ls_color
  else
    if [ -d "$1" ]; then
      \cd "$1" && ls_color
    else
      echo "NO DIR: $1"
      return 1
    fi
  fi
  if git status 2>/dev/null 1>/dev/null; then
    git status
  fi
  pwd
  exists direnv && _direnv_hook
  update_mydirs
}

# File extraction utility
extract() {
  case "$1" in
  *.tar.gz | *.tgz) tar xzvf "$1" ;;
  *.tar.xz) tar Jxvf "$1" ;;
  *.zip) unzip "$1" ;;
  *.lzh) lha e "$1" ;;
  *.tar.bz2 | *.tbz) tar xjvf "$1" ;;
  *.tar.Z) tar zxvf "$1" ;;
  *.gz) gzip -dk -- "$1" ;;
  *.bz2) bzip2 -dk -- "$1" ;;
  *.Z) uncompress "$1" ;;
  *.tar) tar xvf "$1" ;;
  *.arj) unarj "$1" ;;
  *)
    echo "Unknown archive format: $1" >&2
    return 1
    ;;
  esac
}

# Remove non-existent directories from ~/.mydirs
update_mydirs() {
  [ -f "$MYDIRS_HISTORY" ] || return
  perl -i -nlE 'say if -d' "$MYDIRS_HISTORY"
}

# File history management
update_files() {
  if [ $# -ne 2 ]; then
    echo 'Usage: update_files <filepath> <word>'
    echo 'Add <word> to the first line of <filepath>'
    return 1
  fi
  [ -f "$1" ] || touch "$1"
  # perl instead of python3: this runs on every prompt, and python3 startup took about 27ms.
  perl -e '
    my ($file, $word) = @ARGV;
    open my $in, "<", $file or die "$file: $!\n";
    my @others = grep { $_ ne "$word\n" } <$in>;
    open my $out, ">", $file or die "$file: $!\n";
    print $out "$word\n", @others;
  ' "$1" "$2"
}

open_file() {
  local file="$1"
  if ! [ -f "$file" ]; then
    echo "$file doesn't exist"
    return 1
  fi
  update_files "$RECENT_FILES" "$(abspath "$file")"
  if [ $# -eq 2 ]; then
    $EDITOR "$file" "+$2"
  else
    $EDITOR "$file"
  fi
}

#==============================================================================
# FZF
#==============================================================================

fzf_select_history() {
  local min_length="${1:-5}"
  local cmd
  cmd=$(history |
    perl -E 'say for reverse <>' |
    perl -plE 's#^\s*\d+\s*##' |
    perl -nlE "say if length \$_ >= $min_length" |
    perl -ne 'print unless $seen{$_}++' |
    # Start from the typed text and, like fzf's own Ctrl-r, rank recent commands first.
    fzf --prompt "$(pwd) > " --query "$READLINE_LINE" --scheme=history)
  [ -n "$cmd" ] || return
  # Put the selection on the prompt like fzf's own Ctrl-r binding, so it can
  # be edited and Enter records it in history.
  READLINE_LINE=$cmd
  READLINE_POINT=${#cmd}
}

fzf_select_docker_shell() {
  local name
  name=$(docker ps --format "{{.Names}}" | fzf --prompt "$(pwd) > ")
  if [ -n "$name" ]; then
    docker exec --detach-keys ctrl-q,q -it "$name" sh
  fi
}

fzf_select_recent_files() {
  if [ $# -gt 1 ] || [[ "${1-}" == [-+]* ]]; then
    "$EDITOR" "$@"
  elif [ $# -eq 1 ]; then
    [ -f "$1" ] || touch -- "$1" || return
    open_file "$1"
  else
    # The recent list does not exist until the first file is opened.
    cat "$RECENT_FILES" 2>/dev/null | perl -nlE 'say if -f' | fzf --prompt "$(pwd) > " | {
      read -r file
      if [ -f "$file" ]; then
        open_file "$file"
      fi
    }
  fi
}

fzf_find_word() {
  local w=""
  if [ $# -eq 0 ]; then
    read -p "Enter search word: " -r w
  else
    w="$1"
    shift
  fi
  local l
  l=$(grep -Inr "$w" . | fzf --prompt "$(pwd) > ")
  [ -z "$l" ] && return 1
  # grep format: filepath:line number: matching string
  local line file
  line=$(echo "$l" | perl -nlE 'say $1 if /:(\d+):/')
  file=$(echo "$l" | perl -nlE 'say $1 if /^(.*?):/')
  open_file "$file" "$line"
}

fzf_select_markdown() {
  local file
  # A path to an existing file opens as is; anything else is a search term.
  if [ $# -gt 0 ] && [ -f "$1" ]; then
    file=$1
  else
    # --select-1 opens a single match without the picker; --exit-0 does nothing when nothing matches.
    file=$(markdown_candidates "$@" | fzf --select-1 --exit-0 --prompt "$(pwd) > ") || return
  fi
  # Use glow's own pager. `glow --pager` uses $PAGER, and plain `less` shows the colors as raw escapes.
  # glow wraps at 80 columns unless told otherwise, so wrap at the terminal width.
  # `--` keeps a file name that starts with a hyphen from being read as an option.
  glow --tui --width "$(tput cols)" -- "$file"
}

# Markdown files whose path or contents match $1, or every Markdown file without $1.
markdown_candidates() {
  if [ $# -eq 0 ]; then
    rg --files --sort path --glob '*.md'
    return
  fi
  local names
  names=$(rg --files --glob '*.md' | rg --smart-case -e "$1")
  # The one file named after $1 is the file meant, so files that only mention $1 stay out of the picker.
  if [ -n "$names" ] && [[ $names != *$'\n'* ]]; then
    printf '%s\n' "$names"
    return
  fi
  {
    [ -n "$names" ] && printf '%s\n' "$names"
    rg --files-with-matches --smart-case --glob '*.md' -e "$1"
  } | sort -u
}

fzf_select_dir() {
  if [ ! -f "$MYDIRS_HISTORY" ]; then
    touch "$MYDIRS_HISTORY"
  fi
  if [ $# -eq 0 ]; then
    local d
    d=$(fzf --height 100% --prompt "$(pwd) > " <"$MYDIRS_HISTORY") || return
    if [ -d "$d" ]; then
      cdls "$d"
    else
      echo "Invalid directory: $d"
      return 1
    fi
  else
    cdls "$1"
  fi
}

#==============================================================================
# DOCKER
#==============================================================================

docker_purge() {
  read -p "Are you sure? [y]" -n 1 -r
  if [[ $REPLY =~ ^[Yy]$ ]]; then
    docker container prune -f
    docker volume prune -f
    docker system prune -f
    docker image prune -f
  fi
}

docker_remove_containers_safe() {
  docker container prune -f
}

docker_compose_down() {
  docker compose ls --quiet | xargs -I{} docker compose -p {} down -v
}

docker_remove_containers() {
  local containers
  containers=$(docker ps -aq)
  if [ -n "$containers" ]; then
    echo "$containers" | xargs docker rm -f
  else
    echo "No containers to remove"
  fi
}

docker_remove_networks() {
  local networks
  networks=$(docker network ls -q --filter type=custom)
  if [ -n "$networks" ]; then
    echo "$networks" | xargs docker network rm -f
  else
    echo "No custom networks to remove"
  fi
}

docker_remove_volumes() {
  local volumes
  volumes=$(docker volume ls -q)
  if [ -n "$volumes" ]; then
    echo "$volumes" | xargs docker volume rm -f
  else
    echo "No volumes to remove"
  fi
}

docker_remove_volume() {
  local volumes
  volumes=$(
    docker volume ls --format "{{.Name}}" | while read -r volume; do
      if [ -n "$volume" ] && ! docker ps -a --filter "volume=$volume" -q | grep -q .; then
        echo "$volume"
      fi
    done | fzf --height 100% --multi --prompt "$(pwd) > "
  )
  if [ -z "$volumes" ]; then
    echo "No volumes selected"
    return 1
  fi

  echo "$volumes" | xargs docker volume rm -f
}

docker_remove_all() {
  docker_remove_containers
  docker_remove_networks
  docker_remove_volumes
}

docker_remove_images() {
  docker image prune
}

traefik_start() {
  local port="${1:-8888}"
  if ! docker info >/dev/null 2>&1; then
    echo "You need to start docker first to start traefik"
    return 1
  fi
  docker network inspect traefik >/dev/null 2>&1 || {
    docker network create --driver bridge traefik || {
      echo "Failed to create traefik network"
      return 1
    }
  }
  local lockfile="/tmp/traefik_start.lock"
  if mkdir "$lockfile" >/dev/null 2>&1; then
    if ! docker ps -a --format "{{.Names}}" | grep -x traefik >/dev/null 2>&1; then
      echo "Start traefik at port $port ..."
      docker run -d --rm --name traefik \
        --network traefik \
        -v /var/run/docker.sock:/var/run/docker.sock \
        -p "127.0.0.1:$port":80 traefik:v3 \
        --api.insecure=true \
        --providers.docker=true \
        --providers.docker.network=traefik \
        --providers.docker.exposedbydefault=false \
        --entrypoints.web.address=:80
    fi
    rmdir "$lockfile"
  else
    echo "Cannot start traefik. Remove '$lockfile' directory manually"
    return 1
  fi
}

traefik_end() {
  docker rm --force traefik
  docker network rm -f traefik
}

#==============================================================================
# GIT
#==============================================================================

git_current_branch() {
  git rev-parse --abbrev-ref HEAD
}

git_repository_root() {
  git rev-parse --show-toplevel 2>/dev/null
}

git_current_repository() {
  basename "$(git_repository_root)"
}

git_to_branch_name() {
  echo "$1" | tr '[:upper:]' '[:lower:]' | tr ' /' '-'
}

git_submodule_update() {
  git submodule update --recursive --remote
}

git_submodule_reset() {
  local root
  root=$(git_repository_root) || return 1
  (
    cd "$root" || return 1
    git submodule update --init --recursive
    git submodule foreach --recursive 'git reset --hard'
  )
}

# Stale branches and worktrees go with their uncommitted changes and untracked files. This is
# deliberate. A week without commits marks the work as abandoned, so the function does not
# inspect worktrees before removing them (issue #28, PR #516).
git_delete_local_branches() {
  local weeks="1"
  local assume_yes=0
  local option

  OPTIND=1
  while getopts ":hyw:" option; do
    case "$option" in
    h)
      echo "Usage: git_delete_local_branches [-w N] [-y]"
      echo
      echo "Delete local branches whose last commit is at least N weeks old"
      echo "and which do not have an open GitHub pull request. The current"
      echo "branch and origin's default branch are kept. Without -y, matching"
      echo "branches are only listed. Remote-tracking branches are pruned first."
      echo "Linked worktrees with no branch (detached HEAD) whose commit is at"
      echo "least N weeks old match too. -y removes matching worktrees with any"
      echo "uncommitted changes and untracked files."
      echo
      echo "Options:"
      echo "  -h    Show this help"
      echo "  -w N  Match branches not updated for N weeks or more (default: 1)"
      echo "  -y    Force-delete every matching branch and worktree"
      return 0
      ;;
    y) assume_yes=1 ;;
    w) weeks="$OPTARG" ;;
    :)
      echo "git_delete_local_branches: -$OPTARG requires an argument" >&2
      return 2
      ;;
    \?)
      echo "git_delete_local_branches: unknown option: -$OPTARG" >&2
      echo "Run 'git_delete_local_branches -h' for help." >&2
      return 2
      ;;
    esac
  done
  shift $((OPTIND - 1))

  if [ $# -ne 0 ]; then
    echo "git_delete_local_branches: unexpected argument: $1" >&2
    return 2
  fi
  if ! [[ "$weeks" =~ ^[1-9][0-9]*$ ]]; then
    echo "git_delete_local_branches: -w N must be a positive integer" >&2
    return 2
  fi
  if ! git rev-parse --git-dir >/dev/null 2>&1; then
    echo "git_delete_local_branches: not inside a Git repository" >&2
    return 1
  fi
  # GitHub CLI is required to keep branches that still have an open PR.
  if ! command -v gh >/dev/null 2>&1; then
    echo "git_delete_local_branches: gh is required to check open pull requests" >&2
    return 1
  fi

  if ! git fetch --all --prune; then
    echo "git_delete_local_branches: failed to prune remote-tracking branches" >&2
    return 1
  fi
  if ! git worktree prune; then
    echo "git_delete_local_branches: failed to prune worktree information" >&2
    return 1
  fi

  local open_pr_branches
  if ! open_pr_branches=$(gh pr list --state open --limit 1000 \
    --json headRefName --jq '.[].headRefName'); then
    echo "git_delete_local_branches: failed to retrieve open pull requests" >&2
    return 1
  fi

  local default_branch
  if ! default_branch=$(git symbolic-ref --short refs/remotes/origin/HEAD); then
    echo "git_delete_local_branches: failed to find origin's default branch" >&2
    return 1
  fi
  default_branch=${default_branch#origin/}

  local current_branch
  current_branch=$(git branch --show-current)
  local cutoff=$(($(date +%s) - weeks * 7 * 24 * 60 * 60))
  local branch updated_at updated_date worktree_path
  local found=0 failed=0

  while IFS=$'\t' read -r branch updated_at updated_date worktree_path <&3; do
    [ -n "$branch" ] || continue
    [ "$branch" = "$current_branch" ] && continue
    [ "$branch" = "$default_branch" ] && continue
    [ "$updated_at" -le "$cutoff" ] || continue
    if printf '%s\n' "$open_pr_branches" | grep -Fqx -- "$branch"; then
      continue
    fi

    found=$((found + 1))
    if [ "$assume_yes" -eq 0 ]; then
      if [ -n "$worktree_path" ]; then
        printf '%s\t%s\tworktree: %s\n' "$branch" "$updated_date" "$worktree_path"
      else
        printf '%s\t%s\n' "$branch" "$updated_date"
      fi
      continue
    fi

    if [ -n "$worktree_path" ] && ! git worktree remove --force -- "$worktree_path"; then
      echo "git_delete_local_branches: failed to remove worktree: $worktree_path" >&2
      failed=1
      continue
    fi
    git branch -D -- "$branch" || failed=1
  done 3< <(git for-each-ref --sort=committerdate \
    --format='%(refname:short)%09%(committerdate:unix)%09%(committerdate:short)%09%(worktreepath)' \
    refs/heads/)

  # Worktrees with no branch never match above. The first entry is the main checkout, which stays.
  local commit
  while IFS=$'\t' read -r commit worktree_path <&3; do
    updated_at=$(git show -s --format=%ct "$commit") || {
      failed=1; continue
    }
    [ "$updated_at" -le "$cutoff" ] || continue

    found=$((found + 1))
    if [ "$assume_yes" -eq 0 ]; then
      printf '(detached)\t%s\tworktree: %s\n' "$(git show -s --format=%cs "$commit")" "$worktree_path"
      continue
    fi
    if ! git worktree remove --force -- "$worktree_path"; then
      echo "git_delete_local_branches: failed to remove worktree: $worktree_path" >&2
      failed=1
    fi
  done 3< <(git worktree list --porcelain | awk '
    /^worktree / { path = substr($0, 10); entries++ }
    /^HEAD / { head = $2 }
    /^detached$/ && entries > 1 { print head "\t" path }')

  if [ "$assume_yes" -eq 0 ]; then
    printf '%d local branch(es) or worktree(s) matched.\n' "$found"
  elif [ "$found" -eq 0 ]; then
    echo "No local branches or worktrees matched."
  fi
  return "$failed"
}

git_delete_remote_closed_branches() {
  local assume_yes=0
  if [ $# -eq 1 ] && [ "$1" = "-y" ]; then
    assume_yes=1
  elif [ $# -ne 0 ]; then
    echo "Usage: git_delete_remote_closed_branches [-y]" >&2
    return 2
  fi

  # GitHub CLI is required to find PRs created by the current user.
  local origin_repo closed_pr_heads open_pr_branches remote_refs
  origin_repo=$(gh repo view "$(git remote get-url origin)" \
    --json nameWithOwner --jq .nameWithOwner) || return 1
  # Each word is "<head commit>:<branch>" of a closed PR whose head is on origin.
  # Fork PRs are skipped, since only their branch name can match origin.
  closed_pr_heads=$(gh pr list --state closed --author @me --limit 1000 \
    --json headRefName,headRefOid,headRepository \
    --jq "[.[] | select(.headRepository.nameWithOwner == \"$origin_repo\")
      | \"\(.headRefOid):\(.headRefName)\"] | unique[]") || return 1
  open_pr_branches=$(gh pr list --state open --limit 1000 \
    --json headRefName --jq '.[].headRefName') || return 1
  remote_refs=$(git ls-remote --heads origin) || return 1

  local head sha branch reply
  for head in $closed_pr_heads; do
    sha=${head%%:*}
    branch=${head#*:}
    # A branch that moved after its PR closed holds newer work, so keep it.
    printf '%s\n' "$remote_refs" | grep -Fqx -- "$sha"$'\t'"refs/heads/$branch" || continue
    if printf '%s\n' "$open_pr_branches" | grep -Fqx -- "$branch"; then
      continue
    fi

    if [ "$assume_yes" -eq 1 ]; then
      reply=y
    else
      read -r -p "Delete remote branch 'origin/$branch'? [y/N] " reply
    fi
    if [[ "$reply" =~ ^[Yy]$ ]]; then
      # The lease refuses the delete if someone pushed to the branch since ls-remote.
      git push --force-with-lease="refs/heads/$branch:$sha" origin --delete "$branch"
    fi
  done
}

git_worktree() {
  local suffix=false
  local copy_local_config=false
  local OPTIND=1
  local opt

  while getopts ":sc" opt; do
    case "$opt" in
    s)
      suffix=true
      ;;
    c)
      copy_local_config=true
      ;;
    \? | :)
      echo "Usage: git_worktree [-s] [-c] <name>"
      return 1
      ;;
    esac
  done
  shift $((OPTIND - 1))

  if [ $# -ne 1 ]; then
    echo "Usage: git_worktree [-s] [-c] <name>"
    return 1
  fi

  local name="$1"
  local root=$(git_repository_root) || return 1
  local base=$(git_current_branch)
  # Nest under the main worktree so removing one linked worktree never deletes another.
  local main_root
  main_root=$(git worktree list --porcelain | sed -n '1s/^worktree //p')
  local worktree="${main_root}/.worktrees"
  mkdir -p "$worktree" || return 1

  local tmpdir="${worktree}/${name}"
  # A worktree directory holds a .git file, so reuse it instead of failing.
  if [ "$suffix" = false ] && [ -e "${tmpdir}/.git" ]; then
    cd "$tmpdir"
    return
  fi
  mkdir -p "$(dirname "$tmpdir")" || return 1
  if [ "$suffix" = true ]; then
    tmpdir=$(mktemp -d "${tmpdir}-XXX") || return 1
  fi

  local new_branch
  new_branch="${tmpdir#"${worktree}/"}"

  local branch_created_from_head=false
  if git show-ref --verify --quiet "refs/heads/${new_branch}"; then
    git worktree add "$tmpdir" "$new_branch"
  elif git show-ref --verify --quiet "refs/remotes/origin/${new_branch}"; then
    git worktree add --track -b "$new_branch" "$tmpdir" "refs/remotes/origin/${new_branch}"
  else
    git worktree add -b "$new_branch" "$tmpdir" HEAD && branch_created_from_head=true
  fi || {
    [ ! -d "$tmpdir" ] || rmdir "$tmpdir"
    return 1
  }

  if [ "$copy_local_config" = true ]; then
    # Carry local-only environment settings into new worktrees when requested.
    local local_config
    for local_config in .env mise.local.toml; do
      if [ -f "${root}/${local_config}" ] && [ ! -e "${tmpdir}/${local_config}" ]; then
        cp "${root}/${local_config}" "${tmpdir}/${local_config}" || return 1
      fi
    done
  fi

  if [ "$branch_created_from_head" = true ]; then
    git config "branch.${new_branch}.base" "$base"
  fi

  cd "$tmpdir"
}

git_worktree_purge() {
  if [ $# -ne 0 ]; then
    echo "Usage: git_worktree_purge"
    return 1
  fi

  local root
  root=$(git_repository_root) || return 1

  # The first entry is the main worktree, which Git refuses to remove.
  local worktree_paths=()
  local line seen_main=false

  while IFS= read -r line; do
    case "$line" in
    worktree\ *)
      local worktree_path="${line#worktree }"
      if [ "$seen_main" = false ]; then
        seen_main=true
      elif [ "$worktree_path" != "$root" ]; then
        worktree_paths+=("$worktree_path")
      fi
      ;;
    esac
  done < <(git worktree list --porcelain)

  if [ "${#worktree_paths[@]}" -eq 0 ]; then
    echo "No secondary worktrees to purge."
    return 0
  fi

  echo "Secondary worktrees to purge:"
  local i
  for i in "${!worktree_paths[@]}"; do
    echo "- ${worktree_paths[$i]}"
  done

  local reply
  read -p "Purge these worktrees? [y/N] " -r reply
  echo
  if [[ ! "$reply" =~ ^[Yy]$ ]]; then
    echo "Cancelled."
    return 1
  fi

  for i in "${!worktree_paths[@]}"; do
    git worktree remove --force "${worktree_paths[$i]}" || return 1
  done
}

#==============================================================================
# NETWORK AND SERVERS
#==============================================================================

port_kill() {
  local port="$1" pids
  pids=$(lsof -t -iTCP:"$port" -sTCP:LISTEN)
  if [ -z "$pids" ]; then
    echo "port_kill: nothing listens on TCP port $port" >&2
    return 1
  fi
  echo "$pids" | xargs kill -9
}

port_used() {
  lsof -i -P -n | grep LISTEN
}

ip_global() {
  curl http://wtfismyip.com/text
}

ip_info() {
  curl "ipinfo.io/$1"
}

mac_socks5() {
  if [ $# -eq 0 ]; then
    echo 'Usage: mac_socks5 <ssh_name> [port] [device_name]'
    echo 'ssh_name: proxy server specified in ~/.ssh/config'
    return 1
  fi
  local target="$1"
  local port="${2:-9999}"
  local name="${3:-Wi-Fi}"

  if [ -z "$(networksetup -listnetworkserviceorder | grep "$name")" ]; then
    echo "Cannot find $name from networksetup"
    return 1
  fi

  echo "(SOCKS5) ssh $target -vND localhost:$port on $name"
  (
    # Ctrl-C stops ssh but not this subshell, so the proxy is still turned off. Bash would
    # otherwise abort the function when ssh dies from SIGINT.
    trap : INT
    sudo networksetup -setsocksfirewallproxy "$name" localhost "$port" || exit
    ssh "$target" -vND "localhost:$port"
    status=$?
    sudo networksetup -setsocksfirewallproxystate "$name" off
    echo "DONE"
    exit "$status"
  )
}

serve_html() {
  local cwd="${1:-.}"
  local port="${2:-8121}"
  (
    cd "$cwd" || exit
    python3 -m http.server --bind 127.0.0.1 "$port"
  )
}

serve_swagger_ui() {
  local yaml_file="$1"
  local port="${2:-8080}"
  docker run --rm -p "127.0.0.1:$port":8080 \
    -e SWAGGER_JSON="/app/$yaml_file" \
    -v "$(pwd)":/app \
    swaggerapi/swagger-ui
}

serve_redocly() {
  local yaml_file="$1"
  local port="${2:-8080}"
  # The image serves /usr/share/nginx/html and loads the spec from SPEC_URL, not from a command argument.
  docker run --rm -p "127.0.0.1:$port":80 \
    -v "$(pwd)":/usr/share/nginx/html/spec:ro \
    -e SPEC_URL="spec/$yaml_file" \
    redocly/redoc
}

kubectl_kustomize() {
  local cwd="${1:-.}"
  kubectl kustomize --enable-helm "$cwd" | kubectl apply -f -
}

#==============================================================================
# DEV TOOLS
#==============================================================================

open_vscode() {
  local a="${1:-.}"
  VSCODE_CWD="$PWD" open -n -b "com.microsoft.VSCode" --args "$a"
}

# The latest-tag images below run offline, so a compromised release cannot send files out.
check_spell() {
  local target=${1:-.}
  # The read-only mount keeps it from changing files.
  docker run --rm --network none \
    -v "$(pwd)":/workspace:ro \
    -w /workspace \
    ghcr.io/streetsidesoftware/cspell:latest \
    cspell check --no-progress --no-summary --gitignore "$target"
}

gen_mermaid_svg() {
  local args=("-i" "/data/$1")
  [ -n "$2" ] && args+=("-o" "/data/$2")
  docker run --rm --network none -u "$(id -u):$(id -g)" -v "$(pwd)":/data minlag/mermaid-cli "${args[@]}"
}

_replace_help() {
  cat <<'EOF'
Usage: replace [-y] FILE_PATTERN PERL_SUBSTITUTION...

Show a diff of PERL_SUBSTITUTIONs applied to every file whose path matches
FILE_PATTERN (an extended regex). Files come from `rg --files`, so ignored,
hidden, and .git files are skipped. Substitutions run in order on each line.

Options:
  -y  Apply the changes in place instead of only previewing them
  -h  Show this help

Examples:
  replace '\.py$' 's/foo/bar/g'
  replace -y '^src/.*\.ts$' 's/oldName/newName/g' 's/OldType/NewType/g'
EOF
}

replace() {
  local y=false OPT OPTIND=1
  if [ $# -eq 0 ]; then
    _replace_help
    return
  fi
  while getopts hy OPT; do
    case $OPT in
    y) y=true ;;
    h)
      _replace_help
      return
      ;;
    *)
      _replace_help >&2
      return 1
      ;;
    esac
  done
  shift $((OPTIND - 1))

  if [ $# -lt 2 ]; then
    _replace_help >&2
    return 1
  fi

  local pattern="$1" program f changed=0
  shift
  program=$(printf '%s;\n' "$@")
  # rg --files honors .gitignore and skips .git, so -y never rewrites dependencies or repository internals.
  while IFS= read -r -d '' f; do
    [[ $f =~ $pattern ]] || continue
    perl -pE "$program" "$f" | diff -u --label "a/$f" --label "b/$f" "$f" - && continue
    changed=$((changed + 1))
    $y && perl -i -pE "$program" "$f"
  done < <(rg --files --null)
  if $y; then
    echo "replace: changed $changed file(s)" >&2
  else
    echo "replace: $changed file(s) would change; rerun with -y to apply" >&2
  fi
}

nvim_end() {
  read -p "Remove nvim volumes (nvim-cache, nvim-state)? [y/N] " -n 1 -r
  echo
  if [[ $REPLY =~ ^[Yy]$ ]]; then
    docker volume rm nvim-cache nvim-state 2>/dev/null && echo "✅ Removed nvim volumes" || echo "⚠️ Volumes not found or already removed"
  else
    echo "Cancelled"
  fi
}

tmux_new() {
  tmux_attach_or_switch_session() {
    local session_name="$1"

    if [ -n "${TMUX:-}" ]; then
      tmux switch-client -t "=$session_name"
    else
      tmux attach-session -t "=$session_name"
    fi
  }

  if [ $# -eq 0 ]; then
    local sessions
    local session_name

    sessions=$(tmux list-sessions -F "#{session_name}" 2>/dev/null)
    if [ -z "$sessions" ]; then
      tmux new-session -s main
      return
    fi

    session_name=$(printf '%s\n' "$sessions" | fzf --select-1 --prompt "$(pwd) > tmux > ")
    [ -n "$session_name" ] || return 1

    tmux_attach_or_switch_session "$session_name"
    return
  fi

  local session_name="$1"

  if tmux has-session -t "=$session_name" 2>/dev/null; then
    tmux_attach_or_switch_session "$session_name"
    return
  fi

  if [ -n "${TMUX:-}" ]; then
    tmux new-session -d -s "$session_name" && tmux switch-client -t "=$session_name"
  else
    tmux new-session -s "$session_name"
  fi
}

#==============================================================================
# AI CLIS
#==============================================================================

# Fusion routes between models; --fusion-tier sets its effort. Permission mode
# (assisted) lives in ~/.copilot/settings.json because --assisted-approval is non-interactive only.
copilot() {
  command copilot --model fusion --fusion-tier high "$@"
}

codex_model() {
  local model="$1"
  local effort="medium"

  shift
  case "${1-}" in
  "")
    ;;
  minimal | low | medium | high | xhigh)
    effort="$1"
    shift
    ;;
  --)
    shift
    ;;
  *)
    echo "Invalid Codex reasoning effort: $1 (available: minimal, low, medium, high, xhigh)" >&2
    return 2
    ;;
  esac

  command codex --model "$model" \
    --config "model_reasoning_effort=\"$effort\"" \
    "$@"
}

codex56() {
  codex_model "gpt-5.6" "$@"
}

codex55() {
  codex_model "gpt-5.5" "$@"
}

codex54() {
  codex_model "gpt-5.4" "$@"
}

codex53() {
  codex_model "gpt-5.3-codex" "$@"
}

codex52() {
  codex_model "gpt-5.2-codex" "$@"
}

codex51() {
  codex_model "gpt-5.1-codex" "$@"
}

codex51mini() {
  codex_model "gpt-5.1-codex-mini" "$@"
}

codexsol() {
  command codex --profile sol "$@"
}

codexterra() {
  command codex --profile terra "$@"
}

codexluna() {
  command codex --profile luna "$@"
}

#==============================================================================
# INTERACTIVE SHELL
#==============================================================================

if [[ $- == *i* ]]; then
  # Aliases override commands like cd, ls and vim, so scripts that source this file must not get them.
  # Editor aliases
  alias vim='fzf_select_recent_files'
  alias n=nvim

  # Basic command aliases
  alias m='mise run'
  alias mi='mise'
  alias mk='make'
  alias g="git"
  alias ll='ls_color -alF'
  alias ls='ls_color -aCF'
  alias sl=ls
  alias l=ls
  alias r="stty sane"

  # Kubernetes aliases
  alias k="kubectl"
  alias ka="kubectl apply -f"
  alias kk="kubectl_kustomize"

  # Docker aliases
  alias d="docker"
  alias dc="docker compose"
  alias dcr="docker compose run --remove-orphans --rm"
  alias dcd="docker compose down --remove-orphans --volumes"
  alias dcu="docker compose up"
  alias dcw="docker compose up --remove-orphans --force-recreate --watch watch"

  # Project-specific aliases
  alias t="tmux_new"
  alias vs="open_vscode"

  # Utility aliases
  alias f="fzf_find_word"
  alias md="fzf_select_markdown"
  alias cd="fzf_select_dir"
  alias codex='codexterra'

  # Share history across sessions on every prompt.
  export HISTCONTROL=ignoreboth:erasedups
  export HISTIGNORE="fg*:bg*:history:cd*:rm*"
  export HISTSIZE=100000

  shopt -u histappend

  share_history() {
    history -a
    history -c
    history -r
  }

  mise_prompt_status() {
    if ! command -v mise >/dev/null 2>&1; then
      echo ""
      return
    fi

    if [ "${MISE_PROMPT_STATUS_PWD:-}" = "$PWD" ]; then
      echo "${MISE_PROMPT_STATUS:-}"
      return
    fi

    MISE_PROMPT_STATUS_PWD="$PWD"
    local mise_config
    mise_config=$(mise config ls --no-header 2>/dev/null | awk 'END {print $1}')
    if [ -n "$mise_config" ]; then
      MISE_PROMPT_STATUS="$(green "[$mise_config]")"
    else
      MISE_PROMPT_STATUS=""
    fi
    echo "$MISE_PROMPT_STATUS"
  }

  # Tell every open shell when ~/dotfiles is behind origin/master, until it is updated.
  dotfiles_prompt_status() {
    local repo="$HOME/dotfiles" behind
    [ -d "$repo/.git" ] || return 0

    # Fetch at most once an hour. Git touches FETCH_HEAD even when a fetch fails, so being offline
    # does not retry on every prompt.
    if [ -z "$(find "$repo/.git/FETCH_HEAD" -mmin -60 2>/dev/null)" ]; then
      (GIT_TERMINAL_PROMPT=0 git -C "$repo" fetch --quiet origin master </dev/null >/dev/null 2>&1 &)
    fi

    behind=$(git -C "$repo" rev-list --count HEAD..origin/master 2>/dev/null)
    if [ "${behind:-0}" -gt 0 ]; then
      red "[dotfiles: $behind behind, run: mise -C ~/dotfiles run sync]"
    fi
  }

  bash_post_command_hook() {
    update_files "$MYDIRS_HISTORY" "$(pwd)"
    local branch=""
    local origin=""
    if git status 2>/dev/null 1>/dev/null; then
      branch=$(green "$(git_current_branch)")
      origin=$(git config --get remote.origin.url)
    fi
    local mise_status
    mise_status=$(mise_prompt_status)
    [ -n "$mise_status" ] && mise_status=" $mise_status"
    local dotfiles_status
    dotfiles_status=$(dotfiles_prompt_status)
    [ -n "$dotfiles_status" ] && dotfiles_status=" $dotfiles_status"
    export PS1="\u@\w [$branch:$origin]$mise_status$dotfiles_status\n[\H]$ "
    share_history
  }
  PROMPT_COMMAND="bash_post_command_hook;$PROMPT_COMMAND"

  # mise and direnv append to PROMPT_COMMAND, so activate them after it is set.
  command -v mise >/dev/null && eval "$(mise activate bash)"
  command -v direnv >/dev/null && eval "$(direnv hook bash)"

  bind -x '"\ew": fzf_select_docker_shell'
  bind -x '"\eo": fzf_select_recent_files'
  # Do not use bind -x here: cd works, but the displayed PS1 stays on the old directory.
  # Run as a normal command so PROMPT_COMMAND refreshes PS1 after cd.
  # Save the current line in the kill ring with a trailing space, so an empty line is saved too.
  # Execute the command after a space, which keeps it out of history, then yank the input and remove that space.
  bind '"\ed": "\C-e \C-a\C-k fzf_select_dir\n\C-y\C-h"'
  bind '"\eg": "\C-e \C-a\C-k cdls ..\n\C-y\C-h"'
  bind -x '"\es": tmux_new'
  bind -x '"\C-r": fzf_select_history'
  bind '"\C-xr": reverse-search-history'
  bind '"\ei": edit-and-execute-command'

  # --global alone skips the include file that holds the identity.
  if ! git config --global --includes user.name >/dev/null; then
    echo "⚠️ Warning: no Git user name. Set GIT_USER_NAME in ~/dotfiles/.env and run mise run sync."
  fi
fi

__PROFILE_LOADED=1
