#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/.config/my"
  cd -- "$HOME" || return
  book="$HOME/.config/my/snippets.json"
}

@test "my s NAME reuses saved picks and refreshes a dependent command every run" {
  cat >"$book" <<'JSON'
{
  "favorites": {
    "show": {"line": "echo {env} {app} {tag}", "values": {"env": "stg", "app": "web api"}}
  },
  "commands": {"echo": {"sources": {
    "env": "dev|stg",
    "app": "$(touch fetched | fzf)",
    "tag": "$(cat {app})"
  }}}
}
JSON
  echo 'v1; touch injected' >'web api'
  run -0 "$my" s show
  [[ $output == 'stg web api v1; touch injected' && ! -e injected ]]
  echo v2 >'web api'
  run -0 "$my" snippet show
  [[ $output == 'stg web api v2' && ! -e fetched ]]
  jq -e '.favorites.show.values == {"env":"stg","app":"web api"} and
    .commands.echo.recent == {"env":["stg"],"app":["web api"]}' "$book"
}

@test "my s shares rules and recent choices by command prefix while keeping each favorite's picks" {
  cat >"$book" <<'JSON'
{
  "favorites": {
    "api": {"line": "echo deploy {app}={tag}", "values": {"app": "api"}},
    "web": {"line": "echo deploy --dry-run {app}={tag}", "values": {"app": "web"}}
  },
  "commands": {"echo deploy": {"sources": {"tag": "$(cat {app})"}}}
}
JSON
  echo v1 >api
  echo v2 >web
  run -0 "$my" s api
  [[ $output == 'deploy api=v1' ]]
  run -0 "$my" s web
  [[ $output == 'deploy --dry-run web=v2' ]]
  run -0 "$my" s api
  [[ $output == 'deploy api=v1' ]]
  jq -e '.commands["echo deploy"].recent.app == ["api", "web"]' "$book"
}

@test "my s stops on a failed source pipeline without running the favorite or recording choices" {
  cat >"$book" <<'JSON'
{
  "favorites": {"run": {"line": "echo {app} {tag} >ran", "values": {"app": "api"}}},
  "commands": {"echo": {"sources": {"tag": "$(false | cat)"}}}
}
JSON
  cp "$book" before
  run -1 --separate-stderr "$my" s run
  [[ $stderr == *tag* && ! -e ran ]]
  cmp before "$book"
}

@test "my s rejects a dependency cycle before running any source or command" {
  cat >"$book" <<'JSON'
{
  "favorites": {"loop": {"line": "echo {a} >ran"}},
  "commands": {"echo": {"sources": {"a": "$(touch fetched; echo {b})", "b": "$(echo {a})"}}}
}
JSON
  run -1 --separate-stderr "$my" s loop
  [[ $stderr == *"circular reference"* && ! -e fetched && ! -e ran ]]
}

@test "my s rm defaults to cancel and removes only the named favorite on confirmation" {
  cat >"$book" <<'JSON'
{
  "favorites": {
    "east": {"line": "echo {region}", "values": {"region": "east"}},
    "west": {"line": "echo {region}", "values": {"region": "west"}}
  },
  "commands": {"echo": {"sources": {"region": "east|west"}}}
}
JSON
  cp "$book" before
  run -0 --separate-stderr "$my" s rm east <<<""
  [[ $stderr == *east* ]]
  cmp before "$book"
  run -0 "$my" s rm east <<<y
  jq -e '.favorites == {"west":{"line":"echo {region}","values":{"region":"west"}}} and
    .commands.echo.sources.region == "east|west"' "$book"
  run -1 "$my" s east
  [[ $output == *"unknown snippet"* ]]
}
