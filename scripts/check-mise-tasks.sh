#!/usr/bin/env bash
set -euo pipefail

root=$(git rev-parse --show-toplevel)
cd "$root"
# mise refuses to read an untrusted config in a subdirectory.
export MISE_TRUSTED_CONFIG_PATHS=$PWD
# Skip the checks that actionlint skips in workflow scripts, for the same reasons, and the one for
# [ 0 ]. mise sets variables that the script never assigns. ShellCheck reads each script from
# stdin, so it cannot follow a file that the script sources. A Tera expression becomes the
# constant word 0.
excluded=SC1091,SC2043,SC2050,SC2153,SC2154,SC2157,SC2159,SC2194

dirs=$(git ls-files -- ':(glob)**/mise.toml' | sed 's/mise\.toml$//' | sort -u)
status=0
while IFS= read -r dir <&3; do
  # Hide the warnings about Windows cmd, which never runs these tasks.
  mise -C "./$dir" tasks validate --errors-only || status=1
  # Read into a variable first, so a mise failure, such as a TOML error, fails the check.
  tasks=$(mise -C "./$dir" tasks ls --json --hidden) || {
    status=1
    continue
  }
  # mise renders each inline script as a Tera template, then runs it with the interpreter its
  # shebang names, else the task's shell, else sh -o errexit. The check reads a plain {{ }}
  # expression as the word 0, which also passes as a number. Other Tera syntax can change the
  # lines of the script, so a script that has any is skipped. ShellCheck reads only sh, bash,
  # dash, and ksh. It applies a directive to the whole script only before the first command, so
  # set -e goes after the leading comments. The loop reads a pipe, so a jq failure also fails the
  # check.
  jq -j --arg dir "$PWD/$dir" '
    def interpreter: [splits("\\s+") | select(. != "") | split("/")[-1]]
      | if .[0] == "env" then map(select(test("^-|=") | not))[1] else .[0] end;
    .[] | select(.source | sub("[^/]*$"; "") == $dir)
    | .source as $source | .name as $name | .shell as $task_shell
    | .run[]? | strings | sub("^\\s+"; "") | select(test("\\{[%#]|\\{\\{-|-\\}\\}") | not)
    | gsub("\\{\\{[^{}]*\\}\\}"; "0") | select(test("\\{\\{") | not)
    | if startswith("#!") then [(.[2:] | split("\n")[0] | interpreter), .]
      elif $task_shell then [($task_shell | interpreter), .]
      else ["sh", sub("^(?<lead>(?:[ \\t]*(?:#[^\\n]*)?\\n)*)"; "\(.lead)set -e; ")] end
    | select(.[0] | IN("sh", "bash", "dash", "ksh"))
    | "\($source)\u0000\($name)\u0000\(.[0])\u0000\(.[1])\u0000"
  ' <<<"$tasks" | {
    failed=0
    while IFS= read -r -d '' source && IFS= read -r -d '' name && IFS= read -r -d '' shell &&
      IFS= read -r -d '' script; do
      if ! findings=$(shellcheck --shell="$shell" --exclude="$excluded" - <<<"$script"); then
        printf '%s: task %s\n%s\n' "${source#"$PWD"/}" "$name" "$findings" >&2
        failed=1
      fi
    done
    exit "$failed"
  } || status=1
done 3<<<"$dirs"
exit "$status"
