import json
import os
import re
import shutil
import subprocess
import tempfile
from pathlib import Path


def git(*args):
    return subprocess.check_output(["git", *args], text=True)


def results(root, tests, go_tests, outcome):
    matched = set()
    if go_tests:
        run = subprocess.run(
            ["go", "test", "-count=1", "-json", "-run", "^(" + "|".join(go_tests) + ")$", "."],
            cwd=root / "my", stdout=subprocess.PIPE, text=True,
        )
        for line in run.stdout.splitlines():
            event = json.loads(line)
            if event.get("Test") in go_tests and event["Action"] == outcome:
                matched.add(event["Test"])
    if tests:
        subprocess.run(["./scripts/my-binary.sh", "build"], cwd=root, check=True)
    for path, names in tests.items():
        run = subprocess.run(
            ["bats", "--formatter", "tap", path], cwd=root, stdout=subprocess.PIPE, text=True,
        )
        status = "not ok" if outcome == "fail" else "ok"
        for line in run.stdout.splitlines():
            match = re.fullmatch(status + r" [0-9]+ (.+)", line)
            if match and match[1] in names:
                matched.add(f"{path}: {match[1]}")
    return matched


def main():
    tests = {}
    go_tests = set()
    paths = []
    for path in git("diff", "--name-only", "-z", "--diff-filter=AM", "HEAD^1", "HEAD").split("\0"):
        if not re.fullmatch(r"my/[\w-]+_test\.go|test/(my|shell|neovim|tig)/[\w-]+\.bats", path):
            continue
        if not Path(path).is_file() or Path(path).is_symlink():
            return
        paths.append(path)
        diff = git("diff", "-U0", "HEAD^1", "HEAD", "--", path)
        if path.endswith(".go"):
            go_tests.update(re.findall(r"^\+func (Test\w+)\(", diff, re.M))
        else:
            names = re.findall(r'^\+@test "([^"]+)"', diff, re.M)
            if names:
                tests[path] = names
    if not tests and not go_tests:
        return
    with tempfile.TemporaryDirectory() as directory:
        base = Path(directory) / "base"
        git("worktree", "add", "--quiet", "--detach", str(base), "HEAD^1")
        try:
            for path in paths:
                (base / path).parent.mkdir(parents=True, exist_ok=True)
                shutil.copyfile(path, base / path)
            failed = results(base, tests, go_tests, "fail")
        finally:
            git("worktree", "remove", "--force", str(base))
    if failed:
        proven = failed & results(Path.cwd(), tests, go_tests, "pass")
        if proven:
            print("Failed on the base and passed on the PR:", sorted(proven))
            with open(os.environ["GITHUB_OUTPUT"], "a") as output:
                print("proven=true", file=output)


if __name__ == "__main__":
    main()
