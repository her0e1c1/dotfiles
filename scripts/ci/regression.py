import json
import os
import re
import shutil
import subprocess
import tempfile
import xml.etree.ElementTree as ET
from collections import Counter
from pathlib import Path


def git(*args):
    return subprocess.check_output(["git", *args], text=True)


def results(root, tests, go_tests, outcome):
    matched = set()
    expected_exit = 1 if outcome == "fail" else 0
    if go_tests:
        run = subprocess.run(
            ["go", "test", "-count=1", "-json", "-run", "^(" + "|".join(go_tests) + ")$", "."],
            cwd=root / "my", stdout=subprocess.PIPE, text=True,
        )
        events = [json.loads(line) for line in run.stdout.splitlines()]
        if run.returncode not in (0, expected_exit) or not events or "Test" in events[-1]:
            return set()
        if run.returncode == expected_exit and events[-1]["Action"] == outcome:
            matched.update(e["Test"] for e in events if e.get("Test") in go_tests and e["Action"] == outcome)
    if tests:
        subprocess.run(["./scripts/my-binary.sh", "build"], cwd=root, check=True)
    for path, names in tests.items():
        run = subprocess.run(
            ["bats", "--formatter", "junit", path], cwd=root, stdout=subprocess.PIPE, text=True,
        )
        if run.returncode not in (0, expected_exit):
            return set()
        if run.returncode != expected_exit:
            continue
        for case in ET.fromstring(run.stdout).iter("testcase"):
            name = case.get("name")
            if name not in names or case.find("skipped") is not None or case.find("error") is not None:
                continue
            failure = case.findtext("failure")
            if outcome == "fail":
                if not failure or not failure.startswith("(in test file "):
                    continue
                if re.search(r"(status |got )12[67]\b", failure):
                    continue
            elif failure is not None:
                continue
            matched.add(f"{path}: {name}")
    return matched


def main():
    output_path = os.environ.pop("GITHUB_OUTPUT")
    tests = {}
    go_tests = set()
    paths = []
    stats = git("diff", "--no-renames", "--numstat", "-z", "HEAD^1", "HEAD")
    for stat in stats.split("\0")[:-1]:
        _, removed, path = stat.split("\t", 2)
        if not re.fullmatch(r"my/[\w-]+_test\.go|test/(my|shell|neovim)/[\w-]+\.bats", path):
            continue
        if removed != "0" or not Path(path).is_file() or Path(path).is_symlink():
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
    if tests:
        declarations = git("grep", "-h", "^@test ", "HEAD", "--", "test/*.bats")
        counts = Counter(re.findall(r'^@test "([^"]+)"', declarations, re.M))
        if any(counts[name] != 1 for added in tests.values() for name in added):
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
            with open(output_path, "a") as output:
                print("proven=true", file=output)


if __name__ == "__main__":
    main()
