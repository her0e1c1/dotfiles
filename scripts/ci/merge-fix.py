import json
import os
import re
import subprocess
import sys
from pathlib import Path

REPO = os.environ["GITHUB_REPOSITORY"]
BASE = os.environ["GITHUB_SHA"]
HEAD = os.environ["PR_HEAD"]
TRIGGER = json.loads(Path(os.environ["GITHUB_EVENT_PATH"]).read_text())["workflow_run"]

TEST = re.compile(r"my/[\w-]+_test\.go|test/(?:my|shell|neovim)/[\w-]+\.bats")
RISK = re.compile(
    r"\b(?:sudo|doas|rm|rmdir|chmod|chown|setfacl|ssh|scp|eval|curl|wget|kill)\b|"
    r"unlink|remove|delete|purge|gcloud|kubectl|gcp|auth|login|password|token|secret|"
    r"credential|api[_-]?key|private[_-]?key|git\s+(?:clean|reset|push|branch\s+-d)\b", re.I
)


def run(*args):
    return subprocess.check_output(args).decode()


def api(path, *args):
    return json.loads(run("gh", "api", "-H", "X-GitHub-Api-Version: 2026-03-10", path, *args))


def skip(reason):
    print("No automatic merge:", reason)
    sys.exit(0)


def candidate():
    prs = json.loads(run(
        "gh", "pr", "list", "--repo", REPO, "--base", "master", "--head=" + TRIGGER["head_branch"],
        "--json", "number,title,state,isDraft,author,isCrossRepository,baseRefName,baseRefOid,headRefOid,"
        "mergeStateStatus,labels,reviewDecision,latestReviews,reviewRequests",
    ))
    if len(prs) != 1:
        skip("expected one open PR for this branch")
    pr = prs[0]
    if not re.match(r"^fix(?:\([^)]+\))?:\s+\S", pr["title"], re.I):
        skip("only non-breaking fix PRs qualify")
    if not (
        pr["state"] == "OPEN" and pr["isDraft"] is False
        and pr["author"]["login"] == REPO.split("/")[0]
        and pr["isCrossRepository"] is False and pr["baseRefName"] == "master"
        and pr["baseRefOid"] == BASE and pr["headRefOid"] == HEAD
        and pr["mergeStateStatus"] == "CLEAN" and not pr["reviewRequests"]
        and pr["reviewDecision"] in (None, "", "APPROVED")
        and all(r["state"] != "CHANGES_REQUESTED" for r in pr["latestReviews"])
        and all(label["name"].lower() != "do-not-merge" for label in pr["labels"])
    ):
        skip("the PR is not ready or its base or head changed")
    return int(pr["number"])


def check_ci(number):
    checks = api(f"repos/{REPO}/commits/{HEAD}/check-runs?per_page=100")
    if checks["total_count"] != len(checks["check_runs"]):
        skip("incomplete check list")
    required = json.loads(Path(__file__).with_name("required-checks.json").read_text())
    names = {check["context"] for check in required} | {"pr-artifacts", "fix", "regression"}
    jobs = {job["name"]: job for job in sorted(checks["check_runs"], key=lambda job: job["id"])
            if job["name"] in names}
    for name in names:
        job = jobs.get(name)
        if not (job and job["app"]["slug"] == "github-actions"
                and job["status"] == "completed" and job["conclusion"] == "success"):
            skip(f"{name} has not succeeded on GitHub Actions")
        if not any(pr["number"] == number and pr["base"]["sha"] == BASE and pr["head"]["sha"] == HEAD
                   for pr in job["pull_requests"]):
            skip(f"{name} did not run for this PR, base and head")
    if jobs["check"]["check_suite"]["id"] != jobs["regression"]["check_suite"]["id"]:
        skip("regression proof must come from the successful CI run")
    last = max(jobs.values(), key=lambda job: (job["completed_at"], job["id"]))
    if last["check_suite"]["id"] != TRIGGER["check_suite_id"]:
        skip("only the workflow finishing the last passing check can merge")


def related_test(source, test):
    if re.fullmatch(r"my/[\w-]+\.go", source):
        if re.match(r"my/(?:branch|docker|env|history|port|proxy|storage|worktree)", source):
            return False
        name = Path(source).stem
        return test in {f"my/{name}_test.go", f"test/my/{name}.bats"}
    if source == "my/init.bash":
        return test.startswith("test/my/")
    if source in {"home/.bashrc", "home/.config/shell/profile", "home/.config/shell/completion.sh"}:
        return test.startswith("test/shell/")
    return bool(re.fullmatch(r"neovim/nvim/[\w/-]+\.lua", source) and test.startswith("test/neovim/"))


def check_changes():
    diff = ["git", "diff", "--no-ext-diff", "--no-textconv", "--no-renames", f"{BASE}...{HEAD}"]
    raw = run(*diff, "--raw", "-z", "--").rstrip("\0").split("\0")
    sources = []
    tests = []
    for meta, path in zip(raw[::2], raw[1::2]):
        old, new, _, _, status = meta[1:].split()
        if TEST.fullmatch(path) and (old, new, status) in {
            ("000000", "100644", "A"), ("100644", "100644", "M")
        }:
            tests.append(path)
        elif (old, new, status) == ("100644", "100644", "M"):
            sources.append(path)
        else:
            skip("only regular test files may be added and no files may be removed or renamed")
    if len(sources) != 1 or not tests or not all(related_test(sources[0], test) for test in tests):
        skip("expected one eligible implementation file and its regression tests")
    additions = run(*diff, "-U0", "--diff-filter=M", "--", *tests)
    for first in re.findall(r"^@@ .*\n(?:\+\n)*(.+)", additions, re.M):
        if not first.startswith(('+@test "', "+func Test")):
            skip("changes to existing test files must only add new tests")
    patch = run(*diff, "-U0", "--")
    if "Binary files " in patch or any(
        RISK.search(line) for line in patch.splitlines() if line.startswith(("+", "-"))
    ):
        skip("binary or sensitive change")


def check_artifacts(pull):
    artifacts = api(f"{pull}/artifacts?commit_oid={HEAD}&per_page=100")
    current = {a["name"] for a in artifacts if a["type"] == "embedded_html" and a["commit_oid"] == HEAD}
    if not {"Background", "Overview", "Before and after", "Verification"} <= current:
        skip("the four PR artifacts must describe the tested commit")


if __name__ == "__main__":
    if not all(re.fullmatch("[0-9a-f]{40}", sha) for sha in (HEAD, BASE)):
        sys.exit("Invalid commit ID")
    number = candidate()
    pull = f"repos/{REPO}/pulls/{number}"
    identity = f"{pull}@{HEAD}"
    check_ci(number)
    check_artifacts(pull)
    if sys.argv[1:] == ["inspect"]:
        check_changes()
        with open(os.environ["GITHUB_OUTPUT"], "a") as output:
            print(f"candidate={identity}", file=output)
    elif sys.argv[1:] == ["merge"]:
        if os.environ["CANDIDATE"] != identity:
            sys.exit("The candidate PR or commit changed")
        result = api(f"{pull}/merge", "--method", "PUT", "-f", "merge_method=squash", "-f", f"sha={HEAD}")
        if result["merged"] is not True:
            sys.exit("GitHub declined the merge")
    else:
        sys.exit("Usage: merge-fix.py inspect|merge")
