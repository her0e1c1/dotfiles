import json
import os
import sys
from collections import defaultdict
from typing import Annotated, NamedTuple

import typer

from gcp_cli.commands.target import existing_target
from gcp_cli.compose import active_project, gcloud
from gcp_cli.fzf import pick
from gcp_cli.options import non_option
from gcp_cli.runner import fail
from gcp_cli.table import format_table, printable
from gcp_cli.target import read_target

app = typer.Typer(short_help="Review project IAM grants and troubleshoot access.")

REVIEW_ROLES = {
    "roles/owner": "Basic owner",
    "roles/editor": "Basic editor",
    "roles/resourcemanager.projectIamAdmin": "Project IAM admin",
    "roles/iam.securityAdmin": "Security admin",
    "roles/iam.serviceAccountAdmin": "Service account admin",
    "roles/iam.serviceAccountKeyAdmin": "Service account key admin",
    "roles/iam.serviceAccountTokenCreator": "SA impersonation",
    "roles/iam.serviceAccountOpenIdTokenCreator": "SA ID token creation",
    "roles/iam.workloadIdentityUser": "Workload identity",
    "roles/iam.serviceAccountUser": "SA actAs",
}


class Grant(NamedTuple):
    member: str
    role: str
    condition: str


def grants(project: str) -> set[Grant]:
    if not project or project.startswith("-"):
        fail("Invalid target project. Set GOOGLE_CLOUD_PROJECT with gcp target edit.")
    policy = gcloud.json(
        "projects", "get-iam-policy", project, "--format=json", "--quiet"
    )
    return {
        Grant(
            member,
            binding["role"],
            json.dumps(binding["condition"], sort_keys=True, ensure_ascii=False)
            if binding.get("condition")
            else "-",
        )
        for binding in policy.get("bindings", [])
        for member in binding["members"]
    }


def active_account() -> str:
    account = gcloud.output(
        "auth", "list", "--filter=status:ACTIVE", "--format=value(account)"
    ).strip()
    if not account:
        fail("No active gcloud account. Run gcp login or pass --member.")
    return account


ACCOUNT_TYPES = {"user", "serviceAccount"}
MEMBER_TYPES = ACCOUNT_TYPES | {"group"}


def members(policy: set[Grant], kinds: set[str]) -> dict[str, str]:
    emails = {}
    for grant in sorted(policy):
        kind, _, email = grant.member.partition(":")
        if kind in kinds and "@" in email:
            emails[email.lower()] = email
    return emails


def complete_member(ctx: typer.Context, incomplete: str) -> list[str]:
    if not os.getenv("GCP_TARGET"):
        return []
    kinds = ACCOUNT_TYPES if ctx.info_name == "check" else MEMBER_TYPES
    emails = members(grants(active_project()), kinds)
    return sorted(
        email for key, email in emails.items() if key.startswith(incomplete.lower())
    )


def resolve_member(
    project: str, query: str, policy: set[Grant], kinds: set[str]
) -> str:
    emails = members(policy, kinds)
    matches = sorted(email for key, email in emails.items() if query.lower() in key)
    if not matches:
        fail(f"No matching member in {project}. Run gcp iam list.", 1)
    if len(matches) == 1:
        return matches[0]
    if not sys.stdin.isatty() or not sys.stdout.isatty():
        fail(
            "Multiple matching members. Specify an email:\n"
            + "\n".join(map(printable, matches))
        )
    selected = pick(
        "Member",
        project,
        [(email, printable(email)) for email in matches],
        more=False,
        keep_order=False,
    )
    if selected is None:
        raise SystemExit(130)
    return selected


@app.command("list")
def list_members() -> None:
    """List all direct project members and their distinct role counts."""
    project = active_project()
    roles: dict[tuple[str, str], set[str]] = defaultdict(set)
    for grant in grants(project):
        kind, sep, name = grant.member.partition(":")
        if grant.member in {"allUsers", "allAuthenticatedUsers"}:
            kind, name = "public", grant.member
        elif not sep or name.startswith("//"):
            kind, name = "other", grant.member
        roles[kind, name].add(grant.role)
    rows = [("TYPE", "MEMBER", "ROLES")]
    rows.extend(
        (printable(kind), printable(name), str(len(values)))
        for (kind, name), values in sorted(roles.items())
    )
    print(f"Project  {printable(project)}\n")
    print(format_table(rows))
    print(f"\n{len(roles)} member{'s' if len(roles) != 1 else ''}")


@app.callback(invoke_without_command=True)
def iam(
    ctx: typer.Context,
    me: Annotated[
        bool, typer.Option("--me", help="Show roles for the active gcloud account.")
    ] = False,
    member: Annotated[
        str | None,
        typer.Option(
            parser=non_option,
            metavar="EMAIL_OR_TEXT",
            autocompletion=complete_member,
            help="Find a user, group or service account by email or substring.",
        ),
    ] = None,
) -> None:
    """List direct project roles and conditions with --me or --member.

    Run gcp iam list to see members. Partial names select a unique match or
    open fzf for multiple matches. Values containing @ are exact emails.
    Tab completes emails and Shift-Tab opens a picker in Bash.
    For inherited or group access, use gcp iam check with a permission.
    """
    if ctx.invoked_subcommand:
        if me or member:
            raise typer.BadParameter("Use --me or --member without a subcommand.")
        return
    if me == bool(member):
        raise typer.BadParameter("Choose either --me or --member EMAIL_OR_TEXT.")
    project = active_project()
    email = member or active_account()
    policy = grants(project)
    kinds = ACCOUNT_TYPES if me else MEMBER_TYPES
    if member and "@" not in member:
        email = resolve_member(project, member, policy, kinds)
    principals = {f"{kind}:{email}".lower() for kind in kinds}
    rows = [
        (printable(grant.role), printable(grant.condition))
        for grant in sorted(policy)
        if grant.member.lower() in principals
    ]
    print(f"Project  {printable(project)}\nAccount  {printable(email)}\n")
    print("Direct project roles (excludes inherited and indirect group access)")
    if rows:
        print(format_table([("ROLE", "CONDITION"), *rows]))
    else:
        print("No direct project roles found.")


type Row = tuple[str, str, str, str]


def show(header: Row, rows: list[Row], empty: str) -> None:
    if not rows:
        print(empty)
        return
    print(format_table([header, *(tuple(map(printable, row)) for row in rows)]))


@app.command()
def risks() -> None:
    """Review public and broad direct project grants and user-managed SA keys.

    Flags selected predefined roles, without evaluating conditions, custom role
    permissions or inherited access. Lists key metadata once per service account.
    """
    project = active_project()
    print(f"Project  {project}\n")
    rows: list[Row] = []
    for grant in sorted(grants(project)):
        if grant.member in {"allUsers", "allAuthenticatedUsers"}:
            rows.append(("Public access", *grant))
        if finding := REVIEW_ROLES.get(grant.role):
            rows.append((finding, *grant))
    accounts = gcloud.json(
        "iam",
        "service-accounts",
        "list",
        f"--project={project}",
        "--format=json(email)",
        "--quiet",
    )
    for email in sorted(account["email"] for account in accounts):
        keys = gcloud.json(
            "iam",
            "service-accounts",
            "keys",
            "list",
            f"--iam-account={email}",
            "--managed-by=user",
            f"--project={project}",
            "--format=json(name,disabled)",
            "--quiet",
        )
        for key in keys:
            label = "User-managed key" + (" (disabled)" if key.get("disabled") else "")
            rows.append(
                (label, f"serviceAccount:{email}", key["name"].split("/")[-1], "-")
            )
    show(
        ("FINDING", "MEMBER", "ROLE / KEY", "CONDITION"),
        rows,
        "No matching project grants or user-managed keys.",
    )


@app.command()
def diff(target: str) -> None:
    """Compare direct project IAM grants with another local target, including conditions."""
    other = read_target(existing_target(target)).project
    project = active_project()
    left = grants(project)
    right = grants(other)
    print(f"Comparing  {project} → {other}\n")
    rows = [(project, *grant) for grant in sorted(left - right)]
    rows.extend((other, *grant) for grant in sorted(right - left))
    show(
        ("ONLY IN", "MEMBER", "ROLE", "CONDITION"),
        rows,
        "No differences in direct project grants.",
    )


@app.command()
def check(
    permission: Annotated[str, typer.Argument(parser=non_option)],
    member: Annotated[
        str | None,
        typer.Option(
            parser=non_option,
            autocompletion=complete_member,
            metavar="EMAIL_OR_TEXT",
            help="User or service account email or substring. Defaults to the active gcloud account.",
        ),
    ] = None,
    resource: Annotated[
        str | None,
        typer.Option(
            parser=non_option,
            help="Full resource name (//SERVICE/PATH). Defaults to the target project.",
        ),
    ] = None,
) -> None:
    """Explain one permission with Policy Troubleshooter.

    Partial names search direct users and service accounts. Supply a full
    email for other accounts and --resource for a specific child resource.
    The command can succeed even when access is denied or unknown.
    """
    project = active_project()
    if resource is None:
        resource = f"//cloudresourcemanager.googleapis.com/projects/{project}"
    if not resource.startswith("//"):
        raise typer.BadParameter(
            "Use a full resource name starting with //.", param_hint="--resource"
        )
    if member is None:
        member = active_account()
    elif "@" not in member:
        member = resolve_member(project, member, grants(project), ACCOUNT_TYPES)
    gcloud.run(
        "policy-intelligence",
        "troubleshoot-policy",
        "iam",
        resource,
        f"--permission={permission}",
        f"--principal-email={member}",
        f"--project={project}",
        "--quiet",
    )
