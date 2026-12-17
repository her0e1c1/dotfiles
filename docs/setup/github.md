# GitHub repository settings

`mise run ci-setup` runs [`scripts/ci/setup.sh`](../../scripts/ci/setup.sh), which applies the settings below to the repository of the current checkout. The script is the source of truth. Update this page when you change the script.

## Requirements

- A `gh` login with admin access to the repository.
- `ssh-keygen`, when the script creates the deploy key.

The script is safe to rerun.

## Branch rules

The rulesets apply to the default branch. The script replaces a ruleset that has the same name.

| Setting                                    | Value                                                                   |
| ------------------------------------------ | ----------------------------------------------------------------------- |
| Ruleset `required-checks`                  | Requires the status checks `check`, `load-modules`, and `wsl`           |
| `required-checks` bypass                   | The repository admin role can always bypass it and push directly        |
| Ruleset `protect-default-branch`           | Blocks deletion and force-pushes, and requires linear history           |
| `protect-default-branch` bypass            | None, so the admin and the auto-fix deploy key are also blocked         |
| Branch protection: conversation resolution | Every review thread must be resolved before merge, for admins too       |
| Branch protection: other rules             | Off. Status checks stay in the ruleset, and pull requests stay optional |

## Merging

| Setting                      | Value                                                |
| ---------------------------- | ---------------------------------------------------- |
| Merge methods                | Squash only. Merge commits and rebase merges are off |
| Squash commit title and body | The pull request title and body                      |
| Auto-merge                   | Allowed                                              |
| Merged branches              | Deleted automatically                                |
| Update branch button         | Shown on pull requests                               |
| Wiki and Projects            | Off                                                  |

## GitHub Actions

| Setting                         | Value                                                                        |
| ------------------------------- | ---------------------------------------------------------------------------- |
| Actions                         | Enabled for all actions, and each action must be pinned to a full commit SHA |
| Default `GITHUB_TOKEN`          | Read-only. A workflow asks for more in its `permissions` block               |
| Pull requests from Actions      | Allowed, so the `mise.lock` workflow can open its pull request               |
| Fork pull request workflow runs | Wait for approval for every external contributor                             |

## Security

| Setting                         | Value   |
| ------------------------------- | ------- |
| Dependabot alerts               | Enabled |
| Dependabot security updates     | Enabled |
| Private vulnerability reporting | Enabled |
| Secret scanning                 | Enabled |
| Secret scanning push protection | Enabled |

## Auto-fix deploy key

The `Auto-fix` and `mise.lock` workflows push with an SSH deploy key, because a push made with `GITHUB_TOKEN` starts no workflows and would leave the required checks unrun.

| Item           | Value                                  |
| -------------- | -------------------------------------- |
| Deploy key     | `auto-fix`, with write access          |
| Actions secret | `AUTO_FIX_DEPLOY_KEY`, the private key |

The script skips this step when both exist. Otherwise it deletes any `auto-fix` deploy key, generates a new ed25519 key pair, adds the public key, and sets the secret to the private key. GitHub never returns the private key, so half a pair cannot be repaired.
