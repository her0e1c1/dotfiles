# Developing `my`

## Scope

- Simplify development tasks that recur across projects, including finding and resuming work, managing services, and cleaning up Git and Docker resources.
- Keep `my` independent of these dotfiles. Require external tools only for the features that use them.
- Leave personal shortcuts and environment-specific policies to users. `my` provides branch cleanup. Users choose which repositories to clean and when.

## Commands

- Extend an existing command when it handles the same target. In `my docker logs --here`, `logs` names the action and `--here` narrows its scope.
- Reuse verbs such as `cd`, `open`, and `copy`. Keep `list` read-only and noninteractive.
- Default to the common action or a picker. On cancellation, take no action.
- Accept `--` before names that match actions. `my branch -- list` switches to the branch named `list`.

## Removal

- Use `rm` for user-selected targets. When a rule selects targets, use `clean` if it preserves work and `purge` if it can discard work.
- Never default to removal. Before discarding work, show the targets and what could be lost. Ask for confirmation by default and stop if the target changes.
