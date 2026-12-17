# dotfiles repository instructions

- For requested repository changes, commit and push your work branch and open a pull request.
  - Attach three [PR artifacts](https://docs.github.com/en/pull-requests/reference/pull-request-artifacts) to every pull request, so a reviewer can see what changed and how it was verified before reading the diff. Bot pull requests are exempt.
    - `Overview`: a diagram of what the change touches and how the parts connect.
    - `Before and after`: the old and the new behavior, output, or text side by side.
    - `Verification`: the commands you ran, their real output, and what each one proves.
  - Write each artifact as a standalone HTML page with its own styling: headings, tables, inline SVG diagrams, and highlighted code. Plain text pasted into HTML does not count.
  - Publish them with `gh extension install github/gh-pr-artifact`, then `gh pr-artifact publish <PR URL> overview.html#Overview 'before-after.html#Before and after' verification.html#Verification`.
- Give each dependency, package, or external-tool setting whose purpose the code does not show a short comment that says why it is needed.
  - Example: `Required for nvim to render Nerd Font glyphs correctly`

## Implementation principles

- Do not preserve backward compatibility. Remove obsolete paths instead of adding compatibility layers, fallbacks, or migrations.
- Choose the simplest implementation that meets the current requirements. Avoid speculative abstractions, configuration, and indirection.
- Grow the system in layers. Start from the smallest version that works end to end, and add each capability on top of a working product.
- Keep components modular and concerns separated.
- Before writing your own implementation, use the project's existing dependencies, then an established, well-maintained library when it reduces complexity or improves reliability. Check a library's documentation and types before you decide it lacks a capability.
- Make architectural decisions for the long term. Do not accept a stopgap meant to be replaced later.
- Study how established products solve the problem, and adopt their proven patterns instead of inventing your own.

## README

- Keep `README.md` to install commands, a task table, layout, and links. Put option details in `.env.example`, task behavior in the task's `description` or script, and long explanations in `docs/`. `mise run check` fails when `README.md` exceeds its line limit.
