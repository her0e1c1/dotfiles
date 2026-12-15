# dotfiles repository instructions

- For requested repository changes, commit and push your work branch and open a pull request.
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
