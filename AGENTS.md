# dotfiles repository instructions

- For requested repository changes, commit and push your work branch and open a pull request.
  - Attach four [PR artifacts](https://docs.github.com/en/pull-requests/reference/pull-request-artifacts) to every pull request, so a reviewer can learn what to know first, see what changed, and see how it was verified before reading the diff. Bot pull requests are exempt.
    - `Background`: what a reader needs to know before reading the pull request: the systems it touches, the terms it uses, and the assumptions it rests on. Prose is enough. Explain the ground the diff stands on, not the diff itself.
    - `Overview`: a diagram of what the change touches and how the parts connect.
    - `Before and after`: one page that compares the old and the new behavior, output, or text side by side, with at least one figure. Prose or tables alone do not count.
    - `Verification`: the commands you ran, their real output, and what each one proves.
  - Write each artifact as a standalone HTML page with its own styling: headings, tables, inline SVG diagrams, and highlighted code. Plain text pasted into HTML does not count.
  - A figure is an image (`<img>`), an inline `<svg>`, or a Mermaid block (`<pre class="mermaid">`). `Overview` and `Before and after` each need one.
  - Publish them with `gh extension install github/gh-pr-artifact`, then `gh pr-artifact publish <PR URL> background.html#Background overview.html#Overview 'before-after.html#Before and after' verification.html#Verification`.
- Write tests in `test/<feature>/<subject>.bats`, for example `test/my/port.bats`. Run them with `MISE_ENV=ci mise run test`. Two suites need Docker and have their own tasks.
  - Test the pure functions of `my` in Go, in `my/<file>_test.go`. The same task runs them.
  - Run `test/installer/` with `MISE_ENV=ci mise run test-install` from the repository root.
  - Run `test/gcp/` with `MISE_ENV=ci mise run test-gcp` from `gcp/`. Files tagged `host` run on the host and the rest run in the Google Cloud CLI container. Follow the credential isolation rules in [gcp/AGENTS.md](gcp/AGENTS.md).
- `scripts/generate-cheatsheets.sh` writes `docs/cheatsheets/` from a whole-line `# CHEATS: <description>` comment (`-- CHEATS:` in Lua) directly above each binding, so never edit those pages by hand. Every tmux and tig binding, shell alias, and readline binding needs one. Add one above a shell function or Neovim keymap to list it. Regenerate with `MISE_ENV=ci mise run markdown:cheatsheet-generate` and commit the pages with the config.
- Do not write comments. `mise run comments:check` fails on every comment line in a tracked file, except a shebang, a `# shellcheck` or `//go:embed` directive, a Bats tag, or a `CHEATS:` line in a file that the cheatsheets are generated from. Say it in a name, a test, a task description, or the commit message.

## Implementation principles

- Do not preserve backward compatibility. Remove obsolete paths instead of adding compatibility layers, fallbacks, or migrations.
- Choose the simplest implementation that meets the current requirements. Avoid speculative abstractions, configuration, and indirection.
- Grow the system in layers. Start from the smallest version that works end to end, and add each capability on top of a working product.
- Keep components modular and concerns separated.
- Before writing your own implementation, use the project's existing dependencies, then an established, well-maintained library when it reduces complexity or improves reliability. Check a library's documentation and types before you decide it lacks a capability.
- Make architectural decisions for the long term. Do not accept a stopgap meant to be replaced later.
- Study how established products solve the problem, and adopt their proven patterns instead of inventing your own.

## Documentation

- Explain behavior in the task's `description` and `usage`, the command's `--help`, or its messages. Do not add README or docs pages that explain it.
- `README.md` holds the install commands and links only. `mise run check` fails on a new Markdown page or a page over its word limit. Do not edit `scripts/check-markdown-pages.sh` to get past it unless the user asks.
