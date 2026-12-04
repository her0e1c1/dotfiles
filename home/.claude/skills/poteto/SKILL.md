---
name: poteto
description: Short alias for /pstack:poteto-mode.
# Claude Code has no skill aliases, so this skill loads the plugin's file. Like poteto-mode, it
# runs only when the user types it.
disable-model-invocation: true
---

Read `~/.claude/plugins/installed_plugins.json` and take the `installPath` of
`pstack@cursor-plugins`. Then read `skills/poteto-mode/SKILL.md` under that path in full and follow
it as if the user had typed `/pstack:poteto-mode`. Resolve its relative paths from its own folder.

Task: $ARGUMENTS
