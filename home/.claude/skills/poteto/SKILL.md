---
name: poteto
description: Alias for /pstack:poteto-mode.
argument-hint: "[task]"
disable-model-invocation: true
---

<!-- Claude Code has no alias setting, and the Skill tool refuses pstack:poteto-mode, so this skill reads its file. -->

1. Read `~/.claude/plugins/installed_plugins.json` and take the `installPath` of `pstack@cursor-plugins`. The path changes with each plugin update.
2. Read `<installPath>/skills/poteto-mode/SKILL.md` in full. Follow it as if the user had typed `/pstack:poteto-mode` with the arguments below. Resolve its relative links from its own folder.

Arguments: $ARGUMENTS
