---
name: dotfiles-confirm-typo
description: Use when the user's input contains a likely typo, a single correction stands out strongly, and the intended wording should be confirmed before acting.
---

# Confirm Typo

Pause only for a high-confidence typo, and confirm one suggested correction before acting. Treat the user's whole message as a single utterance.

## Decide

1. Read the whole utterance in context and identify wording that looks unnatural or misspelled.
2. Look for a correction. Prefer, in order: existing names in the current repository, nearby known identifiers, common commands, terms, and skill names.
3. Confirm only if all of these hold:
   - The candidate is clearly more natural than the original and clearly stronger than any alternative.
   - The whole request reads naturally with the correction applied.
4. Do not confirm, and proceed with the original wording, if any of these hold:
   - Several candidates remain about equally plausible.
   - The string could well be an intentional name, project term, or arbitrary identifier.
   - The issue looks like style, abbreviation, or phrasing preference rather than a typo.
   - The correction would change the meaning of the request significantly.

## Confirm

- Before acting, ask a one-line question containing exactly one suggested correction. Tool calls and edits wait until the user approves.
- Add no explanation or confidence percentage.
- Examples: `Did you mean "touch README.md"?` / `Do you mean the brainstorming skill?`

## After the reply

- Approved: continue the original request with the corrected reading.
- Rejected: keep the original wording and do not suggest the same correction again unless the user gives new information.
- Different correction: use the wording the user gives.
