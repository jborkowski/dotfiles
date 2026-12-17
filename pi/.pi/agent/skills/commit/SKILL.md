---
name: commit
description: >-
  Create commits with conventional messages (type: description). Use when
  asked to commit or write a message.
user-invocable: true
---

# Commit (conventional commits)

[Blockly conventional commit format](https://developers.google.com/blockly/guides/contribute/get-started/commits):

```
<type>[!]: <description>
```

- **Format**: Single-line imperative commit message by default.
- **Type**: `chore` | `deprecate` | `feat` | `fix` | `release` (lowercase)
- **Breaking**: `!` after type (e.g. `fix!: remove legacy API`)
- **Description**: imperative, concise, under 256 chars

| Type | Use for |
|------|---------|
| `feat` | New behavior |
| `fix` | Bug fix |
| `chore` | Tooling, deps, CI |
| `deprecate` | Deprecating behavior |
| `release` | Version / release prep |

## Workflow

1. **Inspect**: `git status`, `git diff`, `git log -5 --oneline`

2. **Plan & Stage**: Stage explicitly modified paths (avoiding `.env`, secret keys).

3. **Execute Commit Directly**: Commit immediately with a single-line message without extra confirmation prompts.

```bash
git add <explicit paths>
git commit -m "<type>: <concise imperative summary>"
git status
```

Finish with `git log --oneline -n 1`.

## Hooks

Hooks run automatically via the `commit-hooks` extension.
The extension intercepts `git commit` bash calls at the pi lifecycle level:
pre-commit blocks the commit on failure, post-commit fires after success.

| Tier | Location | When |
|------|----------|------|
| Skill | `~/.pi/agent/skills/commit/hooks/pre-commit` | Always |
| Skill | `~/.pi/agent/skills/commit/hooks/post-commit` | Always |
| Project | `$PROJECT_ROOT/.pi/hooks/pre-commit` | If present |
| Project | `$PROJECT_ROOT/.pi/hooks/post-commit` | If present |

## Rules

- Single-line commit message format by default (`<type>: <description>`).
- Commit directly when requested without repetitive confirmation prompts.
- No `Co-Authored-By` or "Generated with …" footers.
- Never update git config; never skip hooks unless user asks.
- Never amend/squash unless user asks.
- Nothing to commit → say so; do not empty-commit.
- Commit only when asked (no push unless asked).
