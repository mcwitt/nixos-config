## GitHub identity

Use `s6-envdir @profilesDir@/github-agent gh …` for GitHub operations. Apply the same prefix to a trusted skill command that calls `gh` internally, such as the branch-cleanup script. This selects the identity for the command and its children.

Use `s6-envdir @profilesDir@/github-personal gh …` only when the user explicitly authorizes their personal identity for the specific action. Existing authorization for that action is sufficient. Each subsequent action defaults to the agent identity. If a skill suggests `gh auth login` after an agent authentication failure, report the failure to the user. Never fall back to the human login, switch accounts, bypass the hook, or print credentials. Use other GitHub integrations only when their identity is known and appropriate.

These profiles select GitHub CLI authentication. Git commit authorship, signing, and Git transport use their own configuration. Plain `gh` in the human's shell uses their normal login.

## Local commands in public artifacts

Write portable commands such as `gh pr view` in shared docs, skills, scripts, and GitHub posts. Apply the local credential profile when executing a skill's examples here. Include host-specific commands in public content only when the repository defines them or the user asks about them.
