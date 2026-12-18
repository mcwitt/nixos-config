# Review queue

Give the reader one Org document they can work through in order. Triage every request before spending time on full reviews.

## Find pending requests

Resolve the reader's GitHub login from the request or context (`git config --get github.user` can help). Ask if unclear. `@me` can point to the agent. Use the reader's login as a search term with the usual credentials.

```sh
gh search prs --state open --review-requested "$login" --limit 1000 --json url,title
gh pr view "$url" --json state,reviewRequests,author,body,createdAt,isDraft,labels,mergeable,statusCheckRollup,baseRefName,headRefOid,commits,changedFiles,additions,deletions,reviews,comments
```

Search across repositories unless scoped (add `--repo OWNER/REPO` for one). Check each URL for a still-open request. Follow pagination where needed. Report any access gaps or truncation. Distinguish a failed search from an empty queue.

Read prior reviews, recent human comments and inline discussions (`gh api --paginate repos/OWNER/REPO/pulls/NUMBER/comments`). Check the last commit and who owes the next response. Measure the wait from the latest review request for this reader (GitHub timeline `REVIEW_REQUESTED_EVENT` via GraphQL). If unavailable, label PR age as a proxy.

## Decide what to review

- **Set aside** drafts, stale work, superseded changes and PRs blocked on authors or other changes. Check whether the change already landed on the base branch, look for successor PRs and read the author's comments. Link the evidence and flag uncertainty. Weigh conflicts and inactivity against recent pushes and pings. Age or a stale label alone is weak evidence. Check whether failing CI affects the review and retry unknown mergeability.
- **Order the rest.** Explain each rating. Use A for a change blocking important work, B for a useful change someone is waiting on and C for work that can wait. Name who is blocked, on what and for how long. Account for explicit pings and other reviewers. Trace dependencies even outside the queue. Put prerequisites first and distinguish what can be reviewed together from what must wait for a merge or rebase.
- **Estimate the reader's minutes with the notes in hand.** Consider diff size, complexity, risk, prior review and shared context. Prefer shorter reviews at similar urgency. Count shared work once.
- **Fit the session.** Without a budget, cover all ready items. With one, select the highest-priority ready work that fits, using the upper end of ranges. Fill gaps with shorter independent items. Show the total against the budget and flag urgent work that did not fit. Keep the rest visible for later, even if nothing fits.

## Prepare the selected items

For a small, straightforward change, review the diff, callers and tests yourself. Write short notes inline with the reviewed head, checks, findings with pinned source links and recommendation.

For large or risky changes, use **Review the change**, **Write the brief** and **Check the brief** in `SKILL.md`. When available and permitted, run independent briefs in parallel, one agent per PR or tightly coupled group. Otherwise work serially. Give each worker the exact targets and a separate scratch file. Workers keep GitHub read-only, leave code and Git untouched, and skip delivery. Only the coordinator writes the queue, handles any authorized posting and opens the result.

## Assemble one Org file

Start with `#+title:`, `#+date:`, `#+startup: overview`, scope, snapshot time and request count. Define the urgency ratings and show the time total here. Put a compact table of all requests above the first heading in working order. Link each PR to GitHub and its notes with a unique `CUSTOM_ID` including owner, repository and number.

```org
| PR                                                | Urgency | Minutes | Plan | Notes                         |
|---------------------------------------------------+---------+---------+------+-------------------------------|
| [[https://github.com/OWNER/REPO/pull/42][REPO#42]] | B       |       5 | Now  | [[#pr-OWNER-REPO-42][brief]] |

* REPO#42 Handle shutdown during a health check
:PROPERTIES:
:CUSTOM_ID: pr-OWNER-REPO-42
:END:
```

- Give each selected review a top-level heading. Lead with a sentence or two on what changes and why. Include the urgency rationale, author, wait, size, checks and their limits, findings summary and the reader's next action. For a re-review, say which earlier concerns remain. For a joint brief, link both rows to the same heading and give each PR its own action and landing order.
- Embed full briefs directly. Keep the revision and check details, drop file-level keywords and demote all Org headings one level. This gives `** What and why`, `** Changes` (groups at `***`, pieces at `****`, hunks at `*****`) and `** Findings` with `*** P0` through `*** P3`. Preserve source blocks and pinned links.
- Put ready work outside the budget under `* Later` and non-actionable requests under `* Set aside`. Give each a linked subheading, short what and why, reason, next action and condition to revisit. Suggest closing a confirmed duplicate, asking for a rebase or waiting as appropriate. Label these as triage only.

Recheck heads and pending requests before delivery. Update or flag changes, reconcile the table with the notes and check links, counts and minutes. Account for every PR once, including any grouped together. Use **Deliver the document** in `SKILL.md` once for the finished queue.
