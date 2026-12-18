---
name: review-brief
description: Triage pending GitHub review requests in one Emacs Org document (optionally --budget="30 minutes") or write a review brief for one change (--pr=123, branch, commit, range or local edits). Use for review briefs, Org review documents or help deciding which PRs to review next. For a slideshow use walkthrough-pr. Leave ordinary code reviews to the review command.
---

# Review brief

Keep the code and Git state unchanged. Keep GitHub read-only unless the user explicitly asks to post findings in this run. In that case, respect the requested scope and severity cutoff. Recheck the head and existing comments, skip stale or duplicate findings and post only if findings remain. Use a `COMMENT` review from the authorized account and link it in the document.

## Usage

| Invocation | Result |
|---|---|
| `/review-brief` | Triage all pending review requests. |
| `/review-brief --budget="30 minutes"` | Plan a queue for 30 minutes of the reader's time. |
| `/review-brief --pr=123` | Review one PR by number or URL. |
| `/review-brief --branch=feature` | Review a branch against its base. |
| `/review-brief --commit=HEAD` | Review a single commit. |
| `/review-brief --range=main..HEAD` | Review the specified comparison. |
| `/review-brief --local` | Review staged, unstaged and untracked changes. |

Use `--repo=OWNER/REPO` to scope the queue or resolve a PR number. Use `--output=PATH` to choose the Org file in either mode. For `--help`, show usage and stop.

Accept `--flag=value` and `--flag value`. A bare invocation selects the queue. Also accept positional targets such as `/review-brief 123` and plain-language requests that refer to a change in context. Ask for clarification if a value is missing, targets conflict or the user combines a target with the queue-only `--budget`.

- **Queue.** With no target, follow [references/queue.md](references/queue.md). Default to `~/review-briefs/queue-YYYY-MM-DD.org`.
- **One change.** With a target, follow the steps below. Default to `~/review-briefs/<repo>-<change>.org`. Use `pr-<number>`, a short commit ID or `local` for the change.

Use the user's output path if given. Create the directory as needed. Add a suffix if the default name already exists.

## Review the change

Read the project's instructions and conventions before judging the code. Resolve the target from the request and context. Ask if the comparison is unclear.

- For a pull request number or URL, identify the repository, base and head. For a pull request or branch, compare the head with its merge base with the base branch.
- For a commit range, respect the requested comparison. For a single commit, compare it with its parent.
- For local edits, check staged, unstaged and untracked files separately. Treat each new file as an addition.

Record the revisions and list the hunks in the full diff. Use `git diff --no-ext-diff --no-color` for plain Git hunks. Read the surrounding code, callers and tests. Distinguish the author's stated intent from your inferences. Trace failure cases and run relevant checks where possible.

When available and permitted, ask a second model to review the same change independently. Give it the scope and read-only instructions. Keep your findings private until it replies. Check each proposed finding against the code and merge duplicates.

## Write the brief

Start with `#+title:` and a short header. Link to the change and give the head commit reviewed, date, checks run and results. Say what you did not run, including any skipped second review. Identify local edits separately from the head commit.

Use an Org table only when every cell contains a few words and the table fits the Emacs window. Otherwise use a description list (`- term :: text`) with nested bullets for detail.

Use exactly these three top-level Org headings, in order.

### `* What and why`

Use fewer than 200 words to describe the motivation and change. Structure lists as bullets. Clearly distinguish **Before** and **After** with explicit labels. Spell out any jargon or shorthand. Keep this section self-contained and readable.

Check factual claims central to the motivation when a quick, low-cost check is available and permitted. If you skip the check or the result is inconclusive, mark the claim as unverified even if you cite the author. If evidence contradicts a claim, say so here and explain the discrepancy in Findings. Limit conclusions to what the check covered.

### `* Changes`

Build a tree three levels deep under this heading. Choose the groups to fit the change. Use these examples as guidance.

- `**` Logical changes, such as “Backward kernel” or “Tests”.
- `***` Pieces of each change, such as “Pallas wrapper” or “Test against the JAX reference”.
- `****` Individual diff hunks.

Give each hunk exactly one leaf. Link the file and line range in the heading. Explain what the hunk does in one or two sentences. When useful, quote the few lines that matter in an Org source block. Give changes without text hunks, such as pure renames, their own leaves.

### `* Findings`

List findings by severity under `** P0` through `** P3`, most severe first. Write `None.` under each empty heading. For each finding, state the claim, evidence, a concrete failure scenario and a suggested fix. Include a source link. Mark a failure you reproduced as verified. Mark one you deduced from the code as inferred and state the assumption.

## Check the brief

Check source links in Changes and Findings. Pin them to the reviewed commit. For deleted lines use the old path and revision.

When a local clone contains the revision, link with `gitrev:REPO-ROOT::REV::PATH::LINE`. Use the absolute root of a clone the reader will keep, the full commit ID, the repository-relative path and the first line. Follow each link with a GitHub permalink when available.

In each Changes leaf, insert a `gitdiff:` link after `gitrev:` when the local clone contains both commits. Omit the diff link in Findings.

```org
[[gitrev:/abs/repo::SHA::src/a.py::8][src/a.py:8-12]] ([[gitdiff:/abs/repo::BASE::SHA::src/a.py::8][diff]], [[https://github.com/OWNER/REPO/blob/SHA/src/a.py#L8-L12][GitHub]])
```

The diff shows `BASE...SHA`. Use the merge base for a pull request or branch and the parent for a single commit. For a range, include the link only if it shows the requested comparison. Use the first line of the hunk in the reviewed revision. Omit `::LINE` for a deleted file and use its old path.

Without a local copy of the revision, use the permalink alone with the file and range as its label. For local edits use a file link such as `[[file:/absolute/path/a.py::8][a.py:8-12]]` and omit the diff link.

Compare the leaves with the hunk list. Check for omissions and duplicates. Recheck the head and any local edits. If the change moved, update the review or flag the stale revision in the header and your reply.

## Deliver the document

Open the finished brief or queue in a new background window of the reviewing tmux session if an Emacs server answers. Set `brief` to the absolute path of the file.

```sh
if [ -n "${TMUX:-}" ] && [ -n "${TMUX_PANE:-}" ] &&
   session=$(tmux display-message -p -t "$TMUX_PANE" '#{session_id}') &&
   [ -n "$session" ] && env -u ALTERNATE_EDITOR emacsclient -e t >/dev/null 2>&1; then
  tmux new-window -d -t "$session:" -n brief -- env -u ALTERNATE_EDITOR emacsclient -nw -- "$brief"
fi
```

Always tell the user the absolute path. If the window opened, name it and the session. Otherwise omit the window details.
