# Workspace Cleanup and Interactive Hand-Off

Shared Step 6 (cleanup) and Step 7 (stop and hand off) rules for `code-review` and `design-review`.

## Step 6: Workspace Cleanup Guard

Remove every temporary directory created during the review (cloned PR checkouts, `--verify` per-reviewer checkouts, staged diff/markdown directories, or scratch staging directories), even if an error or early exit occurred:

1. If the shell `cwd` entered a temporary checkout directory, return to the original workspace directory first.
1. Verify each path is non-empty, exists, and contains the expected temporary directory prefix (`*/pr-review-*`, `*/pr-review-diffs-*`, `*/design-review-*`) before calling `rm -rf`.
1. Retain `--json` output paths requested by a caller (`pr_review_results.json`, `review_results.json`, `design_review_results.json`) and any `<conversation-artifact-dir>/` reports.
1. Keep parked `swarm` workers (`rev-*` / `des-*`) alive as `waiting` per [delegation.md](delegation.md#worker-lifecycle-reuse-vs-fresh-unanchored-context); do not `kill` them here.

## Step 7: Interactive Hand-Off and Stop

### Caller Mode

When invoked by an automated or multi-stage caller (`pr-review`, `ship-it`, or `design-review --post-design` when clean with `0` `critical`/`high` findings and `< 3` total findings/questions):

- Complete Steps 1 through 6 (including cleanup) and skip the standalone chat stop below.
- Hand control back to the caller without printing the triage question.

### Standalone Mode (and Non-Clean `--post-design`)

Send one concise chat message, then **end the turn**:

- Never print the full review markdown in chat.
- Link the report artifact (`review_results.md` or `design_review_results.md`, plus the `--json` file if exported).
- State the `Verdict` (`Ready` / `Minor Revisions Needed` / `Critical Blockers`), overall score (for `design-review`), finding counts by severity plus question count, and any Step 5b playbook proposals link.
- End with one closing question asking which findings to address (or carry into `/plan`) and **stop without editing any workspace files**.

### Wake-Up and Two-Request Rules

- **Reviewer wake-up rule**: When a swarm worker or reviewer subagent wakes you, the only steps remaining are Step 5 (synthesis), Step 6 (cleanup), and Step 7 (stop and hand off). This holds even if the conversation was implementing code before the review started.
- **"Review and fix" requests**: Treat them as two requests. The review still ends at Step 7; editing files starts only in a later turn after the user confirms which findings to address.
