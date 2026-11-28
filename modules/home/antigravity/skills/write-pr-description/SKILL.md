---
name: write-pr-description
description: >-
  Writes a pull request description for the current branch from its diff against
  the base branch: a squash-commit-ready title, the reason for the change, a
  structured summary of what changed, and the testing performed, saved to the
  scratch directory for review. Use when the user asks to write, generate,
  draft, or create a PR or PR description, or before opening a PR. Don't use for
  commit messages (use commit-changes).
---

# Write PR Description Skill

Analyze the differences between the current branch and the main branch and construct a well-written pull request description. Write the description to your temporary scratch area as a Markdown file.

> [!IMPORTANT]
> **WRITING GUIDELINES**
> Before writing prose like PR descriptions, refer to the [write-prose](../write-prose/SKILL.md) master skill to ensure clarity, accessibility, accuracy, and a natural, non-hyperbolic tone.

## Workflow

1. **Analyze Changes**:

   - Start by inspecting high-level change scope and line counts using `git diff --stat main...HEAD` (or target base branch).
   - Evaluate specific differences using focused grouped or per-file diffs (`git diff main...HEAD -- <path>`). Avoid dumping large, unfiltered `git diff` outputs all at once, but do look at all the diffs.
   - Identify the primary entry points and high-leverage files (such as new algorithms, state transitions, or public API signatures) versus mechanical changes (such as renames, test boilerplate, or imports) to determine where reviewer attention is needed.
   - If the `git diff` is empty or unclear, do not make up features. Only describe what is present in the provided code.

1. **Construct Description**:

   - Draft a well-written pull request description following the guidelines and mandatory structure below.
   - Follow the Two-Pass Drafting Protocol in [write-prose](../write-prose/SKILL.md) to audit the draft for banned words, fluff, and sentence length before saving.
   - Write the description to your temporary scratch area (`<conversation-scratch-dir>/`) as a Markdown file.
   - If the PR already exists and `gh` is available, update the PR body with `gh pr edit --body-file <file>`.
   - Avoid hashtag notation when not intending to reference a GitHub issue or PR (for example, "Step #1" or "UAX #31"), because GitHub auto-links these to unrelated issues or PRs. Either reword to omit the hashtag (e.g., "Step 1") or enclose the hashtag in backticks (e.g., "UAX `#31`").

## PR Title (Squash Commit Message)

The title should follow the same rules as in [conventional_commits.md](../commit-changes/references/conventional_commits.md). PR descriptions are different from conventional commit descriptions, however.

## PR Description

- **Focus:** Prioritize the **"Why"** (business/logic intent) over the **"How"** (line-by-line changes).
- **Formatting:** Use Markdown backticks for variable names, file paths, and CLI commands. Use bullet points for readability.
- **Accuracy:** If the `git diff` is empty or unclear, do not make up features. Only describe what is present in the provided code.

## Mandatory Structure

1. **## Summary**: A 1-2 sentence high-level overview of the goal of this PR.
1. **## Reviewer Focus**: (Omit for small or self-contained PRs) A small number of bulleted suggestions highlighting where the reviewer should concentrate their attention (e.g., primary entry points, subtle logic, public API contracts, or non-obvious design decisions). Mention which files can be safely skimmed if there is substantial boilerplate or generated code.
1. **## Changes**: A bulleted list of specific logic changes, refactors, or new files.
1. **## Impact & Risks**: Highlight any breaking changes, database migrations, or performance side effects.
1. **## Testing**: Provide a step-by-step list for the reviewer to verify the changes, and what testing related changes were made in the PR.

## Constraints

- Keep in mind that the description will be read by someone who hasn't seen the PR and isn't intimately familiar with the code.
- Avoid recency bias: look at the entire change anew when composing the description, since the reader doesn't generally care what order things happened in.
- Do not include conversational filler (e.g., "Here is the PR description...").
- Keep `## Reviewer Focus` concise and minimal, pointing directly to files or symbols in backticks. Focus on *why* scrutiny is requested (e.g., edge cases, design tradeoffs) rather than repeating what changed.
- Omit `## Reviewer Focus` entirely if the change is small or self-contained with no non-trivial logic.
- Include references to issues that the PR addresses or resolves.
  - If the issue is completely fixed, write "Resolves \<issue_number>", which will close the issue when the PR is submitted.
  - If the issue is only partially resolved, use "Addresses \<issue_number>" instead.
- Avoid using hashtag notation for non-issue/PR references (e.g., "Step #1" or "UAX #31") as GitHub will auto-link them to unrelated issues or PRs. Reword without the hashtag (e.g., "Step 1") or put backticks around the hashtagged number (e.g., "UAX `#31`").
- Don't describe the changes in hyperbolic language (e.g. "..is a fantastic improvement that the world will rejoice!") or use marketing terms. This is meant to be a factual description of the changes.
