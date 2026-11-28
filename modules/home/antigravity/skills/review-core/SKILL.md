---
name: review-core
description: >-
  Supplies the shared evidence tiers, delegation hierarchy, focus-block templates,
  synthesis rules, cleanup and hand-off rules, canonical API design principles,
  and report lint parser for review skills. Use when loaded as a library by
  code-review or design-review, not directly by users.
disable-slash-command: true
---

# Review Core

Shared library loaded by `code-review` and `design-review`. This skill has no standalone slash command and is never invoked directly by users.

## Contents

| Asset | Role |
| :--- | :--- |
| [references/evidence.md](references/evidence.md) | Evidence tiers, severity caps, 3-hop `Deduction` cap, hypotheses, tree checks, falsification pass, structural theater filters, disproof witness, anti-patterns, and finding formats |
| [references/delegation.md](references/delegation.md) | Delegation tiers, `<prefix>` roster, model classes, quota failover, warm-worker reuse, and no-monitor / stay-parked rules |
| [references/focus_blocks.md](references/focus_blocks.md) | Focus Priority and Focus Mandate templates, ad hoc themes, playbook-read check, and `## Playbook Feedback` handling |
| [references/synthesis.md](references/synthesis.md) | Report collection, grounding and citation audit, `--challenge`, `--cluster` pre-clustering, multi-reviewer merge (remove-vs-keep, recurring-pattern bundling, no cross-file dedup), and verdict vocabulary |
| [references/handoff_and_cleanup.md](references/handoff_and_cleanup.md) | Temporary directory cleanup guard, hand-off, wake-up rule, and caller mode |
| [references/canonical_api_design.md](references/canonical_api_design.md) | Canonical API design principles shared by `--api` code reviews and `api-surface` design reviews |
| [scripts/diff_weight.py](scripts/diff_weight.py) | Weighted substantive line counts for review-depth gating |
| [scripts/review_lint_common.py](scripts/review_lint_common.py) | Shared report-parsing, sequence, evidence-cap, fence, verdict, prose-lint, staged-diff grounding, worker playbook-feedback, and same-file clustering library |
| [scripts/security_prescan.py](scripts/security_prescan.py) | Static diff execution-risk scanner, hardened git config helpers, and salted `<untrusted_repo_content_<nonce>>` fencing |
| [scripts/stage_diffs.py](scripts/stage_diffs.py) | Splits unified diffs into review chunks and structured JSONL tables |
| [scripts/stage_markdown.py](scripts/stage_markdown.py) | Splits Markdown documents into chunks and structured JSONL tables |
