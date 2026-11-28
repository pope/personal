---
name: design-review
description: >-
  Reviews software architectures, design specs, RFCs, ADRs, and existing code
  modules across seven scored design principles with evidence-capped severities,
  pre-mortem and simpler-baseline hypotheses, and citation audits. Use when the
  user asks for a design review, architecture critique, RFC or spec audit,
  module boundary evaluation, spec conformance check, or whole-file API audit
  (--focus api-surface). Flags: --fast, --panel, --claude, --opus, --challenge,
  --focus, --against, --post-design, --json. Don't use for diffs and pull
  requests (use code-review).
---

# Software & Architecture Design Review (`design-review`)

This skill conducts a structured, read-only architectural review of pre-code design specifications (`/design` specs, RFCs, ADRs, protocol schemas), existing codebase modules or packages, and implementation-to-spec conformance (`--against`). It combines scored evaluation across seven canonical design principles with adversarial hypothesis testing, primary-source codebase verification, and citation auditing.

## Core Principles

- **Review Only, Never Fix**: The review artifact (`design_review_results.md`) is this skill's sole workspace output. Never create, edit, or delete repository files, stage commits, or mutate external services (GitHub, Google Docs, Drive). Write only to `<conversation-artifact-dir>/`, `<conversation-scratch-dir>/`, temporary `/tmp/design-review-*` staging directories, and `genui` surfaces. Even if the user asks to "review and fix", stop at [Step 7](#step-7-interactive-handoff-and-stop) and wait for explicit triage confirmation.
- **Survival Rate Over Count**: Three verified structural findings outweigh ten speculative opinions. Every finding cites primary-source evidence from this session and obeys the severity caps in [evidence.md](../review-core/references/evidence.md) and [evidence_and_critique.md](references/evidence_and_critique.md). A review that falsifies its hypotheses and finds zero defects is a success.
- **Respect Settled Decisions**: Treat recorded `Settled Decisions`, `Deferred Decisions`, and `[assumed: ...]` defaults in a converged spec, `design_context.json`, or `--post-design` packet as intentional scope boundaries. Challenge them only when `Read`, `Executed`, or line-cited `Deduction` proves a `critical` or `high` One-Way Door, feasibility, compatibility, or security blocker.
- **Test Against a Simpler Baseline**: Evaluate whether half the moving parts (extending an existing module, using standard library primitives, or doing nothing) satisfies the same falsifiable goals.
- Follow [write-prose](../write-prose/SKILL.md) for plain, natural prose across all findings, rationales, and summaries.

## Flags and Automatic Door Scaling

| Flag | Behavior |
| :--- | :--- |
| *(none)* | Scales automatically via `prepare_design_context.py` **Door Reversibility**: **Two-Way Door** internal designs run **Standard** (1 clean-room reviewer, `des-a`); **One-Way Door** designs (persisted schemas, wire protocols, public contracts, trust boundaries, cross-repo splits, or `> 400` substantive lines) escalate to `--panel` (`des-a` + `des-b`). |
| `--fast` | Single-pass in-session review with self-critique; spawns zero swarm workers or subagents. Mutually exclusive with `--panel`, `--claude`, and `--challenge` (`--fast` wins). |
| `--panel` | Runs 2 clean-room reviewers in parallel with orthogonal principle lanes (`Lane A` and `Lane B`). |
| `--claude` / `--opus` | Pins `des-a` (in Standard mode) or `des-b` (under `--panel`) to the top-tier third-party model on Tier 1 `swarm` ([delegation.md](../review-core/references/delegation.md#model-classes)), or `model: "opus"` on Tier 2a Claude Code. |
| `--challenge` | Sends one refutation round when Step 5's Citation Audit disproves a `critical` or `high` finding. |
| `--focus <id>` | Adds a domain playbook from [focus_playbooks/README.md](references/focus_playbooks/README.md) (such as `api-surface` for whole-file API audits) or quoted `adhoc:<slug>` text (repeatable up to 3). |
| `--against <spec>` | Runs **Spec-Conformance Mode**, checking target code or an implementation plan against `<spec>`. |
| `--post-design` | Caller mode invoked by `/design` Phase 3 with a `< 4 KB` `Design Briefing Packet`; skips Step 7's standalone chat stop when clean (`0` `critical`/`high` and `< 3` items). |
| `--json [<path>]` | Exports `design_review_results.json` via `lint_design_review.py --export-json` (defaults to `<conversation-artifact-dir>/design_review_results.json`). |

## Workflow

### Step 1: Resolve Targets, Stage Context, and Classify Doors

1. Identify the target file(s) or module directory (plus `--against <spec>` when provided). If no target is clear from the prompt or active context, ask the user via your structured question tool or in chat and wait.
1. Create `scratch_dir=$(mktemp -d -t design-review-XXXXXX)` (or `<conversation-scratch-dir>/design-review`) and run [prepare_design_context.py](scripts/prepare_design_context.py):
   ```bash
   python3 <skill-dir>/scripts/prepare_design_context.py \
     --root <repo-root> \
     --output-dir "$scratch_dir" \
     [--against <governing-spec.md>] \
     <target-paths...>
   ```
1. Inspect `$scratch_dir/design_context.json`:
   - `mode` selects the primary rubric: [reviewing_design_docs.md](references/reviewing_design_docs.md) for `design-doc`, or [reviewing_code_architecture.md](references/reviewing_code_architecture.md) for `code-architecture` and `conformance`.
   - Unless an explicit depth flag (`--fast`, `--panel`) was passed, apply `door_classification.recommended_flags` (`--panel` for `one-way`, Standard for `two-way`).

### Step 2: Salience-Filtered Grounding, Seed Hypotheses, and Focus Triage

1. **Salience-Filtered Grounding**: Identify up to 10 high-salience repository files that the design touches, extends, or depends on (interfaces, schemas, callers, package manifests, plus `code_metrics.dependency_cycles`, `high_complexity_functions`, and `markdown.broken_links` from `design_context.json`).
1. **Seed Hypotheses**: Draft 3 to 5 specific, falsifiable hypotheses (1 line each, labeled `[A]` or `[B]` under `--panel`):
   - Include at least one **Pre-Mortem Failure Hypothesis** (load spike, partial write, dependency timeout, or rollout version skew on a One-Way Door).
   - Include at least one **Simpler-Baseline Hypothesis** (whether extending an existing module or dropping an abstraction layer still meets the stated goals).
1. **Focus Triage**: Match non-local architectural hazards against [focus_playbooks/README.md](references/focus_playbooks/README.md) (or create at most one `adhoc:<slug>` playbook `<= 1 KB`). Dedicated `des-f*` workers launch only when explicitly requested via `--focus <id>` or when `substantive_lines > 400` (`<= 1` in Standard, `<= 2` in `--panel`, `0` under `--fast`); otherwise fold matched playbooks into `des-a` or `des-b` via `### Focus Priority` per [focus_blocks.md](../review-core/references/focus_blocks.md) and [reviewer_brief_and_lanes.md](references/reviewer_brief_and_lanes.md).

### Step 3: Generate Clean-Room Review

Select the highest available delegation tier in [delegation.md](../review-core/references/delegation.md) (roster prefix `des-`, focus playbook directory `references/focus_playbooks/`) and build briefs (`< 10 KB`) using [reviewer_brief_and_lanes.md](references/reviewer_brief_and_lanes.md) and [focus_blocks.md](../review-core/references/focus_blocks.md). Every reviewer loads [evidence.md](../review-core/references/evidence.md), [canonical_design_principles.md](references/canonical_design_principles.md), [evidence_and_critique.md](references/evidence_and_critique.md), and the mode rubric ([reviewing_design_docs.md](references/reviewing_design_docs.md) or [reviewing_code_architecture.md](references/reviewing_code_architecture.md)).

- **In-Session Fast Mode (`--fast` or Tier 3 restricted environments)**: Read the staged chunks or target files plus up to 25 repository context files directly, evaluate all 7 principles and seeded hypotheses, apply Step 4's truth filters, and proceed to Step 5.
- **Tier 1 (`swarm` in Jetski root sessions)**: Check quota once via `swarm{action: "models", all: true}` and select models by class with failover to `auto` per [delegation.md](../review-core/references/delegation.md#model-classes), spawn `des-a` (plus `des-b` under `--panel` and any dedicated `des-f*`) via `swarm{action: "add", workspace: "inherit", ...}` in a single turn, and on the turn that creates the swarm include `[Open the Swarm UI](sidecar://swarm/swarm_board/)` in chat and **end the turn immediately** without calling `read_board` or `swarm_wait` (call `swarm_wait` if the swarm already exists).
- **Tier 2 (`Agent` in Claude Code or `invoke_subagent` with `enable_subagent_tools: false`)**: Spawn clean-room read-only subagent(s) (`Design Reviewer`, `Design Reviewer A` / `B`, `Focus Reviewer (<id>)`) in one turn and forbid child subagent spawning.

### Step 4: Self-Critique and Falsification Pass

Before returning findings (or before synthesis under `--fast`), apply all truth filters in [evidence.md](../review-core/references/evidence.md) and [evidence_and_critique.md](references/evidence_and_critique.md):

- Enforce severity caps (`critical` and `high` require `Executed`, `Read`, `Fetched`, or line-cited `Deduction`; `Speculation` caps at `medium` or moves to `Q1..Q3`; `Recalled` is forbidden).
- Drop taste-only objections against locked `Settled Decisions`, and skip flagging `Deferred Decisions` or `[assumed: ...]` defaults unless a One-Way Door, feasibility, compatibility, or security blocker is proven.
- Drop generic advice ("add monitoring", "consider caching") lacking a concrete failure path in `Why`.
- Ensure every `Suggestion` offers a concrete boundary alternative, replacement spec/diagram text, or runnable fitness test with at most one fenced code block.

### Step 5: Synthesis, Citation Audit, and Deterministic Lint

Follow [synthesis.md](../review-core/references/synthesis.md) and the scorecard merge rules in [reviewer_brief_and_lanes.md](references/reviewer_brief_and_lanes.md):

1. **Collect & Merge**: Read reviewer reports (`rev_des_*.md` on Tier 1 `swarm`) and merge scorecards, findings, view assessments, and `Checked and Found Clean` items. Strip any `## Playbook Feedback` section (if non-empty, save proposals separately to `<conversation-artifact-dir>/design_playbook_proposals.md` per [focus_blocks.md](../review-core/references/focus_blocks.md)).
1. **Citation Audit & Optional `--challenge`**: Open the cited `path:line` (±10 lines) on disk for every `critical` and `high` finding (and all findings from a focus reviewer that failed the playbook-read check), record `Citation audit: N checked, M dropped` in `## Summary`, and run one refutation round when `--challenge` is active per [synthesis.md](../review-core/references/synthesis.md).
1. **Write & Lint Report**: Write `<conversation-artifact-dir>/design_review_results.md` (`UserFacing: true`) following the exact 7-section contract in [evidence_and_critique.md](references/evidence_and_critique.md) (ending `## Summary` with `Verdict: <Ready | Minor Revisions Needed | Critical Blockers>`), then run [lint_design_review.py](scripts/lint_design_review.py):
   ```bash
   python3 <skill-dir>/scripts/lint_design_review.py \
     <conversation-artifact-dir>/design_review_results.md \
     --export-json <json-export-path> \
     [--post-design]
   ```
   Fix any reported structural, scorecard-math, severity-cap, single-fence, or `comment-*` prose violations and rerun until `lint_design_review.py` exits `0`.

### Step 6: Workspace Cleanup

Remove temporary staging directories (`if [[ -n "${scratch_dir:-}" && -d "$scratch_dir" && "$scratch_dir" == *"/design-review-"* ]]; then rm -rf "$scratch_dir"; fi`) and any scratch files created during the run (retaining `--json` output if requested by a caller) per [handoff_and_cleanup.md](../review-core/references/handoff_and_cleanup.md). Keep `des-*` swarm workers parked (`waiting`).

### Step 7: Interactive Handoff and Stop

Follow the shared handoff, wake-up, and two-request rules in [handoff_and_cleanup.md](../review-core/references/handoff_and_cleanup.md):

- **Caller Mode (`--post-design`)**: Skip standalone chat stop when `0` `critical`/`high` findings and `< 3` total findings/questions remain; return control to the calling workflow (`/design`) so it can fold minor polish and add `## Design Review Sign-Off`. When any `critical`/`high` blocker or `3+` items exist, render the `scorecard` and `triage_matrix` surfaces below and wait for the user's disposition before finalizing the spec.
- **Standalone Mode**: Emit one concise chat message linking `design_review_results.md`, stating the `Verdict` (`Ready` | `Minor Revisions Needed` | `Critical Blockers`), `Overall Score`, and finding/question counts, and asking which findings to revise or carry into `/plan`. **End the turn without modifying any repository files.**
