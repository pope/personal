# Reviewer Delegation and Roster

This reference defines the delegation tiers, reviewer roster, model classes, quota failover, and worker lifecycle shared by `code-review` (prefix `rev-`) and `design-review` (prefix `des-`).

## Delegation Tiers

Select the highest available tier from this hierarchy:

1. **Fast In-Session (`--fast`)**: Spawn zero swarm workers or subagents. Read the staged diff chunks or target files directly, evaluate all criteria/principles and focus themes (`Focus Priority`), apply the self-critique truth filters, and proceed straight to synthesis without citation auditing or challenge loops.
1. **Tier 1: Jetski Root Session (`swarm` tool available)**:
   - Call `swarm{action: "models", all: true}` once before spawning or waking workers.
   - Spawn `<prefix>a` (plus `<prefix>b` under `--panel` and any dedicated `<prefix>f*`) in a single turn via `swarm{action: "add", workspace: "inherit", ...}`. Never add a `monitor` worker.
   - State the total reviewer count in chat, include `[Open the Swarm UI](sidecar://swarm/swarm_board/)`, and **end the turn immediately** on the turn that creates the swarm. Do not call `read_board`, `post_message`, or `swarm_wait` on that first creation turn; those tools mount on the next turn when a worker wakes `@coordinator`. (If the swarm already exists from an earlier pass, call `swarm_wait{since: <last_seq>}` after adding or messaging workers.)
1. **Tier 2a: Claude Code (`Agent` or `Task` tool available, no `swarm`)**:
   - Spawn 1 `general-purpose` subagent (2 under `--panel`, plus 1 per focus reviewer, all in one turn). Pass `model: "opus"` to the single or lane B reviewer when `--claude` or `--opus` is active.
1. **Tier 2b: Jetski Child Subagent (`invoke_subagent` available, `swarm` unavailable or non-root)**:
   - Call `invoke_subagent` with `TypeName: "self"`, `Model: "inherit"`, and `enable_subagent_tools: false`, forbidding child subagent spawning in the prompt.
1. **Tier 3: Restricted Single-Agent or Swarm Worker (no `swarm` / subagent tool, or brief forbids spawning helpers)**:
   - Run the `--fast` in-session flow (running Lane A then Lane B sequentially if `--panel` was requested). Focus themes fold in as Focus Priority.

## Reviewer Roster (`<prefix>` = `rev-` or `des-`)

| Reviewer | Lane / Assignment | Model class (Tier 1 `swarm`) | Present when |
| :--- | :--- | :--- | :--- |
| `<prefix>a` | `general`, or `A` under `--panel` | Top-tier Gemini (top-tier third-party with `--claude`/`--opus` in Standard mode) | Every review except `--fast` |
| `<prefix>b` | `B` | Top-tier Gemini, or top-tier third-party with `--claude`/`--opus` | `--panel`, `--max` |
| `<prefix>f`, `<prefix>f2`, `<prefix>f3` | `focus:<theme-id>` (one theme each) | Top-tier Gemini | Explicit `--focus <id>` (up to 3), or strong triage match above 400 substantive lines within the depth cap |

Tier 2 role names:

- `code-review`: `Code Reviewer`, `Code Reviewer A`, `Code Reviewer B`, `Focus Reviewer (<theme-id>)`.
- `design-review`: `Design Reviewer`, `Design Reviewer A`, `Design Reviewer B`, `Focus Reviewer (<playbook-id>)`.

## Model Classes

The roster gives each reviewer a model class, never a model ID. Resolve each class when you spawn or switch a worker:

- `swarm{action: "models", all: true}` lists every served model ID and the quota left in each pool (omitting `all: true` returns only a 2-item host-suggested subset). When the host provides a model-selection command or `$AGENT_MODELS_FILE` is set and readable, resolve ranked IDs and quota pools from it first; otherwise fall back to `swarm{action: "models", all: true}` and host defaults.
- Top-tier Gemini is the highest-ranked Gemini model. Top-tier third-party is the highest-ranked model in the third-party (Claude) pool.
- `auto` is the host's built-in alias. It draws on its own quota pool.
- Never review with a lite model, or with a coordinator model that hands work to lighter models.

## Quota Check and Failover

Before spawning or waking workers, call `swarm{action: "models", all: true}` once:

- Failover order: top-tier third-party (only with `--claude`/`--opus`) → top-tier Gemini → highest-ranked available top-tier model in a different quota pool → `auto`. Never fail over to a lower tier, and skip any rows that share an exhausted quota pool.
- If the preferred model has zero remaining quota at spawn time, skip all rows sharing that exhausted quota pool, step to the highest-ranked available model in a different quota pool (falling back to `auto`), and report the fallback in chat and in `## Summary`.
- If a worker hits `RESOURCE_EXHAUSTED` or drops out of quota between passes, skip all rows sharing the exhausted quota pool and switch it in place via `swarm{action: "model", name: "<name>", model: "<fallback>"}` to the highest-ranked available model in a different quota pool (falling back to `auto`).
- Focus reviewers always run on top-tier Gemini (failing over to `auto`) to protect third-party quota.

## Worker Lifecycle: Reuse vs. Fresh Unanchored Context

- **Stay parked after the review**: Neither `code-review` nor `design-review` kills review workers in Step 6. Leaving `<prefix>*` parked (`waiting`) keeps them available for `--challenge` rounds and iterative loops (`ship-it` homeostasis) without burning roster names (`kill` burns the roster name permanently).
- **Warm reuse (continuity desired)**: For Step 5 `--challenge` rounds or `ship-it` homeostasis loops, check `swarm{action: "status"}` and wake the `waiting` worker via `post_message` + `swarm_wait{since: <last_seq>}`. Never `kill` and re-`add` the same name.
- **Unanchored re-review (fresh context required)**: For external PR re-reviews (`pr-review` Round 2+ after new author commits) or when a prior worker was killed, spawn a fresh worker with an incremented suffix (`<prefix>a-2`, `<prefix>b-2`, `<prefix>f-2`) via `swarm{action: "add"}` so the new pass evaluates the full target unanchored by Round 1's conversation history.
- **In-session re-review (`--fast` or Tier 3)**: Complete the full unanchored pass (Steps 1 through 4) before reading prior threads or incremental diffs, then merge in Step 5.
