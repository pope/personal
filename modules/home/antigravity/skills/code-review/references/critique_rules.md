# Rules for Reviewing Reviews

This reference document provides guidelines for reviewing and filtering generated code review comments (the "review the review" step). Use these rules to ensure that only high-quality, actionable comments are included in the final output.

## Filtering Guidelines

A comment should be **dropped** if it meets any of the following conditions:

- It is not on a line that was actually changed (lines starting with `+` or `-` in the diff). Document findings may quote unchanged text as evidence, but they are still anchored to a changed line. Findings that exist only in unchanged files move to the Structural Assessment instead of being dropped.
- It is merely informational, explaining what the code does.
- It is complimentary (e.g., "Good job", "Nice fix").
- It tells the user to "check", "confirm", "verify", or "ensure" something without pointing to a specific issue.
- It is out of bounds for the line range allowed by the SCM API.

A comment should be **kept** or **modified** if:

- It identifies a real issue or bug.
- Its content can be made more concise or actionable.
- Its severity can be adjusted to better match the guidelines.

## Truth Filters

Apply these falsification rules (from [evidence.md](../../review-core/references/evidence.md)) to every candidate finding before keeping it:

- **Tier required, never `Recalled`**: Every finding must carry an `Evidence` field starting with `Executed`, `Read`, `Fetched`, `Deduction`, or `Speculation`. Drop any finding whose tier is `Recalled` or missing, unless you can verify the claim on disk or over the network first.
- **Severity obeys the evidence cap**: `critical` and `high` require `Executed`, `Read`, `Fetched`, or a `Deduction` trace where every step cites an exact `path:line`. Downgrade or convert to a Question when the evidence is `Speculation` or an incomplete trace.
- **Concrete `Why` required**: Every finding must include a `Why` field naming the concrete consequence (what breaks, corrupts, leaks, or fails). If you cannot state a concrete consequence, drop the finding or downgrade it to a Question.
- **Tree checked before claiming removal, misuse, or missing coverage**: Drop any claim that code or test coverage was deleted unless `rg` against `HEAD` confirmed it did not move. Drop any API-misuse or missing-argument claim unless you read the target signature and call sites in this session. Drop any "test pins incidental behavior" claim unless you checked the docstring or spec first.
- **Inline comment prose budget**: Strip any sentence that merely restates what the diff lines already show. Keep each comment's combined prose (`Body` + `Why` + unfenced `Suggestion`) to at most 120 words and 6 sentences, with every sentence $\\le 30$ words, cognitive complexity $\\text{PCC} \\le 5$, and zero banned AI words, em-dashes, or 4+ noun clusters.

Then remove these structural false positives:

- Findings caught by the three [structural theater filters](../../review-core/references/evidence.md#structural-theater-filters): an extra guard inside a private helper whose enclosing seam already enforces the invariant, a catch-and-return-empty fix for a broken internal invariant, and a crash or race claim that an enclosing boundary or a synchronous callback rules out.
- `Deduction` chains longer than 3 hops from an input that a caller can reach.
- `low` findings on lines inside a surface that another finding recommends removing (Step 0 in [reviewer_mandate.md](reviewer_mandate.md#step-0-system-fit--necessity)).
- `## Checked and Found Clean` lines without a [disproof witness](../../review-core/references/evidence.md#disproof-witness), or whose only disproof is an `assert`, a warning log, a default-off flag, an unchecked sibling file, or passing tests that skip the input path.

When 3 or more findings report the same defect pattern, keep one primary finding at its strongest site and list the other sites in its `- **Details**:` field as `Other occurrences: path:line, path:line`.

## Questions

Keep `## Questions` (`Q1…`) tight and actionable:

- Keep a Question only when it names both a specific suspected claim and the exact check (`To settle`) that resolves it. "Verify that…" or "Make sure…" without a concrete claim and check is still dropped.
- Cap at 3 Questions per review. When candidates exceed 3, keep the ones with the highest stated consequence in `Why` and drop the rest.

## Severity Guidelines (Reminders)

Ensure severity levels are applied consistently:

- **Refactoring hardcoded strings/numbers**: Generally `low` severity.
- **Log messages or enhancements**: Generally `low` severity.
- **Comments on reference-doc prose** (READMEs, guides, and changelogs, not specs, design docs, or blueprints): Usually `medium` or `low` severity. Specs, design docs, and blueprints use the severity scale in [reviewing_documents.md](reviewing_documents.md#severity), where a contradiction can be `critical`.
- **Adding/expanding docstrings**: Usually `low` severity.
- **Suppressing warnings or TODOs**: Usually `low` severity.
- **Typos**: Usually `low` severity. In documents, typos and other wording issues are always `low`.
- **Test files**: Comments on tests are usually `low` severity unless they point to a critical gap in coverage. A gap proven by a mutation run (`Evidence: Executed`) where the test passes against broken production code may be `high`.

## Document Findings

For findings on document files, also apply these filters:

- **No evidence, no finding**: Drop a finding that doesn't quote the text it is about. Drop an `inconsistency` finding that doesn't quote both sides.
- **Check before claiming a gap**: Before reporting something as undefined, missing, or unaddressed, search the whole document, the document it is excerpted from, and the files it links to. A term defined elsewhere is not undefined. A gap the document explicitly defers or scopes out (for example, "add a category alongside the first suite that asserts it") is not a finding, unless the deferral itself causes a concrete risk. Name that risk.
- **No template-filling**: Drop "add a section on X" and other generic completeness comments unless the finding names a concrete risk the gap causes.
- **No generic questions**: Keep a question only if it is specific to this document. Drop "Have you considered performance?"
- **Wording stays low**: A `wording` finding is always `low`. If a wording issue has two readings that lead to different behavior, change its category to `ambiguity` and give it a correctness severity.
- **Unchanged files**: Move findings that exist only in unchanged files (for example, inbound links broken by a rename) to the Structural Assessment.
- **Category required**: Every document finding has exactly one category from [reviewing_documents.md](reviewing_documents.md#finding-categories).

## API Findings (Apropos Boundary Filters)

When evaluating public interfaces, methods, endpoints, or configuration surfaces, apply these boundary filters to prevent scope creep:

- **Changed-line anchor required**: Every API finding must anchor to a line modified in the diff (+/-). If an API flaw belongs to an existing, untouched class or method outside the diff, drop the finding from Review Comments.
- **No legacy refactor demands**: Never demand that the author refactor, rename, or modernize unchanged APIs elsewhere in the codebase.
- **Local idioms over canonical ideals**: If the surrounding module adheres to an established local pattern (such as naming conventions or error representations), prioritize local consistency over abstract purity, unless the change is intentionally introducing a new architectural pattern.
- **Accidental complexity filter**: Drop suggestions that demand speculative design patterns (like builders, abstract factories, or intermediate wrapper classes) for simple interfaces unless concrete cognitive complexity warrants it.
- **Systemic observations**: If an API change exposes a broader architectural flaw in the existing codebase that cannot be resolved within the diff, do not file it as a defect against the author. Convert it to a Question (`Q1...`) only if it directly settles whether the change is safe; otherwise drop it.

## Panel and Focus Runs

Under `--panel`, each reviewer drops its own out-of-lane findings below `high`. Out-of-lane findings at `critical` or `high` are kept and tagged `out-of-lane` in their Body.

A focus reviewer (Focus Mandate) applies the same rule to findings outside its theme. A reviewer with a Focus Priority block drops nothing on that basis, because its full mandate still applies. Every focus finding carries a `- **Focus**:` field; drop a `Focus` field whose value is not the assigned theme id. See [focus_blocks.md](../../review-core/references/focus_blocks.md).

## Code Suggestion Quality

When reviewing code suggestions within comments, ensure:

- They are accurately anchored to the lines they intend to replace.
- They preserve the indentation and spacing of the original code.
- They are compilable or syntactically correct for the language.
- They are succinct and easy to understand.
