---
trigger: glob
globs: '**/termui/**, **/packages/termui*/**, **/packages/pty2/**, **/apps/fterm/**, **/apps/termui_cast/**'
description: Universal engineering and self-review guardrails for the termui monorepo and fterm app.
---

# `termui` / `fterm` Universal Self-Review Checks

Apply these on every diff before asking for review:

- **Disposal & async safety**: Check whether held or injected objects are disposable, clarify ownership, detach listeners, and re-check disposal state after every `await`.
- **Single source of truth**: Avoid duplicating parsers, validators, error switches, path resolvers, color math, or regexes; extract a shared helper when a second caller appears.
- **Complexity & structure**: Keep production functions at or below cognitive complexity 15. Prefer flat guard clauses, small private helpers, and private `StatelessWidget` leaves over deep `_buildX` methods.
- **Breaking changes & callers**: When changing defaults, ack semantics, or public behavior, check all in-repo callers/tests (including across stacked PRs) and update specs, dartdoc, and PR descriptions to match.
- **Checks & modern Dart**: Use `flutter pub get` at the monorepo root, watch for banned `<dynamic>` / `as dynamic` tokens, follow the Dart 3 style guardrails, and keep modified production lines at `>= 90%` LCOV coverage.
- **Scope**: Split unrelated subsystems (e.g. HTTP contract changes vs UI features) into separate stacked PRs, and avoid landing unused placeholder files in earlier stack slices.
