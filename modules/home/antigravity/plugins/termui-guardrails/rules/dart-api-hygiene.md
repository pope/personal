---
trigger: glob
globs: '**/packages/termui*/**/*.dart, **/packages/pty2/**/*.dart, **/apps/fterm/**/*.dart, **/apps/termui_cast/**/*.dart, **/termui/tool/**/*.dart'
description: Public API hygiene and modern Dart 3 idioms for the termui monorepo and fterm app.
---

# Public API Hygiene & Dart 3 Idioms (`termui`, `fterm`)

- **Make invalid states unrepresentable**: Avoid parallel boolean + nullable fields (`({bool claimed, int? fd})`) or paired `replaceFoo` + `foo` flags. Use a Dart 3 `sealed class` or a nullable record (`({int? preopenedFd})?`) so impossible combinations cannot be constructed.
- **Keep public APIs minimal and honest**:
  - Annotate test-only seams, clock hooks, and widget injection hooks with `@visibleForTesting`.
  - Keep single-use constants and internal multipliers private.
  - Ensure exported sub-interfaces `implements` their base interface and document stream/lifecycle contracts in dartdoc.
  - Avoid dummy no-op callbacks paired with string-ID sniffing; model capabilities with typed fields.
  - Remove dead fields, unused parameters, and unreachable code.
- **Use modern Dart consistently**:
  - Use dot-shorthands (`.dark`, `.min`, `.notFound`) consistently within a file/function when the context type is known.
  - Prefer collection-`for`/`if`/spreads over `.map(...).where(...).toList()` chains and `Uint32List.fromList`.
  - Prefer `if (value case final v? when v.isNotEmpty)` and tuple pattern matching over null checks + `!`.
  - Prefer `map[key] ??= value` over `putIfAbsent` for non-nullable map values, and `[f1, f2].wait` over `Future.wait<T>([...])`.
