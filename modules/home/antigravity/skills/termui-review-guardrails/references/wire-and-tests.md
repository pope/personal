# Wire Validation, Dart API Hygiene & Tests (`termui`, `termui_cast`, All Tests)

## Wire Protocol, Bounds & Validation

- **Validate and inspect before mutating state**: Run all throwing checks (including compressed-tail inspection) *before* mutating session metadata (`cols`, `rows`, `lastSeq`, etc.) so caught format errors leave state intact.
- **Reuse one parser for skip validation and flag inspection**: Return inspection flags (such as `bool hasRgb24`) from skip/validation helpers instead of forking duplicate trailer parsers that drift on bounds and trigger extra decompression.
- **Use division bounds with the actual `bpp`**: Never multiply `width * height * bpp` before bounds-checking untrusted or public-constructor dimensions (64-bit signed overflow wraps negative/zero). Use `width <= (budgetBytes ~/ bpp) ~/ height` with the real format `bpp` (3 for RGB24, 4 for RGBA32).
- **Whitelist allowed formats explicitly**: Never fall through from "not format A" into assuming raw format B. Explicitly require every accepted format so compressed or unknown values fail cleanly.
- **Never emit new wire values on an unchanged protocol version**: Older relays and clients reject unknown enum/format values with `ProtocolFormatException`. Either normalize at the boundary or bump `protocolVersion` and downgrade for older peers.
- **Fail fast instead of silently clamping**: Reject `<= 0` budgets/counts with `RangeError` (and matching widget `assert`s) rather than clamping to `1`. Use `ArgumentError.notNull('param')` over `!` when a parameter is nullable in one mode. Prefer invariant `assert`s over `max(0, ...)` on strictly accounted counters, unless matching an existing local pattern.

## Public API Hygiene & Dart 3 Idioms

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

## Mutation-Resistant & Deterministic Testing

- **Ask: "If I delete this guard or cleanup line, does a test fail?"**: Reviewers routinely mutate guards to `false` or delete cleanup lines. Pin every new branch, platform guard, post-`await` check, secondary cleanup, ID-reuse rollback, and non-default option with a test that fails if that specific line is removed.
- **Assert observable outcomes, not just counts or non-throws**:
  - Verify *which* exact entry was evicted or ordered, not just `length <= N`.
  - Assert real upstream state (e.g. `isPaused`, held ack counts, closed FDs via a spy, recorded reply lists) rather than downstream buffers that swallow events while paused.
  - Verify exact error types or machine-readable error codes, not just any `FormatException` or `statusCode`.
  - Drive real widget callbacks (`onChanged`, `Enter`, tap) instead of mutating controller state directly.
  - Verify test fakes actually await any gate/completer assigned to them.
- **Use actionable matchers**: Prefer `contains(contains(...))`, `matches(regex)`, and `isNot(contains(key))` over `expect(list.any(...), isTrue)` or `expect(map.containsKey(k), isTrue)` so CI failures print the actual values.
- **Prefer event-driven sync & `fake_async` over fixed sleeps**: Wait on protocol response frames or inject clock/watch seams driven by `fake_async` instead of widening `Future.delayed` timeouts.
- **Keep tests cross-platform, clean & hermetic**:
  - Register `addTearDown` for spawned child processes, timers, sockets, and subscriptions.
  - Spawn `Platform.executable` (Dart) instead of assuming external tools like `python3` exist.
  - Inject the host OS's real `errno` constant (`Platform.isMacOS ? 35 : 11`), and keep OS-independent helper tests outside platform-skipped groups.
  - Resolve repo fixtures relative to a package-root locator helper instead of bare relative paths.
  - Use `markTestSkipped` on privilege-gated Windows symlink tests instead of silent `if (!Platform.isWindows)` skips.
  - Do not assert OS-specific kernel buffer limits across all POSIX runners.
- **Scale, organize & deduplicate test suites**:
  - Rescale existing limit/overflow tests whenever raising a byte or count cap so they still cross the new threshold.
  - Test every package layer that branches on a newly added format or enum.
  - Split multi-hundred-line mega-tests into focused per-scenario tests so early failures do not skip cleanup.
  - Extract shared widget test harnesses instead of copy-pasting long pump setups, and keep constructor `assert` tests in the owning type's test file.
  - Maintain at least 90% LCOV diff line coverage on modified production lines.
