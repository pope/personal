---
name: termui-review-guardrails
description: >-
  Routes to the termui-guardrails plugin rules for the termui monorepo,
  termui_cast, and fterm app when glob-triggered rules have not yet fired.
  Use when running diff-only PR reviews (git diff, gh pr diff, jj diff) or
  pre-read architecture planning in the termui repository. Don't use for
  unrelated repositories.
---

# `termui` / `fterm` Guardrails (PR Review & Planning Index)

When editing or reading files directly, the matching rules in `../../rules/` fire automatically by glob. During diff-only PR reviews or pre-read planning, read [universal.md](../../rules/universal.md) plus only the area rule(s) matching the diff:

| Area / Paths                                                                                                        | Rule                                                         | Covers                                                                                           |
| :------------------------------------------------------------------------------------------------------------------ | :----------------------------------------------------------- | :----------------------------------------------------------------------------------------------- |
| All diffs                                                                                                           | [universal.md](../../rules/universal.md)                     | Universal self-review checks, complexity, scope, coverage                                        |
| Any `.dart` or native C/C++/Swift code                                                                              | [lifecycle-and-async.md](../../rules/lifecycle-and-async.md) | Disposal, reverse teardown, post-`await` guards, FD/buffer ownership, streams                    |
| Any `.dart` file                                                                                                    | [dart-api-hygiene.md](../../rules/dart-api-hygiene.md)       | Unrepresentable invalid states, minimal public APIs, Dart 3 idioms                               |
| `packages/termui_flutter/`                                                                                          | [gpu-and-flutter.md](../../rules/gpu-and-flutter.md)         | Bounded caches & recycle pools, `didUpdateWidget` safety, units, keyboard/IME                    |
| `packages/termui_pty/`, `packages/pty2/`                                                                            | [pty-async.md](../../rules/pty-async.md)                     | Untrusted path/media validation, TOCTOU safety, credit/ack flow control, POSIX/FFI               |
| `apps/fterm/` (Dart + Linux/Win32/macOS runners)                                                                    | [fterm-and-chrome.md](../../rules/fterm-and-chrome.md)       | Controller ownership, preference sync sites, pure-Dart extraction, OpenAPI parity, native chrome |
| `packages/termui/`, `apps/termui_cast/`, `packages/termui_test/`, or any `test/` / `test_bundles/` / `RunnerTests/` | [wire-and-tests.md](../../rules/wire-and-tests.md)           | Validate-before-mutate, bounds math, wire versioning, mutation-resistant tests                   |
