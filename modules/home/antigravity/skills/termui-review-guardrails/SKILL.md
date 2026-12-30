---
name: termui-review-guardrails
description: >-
  Enforces recurring engineering and PR-review guardrails for the termui
  monorepo, termui_cast, and fterm app (packages/termui*, apps/fterm,
  apps/termui_cast): disposal and async lifecycle checks, GPU and texture
  caches, PTY security and flow control, controller and preference wiring,
  wire validation, Dart API hygiene, and mutation-resistant tests. Use when
  working in the termui repository, editing packages/termui* or apps/*,
  or reviewing a termui PR. Don't use for unrelated repositories.
---

# `termui` / `fterm` Engineering & Review Guardrails

Read **only** the reference file(s) matching the code being edited or reviewed.

| Area / Paths | Reference | Covers |
| :--- | :--- | :--- |
| Any async code, disposables, listeners, FDs, native buffers, or streams | [lifecycle-and-async.md](references/lifecycle-and-async.md) | Disposal checks, reverse teardown, post-`await` guards, epoch tokens, FD/buffer ownership, stream matrices |
| `packages/termui_flutter/` | [gpu-and-flutter.md](references/gpu-and-flutter.md) | Bounded caches & recycle pools, `didUpdateWidget` safety, derived caches, units & platform keyboard/IME |
| `packages/termui_pty/`, `packages/pty2/` | [pty-async.md](references/pty-async.md) | Untrusted path/media validation, TOCTOU safety, credit/ack flow control, single-pass scans, POSIX/FFI |
| `apps/fterm/` (Dart + Linux/Win32/macOS runners) | [fterm-and-chrome.md](references/fterm-and-chrome.md) | Controller ownership, preference sync sites, pure-Dart extraction, storage errors, HTTP/OpenAPI parity, native chrome |
| `packages/termui/`, `apps/termui_cast/`, public APIs, or any `test/` suite | [wire-and-tests.md](references/wire-and-tests.md) | Validate-before-mutate, bounds math, wire versioning, Dart 3 idioms & API hygiene, mutation-resistant tests |

## Universal Self-Review Checks

Apply these on every diff before asking for review:

- **Disposal & async safety**: Check whether held or injected objects are disposable, clarify ownership, detach listeners, and re-check disposal state after every `await` (details in `lifecycle-and-async.md`).
- **Single source of truth**: Avoid duplicating parsers, validators, error switches, path resolvers, color math, or regexes; extract a shared helper when a second caller appears.
- **Complexity & structure**: Keep production functions at or below cognitive complexity 15. Prefer flat guard clauses, small private helpers, and private `StatelessWidget` leaves over deep `_buildX` methods.
- **Breaking changes & callers**: When changing defaults, ack semantics, or public behavior, check all in-repo callers/tests (including across stacked PRs) and update specs, dartdoc, and PR descriptions to match.
- **Checks & modern Dart**: Use `flutter pub get` at the monorepo root, watch for banned `<dynamic>` / `as dynamic` tokens, follow the Dart 3 style notes in `wire-and-tests.md`, and keep modified production lines at `>= 90%` LCOV coverage.
- **Scope**: Split unrelated subsystems (e.g. HTTP contract changes vs UI features) into separate stacked PRs, and avoid landing unused placeholder files in earlier stack slices.
