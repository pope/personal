---
name: termui-review-guardrails
description: >-
  Enforces recurring engineering and PR-review guardrails for the termui
  monorepo, termui_cast, and fterm app (packages/termui*, apps/fterm,
  apps/termui_cast): GPU texture caches, async Kitty continuations, controller
  and preference wiring, native desktop window chrome, wire codec validation,
  and deterministic tests. Use when working in the termui repository, editing
  packages/termui* or apps/*, or reviewing a termui PR. Don't use for unrelated
  repositories.
---

# `termui` / `fterm` Engineering & Review Guardrails

Read **only** the reference file(s) matching the packages or areas being edited or reviewed. Do not load unrelated references.

| Area / Paths | Reference | Covers |
| :--- | :--- | :--- |
| `packages/termui_flutter/` | [gpu-and-flutter.md](references/gpu-and-flutter.md) | GPU/texture LRU caches, staging pools, `didUpdateWidget`, derived render caches |
| `packages/termui_pty/` | [pty-async.md](references/pty-async.md) | Async Kitty rollback tokens, scratch-registry isolation, reply queues, POSIX `errno` |
| `apps/fterm/` (Dart + Linux/Win32/macOS runners) | [fterm-and-chrome.md](references/fterm-and-chrome.md) | Shared controller ownership, `FtermPreferences` sync sites, native desktop runners, Win32/GTK window chrome |
| `packages/termui/`, `packages/termui_cast/`, `apps/termui_cast/`, or any `test/` suite | [wire-and-tests.md](references/wire-and-tests.md) | Wire codec versioning, bounds/format validation, Dart idioms, deterministic testing |

Apply every matching checklist both while implementing changes and when self-reviewing diffs.
