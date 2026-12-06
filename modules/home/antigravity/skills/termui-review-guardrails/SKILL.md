---
name: termui-review-guardrails
description: >-
  Enforces recurring engineering and PR-review guardrails for the termui
  monorepo and fterm app (packages/termui*, apps/fterm): GPU texture LRU cache
  invariants, shared TerminalShaderController ownership, complete
  FtermPreferences wiring, Flutter didUpdateWidget repaint safety, cross-layer
  validation, and targeted test assertions. Use when working in the termui
  directory/repository, editing packages/termui* or apps/fterm, or reviewing a
  termui PR. Don't use for unrelated repositories.
---

# `termui` / `fterm` Engineering & Review Guardrails

Apply this checklist whenever working in the `termui` directory—both while implementing changes and when self-reviewing diffs in `packages/termui*` or `apps/fterm`.

## 1. GPU & Texture LRU Caches (`termui_flutter`)

- **Evict before inserting**: Always evict older entries *before* inserting a new texture so a single oversized image never self-evicts.
- **Protect active multi-image frames**: Before uploading cache misses for a frame, touch/promote already-cached active-frame entries to the MRU tail and pass active-frame `minEntries` / `minBytes` floors so uploading one image cannot evict another image needed in the same frame.
- **Identity collections & secondary maps**: Use `LinkedHashMap.identity()` / `LinkedHashSet.identity()` for `ui.Image` handles. Whenever removing, replacing, or clearing cache entries, update all secondary bookkeeping (`_cachedBytes`, `_keyBySlot`, `_lastPrunedRevision`, fallback maps) in lockstep.
- **No-op on unchanged limits**: `updateLimits` / `set*Limits` methods must return early when values are unchanged so dynamic `ensureCapacity` headroom is preserved.

## 2. Shared State Ownership & `FtermPreferences` Wiring (`apps/fterm`)

- **Own shared backend state on the controller**: Never push shared `TerminalShaderController.backend` configuration from per-pane widgets (`TerminalShaderHost`, `TerminalSurface`), because sibling panes (such as Shader Editor) will overwrite it. Configure shared state on `TerminalShaderController` and re-apply it inside `_switchBackendOverrideInternal`.
- **Hit every preference sync site**: When adding a `FtermPreferences` field, grep for a sibling sync helper (for example `_syncKittyLocalMediaPolicies` or `_syncClipboardPolicies`) and wire the new setting in **all** places:
  1. `FtermWorkspaceController` constructor
  1. `FtermWorkspaceController.updatePreferences`
  1. `FtermWorkspaceController._applyCurrentSettingsToRuntime` (`reloadSettingsFromStorage` and `resetSettingsToDefaults`)
  1. `_FtermShellScaffoldState._computeLayoutSignature` (so live edits rebuild `TerminalSurface`)

## 3. Flutter `didUpdateWidget` & Derived Caches

- **Never notify synchronously during `didUpdateWidget`**: Do not call `_paintNotifier.notify()` synchronously inside `didUpdateWidget` (build-phase `setState` hazard for child listeners).
- **Invalidate derived caches + post-frame repaint**: When shrinking caches or changing render-affecting state in `didUpdateWidget`, invalidate `_cachedDirectBatch`, bump `_directPaintVersion`, schedule image disposal first, and schedule `_paintNotifier.notify()` via `SchedulerBinding.instance.addPostFrameCallback`.

## 4. Validation, API Surface & Dart Idioms

- **Match preconditions across layers**: When tightening bounds on a controller or backend (`RangeError` for `<= 0`), add matching `assert(...)` checks on the widget constructor too. Never silently clamp invalid `<= 0` byte budgets to `1`.
- **Keep internal constants private**: Single-use multipliers or internal factors (such as `_rgbaBytesPerPixel` or `_kittyGpuCacheMaxFullSizeImages`) stay private and unexported from package barrels.
- **Non-nullable map lookup**: Prefer `map[key] ??= value` over `putIfAbsent` for non-nullable map values to avoid closure allocation.

## 5. Tests & Assertions

- **Rescale existing limit tests**: Whenever raising a byte/count cap (such as Base64 or GPU budgets), grep for existing overflow/eviction tests and scale them so they still cross the new cap.
- **Assert observable outcomes, not just counts**: Verify *which* entry was evicted (for example `isNot(contains(firstData))`), assert on recorded reply lists (do not leave unused lists), and verify cleanup after delete commands (`a=d`).
- **Drive real UI callbacks**: In settings widget tests, invoke widget callbacks (`slider.onChanged!`) rather than mutating workspace state directly.
- **Cover tricky cases**: Check 2-cell wide glyphs (CJK/emoji continuation cells), in-flight unregistration during async decodes, runtime backend swaps, and `reloadSettingsFromStorage` / `resetSettingsToDefaults`.
