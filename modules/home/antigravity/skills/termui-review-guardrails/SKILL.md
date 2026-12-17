---
name: termui-review-guardrails
description: >-
  Enforces recurring engineering and PR-review guardrails for the termui
  monorepo, termui_cast, and fterm app (packages/termui*, apps/fterm,
  apps/termui_cast): GPU texture LRU cache invariants, async Kitty continuation
  and reply-queue safety, shared controller and preference wiring, wire codec
  validation, and deterministic tests. Use when working in the termui
  directory/repository, editing packages/termui* or apps/*, or reviewing a
  termui PR. Don't use for unrelated repositories.
---

# `termui` / `fterm` Engineering & Review Guardrails

Apply this checklist whenever working in the `termui` directory—both while implementing changes and when self-reviewing diffs in `packages/termui*`, `apps/termui_cast/*`, or `apps/fterm`.

## 1. GPU & Texture LRU Caches (`termui_flutter`)

- **Evict before inserting**: Always evict older entries *before* inserting a new texture so a single oversized image never self-evicts.
- **Protect active multi-image frames**: Before uploading cache misses for a frame, touch/promote already-cached active-frame entries to the MRU tail and pass active-frame `minEntries` / `minBytes` floors so uploading one image cannot evict another image needed in the same frame.
- **Identity collections & secondary maps**: Use `LinkedHashMap.identity()` / `LinkedHashSet.identity()` for `ui.Image` handles. Whenever removing, replacing, or clearing cache entries, update all secondary bookkeeping (`_cachedBytes`, `_keyBySlot`, `_lastPrunedRevision`, `_kittyTextureMeta`, fallback maps) in lockstep.
- **Fire `onEvict` on same-key value replacement**: When a cache `store` overwrites an existing key, only suppress `onEvict` when `identical(existing, incoming)`. Replacing a cached key with a *different* instance (such as async pixel priming racing with synchronous upload) must still fire `onEvict` so secondary identity maps and recycle pools do not leak the superseded GPU texture.
- **Protect quarantined entries & purge oversized items first on shrink**: In frame-quarantined recycle pools, only evict from the ready list when enforcing `maxEntries`/`maxBytes`; if the quarantined set alone cannot fit an incoming resource, drop the incoming resource rather than evicting the oldest quarantined entry (prevents multi-pane / large-texture FIFO livelock with 0% reuse). On `maxBytes` shrink, drop individually oversized entries (`entry.bytes > _maxBytes`) across both lists *before* FIFO-evicting smaller ready entries that fit the new cap.
- **No-op on unchanged limits & clean backend ownership**: `updateLimits` / `set*Limits` methods must return early when values are unchanged so dynamic `ensureCapacity` headroom is preserved. When checking whether a cache shrank, compare post-update `capacity` against previous `capacity` rather than requested `maxImages`. Sync companion pools at the backend owner (`FlutterGpuShaderBackend.updateKittyTextureCacheLimits`) instead of coupling generic caches (`KittyTextureUploadCache`) to backend static helpers or skipping updates when `maxBytes == null`.
- **Gate CPU `decodedRgbaPixels` retention to Windows**: In `_KittyGpuImageCache` (`terminal_surface.dart`), only retain `decodedRgbaPixels` and fallback-expanded RGBA buffers when `!kIsWeb && defaultTargetPlatform == TargetPlatform.windows`. Linux, macOS, and Web wrap `ui.Image` directly (or upload via WebGL2), so caching expanded 4-bpp buffers there pins unused ~33 MiB copies per 4K frame.
- **Quarantine `hostVisible` staging textures per frame in a dedicated pool**: Never rotate a modulo-N staging ring per upload (N+1 uploads in one frame overwrite in-flight GPU memory) or leave staging pools without a byte cap. Use a dedicated, byte-bounded `KittyTextureRecyclePool` separate from the `devicePrivate` destination pool, advance its epoch per vsync, and clear/resize it on `updateKittyTextureCacheLimits` shrink and `dispose()`.
- **Bound every auxiliary Kitty map and sync mode flags unconditionally**: Side-channel maps (`rawRgb24ById` / `fallbackRawRgb24ByRegistry`) must enforce `_maxKittyGpuImages` and `_maxKittyGpuBytes` with LRU eviction and clean up `_lastPrunedRevision` for detached registries. On backend or config changes (`_onShaderControllerChanged`, `didUpdateWidget`), sync mode flags (`setSkipRawRgb24Decode`) and clear obsolete maps *before* short-circuiting on empty buffers.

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
- **Mirror full direct-render preconditions before skipping Canvas decode**: Never bypass `ui.Image` decode based on `backendKind == ShaderBackendKind.flutterGpu` alone. Require `shaderConfig.enabled`, `backend is DirectTerminalShaderBackend && backend.supportsDirectTerminalRender`, and `!_directHostFallbackActive` (propagated post-frame from `TerminalShaderHost.onDirectFallbackChanged`), and re-sync in `didUpdateWidget` when `shaderConfig?.enabled` changes.

## 4. Async Kitty State, Reply Queues & Continuations (`termui_pty`)

- **Use monotonic tokens for overlapping rollback baselines**: Never compare `identical(next.previousImage, entry.previousImage)` to forward committed async baselines across overlapping uploads; the first completion advances `next.previousImage` and stalls 3+ overlaps or out-of-order completions. Track a monotonic `previousImageToken` (`hasActivePlaceholder ? priorEntry.previousImageToken : token - 1`) and advance only when `entry.token < next.token && entry.token > next.previousImageToken` (preserving intervening synchronous commits).
- **Clean up speculative mutations on superseded error paths**: When an operation commits optimistic state (such as `_handlePlace` registering a placement and cells before deferring its reply) and later fails (`ENOENT`) after a synchronous overwrite made the placeholder inactive, verify `identical(...)` and remove/clear the optimistic placement. Check `registry.revision` around error continuations too so `onAsyncImageReady` notifies listeners of asynchronous cleanup.
- **Isolate inactive async continuations from live registries**: Never mutate a shared live registry while replaying continuations for a superseded/deleted upload (restoring `_images[id]` alone leaves `_animations[id]` live and corrupts or shadows recreated animations). Swap to a disposable scratch `KittyImageRegistry`, suspend `_scratchRegistry = null` inside reply-slot callbacks so re-entrant writes/resets hit the primary registry, and clear `_scratchRegistry` in `reset()`.
- **Gate global deferred cleanups on outcome**: Global deferred actions queued behind in-flight entries (such as `a=d,d=f` `removeAnimationFrames`) must check `if (rootSucceeded)` so failing pre-delete uploads never wipe post-delete animations.
- **Drain reserved reply slots in `finally`**: Never clear `childSlots` before iterating continuations. Because reply-slot completers are idempotent, keep `childSlots` populated through a `try / finally` block so re-entrant `reset()` (`abortAllSlots()`) or exceptions unwind every reserved FIFO slot without wedging callers.
- **Gate OS-divergent POSIX `errno` constants & pre-resolve `errnoPtr()`**: Never match both Linux and macOS `errno` numbers unconditionally—values like `EAGAIN` (`11` on Linux, `35` on macOS) alias `EDEADLK` on the other OS. Gate OS-specific `errno` checks on `Platform.isMacOS` (or `_PosixAbi`), pre-resolve `errnoPtr()` before syscalls (including in test helpers) so cold JIT/FFI lookup cannot clobber `errno`, and drop dead `?? lib` fallbacks when `@Native` syscalls always write to host `errno`.

## 5. Wire Protocol, Validation & Dart Idioms

- **Validate and inspect before mutating state**: In relay forwarding (`SessionRegistry._forwardSnapshot` / `_forwardDelta`), run all throwing checks (including compressed-tail `hasInlineRgb24Kitty` inspection) *before* mutating session `cols`, `rows`, or `lastSeq`, so caught `ProtocolFormatException` errors leave session metadata intact.
- **Reuse one parser for skip validation and flag inspection**: Do not fork a duplicate trailer parser for header/format inspection—it drifts from validation bounds and forces unnecessary decompression. Have `_skipSnapshotKittyTrailer` / `_skipDeltaKittyTrailer` return the flag (`bool hasRgb24`) so skip and inspection share one path.
- **Match preconditions across layers**: When tightening bounds on a controller or backend (`RangeError` for `<= 0`), add matching `assert(...)` checks on the widget constructor too. Never silently clamp invalid `<= 0` byte budgets to `1`.
- **Use division bounds with actual `bpp` for pixel-size checks**: Never multiply `width * height * bpp` before bounds-checking untrusted or public-constructor dimensions (64-bit signed overflow wraps negative/zero). Always use division bounds (`width <= (budgetBytes ~/ bpp) ~/ height`) and pass the actual format `bpp` (3 for `formatRgb24`, 4 for `formatRgba32`) rather than hardcoding `~/ 4`.
- **Whitelist raw pixel formats explicitly**: In upload payload validators (such as `_validateQuadUploadPayload`), never fall through from "not `formatRgb24`" into raw RGBA32—explicitly require `format == formatRgba32` so compressed (`formatPng`) or unknown formats are rejected cleanly.
- **Never emit new wire values on an unchanged `BufferFrameCodec` version**: Deployed `termui_cast` relays and clients reject unknown format/enum values with `ProtocolFormatException`. Either normalize at the caster boundary (`AuthoritativeTerminal`) or bump `protocolVersion` and gate the new format with downgrade transcoding for older peers.
- **Keep internal constants private & avoid `putIfAbsent` closures**: Single-use multipliers or internal factors stay private and unexported. Prefer `map[key] ??= value` over `putIfAbsent` for non-nullable map values.

## 6. Tests & Assertions

- **Prefer event-driven sync & `fake_async` over fixed sleeps**: Do not rely on wider `Future.delayed` margins for OS file watchers or WebSocket round-trips (which remain flaky on busy CI VMs). Await the protocol response frame (e.g., `SubscriberCountFrame`) or inject a seam (`watchDirectory`) and drive debounce boundaries deterministically with `fake_async`.
- **Rescale existing limit tests**: Whenever raising a byte/count cap (such as Base64 or GPU budgets), grep for existing overflow/eviction tests and scale them so they still cross the new cap.
- **Assert observable outcomes, not just counts**: Verify *which* entry was evicted (`isNot(contains(firstData))`), assert on recorded reply lists (do not leave unused lists), and verify cleanup after delete commands (`a=d`).
- **Drive real UI callbacks**: In settings widget tests, invoke widget callbacks (`slider.onChanged!`) rather than mutating workspace state directly.
- **Cover tricky cases & saturation regimes**: Check 2-cell wide glyphs, in-flight unregistration/overwrites during async decodes (3+ overlaps, re-entrant `reset()`, inactive animation isolation), runtime backend swaps, `reloadSettingsFromStorage` / `resetSettingsToDefaults`, `maxEntries`/`maxBytes` shrink + quarantine saturation, and >=90% LCOV diff coverage.
- **Test every package layer that branches on a new format**: When adding a format (`formatRgb24`), add an assertion in every layer with a format branch (`termui`, `termui_pty`, `termui_flutter` GPU/Canvas/Windows, and `termui_cast`).
- **Ensure fault-injection tests actually exercise the guarded path**: Do not inject fake `errno` or mock faults that the code under test never reads (e.g., setting `fakeErrno = EINTR` before a succeeding `@Native` `pread` that only checks host `errno` on `chunk < 0`), and skip test-only helper plumbing (such as async lifetimes for sync-only helpers). Place OS-independent retry/helper tests outside platform-skipped groups so every OS executes them.
- **Guard secondary cleanup branches against mutation (not just line coverage)**: Line coverage can hit a cleanup guard (such as `_pruneRevisionIfUntracked` in `_clearRegistryFallback`) via a caller that already performs the same cleanup (`_pruneRegistry`), masking leaks on other callers (`_ensureSingleRegistry` clearing a fallback without caching a replacement). Add a test that fails if that specific guard is deleted.
- **Extract shared widget harnesses & avoid duplicate assert tests**: When adding multiple widget tests with the same controller, fake backend, and `TerminalSurface` pump setup, factor out a fixture helper (e.g., `_pumpDirectGpuSurface`) instead of copy-pasting multi-dozen-line harnesses, and keep constructor `assert` tests in the owning type's test file rather than duplicating them in unrelated cache tests.
