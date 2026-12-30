---
trigger: glob
globs: '**/packages/termui_flutter/**'
description: Bounded caches, Flutter widget lifecycle, and platform input guardrails for packages/termui_flutter.
---

# Caches, Bounds, Flutter Lifecycle & Input (`packages/termui_flutter`)

## Bounded Caches, LRU & Recycle Pools

- **Bound every cache and side-channel map**: Enforce entry-count and byte budgets on primary caches, staging pools, and auxiliary/fallback maps alike. Document any intentional exemption (such as 0-byte placeholders) or cap entry counts so leaked entries cannot grow unboundedly.
- **Evict before inserting**: Evict older entries *before* inserting a new entry so a single oversized item never self-evicts.
- **Protect active multi-item frames**: Before uploading cache misses for a frame, promote already-cached active-frame entries to the MRU tail and pass active-frame minimum floors so uploading one item cannot evict another needed in the same frame.
- **Protect quarantined resources & drop oversized items first on shrink**: In frame-quarantined recycle pools, evict only from the ready list when enforcing limits; if quarantined entries alone prevent fitting an incoming resource, drop the incoming resource instead of evicting in-flight entries. On byte-budget shrink, drop individually oversized entries (`entry.bytes > _maxBytes`) across both lists *before* FIFO-evicting smaller ready entries.
- **Quarantine host-visible staging memory per frame**: Never rotate a modulo-N staging ring per upload (N+1 uploads in one frame overwrite in-flight GPU memory) or leave staging pools without a byte cap. Use a dedicated, byte-bounded pool whose epoch advances per vsync, and clear/resize it on shrink and `dispose()`.
- **Keep identity collections & secondary maps in lockstep**: Use `LinkedHashMap.identity()` for `ui.Image` handles. When removing, replacing, or clearing an entry, update every paired bookkeeping structure (byte totals, slot maps, revision maps, metadata, fallback maps) together, and prune tracking maps for detached registries even when their revision stops changing.
- **Fire `onEvict` on same-key value replacement**: Suppress `onEvict` only when `identical(existing, incoming)`. Replacing a cached key with a different instance must still notify `onEvict` so secondary maps and pools do not leak the superseded resource.
- **No-op on unchanged limits & avoid double-budgeting**: Return early from `updateLimits` when values are unchanged so dynamic active-frame headroom is preserved. Detect shrink by comparing post-update `capacity` against prior `capacity` rather than requested limits. Sync companion pools from the backend owner rather than coupling generic caches to backend statics or skipping updates when one parameter is null. Account for dual layers holding separate copies of the same budget.
- **Platform-gate extra CPU pixel retention**: Retain expanded 4-bpp CPU copies only on platforms that need them (such as Windows pixel upload); on other platforms wrap `ui.Image` directly to avoid pinning tens of MiB per frame.
- **Check revision changes around async decode completion**: When an async decode completes, do not blindly overwrite the tracked per-registry revision without pruning first, or deletions on sibling IDs while the decode was in flight stay pinned. Always clear stale fallback textures when the final queued decode fails or when a registry is cleared.
- **Match fallback textures accurately**: Do not substitute fallback textures by pixel dimensions alone, and account for virtual placements and active/alt screen separation; separately, prefer live cached frames over retired stale frames.

## Flutter `didUpdateWidget` & Derived Caches

- **Never notify synchronously during `didUpdateWidget`**: Calling a notifier synchronously inside `didUpdateWidget` risks `setState() or markNeedsBuild() called during build` for child listeners.
- **Invalidate derived caches + post-frame repaint**: When shrinking caches or changing render-affecting state in `didUpdateWidget`, invalidate cached batches, bump paint versions, schedule image disposal first, and schedule notifier updates via `SchedulerBinding.instance.addPostFrameCallback`.
- **Reset transient UI state on instance swaps**: When `didUpdateWidget` swaps a controller, workspace, or catalog, reset in-flight flags (loading/importing states) and stale status notices that belonged to the previous instance.
- **Sync mode flags unconditionally**: On backend or config changes, sync mode flags and clear obsolete maps *before* short-circuiting on empty buffers.
- **Mirror full direct-render preconditions**: Before bypassing Canvas decode or assuming direct GPU rendering, check the full set of preconditions (shader enabled, backend supports direct render, host fallback not active) and re-sync when config changes.
- **Invalidate host priming state on cache shrink**: If a cache shrink evicts backend textures, invalidate tracked primed-image state so the host does not misclassify the expected miss as a runtime error and lock itself into Canvas fallback.

## Units, Keyboard & Platform Edge Cases

- **Keep physical vs. logical pixel units unambiguous**: Do not reuse identical getter names across related classes if one returns physical pixels (`devicePixelRatio`-scaled) and the other returns logical pixels.
- **Remember macOS Web matches `defaultTargetPlatform == .macOS`**: Check both desktop and web embedder behavior for platform-specific key handling (e.g. `NBSP` on `Option+Space` and empty-label dead keys on web).
- **Avoid double-shifting non-US keyboard layouts**: On macOS desktop, the embedder already applies Shift for non-mandatory punctuation keys; gate manual shifted-character mapping on the physical key/layout condition so non-US layouts do not double-shift.
