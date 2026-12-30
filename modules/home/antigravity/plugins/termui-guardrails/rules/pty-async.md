---
trigger: glob
globs: '**/packages/termui_pty/**, **/packages/pty2/**'
description: PTY, terminal emulation, untrusted media/path security, and POSIX/FFI guardrails for termui_pty and pty2.
---

# PTY, Terminal Emulation, Media Security & POSIX/FFI (`termui_pty`, `pty2`)

## Untrusted Input, Media & Path Security

- **Fail closed on local filesystem / shm access**: Keep local file, temp, and shared-memory media reads opt-in and revocable at runtime, enforcing revocation on both queued jobs and in-flight completions.
- **Validate names, paths, and size caps *before* syscalls or allocation**: Reject UNC paths, device paths, leading slashes, `..` traversal, and disallowed IPC names before calling `existsSync`, `openat`, `unlinkat`, `decode`, or `malloc`. Apply encoded payload limits on synchronous UI-isolate entry points as well as background workers so untrusted input cannot stall or exhaust memory.
- **Eliminate TOCTOU races & unvalidated deletes**: Avoid path-based `existsSync` / `typeSync` / `openSync` / `deleteSync` sequences on shared temp or shm roots. Open with descriptor-relative / `O_NOFOLLOW` primitives, verify regular-file and owner checks, and only unlink after validation passes (never unconditionally in `finally`).
- **Share one path/target normalization helper**: Keep shm/temp name validation and leading-slash stripping in a single helper shared across platforms so Linux, macOS, and Windows cannot drift.
- **Align wire/base64 limits with decoded limits**: Scale Base64 wire caps by the encoding expansion ratio (or decode incrementally) so valid maximum-size payloads are not rejected. Watch percent-escaped padding (e.g. `%3D`) and trailing data after padding.
- **Copy short reads to exact size**: When a file shrinks between `fstat` and `pread`, copy to an exact-sized `Uint8List` instead of returning `Uint8List.sublistView` over the full allocated buffer.
- **Be careful with `isLeaf: true` blocking syscalls**: `Uint8List.address` requires `isLeaf: true`, which stalls all isolates in the group at the next GC safepoint if the syscall blocks on slow disk, FUSE, or NFS.

## Flow Control, Credits & Hot-Loop Performance

- **Count credits 1:1 with emitted chunks, not raw reads**: If a decoder can consume a read without emitting output (e.g. incomplete UTF-8 bytes or a leading BOM), incrementing `inFlight` per raw read permanently leaks credits and deadlocks the stream.
- **Match ack semantics across all callers**: When changing a backend contract from coalesced acks to 1:1 per-chunk acks, update every in-repo caller in the same stack so pipelining does not collapse to stop-and-wait.
- **Guard time-budgeted yield loops against single slow chunks**: If a single chunk takes longer than the yield time budget, resetting both byte and time counters on expiry prevents the loop from ever yielding, starving UI frames and input during continuous heavy output.
- **Avoid `O(K * (P + W * H))` loops on untrusted input**: Batch eligibility and visibility scans into single `O(P)` and `O(W * H)` passes instead of rescanning the full buffer/placement list per overwritten ID.
- **Keep hot-loop state tight**: Remove dead defaults and unreachable fallback arms shadowed by a fast path, and reuse decoded values inside per-cell loops.
- **Reset parser state *before* invoking callbacks**: Reset internal parser buffers and overflow flags *before* dispatching a completed escape/APC sequence so re-entrant calls or thrown exceptions cannot corrupt the next sequence or bypass length caps.
- **Maintain buffer metadata invariants on in-place mutation**: When mutating retained scrollback lines in place, increment a dedicated mutation counter separate from counters that reset scroll/selection, trim trailing blanks, null out all-zero auxiliary arrays, and use an explicit boolean feature flag instead of overloading unrelated nullable arrays as proxies.

## Terminal State, Placements & Eviction

- **Treat placement rects as hints, not strict bounds**: Scroll, insert, and delete operations (`ICH`, `DCH`, `IL`, `DECSTBM`) can shift cells outside the original placement rectangle. Scan live cells before deleting an image so active placeholders remain consistent.
- **Re-evaluate unreferenced priority after cascade deletes**: When evicting a parent cascades removal of another item's relative placements, recompute priority (or use an insertion-ordered `Set<int>` with active-ref tracking) so newly unreferenced items are evicted before still-referenced ones.
- **Touch LRU recency on all mutators**: Ensure sibling mutators (playback, seek, frame composition, frame replacement) refresh LRU recency consistently, not only initial registration.
- **Clear ID mappings and rollback metadata on *all* deletion paths**: Clear stale rollback IDs on explicit deletions as well as quota evictions so reusing an ID cannot hijack an explicit number mapping on rollback. Guard restoration so a failing older upload never overwrites a mapping owned by a newer image.
- **Notify listeners on all relevant geometry changes**: When `resize()` updates cell pixel dimensions alongside or independently of grid dimensions, notify listeners consistently.
- **Verify protocol flag interactions**: Ignore chunking flags on non-direct media, keep placement metadata per placement rather than mutating shared image data, and preserve exact target/scope qualifiers (e.g. placement ID, virtual vs direct) on delete.

## POSIX `errno` & Cross-Platform FFI

- **Gate OS-divergent `errno` values & pre-resolve `errnoPtr()`**: Gate `errno` constants on the host ABI (`EAGAIN` is `11` on Linux, `35` on macOS, aliasing `EDEADLK` on the other OS), and pre-resolve `errnoPtr()` before FFI syscalls (including test wrappers) so lazy lookup cannot clobber `errno`. Remove dead `?? lib` fallbacks when bindings are always populated.
- **Check native pointer types**: Allocate native read buffers directly as the unsigned pointer type consumers expect to avoid unnecessary casts and padding bytes.
