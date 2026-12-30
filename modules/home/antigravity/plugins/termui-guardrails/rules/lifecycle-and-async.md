---
trigger: glob
globs: '**/packages/termui*/**/*.dart, **/packages/pty2/**/*.dart, **/apps/fterm/**/*.dart, **/apps/termui_cast/**/*.dart, **/termui/tool/**/*.dart, **/packages/pty2/src/**, **/packages/termui_audio/src/**, **/apps/fterm/**/*.cpp, **/apps/fterm/**/*.cc, **/apps/fterm/**/*.h, **/apps/fterm/**/*.swift'
description: Disposal, resource ownership, async races, and stream lifecycle guardrails for termui and fterm.
---

# Disposal, Resource Ownership, Async Races & Stream Lifecycles

Apply these checks whenever code holds disposables, subscribes to streams or listeners, manages OS/native resources, or performs work across `await` boundaries.

## Disposal & Ownership

- **Verify every held dependency is disposable**: Check whether stored or injected fields expose `dispose()`, `close()`, `cancel()`, or `removeListener()`. Document whether the owning class disposes an injected dependency or expects the caller to do so.
- **Detach listeners and self-clear watchers**: Every listener registered on an external notifier or registry needs a matching removal path in `dispose()`. Attach `onDone` handlers on stream subscriptions (such as directory watchers) that clear the stored field only when `identical(_sub, current)` so callers can re-attach after transient errors or stream closure.
- **Dispose in reverse usage order**: Shut down active consumers, async drivers, servers, and workers **before** disposing the stores, catalogs, or registries they read so in-flight requests do not observe torn-down state.
- **Guard pending callbacks against post-dispose execution**: Mark a disposed flag (or cancel timers) in `dispose()` so already-scheduled callbacks (`Timer.run`, post-frame callbacks, microtasks) cannot invoke methods or emit replies after `dispose()` returns.
- **Avoid side-effectful lazy construction in `dispose()`**: Do not call getters during `dispose()` or `reset()` that lazily allocate handlers and attach permanent listeners to shared registries just to tear them down.

## Async Suspension Points & Overlapping Operations

- **Re-check lifecycle state after every `await`**: After suspending on I/O, asset/font loading, animations, or teardown, re-check disposal state (and `mounted` in widgets) before mutating state, writing files, waiting on frame settle, or notifying listeners.
- **Use monotonic epoch tokens, not object identity**: When multiple async operations overlap on the same key or slot, `identical(previous, current)` fails once an intermediate completion advances state. Capture a monotonic counter (e.g. reset, workspace, or disconnect epoch) before awaiting and skip stale commits, rollbacks, and notifications when it changes.
- **Scope `finally` cleanup to the captured operation**: Do not unconditionally clear an in-flight flag or remove an ID from a shared set in `finally` without checking that the owning instance/epoch has not swapped. Otherwise a stale completion re-enables actions for a newer in-flight operation.
- **Clear transient state on no-op or unrelated transitions**: When a command returns early as a no-op or commits an unrelated mode, still clear or revert any active transient preview, overlay, or modal flag so UI and underlying state do not stay stuck out of sync.
- **Coalesce concurrent teardown calls**: When async teardown (`stop()`, `disconnect()`, `close()`) can be triggered repeatedly while draining, store and return the in-flight `Future` so a second call does not see partially cleared state and report completion early.
- **Isolate superseded continuations from live state**: Deferred work belonging to a deleted or replaced entry must not read or mutate a live entry that later reuses the same ID. Run inactive continuations against scratch/isolated state, suspend redirection during external callbacks so re-entrant writes hit live state, and gate global deferred cleanups on whether the root operation succeeded.
- **Roll back speculative state on error or revocation**: When an operation applies optimistic mutations before awaiting confirmation, verify `identical(...)` on failure and undo them. Re-check runtime permission/policy flags on completion and notify listeners when error paths clean up visible state.
- **Isolate errors on unawaited async paths**: Handle errors from `Future.wait` or `unawaited` teardown calls so callers do not hit uncaught zone exceptions or skip post-teardown notifications.

## OS Descriptors & Native Buffers

- **Transfer ownership with a single `transferred` + `finally` guard**: Avoid scattering manual `close(fd)` or `free(ptr)` calls across early-return branches. Release in a single `try / finally` unless `transferred` is set true.
- **Document ownership transfer on APIs**: State in dartdoc (on both IO implementations and stubs) when a function takes ownership of closing a raw FD or freeing a native pointer.
- **Never double-close raw integer descriptors**: Once FD ownership transfers (especially across an `await`), never close it again in the caller or tests. The OS may recycle that FD number for another live file, socket, or isolate eventfd.
- **Avoid unsafe eager native recycling**: Do not eagerly free or reuse native backing buffers on collection eviction while downstream caches, renderers, or serializers can still hold views into them; prefer `NativeFinalizer`-backed ownership when buffers are shared.
- **Drain reserved FIFO reply slots in `finally`**: Do not clear a reserved-slot list before iterating callbacks; complete remaining idempotent slots and clear in `finally` so re-entrant resets or exceptions cannot wedge callers.
- **Bound process-global background workers**: Cap queues (and path lengths) on shared workers and enforce FIFO fairness so one caller cannot starve others. Avoid trapping `ReceivePort`s or idle timers in an arbitrary caller `Zone`, and guard startup-exit races so a dying worker does not spawn an orphan isolate or fail jobs queued for its replacement.

## Multi-Listener Streams

When one upstream subscription feeds multiple streams or controllers, trace and test the full transition matrix:

- Subscribing to a second stream after the first has **cancelled**.
- Subscribing to a second stream while the first is **paused** (resume upstream and flush any held ack/credit wait).
- Cancelling the active stream while a sibling is **paused** (re-pause upstream to keep backpressure).
- Calling `kill()` or `dispose()` **before** any listener subscribes (do not reset cancelled state on listen).
- Forwarding errors to **every** active listener, not only when one sibling is cancelled.
