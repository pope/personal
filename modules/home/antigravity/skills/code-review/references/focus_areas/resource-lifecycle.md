# Resource Lifecycle

Theme id: `resource-lifecycle`. Lane for merges: A.

## Cues (for triage)

- New file descriptors, sockets, database connections, streams, subscriptions, timers, or native buffers are opened.
- Cleanup blocks (`close`, `dispose`, `cancel`, `free`, `defer`, `with`, `finally`) are added, moved, or removed.
- Ownership of a handle moves between a factory, a caller, a cache, or a struct field.

## Failure modes

1. A resource is opened before a fallible step, and an early return or exception exits without closing it.
   Look at: every path between resource acquisition and its guard (`defer`, `with`, `try`/`finally`, or `dispose`). Settles it: trace early returns and thrown exceptions between open and close; `Read` or `Deduction`.
1. Composite resources are closed or disposed in the wrong order, flushing or referencing a child handle after it closed.
   Look at: `dispose`, `close`, or destructor methods that tear down multiple fields or wrappers. Settles it: read the teardown sequence and compare it against the construction dependency order; `Read`.
1. Ownership transfers to a caller or container while the creator also closes the handle on scope exit, causing double-close or use-after-close.
   Look at: factory helpers or methods that store or return a handle opened inside a scoped guard. Settles it: trace the handle lifetime across the return boundary; `Deduction`.
1. Reassigning a field that holds an active subscription, timer, or stream overwrites the previous handle without canceling it first.
   Look at: assignments to handle fields in `init`, `update`, reconnect, or reload methods. Settles it: trace two consecutive calls to the method and check whether the first handle is closed; `Deduction`.
1. Callbacks, listeners, or background tasks continue to fire after the owning component is disposed and access closed state.
   Look at: event subscriptions, timers, or completion callbacks registered during setup. Settles it: check whether `dispose` cancels each registration and whether callbacks guard against closed state; `Read`.
1. Teardown deletes persisted keys or cached state while an in-memory flag remains set, letting a later UI callback rewrite the deleted state back to storage.
   Look at: every `clear*` or `removeItem` call during disconnect, sign-out, or reset, and all write helpers guarded by a readiness or reconciliation boolean. Settles it: trace post-teardown user actions against the write helper's guard flag; `Deduction` or `Read`.
1. A resource swap notifies listeners before assigning the new handle, so re-entrant `dispose()` closes the old handle twice and leaks the new one.
   Look at: swap or reconnect helpers that allocate a replacement handle, notify observers, and then assign the field. Settles it: trace a listener invoking `dispose()` during the notification call; `Deduction`.

## Hypothesis templates

- "If `<fallible_call>` fails at `<file:line>`, the `<resource>` opened on line `<open_line>` is leaked without being closed."
- "Calling `<reinit_method>` a second time overwrites `<handle_field>` without closing or canceling the previous instance."
- "Function `<factory_fn>` closes `<resource>` in its `finally`/`defer` block even when ownership was returned to `<caller>`."
- "After `<owner>.dispose()` runs, callback `<callback>` can still fire and access closed `<resource>`."
- "After `<teardown_fn>` clears persisted `<storage_key>`, an unreset `<guard_flag>` lets `<ui_action>` write stale state back to storage."
- "In `<swap_fn>`, notifying `<listener_call>` before assigning `<handle_field> = <next_handle>` leaks `<next_handle>` if a listener calls `dispose()`."
