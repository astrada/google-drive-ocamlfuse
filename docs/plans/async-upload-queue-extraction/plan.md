# Extract Async Upload Queue Policy

## Goal

Make enqueue policy, individual upload jobs, and queue draining independently
testable without global context, real threads, sleeps, or a database. Preserve
the existing `UploadQueue` public API and production behavior.

This is the active plan for the async upload queue candidate from the
testability backlog. Implementation has not started.

## Current Behavior

`src/uploadQueue.ml` combines cache operations, `ConcurrentUploadQueue`, a
concrete `ThreadPool.t`, polling, and worker execution:

- `queue_resource` looks up the resource first. An existing entry suppresses
  insertion. Otherwise, a positive queue limit causes repeated count checks
  and one-second waits until the count is below the limit. Zero and negative
  limits skip counting. The inserted entry has ID `0L`, state `ToUpload`, and
  the current Unix timestamp; the cache assigns its persisted ID.
- `upload_resource` selects an entry and submits a job. The job changes the
  queue entry to `Uploading`, invokes the upload callback with its resource
  ID, and deletes the entry on success. A callback exception restores the
  queue entry to `ToUpload` and is re-raised.
- `poll_upload_queue` checks the stop flag before each one-second delay and
  selection. After a stop request it continues polling until the total entry
  count is zero, then shuts down the pool. The count includes uploading entries.
- Startup creates the pool and polling thread and stores the thread handle in
  `Context`; stopping only sets the flag.

The upload callback and its retry policy already belong to the tested Drive
upload modules. Queue failure recovery changes an upload-entry state, not a
`CacheData.Resource.State` value.

## Scope and Constraints

Keep cache backend selection, global state, thread creation, pool management,
and context updates in `src/uploadQueue.ml`. Keep the three signatures in
`src/uploadQueue.mli` unchanged. No changes to configuration, OAuth, Drive
upload execution, database schema, or `ThreadPool` are required.

Preserve these existing limitations explicitly:

- Duplicate lookup and insertion are separate operations. Capacity checking
  and insertion are also separate; neither guarantees atomic behavior across
  concurrent producers. Do not add a second duplicate lookup after waiting.
- Selection does not reserve a row. The `Uploading` transition happens inside
  the submitted worker, so delayed worker startup can permit reselection.
- Duplicate lookup differs by backend: memory cache matches any state, while
  SQLite matches only `ToUpload`. The core must honor the lookup result, not
  introduce its own state filter or claim backend parity.
- Neither backend promises FIFO selection. Keep selection delegated to cache.
- A repeatedly failing upload can prevent draining indefinitely. Do not add
  retry limits, cancellation, enqueue rejection after stop, or drain timeouts.

These are separate correctness candidates, not behavior changes to bundle with
the extraction.

## Proposed Boundary

Add `src/uploadQueueCore.ml` and `src/uploadQueueCore.mli` using the existing
`PORTS` / `Make` pattern. Keep this module independent of `Context`,
`ConcurrentGlobal`, `ThreadPool`, and direct calls to `Thread` or `Unix`.

Cache ports should mirror the six existing `Cache.UploadQueue` operations:
resource lookup, next-entry selection, insertion, state update, deletion, and
total count. Keep `CacheData.t` explicit in these operations, matching the
existing adapters. Add injected `now : unit -> float` and
`delay : float -> unit` ports for deterministic enqueue waits and polling.

Pass worker lifecycle capabilities explicitly in a small runtime record:

- `upload_resource_by_id : int64 -> unit`
- `submit : (unit -> unit) -> unit`
- `is_stopping : unit -> bool`
- `shutdown : unit -> unit`

The production adapter obtains the current upload callback and pool at the
same points as today. `is_stopping` reads the current global flag on every
iteration. `shutdown` retains pending-thread logging and the concrete pool
shutdown call. Keep ordinary diagnostic logging at equivalent points without
making exact log strings part of the test contract.

Expose focused operations from the functor:

1. `queue_resource`: preserve duplicate lookup, optional capacity wait, and
   insertion ordering, using injected time and delay.
2. `execute_entry`: mark `Uploading`, call the upload callback, and delete on
   success; restore `ToUpload` and re-raise only for callback failures.
3. `dispatch_next`: select once and submit a closure for `execute_entry` only
   when an entry exists. Do not execute or mark the entry before submission.
4. `poll_step`: check the stop flag and, only when stopping, the total count.
   Return `Stop` for an empty draining queue; otherwise delay one second,
   dispatch once, and return `Continue`.
5. `run`: repeat `poll_step`, then invoke shutdown once. Preserve the existing
   outer `Exit` handling as well: an `Exit` raised by a polling dependency
   currently reaches the shutdown path, while other polling exceptions escape.

Preserve the capacity-wait loop's existing `Exit` catch boundary too. Replacing
sentinel exits with explicit decisions must not accidentally change how an
`Exit` from a dependency is handled. Keep state-update and deletion failures
outside the upload callback recovery handler, as in the current code.

## Tests

Add `test/testUploadQueue.ml` and register its `suite` in
`test/testSuite.ml`. Use local fake state, scripted counts, a fixed clock,
captured job closures, and an ordered event trace. Fake delays must advance
scripted state or fail promptly on unexpected calls; tests must never block.

| Area | Cases and observable expectations |
| --- | --- |
| Duplicate lookup | `Some entry` causes no count, delay, clock read, or insertion; suppression follows the port result even for an `Uploading` entry. |
| Unlimited enqueue | Both zero and negative limits insert without count or delay. Assert resource ID, initial ID, state, and fixed timestamp. |
| Bounded enqueue | Below limit inserts immediately; equal to or above limit waits and rechecks until below. Read the timestamp only after waiting; insert once and do not repeat duplicate lookup. |
| Selection | Empty selection submits nothing; selected entry submits exactly one deferred job, with no state changes until it runs. |
| Worker success | Assert `Uploading -> callback(resource_id) -> delete(original entry)` ordering, distinguishing entry ID from resource ID. |
| Worker failure | Callback failure restores `ToUpload`, skips deletion, and propagates the same exception. A subsequent successful attempt deletes the entry. |
| Other worker errors | Initial state-update failure prevents upload; deletion failure does not restore `ToUpload`; recovery-update failure retains the current exception propagation behavior. |
| Normal polling | No drain count when stop is false; delay precedes selection even when no entry is selected. |
| Draining | Stop with pending entries continues dispatching; stop with only an in-flight entry continues waiting even when selection is empty. Stop with zero entries performs no delay or selection. |
| Loop lifecycle | Script a stop request between iterations and pending counts down to zero; assert shutdown occurs once after draining. Cover immediate empty shutdown, polling `Exit` reaching shutdown, and other polling failures escaping. |
| Enqueue errors | Lookup/count/insert failures propagate according to their existing catch boundaries; preserve capacity-wait handling of `Exit`. |

Captured jobs allow a drain test to keep an entry in flight across iterations
without real concurrency. These tests validate policy and ordering, not
atomicity, scheduler fairness, database persistence, or thread safety.

## Implementation Sequence

- [ ] Add the core interface and implementation, preserving exception scopes
  and operation order from `uploadQueue.ml`.
- [ ] Add deterministic enqueue, worker, dispatch, and drain tests, including
  the full scripted run-to-shutdown path.
- [ ] Wire `UploadQueue` to the core through concrete cache/time adapters and
  lifecycle closures. Keep startup, stop signaling, and public signatures.
- [ ] Register the suite and review the diff for moved policy that still
  accesses globals or starts real threads in tests.
- [ ] Update affected `docs/agent-docs/upload-queue-*.md` pages and architecture
  references to describe the resulting ownership and call flow. Configuration
  semantics stay unchanged, so no configuration wiki change is expected.
- [ ] Format changed OCaml files with the repository's ocamlformat settings.
- [ ] Run `dune build @install`, then `dune runtest`, sequentially.

## Acceptance and Validation

The new suite must run without OAuth credentials, a live Drive connection,
FUSE, real waits, or queue threads. Existing upload dispatch, upload worker
bridge, runtime services, and thread-pool tests must continue to pass.

Review production wiring for the unchanged one-second cadence, pool size,
callback selection, exception boundaries, stop flag reads, and thread handle
storage. When a configured live environment is available, manually smoke-test
an async upload and unmount with pending uploads outside the sandbox; report
whether that validation was performed rather than implying unit tests cover
the real mount lifecycle.

Completion requires the extracted core, production wiring, registered tests,
current architecture documentation, and successful build/test checks. Then
move this plan to `docs/plans/archive/` and update the plan indexes.
