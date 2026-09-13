# Testability Refactoring Backlog

This backlog tracks candidates that are not currently active. Keep active
implementation plans as separate files under `docs/plans/`; move completed
plans into `docs/plans/archive/`.

## Candidates

Candidates are listed in suggested priority order.

### 1. Resource-specific retry

- Location: `src/drive.ml`, `with_retry`.
- The retry loop combines remote metadata refresh, cache updates, resource-state
  selection, global retry settings, and backoff. Existing upload-worker tests
  fake this boundary rather than exercising its behavior.
- Extract a small core using the existing `PORTS`/functor pattern, with explicit
  retry settings and fakeable refresh, cache-update, and delay operations.
- Cover retry exhaustion, permanent failures, refresh failures, passing the
  refreshed resource into the next attempt, upload/download state selection,
  and cache-update ordering.

### 2. Async upload queue

- Location: `src/uploadQueue.ml`.
- Queue scheduling and failure recovery lack a dedicated unit suite, while
  upload dispatch and execution already have extracted, tested cores.
- Separate enqueue policy, individual worker execution, and drain decisions
  from the polling loop, global state, and concrete thread pool.
- Cover duplicate enqueue suppression, bounded and unlimited queues, waiting
  for capacity, empty selection, successful-entry deletion, failure restoring
  `ToUpload`, and draining pending uploads before pool shutdown.

### 3. OAuth request execution

- Location: `src/oauth2.ml`, `do_request`.
- Request recovery combines global context, authenticated sessions, token
  persistence, proxy refresh, and backoff.
- Isolate request execution and recovery policy behind narrow dependencies for
  session execution, state access, token persistence, proxy refresh, and delays.
  Keep interactive authorization flows outside this candidate's scope.
- Cover transient-error retries and exhaustion, non-retryable failures,
  invalid-token rejection, proxy refresh limits, and persistence only when the
  access token changes.

### 4. Memory-cache persistence

- Location: `src/memoryCache.ml`, `setup`, `flush_db`, and flush-thread lifecycle.
- Persistence ordering and dirty-state handling lack direct coverage. Shared
  mutable resource and upload-queue tables make this a larger extraction.
- Introduce a testable persistence boundary while making snapshot and locking
  behavior explicit. Separate flush decisions from periodic scheduling.
- Cover clean-cache no-op behavior, persistence ordering and failures, mutations
  during flushing, stop behavior, and restoration of persisted metadata,
  resources, upload entries, and identifier counters.

### 5. Background folder fetching

- Location: `src/backgroundFolderFetching.ml`.
- A small follow-up candidate for testing folder selection, callback dispatch,
  and stop decisions without global state or real sleeps and threads.
- Separate one fetch step and polling decisions from thread startup and runtime
  wiring.
- Cover empty selection, selected-folder callback paths, callback failures, and
  stop behavior.
