# Testability Refactoring Backlog

This backlog tracks candidates that are not currently active. Keep active
implementation plans as separate files under `docs/plans/`; move completed
plans into `docs/plans/archive/`.

## Candidates

Candidates are listed in suggested priority order.

### 1. Memory-cache persistence

- Location: `src/memoryCache.ml`, `setup`, `flush_db`, and flush-thread lifecycle.
- Persistence ordering and dirty-state handling lack direct coverage. Shared
  mutable resource and upload-queue tables make this a larger extraction.
- Introduce a testable persistence boundary while making snapshot and locking
  behavior explicit. Separate flush decisions from periodic scheduling.
- Cover clean-cache no-op behavior, persistence ordering and failures, mutations
  during flushing, stop behavior, and restoration of persisted metadata,
  resources, upload entries, and identifier counters.

### 2. Background folder fetching

- Location: `src/backgroundFolderFetching.ml`.
- A small follow-up candidate for testing folder selection, callback dispatch,
  and stop decisions without global state or real sleeps and threads.
- Separate one fetch step and polling decisions from thread startup and runtime
  wiring.
- Cover empty selection, selected-folder callback paths, callback failures, and
  stop behavior.
