# Extract Drive Resource Retry

## Goal

Extract `Drive.with_retry` into a focused `DriveResourceRetry` module with
direct unit coverage for resource refresh and retry policy. Preserve existing
behavior and the internal `Drive.with_retry` call shape.

Status: completed.

## Completion And Validation

- Added `DriveResourceRetry` and production ports; `Drive.with_retry` is a
  polymorphic alias with unchanged callers and public interface.
- Added 20 deterministic tests covering retry budgets, refresh propagation,
  original-state selection, recovery failures, and session continuity.
- Updated agent documentation to describe the extracted core.
- Formatted touched OCaml files with ocamlformat 0.29.0.
- `opam exec --switch=5.5.0 -- dune build @install` passed.
- `opam exec --switch=5.5.0 -- dune runtest` passed: 358 tests. Tests ran outside
  the sandbox because dependency initialization requires `getifaddrs`.
- Validation used the installed OCaml 5.5.0 switch because the default
  sanitizer-enabled toolchain failed during compiler discovery.
- No live Drive/FUSE tests were run.

## Current Behavior And Scope

`src/drive.ml` owns the resource-specific retry loop. It retries a session
computation built from a cached resource, refreshes remote metadata after a
temporary failure, saves the refreshed resource, and supplies it to the next
attempt.

Callers include:

- upload execution through `DriveUploadWorkerBridge`
- local-content materialization for views, reads, writes, and rename replacement
- direct and memory-buffer streaming
- deferred read-ahead requests through `DriveStreamingPorts`

The existing upload-worker tests fake `with_resource_retry`; they verify the
bridge contract, not the production retry loop. `DriveRequestHandling` tests
cover default request retry and exception translation, which are separate
responsibilities.

This extraction covers only resource-specific retry orchestration. It does
not change OAuth retries, default exception translation, queue behavior,
download materialization, resource mapping rules, or caller retry boundaries.
Do not introduce new config settings or change the public `src/drive.mli`.

## Behavior To Preserve

1. Start with retry index zero and execute the callback with the original
   resource. Return its result and session on success; retain a polymorphic
   result type for both content-path and unit-returning callers.
2. Catch only `Utils.Temporary_error` for retry. Other exceptions propagate
   unchanged; this loop does not normalize raw GAPI exceptions.
3. If the retry index is at least the current retry limit, raise the existing
   `DriveMutations.IO_error` exception without waiting or refreshing. A limit
   of zero allows the initial attempt but no retries.
4. Before each retry, wait with the current zero-based retry index.
5. Read the remote id from the current attempt's resource using the existing
   `Option.get` behavior, then fetch remote metadata. Preserve the existing
   missing-id failure and its position after the wait.
6. Wrap the metadata fetch in `with_retry_default`, as production currently
   does. Its retry budget and exception translation remain independent of the
   outer resource retry loop.
7. Choose the refreshed state from the **original** resource: `ToUpload` stays
   `ToUpload`; every other original state, including `Uploading`, selects
   `ToDownload`. Preserve this rule across successive refreshes.
8. Map the fetched file onto the current resource, using the chosen state,
   then save the mapped resource into the current context's cache.
9. Log the incremented retry count, current maximum, original resource id,
   and the existing uploading/downloading verb; invoke the next attempt with
   the mapped resource.
10. Failures in backoff, metadata refresh, mapping, or cache persistence escape
    the recovery path. Do not add a catch around the recovery sequence that
    would turn such failures into another outer retry.

Keep the current `Utils.try_with_m` and session-bind structure. In particular,
`f resource` constructs the attempt before `try_with_m` executes it; an
exception raised during callback construction is not newly made retryable.
Recovery starts from the session supplied to the failed attempt, and a
successful refresh passes its returned session into the next attempt.

## Proposed Module Boundary

Add `src/driveResourceRetry.ml` and `src/driveResourceRetry.mli`:

```ocaml
exception IO_error

module type PORTS = sig
  val max_retries : unit -> int
  val wait_exponential_backoff : int -> unit

  val fetch_file_with_default_retry :
    string -> GapiDriveV3Model.File.t GapiMonad.SessionM.m

  val update_resource_from_file :
    state:CacheData.Resource.State.t ->
    CacheData.Resource.t ->
    GapiDriveV3Model.File.t ->
    CacheData.Resource.t

  val save_resource : CacheData.Resource.t -> unit
end

module Make (P : PORTS) : sig
  val with_retry :
    (CacheData.Resource.t -> 'a GapiMonad.SessionM.m) ->
    CacheData.Resource.t ->
    'a GapiMonad.SessionM.m
end
```

Alias `IO_error` to `DriveMutations.IO_error` in the implementation so existing
exception identity is preserved. Keep the retry log in the core, using the
existing logging helper and message.

Use operation ports rather than introducing a runtime record. The loop does
not need a cache handle or config record directly. `save_resource` obtains the
current cache at save time, and the mapping port retains the existing context
and clock access. This preserves dependency timing instead of capturing context
when the retry computation is constructed. `max_retries ()` continues reading
the current setting at the existing decision and logging points.

The fetch port deliberately includes default retry: its contract is a complete
metadata fetch with the existing request-level policy. Resource retry owns the
outer attempt count, refresh ordering, and state selection. Keep mapping and
saving as separate ports so their inputs and ordering are directly testable.

## Production Wiring

At the current `with_retry` definition in `src/drive.ml`, add
`DriveResourceRetryPorts` and instantiate `ResourceRetryOps`.

Wire the ports to:

- `max_retries () = !Utils.max_retries`
- `GapiUtils.wait_exponential_backoff`
- `with_retry_default (FilesResource.get ~supportsAllDrives:true
  ~std_params:file_std_params ~fileId)` for metadata fetch
- the existing `update_resource_from_file ~state` helper
- `Context.get_ctx ()` followed by `update_cached_resource context.Context.cache`
  for persistence

Replace the loop with `let with_retry = ResourceRetryOps.with_retry`. Keep the
alias polymorphic and leave all existing callers and their ports unchanged.
In particular, preserve the read-ahead adapter's `fun _ -> request`: that
caller deliberately reuses a prebuilt request rather than rebuilding it from
the refreshed row. No resource-key headers or other request options are added
in this extraction.

## Unit Test Plan

Add `test/testDriveResourceRetry.ml` and register its `suite` in
`test/testSuite.ml`. Reuse `DriveTestSupport` resource/file fixtures, session
helpers, and trace support. Keep fake port state and scripted failures local
to the new suite and reset them between tests. No real network, cache database,
global context initialization, global retry-setting mutation, or sleeps are
needed.

Cover these observable behaviors:

- First-attempt success returns an arbitrary result with no recovery effects.
- One and multiple temporary failures eventually succeed, with exact attempt
  counts, wait indexes, and `attempt -> wait -> fetch -> map -> save -> attempt`
  ordering.
- Exhaustion raises the existing `IO_error`; zero and positive limits allow
  exactly one initial attempt plus the configured number of retries, with no
  extra refresh after exhaustion.
- Non-temporary exceptions, including a raw GAPI request exception, propagate
  without recovery effects.
- Refresh receives the current resource's remote id; mapping receives the
  current resource and fetched file; saving and the next attempt receive the
  exact mapped resource. Use distinct fixtures across successive retries.
- Original `ToUpload` selects `ToUpload`; table-driven cases for all other
  resource states select `ToDownload`. Have the fake mapper return a resource
  with a different state in a multi-retry case to prove the decision continues
  to use the original input.
- Failures from wait, fetch, mapping, and save propagate and prevent subsequent
  recovery steps. Include `Utils.Temporary_error` from fetch or save to prove
  the outer loop does not retry recovery failures.
- Missing remote id preserves the existing failure after backoff and performs
  no fetch, mapping, save, or second attempt.
- Callback-construction failures remain outside the retry catch; constructing
  an ordinary deferred attempt performs no wait, fetch, or save.
- Session continuity is preserved: inspect the request's returned session
  directly, using distinct session markers for refresh and the successful
  attempt. Verify refresh starts with the failed attempt's input session and
  the next attempt receives the refresh result session.

Existing `DriveRequestHandling` tests remain responsible for the inner default
retry algorithm. Existing bridge, streaming, download, read, and mutation
suites continue to verify their own caller contracts. Review production wiring
explicitly: those fake-port tests do not exercise the concrete adapter.

## Implementation Steps

1. Add the core and matching interface, preserving the existing loop structure
   and exception alias. Add the production ports and replace the `Drive` body.
2. Add the focused unit suite and register it. Implement the failure-path,
   state-selection, and session tests above using deterministic fake ports.
3. Update agent documentation to describe the implemented boundary:
   `docs/agent-docs/architecture.md`, `repo-map.md`,
   `drive-upload-resource-with-retry.md`, `drive-download-resource.md`, and
   `drive-upload-path.md`. Check other references to `with_retry` for source
   ownership descriptions that need adjustment. No user-facing wiki changes
   are expected for this behavior-preserving extraction.
4. Format touched OCaml files with the checked-in ocamlformat settings. New
   files need explicit formatting if they are not yet tracked by the formatting
   script. Dune discovers modules automatically; no stanza changes are expected.
5. Run `dune build @install`, then `dune runtest` sequentially. Run
   `git diff --check` and review the production fetch arguments, context-access
   timing, exception identity, and unchanged callers.
6. After implementation and validation, archive this plan and update the plan
   indexes according to `docs/plans/README.md`.

## Acceptance Criteria

- `DriveResourceRetry` owns the resource retry policy and has no direct
  `Context`, cache I/O, network, real backoff, or global retry-setting access.
- `Drive.with_retry` remains an internal polymorphic alias, and `drive.mli`
  and caller interfaces remain unchanged.
- Tests cover the retry budget, refresh ordering, original-state rule,
  resource propagation, recovery failures, and session behavior.
- Default retry and OAuth retry remain separate and unchanged.
- Updated documentation describes the current implemented architecture.
- Formatting, `dune build @install`, `dune runtest`, and `git diff --check` pass.

Live Drive/FUSE validation is not required for the extraction as scoped: no
request shape or filesystem behavior changes are intended. Unit tests do not
establish real network or mount correctness. Any behavior change discovered
during implementation should be recorded separately rather than folded into
this extraction.
