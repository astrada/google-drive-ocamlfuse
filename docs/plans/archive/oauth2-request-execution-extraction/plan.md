# Extract OAuth Request Execution and Recovery Policy

## Goal

Extract the session execution and recovery policy currently implemented by
`Oauth2.do_request` into a focused `Oauth2Request` module with direct unit
coverage. Preserve the existing `Oauth2.do_request` call shape, exception
identity, retry behavior, and token-persistence behavior.

Status: completed.

## Completion And Validation

- Added `Oauth2Request` and production ports in `Oauth2`; `Oauth2.do_request`
  and `Oauth2.InvalidRefreshToken` retain their existing public shape and
  exception identity.
- Added `test/testOauth2Request.ml` covering transient retries and exhaustion,
  offline and non-retryable failures, invalid refresh tokens, proxy refresh
  limits, conditional token persistence, and recovery-handler placement.
- Updated agent documentation for the new module ownership and test map.
- Formatted touched OCaml files with the checked-in ocamlformat settings.
- `dune build @install` passed.
- `dune runtest` passed: 403 tests.
- `git diff --check` passed.
- No live Drive/FUSE or OAuth validation was run.

## Current Behavior And Scope

`src/oauth2.ml` owns:

- `do_request`, the authenticated request wrapper used throughout `Drive`
- interactive authorization in `get_access_token`
- explicit token refresh in `refresh_access_token`

`do_request` combines several responsibilities:

- reads the current context state, GAPI config, and curl state on every attempt
- builds an OAuth2 session context from the saved access and refresh tokens
- executes the caller's session computation through
  `GapiConversation.with_session`
- persists the access token returned by a successful session when it differs
  from the saved token
- classifies CURL/network failures, offline failures, temporary errors, invalid
  refresh tokens, unauthorized responses, and service errors
- retries temporary failures with exponential backoff and handles GAE-proxy
  token refresh

Existing `DriveRequestHandling` tests cover Drive-specific exception mapping and
default request retries. They do not cover the outer OAuth session wrapper.

This extraction covers only `do_request`. Do not move or change interactive
authorization flows, device/headless/loopback prompts, `get_access_token`,
`refresh_access_token`, `GaeProxy`, `LoopbackServer`, or the public
`src/oauth2.mli` surface. Do not introduce new config settings or new retry
behavior.

## Behavior To Preserve

1. `Oauth2.do_request` keeps its polymorphic type:
   `(GapiConversation.Session.t -> 'a * GapiConversation.Session.t) -> 'a * GapiConversation.Session.t`.
2. Start the retry count at zero. Each attempt reads the saved access token,
   saved refresh token, GAPI config, and curl state from the current context;
   do not capture them once when `do_request` is called.
3. Execute the caller's computation with an OAuth2 auth context built from the
   saved access token and saved refresh token, using the current context's GAPI
   config and curl state.
4. On a successful session, extract the returned access token with the existing
   `option_get` behavior. When it differs from the current saved access token,
   update the saved token and persist the state. Do not persist when the token
   is unchanged. Preserve the existing placement of this update inside the
   session callback and inside the recovery `try` scope.
5. Keep the single shared retry counter across all retry paths. Temporary CURL
   failures, `Utils.Temporary_error`, and the one allowed proxy-refresh retry
   all advance the same count.
6. For `Failure message`:
   - temporary CURL errors are
     `CURLE_OPERATION_TIMEOUTED`, `CURLE_COULDNT_CONNECT`,
     `CURLE_SSL_CONNECT_ERROR`, `CURLE_SEND_ERROR`, and `CURLE_RECV_ERROR`;
   - retry with the current zero-based count as the backoff index while
     `n < max_retries`;
   - when exhaustion is reached, raise the original `Failure` without another
     wait or attempt;
   - offline errors (`CURLE_COULDNT_RESOLVE_HOST` and
     `CURLE_COULDNT_RESOLVE_PROXY`) are not retried and raise the original
     `Failure`;
   - other `Failure` values are not retried and raise unchanged.
7. Map `GapiOAuth2.InvalidGrant`, `InvalidRequest`, and `DeletedClient` to the
   existing `InvalidRefreshToken` exception without retrying or refreshing.
   Preserve the exception identity exposed as `Oauth2.InvalidRefreshToken`.
8. For `GapiRequest.Unauthorized` and `GapiRequest.RefreshTokenFailed`, allow
   exactly one GAE-proxy refresh only when the retry count is zero and both
   configured client id and client secret equal `GaeProxy.gae_proxy_mode`.
   Otherwise fail with the existing
   `"Cannot access resource: Refreshing token was not enough"` message. After a
   proxy refresh, retry with count `n + 1` without a backoff wait or
   `max_retries` check. A second unauthorized result must fail, and a prior
   retry for any reason must prevent the proxy refresh.
9. `Utils.Temporary_error` retries while `n < max_retries` using the same
   backoff and logging sequence as temporary CURL failures; exhaustion raises
   the original exception.
10. `GapiService.ServiceError` retains its existing JSON serialization of the
    request error and raises `Failure` with that serialized message. It is not
    retried.
11. Preserve the existing log messages and ordering, including retry counts,
    maximum retry values, `"Offline"`, `"Giving up"`, `"Invalid refresh token"`,
    and `"ServiceError"`.
12. Exceptions raised while reading state or persisting tokens remain inside
    the existing recovery `try` scope. Exceptions raised by the proxy refresh
    itself propagate without being caught by the same handler.

## Proposed Module Boundary

Add `src/oauth2Request.ml` and `src/oauth2Request.mli`:

```ocaml
exception InvalidRefreshToken

module type PORTS = sig
  val run_session :
    access_token:string ->
    refresh_token:string ->
    (GapiConversation.Session.t -> 'a * GapiConversation.Session.t) ->
    'a * GapiConversation.Session.t

  val last_access_token : unit -> string
  val refresh_token : unit -> string
  val client_id : unit -> string
  val client_secret : unit -> string
  val proxy_mode : string
  val save_access_token : string -> unit
  val refresh_proxy_access_token : unit -> unit
  val max_retries : unit -> int
  val wait_exponential_backoff : int -> unit
end

module Make (P : PORTS) : sig
  val do_request :
    (GapiConversation.Session.t -> 'a * GapiConversation.Session.t) ->
    'a * GapiConversation.Session.t
end
```

Keep the recovery loop, classification helpers, logging, service-error
serialization, and the "persist only when the token changed" comparison in the
core. `run_session` owns the GAPI conversation call and auth-context
construction, including reading the current GAPI config and curl state.
`save_access_token` is unconditional persistence; the core decides whether to
call it. `max_retries` and `wait_exponential_backoff` are function ports so
settings and delays are read at the existing decision points.

Alias `InvalidRefreshToken` in `src/oauth2.ml` so the exception identity
remains `Oauth2.InvalidRefreshToken` for all existing matches.

## Production Wiring

In `src/oauth2.ml`, define production ports and instantiate the functor in place
of the current `do_request` body:

- `run_session ~access_token ~refresh_token` reads `Context.get_ctx ()`, builds
  the existing OAuth2 auth context and calls `GapiConversation.with_session`
  with the context's GAPI config and curl state.
- `last_access_token`, `refresh_token`, `client_id`, and `client_secret` read
  from the current context's state/config lenses.
- `proxy_mode = GaeProxy.gae_proxy_mode`.
- `save_access_token` updates the current context's `last_access_token` lens and
  calls `Context.save_state_from_context`.
- `refresh_proxy_access_token = GaeProxy.refresh_access_token`.
- `max_retries () = !Utils.max_retries`.
- `wait_exponential_backoff = GapiUtils.wait_exponential_backoff`.

Define `let do_request = Oauth2RequestOps.do_request`. Leave
`get_access_token` and `refresh_access_token` and the public `src/oauth2.mli`
interface unchanged. Keep all existing callers in `Drive` and `bin/` using
`Oauth2.do_request`.

## Unit Test Plan

Add `test/testOauth2Request.ml` and register its `suite` in
`test/testSuite.ml`. Use local fake ports with an ordered event trace and
scripted exceptions. No real network, context, state files, sleeps, or proxy
refresh are needed. Build sessions with the existing GAPI session type and
OAuth2 auth context; do not mutate `Utils.max_retries` or `Context`.

Cover these observable behaviors:

- Successful execution returns the callback's arbitrary result and session and
  invokes the callback once.
- Each attempt passes the currently saved access and refresh tokens to
  `run_session`; changing the fake state between attempts is observed.
- A changed access token returned by a successful session triggers exactly one
  `save_access_token` with that token; an unchanged token triggers no save.
  Verify that the save occurs during the session callback and before the result
  is returned.
- Each temporary CURL error message retries with the expected zero-based wait
  indexes until success. Exhaustion uses exactly `max_retries` waits and
  `max_retries + 1` attempts, raises the original `Failure`, and performs no
  extra wait or attempt. Also cover a zero retry budget.
- Offline CURL failures and non-temporary `Failure` values propagate with no
  wait and no retry. Verify classification precedence when relevant.
- `Utils.Temporary_error` retries and exhausts with the same attempt/wait
  ordering and raises the original exception.
- `InvalidGrant`, `InvalidRequest`, and `DeletedClient` each raise
  `Oauth2Request.InvalidRefreshToken` without waits, proxy refresh, or retry.
- In GAE-proxy mode with matching client id and secret at count zero,
  Unauthorized/RefreshTokenFailed calls the proxy refresh once and retries with
  count one using freshly read state tokens. Success after that refresh still
  performs token persistence when needed.
- Non-proxy credentials, missing matching client id or secret, a second
  unauthorized failure, and an unauthorized failure reached after a prior
  temporary retry all fail with the existing message and do not refresh.
- Proxy refresh exceptions propagate without retry. The proxy refresh path does
  not wait and is not blocked by a zero `max_retries` value.
- Service errors become `Failure` with the existing serialized JSON message and
  are not retried.
- Callback failures perform no token persistence; persistence failures follow
  the existing recovery handlers and are not silently swallowed.
- Generic non-matching exceptions propagate unchanged with no wait or refresh.

Keep tests serial because logging and any shared fake state are process-global.
Do not assert on log output; use port traces and returned/raised values.

Existing `DriveRequestHandling` tests remain responsible for Drive-specific
exception mapping and inner default retry. Review production wiring explicitly:
the fake-port tests do not exercise the concrete `Context` and
`GapiConversation` adapters.

## Implementation Steps

1. Add `Oauth2Request` with the ports and functor, preserving the existing
   control flow, exception matching order, messages, and token-update
   placement.
2. Replace the `do_request` body in `src/oauth2.ml` with production ports and
   the `InvalidRefreshToken` alias. Leave interactive auth flows unchanged.
3. Add the focused unit suite and register it in `test/testSuite.ml`.
4. Update agent documentation that describes OAuth request ownership and the
   module/test map: `docs/agent-docs/architecture.md`,
   `docs/agent-docs/repo-map.md`, and `docs/agent-docs/workflows.md`. Keep the
   user-facing wiki unchanged unless implementation reveals a behavior change.
5. Format touched OCaml files with the checked-in ocamlformat settings.
6. Run `dune build @install`, then `dune runtest` sequentially. Run
   `git diff --check` and review exception identity, token persistence, retry
   counter sharing, and the unchanged callers.
7. After implementation and validation, archive this plan and update the plan
   indexes according to `docs/plans/README.md`.

## Acceptance Criteria

- `Oauth2Request` owns request execution and recovery policy without direct
  `Context`, `GaeProxy`, `GapiConversation.with_session`, real backoff, or
  global retry-setting access.
- `Oauth2.do_request` and `src/oauth2.mli` remain unchanged for callers, and
  `Oauth2.InvalidRefreshToken` retains the same exception identity.
- Tests cover transient retries and exhaustion, non-retryable failures, offline
  and service-error handling, invalid-token rejection, proxy refresh limits,
  shared retry counting, and conditional token persistence.
- Interactive authorization flows remain outside the extracted core.
- Updated documentation describes the current architecture.
- Formatting, `dune build @install`, `dune runtest`, and `git diff --check`
  pass.

Live Drive/FUSE and OAuth validation is not required for this
behavior-preserving extraction, but the test suite does not establish real
network, proxy, or token-round-trip correctness. Record any behavior change
discovered during implementation separately rather than folding it into this
extraction.
