open OUnit
module Trace = DriveTestSupport.Trace

let session = DriveTestSupport.session
let pipe () = GapiPipe.OcamlnetPipe.create ()

let single_error reason =
  { GapiError.SingleError.empty with GapiError.SingleError.reason }

let request_error errors =
  { GapiError.RequestError.errors; code = 500; message = "error" }

module FakePorts = struct
  let trace = Trace.create ()
  let max_retries_value = ref 2
  let access_token = ref "token-0"
  let refresh_token_value = ref "refresh-0"
  let client_id_value = ref "client"
  let client_secret_value = ref "secret"
  let proxy_mode_value = "gae-proxy"
  let outcomes : (unit -> exn option) list ref = ref []
  let next_token : string option ref = ref None
  let save_failures : exn list ref = ref []
  let proxy_refresh_failure : exn option ref = ref None

  let reset () =
    Trace.reset trace;
    max_retries_value := 2;
    access_token := "token-0";
    refresh_token_value := "refresh-0";
    client_id_value := "client";
    client_secret_value := "secret";
    outcomes := [];
    next_token := None;
    save_failures := [];
    proxy_refresh_failure := None

  let fail exn = outcomes := !outcomes @ [ (fun () -> Some exn) ]

  let fail_many exns =
    List.iter (fun exn -> outcomes := !outcomes @ [ (fun () -> Some exn) ]) exns

  let max_retries () = !max_retries_value

  let wait_exponential_backoff n =
    Trace.record trace (Printf.sprintf "wait:%d" n)

  let last_access_token () =
    Trace.record trace "last_access_token";
    !access_token

  let refresh_token () =
    Trace.record trace "refresh_token";
    !refresh_token_value

  let client_id () = !client_id_value
  let client_secret () = !client_secret_value
  let proxy_mode = proxy_mode_value

  let save_access_token token =
    Trace.record trace ("save:" ^ token);
    match !save_failures with
    | exn :: rest ->
        save_failures := rest;
        raise exn
    | [] -> access_token := token

  let refresh_proxy_access_token () =
    Trace.record trace "proxy-refresh";
    match !proxy_refresh_failure with
    | Some exn -> raise exn
    | None -> access_token := "proxy-token"

  let session_with token refresh =
    {
      session with
      GapiConversation.Session.auth =
        GapiConversation.Session.OAuth2
          {
            GapiConversation.Session.oauth2_token = token;
            refresh_token = refresh;
          };
    }

  let run_session ~access_token:attempt_token ~refresh_token:attempt_refresh go
      =
    Trace.record trace
      (Printf.sprintf "run:%s:%s" attempt_token attempt_refresh);
    let outcome =
      match !outcomes with
      | [] -> None
      | next :: rest ->
          outcomes := rest;
          next ()
    in
    match outcome with
    | Some exn -> raise exn
    | None ->
        let token =
          match !next_token with Some token -> token | None -> attempt_token
        in
        let result, returned = go (session_with token attempt_refresh) in
        Trace.record trace "run:end";
        (result, returned)
end

module Ops = Oauth2Request.Make (FakePorts)

let set_proxy_credentials () =
  FakePorts.client_id_value := FakePorts.proxy_mode;
  FakePorts.client_secret_value := FakePorts.proxy_mode

let assert_trace expected =
  assert_equal ~printer:(String.concat ", ") expected
    (Trace.events FakePorts.trace)

let run_request () = Ops.do_request (fun session -> ("ok", session))

let expected_success_trace =
  [
    "last_access_token";
    "refresh_token";
    "run:token-0:refresh-0";
    "last_access_token";
    "run:end";
  ]

let test_success () =
  FakePorts.reset ();
  let result, returned_session =
    Ops.do_request (fun session ->
        ("result", { session with GapiConversation.Session.etag = "done" }))
  in
  assert_equal "result" result;
  assert_equal "done" returned_session.GapiConversation.Session.etag;
  assert_trace expected_success_trace

let test_persist_only_when_token_changes () =
  FakePorts.reset ();
  ignore (run_request ());
  assert_trace expected_success_trace;
  FakePorts.reset ();
  FakePorts.next_token := Some "token-1";
  ignore (run_request ());
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "last_access_token";
      "save:token-1";
      "run:end";
    ];
  assert_equal "token-1" !FakePorts.access_token

let test_state_is_read_on_each_attempt () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 1;
  FakePorts.outcomes :=
    [
      (fun () ->
        FakePorts.access_token := "token-1";
        FakePorts.refresh_token_value := "refresh-1";
        Some Utils.Temporary_error);
    ];
  ignore (run_request ());
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "wait:0";
      "last_access_token";
      "refresh_token";
      "run:token-1:refresh-1";
      "last_access_token";
      "run:end";
    ]

let test_temporary_curl_retry message () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 1;
  FakePorts.fail (Failure message);
  ignore (run_request ());
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "wait:0";
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "last_access_token";
      "run:end";
    ]

let test_temporary_curl_exhaustion () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 2;
  let message = "CURLE_OPERATION_TIMEOUTED" in
  FakePorts.fail_many [ Failure message; Failure message; Failure message ];
  assert_raises (Failure message) (fun () -> ignore (run_request ()));
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "wait:0";
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "wait:1";
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
    ]

let test_zero_retry_budget () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 0;
  FakePorts.fail (Failure "CURLE_COULDNT_CONNECT");
  assert_raises (Failure "CURLE_COULDNT_CONNECT") (fun () ->
      ignore (run_request ()));
  assert_trace [ "last_access_token"; "refresh_token"; "run:token-0:refresh-0" ]

let test_offline_failure message () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 5;
  FakePorts.fail (Failure message);
  assert_raises (Failure message) (fun () -> ignore (run_request ()));
  assert_trace [ "last_access_token"; "refresh_token"; "run:token-0:refresh-0" ]

let test_non_temporary_failure message () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 5;
  FakePorts.fail (Failure message);
  assert_raises (Failure message) (fun () -> ignore (run_request ()));
  assert_trace [ "last_access_token"; "refresh_token"; "run:token-0:refresh-0" ]

let test_temporary_error_retry () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 1;
  FakePorts.fail Utils.Temporary_error;
  ignore (run_request ());
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "wait:0";
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "last_access_token";
      "run:end";
    ]

let test_temporary_error_exhaustion () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 1;
  FakePorts.fail_many [ Utils.Temporary_error; Utils.Temporary_error ];
  assert_raises Utils.Temporary_error (fun () -> ignore (run_request ()));
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "wait:0";
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
    ]

let test_invalid_refresh_token exn () =
  FakePorts.reset ();
  FakePorts.fail exn;
  assert_raises Oauth2Request.InvalidRefreshToken (fun () ->
      ignore (run_request ()));
  assert_trace [ "last_access_token"; "refresh_token"; "run:token-0:refresh-0" ]

let test_proxy_refresh_success () =
  FakePorts.reset ();
  set_proxy_credentials ();
  FakePorts.max_retries_value := 0;
  FakePorts.fail (GapiRequest.RefreshTokenFailed session);
  ignore (run_request ());
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "proxy-refresh";
      "last_access_token";
      "refresh_token";
      "run:proxy-token:refresh-0";
      "last_access_token";
      "run:end";
    ]

let test_proxy_refresh_only_once () =
  FakePorts.reset ();
  set_proxy_credentials ();
  FakePorts.fail_many
    [
      GapiRequest.Unauthorized (session, 401, pipe ());
      GapiRequest.RefreshTokenFailed session;
    ];
  assert_raises
    (Failure "Cannot access resource: Refreshing token was not enough")
    (fun () -> ignore (run_request ()));
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "proxy-refresh";
      "last_access_token";
      "refresh_token";
      "run:proxy-token:refresh-0";
    ]

let test_proxy_requires_both_credentials () =
  List.iter
    (fun (client_id, client_secret) ->
      FakePorts.reset ();
      FakePorts.client_id_value := client_id;
      FakePorts.client_secret_value := client_secret;
      FakePorts.fail (GapiRequest.Unauthorized (session, 401, pipe ()));
      assert_raises
        (Failure "Cannot access resource: Refreshing token was not enough")
        (fun () -> ignore (run_request ()));
      assert_trace
        [ "last_access_token"; "refresh_token"; "run:token-0:refresh-0" ])
    [
      ("client", "secret");
      (FakePorts.proxy_mode, "secret");
      ("client", FakePorts.proxy_mode);
    ]

let test_proxy_refresh_blocked_after_prior_retry () =
  FakePorts.reset ();
  set_proxy_credentials ();
  FakePorts.max_retries_value := 2;
  FakePorts.fail_many
    [
      Failure "CURLE_COULDNT_CONNECT";
      GapiRequest.Unauthorized (session, 401, pipe ());
    ];
  assert_raises
    (Failure "Cannot access resource: Refreshing token was not enough")
    (fun () -> ignore (run_request ()));
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "wait:0";
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
    ]

let test_proxy_refresh_failure_propagates () =
  FakePorts.reset ();
  set_proxy_credentials ();
  FakePorts.fail (GapiRequest.Unauthorized (session, 401, pipe ()));
  FakePorts.proxy_refresh_failure := Some (Failure "proxy failed");
  assert_raises (Failure "proxy failed") (fun () -> ignore (run_request ()));
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "proxy-refresh";
    ]

let test_service_error () =
  FakePorts.reset ();
  let error = request_error [ single_error "backendError" ] in
  let message =
    error |> GapiError.RequestError.to_data_model |> GapiJson.data_model_to_json
    |> Yojson.Safe.to_string
  in
  FakePorts.fail (GapiService.ServiceError (session, error));
  assert_raises (Failure message) (fun () -> ignore (run_request ()));
  assert_trace [ "last_access_token"; "refresh_token"; "run:token-0:refresh-0" ]

let test_callback_failure_does_not_persist () =
  FakePorts.reset ();
  FakePorts.next_token := Some "token-1";
  assert_raises (Failure "callback failed") (fun () ->
      ignore (Ops.do_request (fun _session -> failwith "callback failed")));
  assert_trace [ "last_access_token"; "refresh_token"; "run:token-0:refresh-0" ]

let test_persistence_failure_uses_recovery_handlers () =
  FakePorts.reset ();
  FakePorts.max_retries_value := 1;
  FakePorts.next_token := Some "token-1";
  FakePorts.save_failures := [ Utils.Temporary_error ];
  ignore (run_request ());
  assert_trace
    [
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "last_access_token";
      "save:token-1";
      "wait:0";
      "last_access_token";
      "refresh_token";
      "run:token-0:refresh-0";
      "last_access_token";
      "save:token-1";
      "run:end";
    ]

let test_other_exception_propagates () =
  FakePorts.reset ();
  let exn = GapiRequest.NotFound (session, 404, pipe ()) in
  FakePorts.fail exn;
  assert_raises exn (fun () -> ignore (run_request ()));
  assert_trace [ "last_access_token"; "refresh_token"; "run:token-0:refresh-0" ]

let suite =
  "Oauth2Request tests"
  >::: [
         "success" >:: test_success;
         "persist_only_when_token_changes"
         >:: test_persist_only_when_token_changes;
         "state_is_read_on_each_attempt" >:: test_state_is_read_on_each_attempt;
         "temporary_curl_retry" >:: test_temporary_curl_retry "CURLE_SEND_ERROR";
         "temporary_error_retry" >:: test_temporary_error_retry;
         "temporary_curl_exhaustion" >:: test_temporary_curl_exhaustion;
         "temporary_error_exhaustion" >:: test_temporary_error_exhaustion;
         "zero_retry_budget" >:: test_zero_retry_budget;
         "proxy_refresh_success" >:: test_proxy_refresh_success;
         "proxy_refresh_only_once" >:: test_proxy_refresh_only_once;
         "proxy_requires_both_credentials"
         >:: test_proxy_requires_both_credentials;
         "proxy_refresh_blocked_after_prior_retry"
         >:: test_proxy_refresh_blocked_after_prior_retry;
         "proxy_refresh_failure_propagates"
         >:: test_proxy_refresh_failure_propagates;
         "service_error" >:: test_service_error;
         "callback_failure_does_not_persist"
         >:: test_callback_failure_does_not_persist;
         "persistence_failure_uses_recovery_handlers"
         >:: test_persistence_failure_uses_recovery_handlers;
         "other_exception_propagates" >:: test_other_exception_propagates;
       ]
       @ List.map
           (fun message ->
             "temporary_curl:" ^ message >:: test_temporary_curl_retry message)
           [
             "CURLE_OPERATION_TIMEOUTED";
             "CURLE_COULDNT_CONNECT";
             "CURLE_SSL_CONNECT_ERROR";
             "CURLE_SEND_ERROR";
             "CURLE_RECV_ERROR";
           ]
       @ List.map
           (fun message ->
             "offline:" ^ message >:: test_offline_failure message)
           [ "CURLE_COULDNT_RESOLVE_HOST"; "CURLE_COULDNT_RESOLVE_PROXY" ]
       @ List.map
           (fun message ->
             "non_temporary_failure:" ^ message
             >:: test_non_temporary_failure message)
           [ "network down"; "CURLE_WRITE_ERROR" ]
       @ List.map
           (fun (name, exn) ->
             "invalid_refresh_token:" ^ name >:: test_invalid_refresh_token exn)
           [
             ("invalid_grant", GapiOAuth2.InvalidGrant session);
             ("invalid_request", GapiOAuth2.InvalidRequest session);
             ("deleted_client", GapiOAuth2.DeletedClient session);
           ]
