open OUnit
module Resource = CacheData.Resource
module State = Resource.State
module Trace = DriveTestSupport.Trace

let original =
  DriveTestSupport.make_resource ~remote_id:"remote-0" ~state:State.ToUpload
    "/original"

let session = DriveTestSupport.session
let run_session = DriveTestSupport.run_session

module FakePorts = struct
  let trace = Trace.create ()
  let limit = ref 2
  let failure = ref None
  let mapped_state = ref None
  let fetch_sessions = ref []
  let mappings = ref []
  let saved = ref []
  let generation = ref 0

  let reset () =
    Trace.reset trace;
    limit := 2;
    failure := None;
    mapped_state := None;
    fetch_sessions := [];
    mappings := [];
    saved := [];
    generation := 0

  let step name event =
    Trace.record trace event;
    match !failure with
    | Some (stage, exn) when stage = name -> raise exn
    | _ -> ()

  let max_retries () = !limit
  let wait_exponential_backoff n = step "wait" (Printf.sprintf "wait:%d" n)

  let fetch_file_with_default_retry remote_id session =
    step "fetch" ("fetch:" ^ remote_id);
    fetch_sessions := !fetch_sessions @ [ session ];
    incr generation;
    let id = Printf.sprintf "remote-%d" !generation in
    ( DriveTestSupport.make_file ~id ~version:(Int64.of_int !generation) (),
      { session with GapiConversation.Session.etag = id } )

  let update_resource_from_file ~state resource file =
    step "map" ("map:" ^ resource.Resource.path);
    mappings := !mappings @ [ (state, resource, file) ];
    {
      resource with
      Resource.path = "/" ^ file.GapiDriveV3Model.File.id;
      remote_id = Some file.GapiDriveV3Model.File.id;
      version = Some file.GapiDriveV3Model.File.version;
      state = Option.default state !mapped_state;
    }

  let save_resource resource =
    step "save" ("save:" ^ resource.Resource.path);
    saved := !saved @ [ resource ]
end

module Ops = DriveResourceRetry.Make (FakePorts)

let assert_trace expected =
  assert_equal ~printer:(String.concat ", ") expected
    (Trace.events FakePorts.trace)

let attempt resource session =
  Trace.record FakePorts.trace ("attempt:" ^ resource.Resource.path);
  (resource.Resource.path, session)

let failing_attempt resource session =
  ignore (attempt resource session);
  raise Utils.Temporary_error

let test_success_and_deferred_execution () =
  FakePorts.reset ();
  let request = Ops.with_retry attempt original in
  assert_trace [];
  let result, returned_session = request session in
  assert_equal original.Resource.path result;
  assert_equal session returned_session;
  assert_trace [ "attempt:/original" ]

let test_refresh_propagation failures () =
  FakePorts.reset ();
  let seen = ref [] in
  let callback resource session =
    seen := !seen @ [ resource ];
    let result = attempt resource session in
    if List.length !seen <= failures then raise Utils.Temporary_error;
    result
  in
  assert_equal
    (Printf.sprintf "/remote-%d" failures)
    (run_session (Ops.with_retry callback original));
  let expected =
    [ "attempt:/original" ]
    @ List.concat
        (List.init failures (fun n ->
             let path =
               if n = 0 then "/original" else Printf.sprintf "/remote-%d" n
             in
             [
               Printf.sprintf "wait:%d" n;
               Printf.sprintf "fetch:remote-%d" n;
               "map:" ^ path;
               Printf.sprintf "save:/remote-%d" (n + 1);
               Printf.sprintf "attempt:/remote-%d" (n + 1);
             ]))
  in
  assert_trace expected;
  assert_equal (original :: !FakePorts.saved) !seen;
  List.iteri
    (fun n (state, resource, file) ->
      assert_equal State.ToUpload state;
      assert_equal (List.nth !seen n) resource;
      assert_equal
        (Printf.sprintf "remote-%d" (n + 1))
        file.GapiDriveV3Model.File.id)
    !FakePorts.mappings

let test_exhaustion limit () =
  FakePorts.reset ();
  FakePorts.limit := limit;
  assert_raises DriveMutations.IO_error (fun () ->
      run_session (Ops.with_retry failing_attempt original));
  assert_equal limit (List.length !FakePorts.saved);
  assert_equal (limit + 1)
    (List.length
       (List.filter
          (String.starts_with ~prefix:"attempt:")
          (Trace.events FakePorts.trace)));
  let waits =
    List.filter
      (String.starts_with ~prefix:"wait:")
      (Trace.events FakePorts.trace)
  in
  assert_equal (List.init limit (Printf.sprintf "wait:%d")) waits;
  assert_equal
    (Printf.sprintf "attempt:%s"
       (if limit = 0 then "/original" else Printf.sprintf "/remote-%d" limit))
    (List.hd (List.rev (Trace.events FakePorts.trace)))

let test_non_temporary_failure exn () =
  FakePorts.reset ();
  let callback resource session =
    ignore (attempt resource session);
    raise exn
  in
  assert_raises exn (fun () -> run_session (Ops.with_retry callback original));
  assert_trace [ "attempt:/original" ]

let test_original_state state () =
  FakePorts.reset ();
  let expected =
    if state = State.ToUpload then State.ToUpload else State.ToDownload
  in
  FakePorts.mapped_state :=
    Some (if state = State.ToUpload then State.ToDownload else State.ToUpload);
  let calls = ref 0 in
  let callback _resource session =
    incr calls;
    if !calls <= 2 then raise Utils.Temporary_error;
    ((), session)
  in
  run_session (Ops.with_retry callback { original with Resource.state });
  assert_equal [ expected; expected ]
    (List.map (fun (state, _, _) -> state) !FakePorts.mappings)

let test_recovery_failure stage exn expected () =
  FakePorts.reset ();
  FakePorts.failure := Some (stage, exn);
  assert_raises exn (fun () ->
      run_session (Ops.with_retry failing_attempt original));
  assert_trace expected;
  assert_equal [] !FakePorts.saved

let test_missing_remote_id () =
  FakePorts.reset ();
  let expected =
    try
      ignore (Option.get None);
      assert_failure "Option.get None unexpectedly succeeded"
    with exn -> exn
  in
  assert_raises expected (fun () ->
      run_session
        (Ops.with_retry failing_attempt
           { original with Resource.remote_id = None }));
  assert_trace [ "attempt:/original"; "wait:0" ]

let test_callback_construction_failure () =
  FakePorts.reset ();
  assert_raises Utils.Temporary_error (fun () ->
      let _request =
        Ops.with_retry (fun _ -> raise Utils.Temporary_error) original
      in
      ());
  assert_trace []

let test_session_continuity () =
  FakePorts.reset ();
  let seen = ref [] in
  let callback _resource session =
    seen := !seen @ [ session.GapiConversation.Session.etag ];
    if List.length !seen <= 2 then raise Utils.Temporary_error;
    (42, { session with GapiConversation.Session.etag = "finished" })
  in
  let input = { session with GapiConversation.Session.etag = "initial" } in
  let result, output = Ops.with_retry callback original input in
  assert_equal 42 result;
  assert_equal "finished" output.GapiConversation.Session.etag;
  assert_equal [ "initial"; "remote-1"; "remote-2" ] !seen;
  assert_equal [ "initial"; "remote-1" ]
    (List.map
       (fun s -> s.GapiConversation.Session.etag)
       !FakePorts.fetch_sessions)

let suite =
  "DriveResourceRetry tests"
  >::: [
         "success_and_deferred_execution"
         >:: test_success_and_deferred_execution;
         "one_retry" >:: test_refresh_propagation 1;
         "multiple_retries" >:: test_refresh_propagation 2;
         "zero_budget" >:: test_exhaustion 0;
         "positive_budget" >:: test_exhaustion 2;
         "permanent_failure"
         >:: test_non_temporary_failure (Failure "permanent");
         "raw_gapi_failure"
         >:: test_non_temporary_failure (GapiRequest.RequestTimeout session);
         "missing_remote_id" >:: test_missing_remote_id;
         "callback_construction_failure" >:: test_callback_construction_failure;
         "session_continuity" >:: test_session_continuity;
       ]
       @ List.map
           (fun state -> State.to_string state >:: test_original_state state)
           State.
             [
               ToUpload;
               Uploading;
               ToDownload;
               Downloading;
               Synchronized;
               NotFound;
             ]
       @ List.map
           (fun (stage, expected) ->
             stage
             >:: test_recovery_failure stage Utils.Temporary_error expected)
           [
             ("wait", [ "attempt:/original"; "wait:0" ]);
             ("fetch", [ "attempt:/original"; "wait:0"; "fetch:remote-0" ]);
             ( "map",
               [
                 "attempt:/original";
                 "wait:0";
                 "fetch:remote-0";
                 "map:/original";
               ] );
             ( "save",
               [
                 "attempt:/original";
                 "wait:0";
                 "fetch:remote-0";
                 "map:/original";
                 "save:/remote-1";
               ] );
           ]
