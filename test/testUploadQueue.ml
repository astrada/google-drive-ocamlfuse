open OUnit

let cache : CacheData.t =
  {
    cache_dir = "";
    db_path = "";
    busy_timeout = 0;
    in_memory = true;
    autosaving_interval = 0;
  }

let resource_id = 901L

let resource : CacheData.Resource.t =
  {
    id = resource_id;
    remote_id = None;
    name = None;
    mime_type = None;
    created_time = None;
    modified_time = None;
    viewed_by_me_time = None;
    file_extension = None;
    full_file_extension = None;
    md5_checksum = None;
    size = None;
    can_edit = None;
    trashed = None;
    web_view_link = None;
    export_links = None;
    version = None;
    resource_key = None;
    target_id = None;
    target_resource_key = None;
    file_mode_bits = None;
    uid = None;
    gid = None;
    link_target = None;
    xattrs = "";
    parent_path = "";
    path = "";
    state = CacheData.Resource.State.ToUpload;
    last_update = 0.;
  }

let entry ?(entry_id = 42L) ?(rid = resource_id) ?(entry_state = "ToUpload") ()
    =
  CacheData.UploadEntry.
    { id = entry_id; resource_id = rid; state = entry_state; last_update = 0. }

module FakePorts = struct
  let entries = ref []
  let events = ref []
  let count_script = ref []
  let selected = ref None
  let duplicate = ref None
  let jobs = ref []
  let fail_update_state = ref None
  let fail_delete = ref false
  let count_calls = ref 0
  let duplicate_calls = ref 0
  let now_calls = ref 0
  let delay_calls = ref 0
  let insert_calls = ref 0
  let record event = events := !events @ [ event ]

  let reset () =
    entries := [];
    events := [];
    count_script := [];
    selected := None;
    duplicate := None;
    jobs := [];
    fail_update_state := None;
    fail_delete := false;
    count_calls := 0;
    duplicate_calls := 0;
    now_calls := 0;
    delay_calls := 0;
    insert_calls := 0

  let select_with_resource_id (_ : CacheData.t) id =
    incr duplicate_calls;
    record (Printf.sprintf "duplicate:%Ld" id);
    !duplicate

  let select_next_resource (_ : CacheData.t) =
    record "select";
    match !selected with
    | Some e -> Some e
    | None ->
        List.find_opt
          (fun e -> e.CacheData.UploadEntry.state = "ToUpload")
          !entries

  let insert_upload_entry (_ : CacheData.t) e =
    incr insert_calls;
    record "insert";
    let inserted = CacheData.UploadEntry.{ e with id = 77L } in
    entries := !entries @ [ inserted ];
    inserted

  let update_entry_state (_ : CacheData.t) state id =
    let state_string = CacheData.UploadEntry.State.to_string state in
    record (Printf.sprintf "state:%Ld:%s" id state_string);
    if !fail_update_state = Some state then failwith "state update failed";
    entries :=
      List.map
        (fun e ->
          if e.CacheData.UploadEntry.id = id then
            CacheData.UploadEntry.{ e with state = state_string }
          else e)
        !entries

  let delete_upload_entry (_ : CacheData.t) e =
    record (Printf.sprintf "delete:%Ld" e.CacheData.UploadEntry.id);
    if !fail_delete then failwith "delete failed";
    entries :=
      List.filter
        (fun current ->
          current.CacheData.UploadEntry.id <> e.CacheData.UploadEntry.id)
        !entries

  let count_entries (_ : CacheData.t) =
    incr count_calls;
    record "count";
    match !count_script with
    | n :: rest ->
        count_script := rest;
        n
    | [] -> List.length !entries

  let now () =
    incr now_calls;
    record "now";
    1234.5

  let delay seconds =
    incr delay_calls;
    record (Printf.sprintf "delay:%g" seconds)

  let log message = record ("log:" ^ message)
end

module Core = UploadQueueCore.Make (FakePorts)

let runtime ?(stopping = fun () -> false)
    ?(submit = fun job -> FakePorts.jobs := !FakePorts.jobs @ [ job ])
    ?(upload = fun _ -> ()) ?(shutdown = fun () -> FakePorts.record "shutdown")
    () =
  UploadQueueCore.
    {
      upload_resource_by_id =
        (fun id ->
          FakePorts.record (Printf.sprintf "upload:%Ld" id);
          upload id);
      submit;
      is_stopping = stopping;
      shutdown;
    }

let assert_events expected = assert_equal expected !FakePorts.events

let test_duplicate_suppressed () =
  FakePorts.reset ();
  FakePorts.duplicate := Some (entry ~entry_state:"Uploading" ());
  Core.queue_resource cache ~max_length:10 resource;
  assert_equal 1 !FakePorts.duplicate_calls;
  assert_equal 0 !FakePorts.count_calls;
  assert_equal 0 !FakePorts.delay_calls;
  assert_equal 0 !FakePorts.now_calls;
  assert_equal 0 !FakePorts.insert_calls

let test_unlimited_enqueue () =
  List.iter
    (fun max_length ->
      FakePorts.reset ();
      Core.queue_resource cache ~max_length resource;
      assert_equal 0 !FakePorts.count_calls;
      assert_equal 0 !FakePorts.delay_calls;
      assert_equal 1 !FakePorts.now_calls;
      assert_equal 1 !FakePorts.insert_calls;
      let inserted = List.hd !FakePorts.entries in
      assert_equal 77L inserted.CacheData.UploadEntry.id;
      assert_equal resource_id inserted.CacheData.UploadEntry.resource_id;
      assert_equal "ToUpload" inserted.CacheData.UploadEntry.state;
      assert_equal 1234.5 inserted.CacheData.UploadEntry.last_update)
    [ 0; -1 ]

let test_bounded_enqueue_waits_until_below_limit () =
  FakePorts.reset ();
  FakePorts.count_script := [ 3; 2; 1 ];
  Core.queue_resource cache ~max_length:2 resource;
  assert_equal 3 !FakePorts.count_calls;
  assert_equal 2 !FakePorts.delay_calls;
  assert_equal 1 !FakePorts.duplicate_calls;
  assert_equal 1 !FakePorts.insert_calls;
  let reversed = List.rev !FakePorts.events in
  assert_equal "now" (List.nth reversed 2)

let test_capacity_exit_is_caught () =
  FakePorts.reset ();
  FakePorts.count_script := [ 0 ];
  let exit_delay seconds =
    FakePorts.delay seconds;
    raise Exit
  in
  let module ExitPorts = struct
    include FakePorts

    let delay = exit_delay
  end in
  let module ExitCore = UploadQueueCore.Make (ExitPorts) in
  ExitCore.queue_resource cache ~max_length:1 resource;
  assert_equal 1 !FakePorts.insert_calls

let test_dispatch_defers_worker () =
  FakePorts.reset ();
  Core.dispatch_next (runtime ()) cache;
  assert_equal [] !FakePorts.jobs;
  assert_bool "empty selection is a no-op" (List.mem "select" !FakePorts.events);
  FakePorts.reset ();
  let selected = entry ~entry_id:5L ~rid:9001L () in
  FakePorts.selected := Some selected;
  Core.dispatch_next (runtime ()) cache;
  assert_equal 1 (List.length !FakePorts.jobs);
  assert_bool "entry remains untouched before job runs"
    (not (List.exists (fun e -> e = "state:5:Uploading") !FakePorts.events));
  List.hd !FakePorts.jobs ();
  assert_events
    [
      "select";
      "log:Uploading queued entry (id=5) resource_id=9001.\n";
      "state:5:Uploading";
      "upload:9001";
      "log:Removing queued entry (id=5).\n";
      "delete:5";
    ]

let test_worker_failure_restores_and_propagates () =
  FakePorts.reset ();
  let selected = entry ~entry_id:9L ~rid:31L () in
  FakePorts.entries := [ selected ];
  let failure = Failure "upload" in
  let rt = runtime ~upload:(fun _ -> raise failure) () in
  (try
     Core.execute_entry rt cache selected;
     assert_failure "upload exception should escape"
   with Failure message -> assert_equal "upload" message);
  assert_events
    [
      "log:Uploading queued entry (id=9) resource_id=31.\n";
      "state:9:Uploading";
      "upload:31";
      "log:Upload failed for queued entry (id=9).\n";
      "state:9:ToUpload";
    ];
  assert_equal "ToUpload"
    (List.hd !FakePorts.entries).CacheData.UploadEntry.state;
  Core.execute_entry (runtime ()) cache selected;
  assert_equal [] !FakePorts.entries;
  assert_equal "state:9:Uploading" (List.nth !FakePorts.events 6);
  assert_equal "delete:9" (List.hd (List.rev !FakePorts.events))

let test_worker_error_boundaries () =
  FakePorts.reset ();
  let selected = entry () in
  FakePorts.fail_update_state := Some CacheData.UploadEntry.State.Uploading;
  (try
     Core.execute_entry (runtime ()) cache selected;
     assert_failure "initial state update should escape"
   with
  | Failure message when message = "state update failed" -> ()
  | _ -> assert_failure "wrong error");
  assert_bool "upload did not run"
    (not (List.mem "upload:901" !FakePorts.events));
  FakePorts.reset ();
  FakePorts.entries := [ selected ];
  FakePorts.fail_delete := true;
  (try
     Core.execute_entry (runtime ()) cache selected;
     assert_failure "delete error should escape"
   with
  | Failure message when message = "delete failed" -> ()
  | _ -> assert_failure "wrong error");
  assert_equal "Uploading"
    (List.hd !FakePorts.entries).CacheData.UploadEntry.state

let test_recovery_update_failure_propagates () =
  FakePorts.reset ();
  let selected = entry () in
  FakePorts.entries := [ selected ];
  FakePorts.fail_update_state := Some CacheData.UploadEntry.State.ToUpload;
  (try
     Core.execute_entry
       (runtime ~upload:(fun _ -> raise (Failure "upload failed")) ())
       cache selected;
     assert_failure "recovery update error should escape"
   with
  | Failure message when message = "state update failed" -> ()
  | _ -> assert_failure "wrong error");
  assert_equal [ "Uploading" ]
    (List.map (fun e -> e.CacheData.UploadEntry.state) !FakePorts.entries)

let test_poll_step_order_and_drain_count () =
  FakePorts.reset ();
  let stopped = ref false in
  let rt = runtime ~stopping:(fun () -> !stopped) () in
  assert_equal UploadQueueCore.Continue (Core.poll_step rt cache);
  assert_equal 0 !FakePorts.count_calls;
  assert_equal [ "delay:1"; "select" ]
    (List.filter (fun x -> x = "delay:1" || x = "select") !FakePorts.events);
  FakePorts.reset ();
  stopped := true;
  FakePorts.count_script := [ 1; 0 ];
  assert_equal UploadQueueCore.Continue (Core.poll_step rt cache);
  FakePorts.reset ();
  assert_equal UploadQueueCore.Stop (Core.poll_step rt cache);
  assert_equal 1 !FakePorts.count_calls;
  assert_equal 0 !FakePorts.delay_calls

let test_run_drains_then_shuts_down_once () =
  FakePorts.reset ();
  let queued = entry ~entry_id:12L () in
  FakePorts.entries := [ queued ];
  let checks = ref 0 in
  let rt =
    runtime
      ~stopping:(fun () ->
        incr checks;
        !checks > 1)
      ~submit:(fun job -> job ())
      ()
  in
  Core.run rt cache;
  assert_equal 2 !checks;
  assert_equal [] !FakePorts.entries;
  assert_equal 1
    (List.length (List.filter (( = ) "shutdown") !FakePorts.events))

let test_stopping_with_inflight_entry_keeps_polling () =
  FakePorts.reset ();
  FakePorts.entries := [ entry ~entry_id:30L ~entry_state:"Uploading" () ];
  let rt = runtime ~stopping:(fun () -> true) () in
  assert_equal UploadQueueCore.Continue (Core.poll_step rt cache);
  assert_equal 1 !FakePorts.count_calls;
  assert_equal 1 !FakePorts.delay_calls;
  assert_equal 0 (List.length !FakePorts.jobs);
  assert_equal "Uploading"
    (List.hd !FakePorts.entries).CacheData.UploadEntry.state

let test_run_exit_shutdown_and_other_errors () =
  FakePorts.reset ();
  Core.run (runtime ~stopping:(fun () -> raise Exit) ()) cache;
  assert_equal 1
    (List.length (List.filter (( = ) "shutdown") !FakePorts.events));
  FakePorts.reset ();
  (try
     Core.run (runtime ~stopping:(fun () -> failwith "poll failed") ()) cache;
     assert_failure "poll failure should escape"
   with
  | Failure message when message = "poll failed" -> ()
  | _ -> assert_failure "wrong error");
  assert_equal 0
    (List.length (List.filter (( = ) "shutdown") !FakePorts.events))

let suite =
  "Upload queue core"
  >::: [
         "duplicate suppressed" >:: test_duplicate_suppressed;
         "unlimited enqueue" >:: test_unlimited_enqueue;
         "bounded enqueue waits"
         >:: test_bounded_enqueue_waits_until_below_limit;
         "capacity Exit caught" >:: test_capacity_exit_is_caught;
         "dispatch defers worker" >:: test_dispatch_defers_worker;
         "worker failure restores"
         >:: test_worker_failure_restores_and_propagates;
         "worker error boundaries" >:: test_worker_error_boundaries;
         "recovery update error" >:: test_recovery_update_failure_propagates;
         "poll order and drain count" >:: test_poll_step_order_and_drain_count;
         "run drains before shutdown" >:: test_run_drains_then_shuts_down_once;
         "inflight entry drains"
         >:: test_stopping_with_inflight_entry_keeps_polling;
         "run Exit and other errors" >:: test_run_exit_shutdown_and_other_errors;
       ]
