module type PORTS = sig
  val select_with_resource_id :
    CacheData.t -> int64 -> CacheData.UploadEntry.t option

  val select_next_resource : CacheData.t -> CacheData.UploadEntry.t option

  val insert_upload_entry :
    CacheData.t -> CacheData.UploadEntry.t -> CacheData.UploadEntry.t

  val update_entry_state :
    CacheData.t -> CacheData.UploadEntry.State.t -> int64 -> unit

  val delete_upload_entry : CacheData.t -> CacheData.UploadEntry.t -> unit
  val count_entries : CacheData.t -> int
  val now : unit -> float
  val delay : float -> unit
  val log : string -> unit
end

type runtime = {
  upload_resource_by_id : int64 -> unit;
  submit : (unit -> unit) -> unit;
  is_stopping : unit -> bool;
  shutdown : unit -> unit;
}

type poll_result = Continue | Stop

module Make (P : PORTS) = struct
  let queue_resource cache ~max_length resource =
    let resource_id = resource.CacheData.Resource.id in
    P.log
      (Printf.sprintf "BEGIN: Queue resource id=%Ld for uploading\n%!"
         resource_id);
    match P.select_with_resource_id cache resource_id with
    | Some entry ->
        P.log
          (Printf.sprintf
             "END: Resource with id=%Ld already queued (entry id=%Ld)\n%!"
             resource_id entry.CacheData.UploadEntry.id)
    | None ->
        (if max_length > 0 then
           let wait_for_slot () =
             let check () =
               let entries = P.count_entries cache in
               if entries >= max_length then
                 P.log
                   (Printf.sprintf
                      "Waiting for pending uploads (%d) to get below the limit \
                       (%d)\n\
                       %!"
                      entries max_length)
               else (
                 P.log
                   (Printf.sprintf
                      "Pending uploads (%d) below the limit (%d)\n%!" entries
                      max_length);
                 raise Exit)
             in
             try
               while true do
                 check ();
                 P.delay 1.0
               done
             with Exit -> ()
           in
           wait_for_slot ());
        let entry =
          {
            CacheData.UploadEntry.id = 0L;
            resource_id;
            state = CacheData.UploadEntry.State.(to_string ToUpload);
            last_update = P.now ();
          }
        in
        let inserted = P.insert_upload_entry cache entry in
        P.log
          (Printf.sprintf
             "END: Resource id=%Ld queued for uploading (entry id=%Ld)\n%!"
             resource_id inserted.CacheData.UploadEntry.id)

  let execute_entry runtime cache entry =
    let entry_id = entry.CacheData.UploadEntry.id in
    let resource_id = entry.CacheData.UploadEntry.resource_id in
    P.log
      (Printf.sprintf "Uploading queued entry (id=%Ld) resource_id=%Ld.\n%!"
         entry_id resource_id);
    P.update_entry_state cache CacheData.UploadEntry.State.Uploading entry_id;
    (try runtime.upload_resource_by_id resource_id
     with error ->
       P.log
         (Printf.sprintf "Upload failed for queued entry (id=%Ld).\n%!" entry_id);
       P.update_entry_state cache CacheData.UploadEntry.State.ToUpload entry_id;
       raise error);
    P.log (Printf.sprintf "Removing queued entry (id=%Ld).\n%!" entry_id);
    P.delete_upload_entry cache entry

  let dispatch_next runtime cache =
    match P.select_next_resource cache with
    | None -> ()
    | Some entry -> runtime.submit (fun () -> execute_entry runtime cache entry)

  let poll_step runtime cache =
    if runtime.is_stopping () then (
      let entries = P.count_entries cache in
      P.log (Printf.sprintf "Waiting for pending uploads (%d)\n%!" entries);
      if entries = 0 then Stop
      else (
        P.delay 1.0;
        dispatch_next runtime cache;
        Continue))
    else (
      P.delay 1.0;
      dispatch_next runtime cache;
      Continue)

  let run runtime cache =
    let rec loop () =
      match poll_step runtime cache with Continue -> loop () | Stop -> ()
    in
    (try loop () with Exit -> ());
    runtime.shutdown ()
end
