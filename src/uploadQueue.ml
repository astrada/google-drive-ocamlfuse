open GapiLens.Infix

type t = {
  stop_async_upload : bool;
  upload_resource_by_id : int64 -> unit;
  thread_pool : ThreadPool.t;
}

let stop_async_upload =
  {
    GapiLens.get = (fun x -> x.stop_async_upload);
    GapiLens.set = (fun v x -> { x with stop_async_upload = v });
  }

let upload_resource_by_id =
  {
    GapiLens.get = (fun x -> x.upload_resource_by_id);
    GapiLens.set = (fun v x -> { x with upload_resource_by_id = v });
  }

let thread_pool =
  {
    GapiLens.get = (fun x -> x.thread_pool);
    GapiLens.set = (fun v x -> { x with thread_pool = v });
  }

module ConcurrentUploadQueue = ConcurrentGlobal.Make (struct
  type u = t

  let label = "upload-queue"
end)

module Core = UploadQueueCore.Make (struct
  let select_with_resource_id = Cache.UploadQueue.select_with_resource_id
  let select_next_resource = Cache.UploadQueue.select_next_resource
  let insert_upload_entry = Cache.UploadQueue.insert_upload_entry
  let update_entry_state = Cache.UploadQueue.update_entry_state
  let delete_upload_entry = Cache.UploadQueue.delete_upload_entry
  let count_entries = Cache.UploadQueue.count_entries
  let now = Unix.gettimeofday
  let delay = Thread.delay
  let log message = Utils.log_with_header "%s" message
end)

let make_runtime () =
  let data = ConcurrentUploadQueue.get () in
  {
    UploadQueueCore.upload_resource_by_id = data.upload_resource_by_id;
    submit =
      (fun job -> ThreadPool.add_work (fun () -> job ()) () data.thread_pool);
    is_stopping = (fun () -> (ConcurrentUploadQueue.get ()).stop_async_upload);
    shutdown =
      (fun () ->
        let current = ConcurrentUploadQueue.get () in
        Utils.log_with_header "Waiting for pending upload threads (%d)...%!"
          (ThreadPool.pending_threads current.thread_pool);
        ThreadPool.shutdown current.thread_pool;
        Utils.log_message "done\n%!");
  }

let poll_upload_queue cache = Core.run (make_runtime ()) cache

let start_async_upload_thread cache upload_threads upload_resource =
  let data =
    {
      stop_async_upload = false;
      upload_resource_by_id = upload_resource;
      thread_pool = ThreadPool.create ~max_threads:upload_threads ();
    }
  in
  ConcurrentUploadQueue.set data;
  let thread = Thread.create poll_upload_queue cache in
  Utils.log_with_header "Starting async upload thread (TID=%d)\n%!"
    (Thread.id thread);
  Context.update_ctx (Context.async_upload_thread ^= Some thread)

let stop_async_upload_thread () =
  ConcurrentUploadQueue.update (fun q -> q |> stop_async_upload ^= true)

let queue_resource cache config resource =
  Core.queue_resource cache
    ~max_length:config.Config.async_upload_queue_max_length resource
