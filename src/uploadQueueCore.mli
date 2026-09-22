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

module Make (P : PORTS) : sig
  val queue_resource :
    CacheData.t -> max_length:int -> CacheData.Resource.t -> unit

  val execute_entry : runtime -> CacheData.t -> CacheData.UploadEntry.t -> unit
  val dispatch_next : runtime -> CacheData.t -> unit
  val poll_step : runtime -> CacheData.t -> poll_result
  val run : runtime -> CacheData.t -> unit
end
