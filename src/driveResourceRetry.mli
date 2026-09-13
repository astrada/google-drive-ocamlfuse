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
