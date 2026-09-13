open GapiMonad.SessionM.Infix

exception IO_error = DriveMutations.IO_error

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

module Make (P : PORTS) = struct
  let with_retry f resource =
    let rec loop res n =
      Utils.try_with_m (f res) (function
        | Utils.Temporary_error ->
            if n >= P.max_retries () then Utils.raise_m IO_error
            else (
              P.wait_exponential_backoff n;
              let file_id = res.CacheData.Resource.remote_id |> Option.get in
              P.fetch_file_with_default_retry file_id >>= fun file ->
              (* Retry state follows the original input, not the refreshed row. *)
              let state, verb =
                if
                  resource.CacheData.Resource.state
                  = CacheData.Resource.State.ToUpload
                then (CacheData.Resource.State.ToUpload, "uploading")
                else (CacheData.Resource.State.ToDownload, "downloading")
              in
              let refreshed_resource =
                P.update_resource_from_file ~state res file
              in
              P.save_resource refreshed_resource;
              let n' = n + 1 in
              Utils.log_with_header "Retry (%d/%d) %s resource (id=%Ld).\n%!" n'
                (P.max_retries ()) verb resource.CacheData.Resource.id;
              loop refreshed_resource n')
        | e -> Utils.raise_m e)
    in
    loop resource 0
end
