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
