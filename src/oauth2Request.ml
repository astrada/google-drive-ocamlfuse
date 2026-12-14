open GapiUtils.Infix
open GapiLens.Infix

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

module Make (P : PORTS) = struct
  let update_state session =
    let access_token =
      session |. GapiConversation.Session.auth
      |. GapiConversation.Session.oauth2 |. GapiLens.option_get
      |. GapiConversation.Session.oauth2_token
    in
    if P.last_access_token () <> access_token then
      P.save_access_token access_token

  let interact go session =
    let ((_, session') as result) = go session in
    update_state session';
    result

  let rec try_request go n =
    try
      let access_token = P.last_access_token () in
      let refresh_token = P.refresh_token () in
      P.run_session ~access_token ~refresh_token (interact go)
    with
    | Failure message as e ->
        let check_offline () =
          ExtString.String.exists message "CURLE_COULDNT_RESOLVE_HOST"
          || ExtString.String.exists message "CURLE_COULDNT_RESOLVE_PROXY"
        in
        let is_temporary_curl_error () =
          ExtString.String.exists message "CURLE_OPERATION_TIMEOUTED"
          || ExtString.String.exists message "CURLE_COULDNT_CONNECT"
          || ExtString.String.exists message "CURLE_SSL_CONNECT_ERROR"
          || ExtString.String.exists message "CURLE_SEND_ERROR"
          || ExtString.String.exists message "CURLE_RECV_ERROR"
        in
        Utils.log_with_header "Error during request: %s\n%!" message;
        if is_temporary_curl_error () && n < P.max_retries () then (
          let n' = n + 1 in
          Utils.log_with_header "Retrying (%d/%d)\n%!" n' (P.max_retries ());
          P.wait_exponential_backoff n;
          (* Retry on timeout *)
          try_request go n')
        else if check_offline () then (
          Utils.log_with_header "Offline\n%!";
          raise e)
        else (
          Utils.log_with_header "Giving up\n%!";
          raise e)
    | GapiOAuth2.InvalidGrant _ | GapiOAuth2.InvalidRequest _
    | GapiOAuth2.DeletedClient _ ->
        (* These errors indicate that the refresh token is no longer valid, so we should not retry. *)
        Utils.log_with_header "Invalid refresh token\n%!";
        raise InvalidRefreshToken
    | GapiRequest.Unauthorized _ | GapiRequest.RefreshTokenFailed _ ->
        let client_id = P.client_id () in
        let client_secret = P.client_secret () in
        if
          n > 0 || not (client_id = P.proxy_mode && client_secret = P.proxy_mode)
        then failwith "Cannot access resource: Refreshing token was not enough";
        P.refresh_proxy_access_token ();
        (* Retry with refreshed token *)
        try_request go (n + 1)
    | Utils.Temporary_error as e ->
        if n < P.max_retries () then (
          let n' = n + 1 in
          Utils.log_with_header "Retrying (%d/%d)\n%!" n' (P.max_retries ());
          P.wait_exponential_backoff n;
          (* Retry on timeout *)
          try_request go n')
        else (
          Utils.log_with_header "Giving up\n%!";
          raise e)
    | GapiService.ServiceError (_, e) ->
        Utils.log_with_header "ServiceError\n%!";
        let message =
          e |> GapiError.RequestError.to_data_model
          |> GapiJson.data_model_to_json |> Yojson.Safe.to_string
        in
        failwith message

  let do_request go = try_request go 0
end
