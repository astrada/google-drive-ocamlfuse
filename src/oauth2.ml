open GapiUtils.Infix
open GapiLens.Infix
open GapiMonad
open GapiMonad.SessionM.Infix

exception InvalidRefreshToken = Oauth2Request.InvalidRefreshToken

let scope = [ GapiDriveV2Service.Scope.drive ]

(* Gapi request wrapper *)
module Oauth2RequestPorts = struct
  let run_session ~access_token ~refresh_token go =
    let context = Context.get_ctx () in
    let config = context.Context.gapi_config in
    let curl_state = context.Context.curl_state in
    let auth_context =
      GapiConversation.Session.OAuth2
        { GapiConversation.Session.oauth2_token = access_token; refresh_token }
    in
    GapiConversation.with_session ~auth_context config curl_state go

  let last_access_token () =
    (Context.get_ctx () |. Context.state_lens).State.last_access_token

  let refresh_token () =
    (Context.get_ctx () |. Context.state_lens).State.refresh_token

  let client_id () =
    Context.get_ctx () |. Context.config_lens |. Config.client_id

  let client_secret () =
    Context.get_ctx () |. Context.config_lens |. Config.client_secret

  let proxy_mode = GaeProxy.gae_proxy_mode

  let save_access_token access_token =
    let context = Context.get_ctx () in
    context
    |> (Context.state_lens |-- State.last_access_token) ^= access_token
    |> Context.save_state_from_context

  let refresh_proxy_access_token = GaeProxy.refresh_access_token
  let max_retries () = !Utils.max_retries
  let wait_exponential_backoff = GapiUtils.wait_exponential_backoff
end

module Oauth2RequestOps = Oauth2Request.Make (Oauth2RequestPorts)

let do_request = Oauth2RequestOps.do_request

(* Get access token using the installed apps flow or print authorization URL
 * if headless mode is on or get access token using the device flow if device
 * mode is on. *)
let get_access_token headless device browser =
  let context = Context.get_ctx () in
  let config_lens = context |. Context.config_lens in
  let client_id = config_lens |. Config.client_id in
  let client_secret = config_lens |. Config.client_secret in
  let verification_code = config_lens |. Config.verification_code in
  let redirect_uri =
    match config_lens |. Config.redirect_uri with
    | "" when config_lens |. Config.oauth2_loopback ->
        Printf.sprintf "http://127.0.0.1:%d/oauth2callback"
          (config_lens |. Config.oauth2_loopback_port)
    | "" -> "urn:ietf:wg:oauth:2.0:oob"
    | uri -> uri
  in
  let scope =
    match config_lens |. Config.scope with "" -> scope | s -> [ s ]
  in
  let get_access_token =
    if device then (
      GapiOAuth2Devices.request_code ~client_id ~scope
      >>= fun authorization_code ->
      Printf.printf
        "Please, open the following URL in a web browser: %s\n\
         and enter the following code: %s\n\
         %!"
        authorization_code.GapiOAuth2Devices.AuthorizationCode.verification_url
        authorization_code.GapiOAuth2Devices.AuthorizationCode.user_code;
      GapiOAuth2Devices.poll_authorization_server ~client_id ~client_secret
        ~authorization_code
      >>= fun access_token -> SessionM.return access_token)
    else
      let code =
        let start_context_polling () =
          let get_code_from_context () =
            let context = Context.get_ctx () in
            context |. Context.verification_code
          in
          let rec loop n =
            if n = 60 then
              failwith "Cannot retrieve verification code: Timeout expired";
            let code = get_code_from_context () in
            if code <> "" then (
              Printf.printf "Verification code retrieved correctly: %s.\n%!"
                code;
              code)
            else (
              Thread.delay 5.0;
              loop (succ n))
          in
          loop 0
        in
        if verification_code = "" then (
          let url =
            GapiOAuth2.authorization_code_url ~redirect_uri ~scope
              ~response_type:"code" client_id
          in
          if headless then
            Printf.printf
              "Please, open the following URL in a web browser: %s\n%!" url
          else (
            if config_lens |. Config.oauth2_loopback then
              LoopbackServer.start (config_lens |. Config.oauth2_loopback_port);
            Utils.start_browser browser url);
          if (not headless) && config_lens |. Config.oauth2_loopback then
            start_context_polling ()
          else (
            Printf.printf "Please enter the verification code: %!";
            input_line stdin))
        else verification_code
      in
      GapiOAuth2.get_access_token ~client_id ~client_secret ~code ~redirect_uri
      >>= fun access_token -> SessionM.return access_token
  in
  try
    let response, _ = do_request get_access_token in
    Printf.printf "Access token retrieved correctly.\n%!";
    let { GapiAuthResponse.OAuth2.access_token; refresh_token; _ } =
      response |. GapiAuthResponse.oauth2_access_token |. GapiLens.option_get
    in
    let now = GapiDate.now () in
    let current_state = context |. Context.state_lens in
    context
    |> Context.state_lens
       ^= {
            current_state with
            State.auth_request_date = now;
            refresh_token;
            last_access_token = access_token;
            access_token_date = now;
          }
    |> Context.save_state_from_context
  with e ->
    prerr_endline "Cannot retrieve auth tokens.";
    Printexc.to_string e |> prerr_endline;
    exit 1

let refresh_access_token () =
  Utils.log_with_header "BEGIN: Refreshing access token\n%!";
  let context = Context.get_ctx () in
  let client_id = context |. Context.config_lens |. Config.client_id in
  if client_id = GaeProxy.gae_proxy_mode || client_id = "" then
    failwith "Cannot refresh access token: Client ID is not set";
  let client_secret = context |. Context.config_lens |. Config.client_secret in
  if client_secret = GaeProxy.gae_proxy_mode || client_secret = "" then
    failwith "Cannot refresh access token: Client secret is not set";
  let refresh_token = context |. Context.refresh_token_lens in
  if refresh_token = "" then
    failwith "Cannot refresh access token: No refresh token available";
  let refresh_access_token =
    GapiOAuth2.refresh_access_token ~client_id ~client_secret ~refresh_token
  in
  let response, _ = do_request refresh_access_token in
  let oauth2_access_token_option =
    response |. GapiAuthResponse.oauth2_access_token
  in
  let oauth2_access_token = oauth2_access_token_option |. GapiLens.option_get in
  let access_token =
    oauth2_access_token |. GapiAuthResponse.OAuth2.access_token
  in
  let access_token_date = GapiDate.now () in
  let current_state = context |. Context.state_lens in
  context
  |> Context.state_lens
     ^= {
          current_state with
          last_access_token = access_token;
          access_token_date;
        }
  |> Context.save_state_from_context;
  Utils.log_with_header "END: Refreshing access token\n%!";
  access_token
