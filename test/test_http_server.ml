open Alcotest
open Blossom_core
open Blossom_shell

(* サーバー内部の情報を含むエラー *)
let detail = {|Request to <sqlite3:./db/blossom.db> failed: Query: "UPDATE blobs"|}

(* [f] の実行中に [Eio.traceln] で出力されたログを集める *)
let with_captured_log f =
  Eio_main.run @@ fun env ->
  let log = Buffer.create 256 in
  let traceln : Eio.Debug.traceln = { traceln = fun ?__POS__:_ fmt ->
    Format.kasprintf (fun line -> Buffer.add_string log (line ^ "\n")) fmt } in
  let result =
    Eio.Fiber.with_binding (Eio.Stdenv.debug env)#traceln traceln f in
  result, Buffer.contents log

(* #24: 内部エラーの詳細はログだけに残し、クライアントには返さない *)
let test_internal_error_is_not_exposed () =
  let (reason, body), log = with_captured_log (fun () ->
    let response =
      Http_response.create (Http_server.error_to_response_kind (Domain.Storage_error detail)) in
    check int "status" 500 (Piaf.Status.to_code (Piaf.Response.status response));
    Piaf.Headers.get (Piaf.Response.headers response) "x-reason",
    Result.get_ok (Piaf.Body.to_string (Piaf.Response.body response)))
  in
  check (option string) "X-Reason" (Some "Internal server error") reason;
  check string "body" "Internal server error" body;
  check bool "detail is logged" true
    (List.exists (String.ends_with ~suffix:detail) (String.split_on_char '\n' log))

(* クライアント側の原因によるエラーは、これまでどおり理由を返す *)
let test_client_errors_keep_their_reason () =
  List.iter (fun (error, status, reason) ->
    let response = Http_response.create (Http_server.error_to_response_kind error) in
    check int "status" status (Piaf.Status.to_code (Piaf.Response.status response));
    check (option string) "X-Reason" (Some reason)
      (Piaf.Headers.get (Piaf.Response.headers response) "x-reason"))
    [ Domain.Body_error "missing bytes", 400, "Failed to read the request body: missing bytes";
      Domain.Mirror_fetch_error "missing bytes", 502, "missing bytes";
      Domain.Auth_error "Event expired", 401, "Event expired";
      Domain.Forbidden "Not authorized", 403, "Not authorized";
      Domain.Unsupported_media_type "not allowed", 415, "not allowed" ]

let tests = [
  test_case "internal error details are not exposed" `Quick test_internal_error_is_not_exposed;
  test_case "client errors keep their reason" `Quick test_client_errors_keep_their_reason;
]
