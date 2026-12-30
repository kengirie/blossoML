(** HTTPレスポンス生成の純粋関数モジュール

    このモジュールはHTTPレスポンス生成ロジックを純粋関数として提供します。
    すべての関数は副作用を持たず、ユニットテストが可能です。
*)

open Piaf
open Blossom_core

(** レスポンスの種類を表すバリアント型 *)
type response_kind =
  | Success_blob of { data: string; mime_type: string; size: int }
    (** Blobデータの取得成功（メモリ上のデータ） *)
  | Success_blob_stream of { body: Body.t; mime_type: string; size: int }
    (** Blobデータの取得成功（ストリーミング） *)
  | Success_blob_range of { body: Body.t; mime_type: string; start: int; end_: int; total: int }
    (** BUD-01: Rangeリクエスト成功（206 Partial Content、start/end_は両端を含む） *)
  | Success_metadata of { mime_type: string; size: int }
    (** Blobメタデータの取得成功（HEADリクエスト用） *)
  | Success_upload of Domain.blob_descriptor
    (** Blobアップロード成功 *)
  | Success_list of Domain.blob_descriptor list
    (** Blob list取得成功（BUD-12 GET /list/<pubkey>） *)
  | Success_delete
    (** Blob削除成功 *)
  | Success_upload_check
    (** アップロード事前チェック成功（HEAD /upload用） *)
  | Success_report
    (** BUD-09: PUT /report 受理成功 *)
  | Success_terms_of_service of string
    (** BUD-09: GET / で返すサーバー規約（text/plain） *)
  | Cors_preflight
    (** CORSプリフライトレスポンス *)
  | Error_not_found of string
    (** 404 Not Found *)
  | Error_unauthorized of string
    (** 401 Unauthorized *)
  | Error_forbidden of string
    (** 403 Forbidden *)
  | Error_bad_request of string
    (** 400 Bad Request *)
  | Error_length_required of string
    (** 411 Length Required *)
  | Error_payload_too_large of string
    (** 413 Payload Too Large *)
  | Error_unsupported_media_type of string
    (** 415 Unsupported Media Type *)
  | Error_range_not_satisfiable of { total: int }
    (** BUD-01: 416 Range Not Satisfiable（Content-Range: bytes */<total> を付与） *)
  | Error_internal of string
    (** 500 Internal Server Error *)
  | Error_bad_gateway of string
    (** 502 Bad Gateway *)
  | Error_service_unavailable of string
    (** 503 Service Unavailable（一時的な容量制限） *)

(** CORSヘッダーのリスト

    @koa/cors 相当の全面適用:
    - Access-Control-Allow-Origin: *
    - Access-Control-Allow-Methods: * (全メソッド許可)
    - Access-Control-Allow-Headers: Authorization, Content-Type, Content-Length, *
    - Access-Control-Expose-Headers: * (全ヘッダー公開)
    - Access-Control-Max-Age: 86400 (プリフライトキャッシュ24時間)
*)
let cors_headers = [
  ("access-control-allow-origin", "*");
  ("access-control-allow-methods", "*");
  ("access-control-allow-headers", "Authorization, Content-Type, Content-Length, *");
  ("access-control-expose-headers", "*");
  ("access-control-max-age", "86400");
]

(** クライアントが送った文字列を含み得るヘッダーの値から、制御文字を取り除く。
    改行をそのまま出すと、ヘッダーが壊れたり、任意のヘッダーを追加されたりする *)
let header_value =
  String.map (fun c -> if Char.code c < 0x20 || c = '\x7f' then ' ' else c)

(** エラーの理由を伝える X-Reason ヘッダー（JSON のエラーなど、改行を含むこともある） *)
let x_reason message = "x-reason", header_value message

(** 保存されている MIME type を返す Content-Type ヘッダー *)
let content_type mime_type = "content-type", header_value mime_type

(** blob descriptorをYojson値に変換する純粋関数 *)
let descriptor_to_yojson (descriptor : Domain.blob_descriptor) : Yojson.Basic.t =
  `Assoc [
    ("url", `String descriptor.url);
    ("sha256", `String descriptor.sha256);
    ("size", `Int descriptor.size);
    ("type", `String descriptor.mime_type);
    ("uploaded", `Int (Int64.to_int descriptor.uploaded));
  ]

(** blob descriptorをJSON文字列に変換する純粋関数 *)
let descriptor_to_json (descriptor : Domain.blob_descriptor) =
  descriptor_to_yojson descriptor |> Yojson.Basic.to_string

(** レスポンスの種類から実際のHTTPレスポンスを生成する純粋関数

    この関数はパターンマッチを使用してすべてのresponse_kindを網羅的に処理します。
    新しいレスポンス種別を追加した場合、コンパイラが未処理のケースを警告します。
    全レスポンスにCORSヘッダーが自動的に付与されます。
*)
let create = function
  | Success_blob { data; mime_type; size } ->
      let headers = Headers.of_list (cors_headers @ [
        content_type mime_type;
        ("content-length", string_of_int size);
        ("accept-ranges", "bytes");
      ]) in
      Response.create ~headers ~body:(Body.of_string data) `OK

  | Success_blob_stream { body; mime_type; size } ->
      let headers = Headers.of_list (cors_headers @ [
        content_type mime_type;
        ("content-length", string_of_int size);
        ("accept-ranges", "bytes");
      ]) in
      Response.create ~headers ~body `OK

  | Success_blob_range { body; mime_type; start; end_; total } ->
      let headers = Headers.of_list (cors_headers @ [
        content_type mime_type;
        ("content-length", string_of_int (end_ - start + 1));
        ("content-range", Printf.sprintf "bytes %d-%d/%d" start end_ total);
        ("accept-ranges", "bytes");
      ]) in
      Response.create ~headers ~body `Partial_content

  | Success_metadata { mime_type; size } ->
      let headers = Headers.of_list (cors_headers @ [
        content_type mime_type;
        ("content-length", string_of_int size);
        ("accept-ranges", "bytes");
      ]) in
      Response.create ~headers `OK

  | Success_upload descriptor ->
      let json = descriptor_to_json descriptor in
      let headers = Headers.of_list (cors_headers @ [
        ("content-type", "application/json");
      ]) in
      Response.create ~headers ~body:(Body.of_string json) `OK

  | Success_list descriptors ->
      let json =
        `List (List.map descriptor_to_yojson descriptors)
        |> Yojson.Basic.to_string
      in
      let headers = Headers.of_list (cors_headers @ [
        ("content-type", "application/json");
      ]) in
      Response.create ~headers ~body:(Body.of_string json) `OK

  | Success_delete ->
      let json = `Assoc [("message", `String "Deleted")] |> Yojson.Basic.to_string in
      let headers = Headers.of_list (cors_headers @ [
        ("content-type", "application/json");
      ]) in
      Response.create ~headers ~body:(Body.of_string json) `OK

  | Success_upload_check ->
      let headers = Headers.of_list cors_headers in
      Response.create ~headers `OK

  | Success_report ->
      let json = `Assoc [("message", `String "Report received")] |> Yojson.Basic.to_string in
      let headers = Headers.of_list (cors_headers @ [
        ("content-type", "application/json");
      ]) in
      Response.create ~headers ~body:(Body.of_string json) `OK

  | Success_terms_of_service body ->
      let headers = Headers.of_list (cors_headers @ [
        ("content-type", "text/plain; charset=utf-8");
      ]) in
      Response.create ~headers ~body:(Body.of_string body) `OK

  | Cors_preflight ->
      let headers = Headers.of_list cors_headers in
      Response.create ~headers `No_content

  | Error_not_found message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Not_found

  | Error_unauthorized message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Unauthorized

  | Error_forbidden message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Forbidden

  | Error_bad_request message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Bad_request

  | Error_length_required message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Length_required

  | Error_payload_too_large message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Payload_too_large

  | Error_unsupported_media_type message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Unsupported_media_type

  | Error_range_not_satisfiable { total } ->
      let message = "Range not satisfiable" in
      let headers = Headers.of_list (cors_headers @ [
        ("content-range", Printf.sprintf "bytes */%d" total);
        x_reason message;
      ]) in
      Response.create ~headers ~body:(Body.of_string message) `Range_not_satisfiable

  | Error_internal message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Internal_server_error

  | Error_bad_gateway message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message]) in
      Response.create ~headers ~body:(Body.of_string message) `Bad_gateway

  | Error_service_unavailable message ->
      let headers = Headers.of_list (cors_headers @ [x_reason message; ("retry-after", "10")]) in
      Response.create ~headers ~body:(Body.of_string message) `Service_unavailable
