(** Blobストレージサービス - StorageとDBを組み合わせた高レベルAPI *)

open Blossom_core

(** 受信したデータを保存してよいか判定する関数。
    [mime_type] はバイト検査（検出できない場合はフォールバック）で決まった値 *)
type validate = sha256:string -> mime_type:string -> (unit, Domain.error) result

(** Blob_serviceのシグネチャ *)
module type S = sig
  type storage
  type db

  (** Blobを保存する（ストリーミング受信 → SHA256計算 → 検証 → ファイル保存 → DB保存 → 所有者追加）
      max_size: 最大サイズ（バイト）。超過時はエラーを返す
      validate: 保存前の検証。[Error] の場合は受信したデータを破棄し、
      既存のblobやその所有者には何も影響を与えない *)
  val save :
    storage:storage ->
    db:db ->
    body:Piaf.Body.t ->
    mime_type:string ->
    uploader:string ->
    max_size:int ->
    validate:validate ->
    (string * int * string, Domain.error) result  (* sha256, size, mime_type *)

  (** Blobを取得する（DB取得 → ストリーミング返却） *)
  val get :
    sw:Eio.Switch.t ->
    watch:Storage_intf.watch ->
    storage:storage ->
    db:db ->
    sha256:string ->
    (Piaf.Body.t * Domain.blob_descriptor, Domain.error) result

  (** Blobの一部を取得する（BUD-01 Rangeリクエスト用）
      offset/lengthは呼び出し側で検証済みであること（Range.parseを使用） *)
  val get_range :
    sw:Eio.Switch.t ->
    watch:Storage_intf.watch ->
    storage:storage ->
    db:db ->
    sha256:string ->
    offset:int ->
    length:int ->
    (Piaf.Body.t, Domain.error) result

  (** メタデータのみ取得（HEADリクエスト用） *)
  val get_metadata :
    storage:storage ->
    db:db ->
    sha256:string ->
    (Domain.blob_descriptor, Domain.error) result

  (** Blobを削除する（所有者検証 → 所有関係削除 → 所有者0なら論理削除＋物理削除） *)
  val delete :
    storage:storage ->
    db:db ->
    sha256:string ->
    pubkey:string ->
    (unit, Domain.error) result

  (** リモートURLからBlobをミラーリングする（BUD-04） *)
  val mirror :
    sw:Eio.Switch.t ->
    env:Eio_unix.Stdenv.base ->
    storage:storage ->
    db:db ->
    url:string ->
    uploader:string ->
    max_size:int ->
    validate:validate ->
    (string * int * string, Domain.error) result  (* sha256, size, mime_type *)
end

(** Blob_serviceファンクタ *)
module Make (Storage : Storage_intf.S) (Db : Db_intf.S) :
  S with type storage = Storage.t and type db = Db.t = struct

  type storage = Storage.t
  type db = Db.t

  open Syntax

  (** 同じ sha256 への保存と削除を1つずつ実行するためのロック。
      ファイルの存在確認・所有者数の確認と、その結果に基づく更新との間に、
      他のリクエストが割り込まないようにする *)
  let locks = Keyed_lock.create ()

  (** ファイルの存在確認。存在しない場合はBlob_not_foundを返す *)
  let ensure_file_exists storage ~sha256 =
    let* exists = Storage.exists storage ~path:sha256 in
    if exists then Ok () else Error (Domain.Blob_not_found sha256)

  (** DBにない場合のフォールバック: ファイルがあればstatからdescriptorを合成（後方互換性） *)
  let fallback_descriptor storage ~sha256 =
    let* () = ensure_file_exists storage ~sha256 in
    let* size = Storage.stat storage ~path:sha256 in
    Ok {
      Domain.sha256 = sha256;
      size;
      mime_type = "application/octet-stream";
      uploaded = 0L;
      url = "/";
    }

  let save ~storage ~db ~body ~mime_type:fallback_mime_type ~uploader ~max_size ~validate =
    (* 一時ファイルに受信（サイズ制限付き）。時間がかかるためロックの外で行う *)
    let* received = Storage.receive storage ~body ~max_size in
    Fun.protect ~finally:(fun () -> Storage.discard storage received) @@ fun () ->
    let sha256 = received.sha256 in
    (* MIME type は常にバイト検査を優先し、検出できない場合のみフォールバックを使用 *)
    let final_mime_type =
      Option.bind received.first_chunk Mime_detect.detect_from_bytes
      |> Option.value ~default:fallback_mime_type
    in
    let* () = validate ~sha256 ~mime_type:final_mime_type in
    (* ファイルの存在確認から所有者の追加までを、同じblobの他の保存・削除と排他する *)
    Keyed_lock.with_lock locks sha256 @@ fun () ->
    let* committed = Storage.commit storage received in
    (* DBにメタデータと所有者を保存 *)
    match Db.save db ~sha256 ~size:received.size ~mime_type:final_mime_type ~owner:uploader with
    | Ok () -> Ok (sha256, received.size, final_mime_type)
    | Error e ->
        (* このリクエストが置いたファイルだけを削除する。
           既にあったファイルは他のユーザーのものかもしれないので残す *)
        (match committed with
         | Storage_intf.Created -> ignore (Storage.unlink storage ~path:sha256)
         | Storage_intf.Already_exists -> ());
        Error e

  let get_metadata ~storage ~db ~sha256 =
    match Db.get db ~sha256 with
    | Ok metadata ->
        let* () = ensure_file_exists storage ~sha256 in
        Ok metadata
    | Error (Domain.Blob_not_found _) ->
        (* DBにない場合もファイルがあればメタデータを返す（後方互換性） *)
        fallback_descriptor storage ~sha256
    | Error e -> Error e

  let get ~sw ~watch ~storage ~db ~sha256 =
    (* メタデータ取得（ファイルの存在確認込み） → ストリーミング返却 *)
    let* metadata = get_metadata ~storage ~db ~sha256 in
    let* body = Storage.get ~sw ~watch storage ~path:sha256 ~size:metadata.Domain.size in
    Ok (body, metadata)

  let get_range ~sw ~watch ~storage ~db:_ ~sha256 ~offset ~length =
    (* メタデータ検証（Range境界の検証）は呼び出し側でget_metadata + Range.parseにより実施済み。
       ここではファイルの存在確認とストリーミング取得のみ行う *)
    let* () = ensure_file_exists storage ~sha256 in
    Storage.get_range ~sw ~watch storage ~path:sha256 ~offset ~length

  let delete ~storage ~db ~sha256 ~pubkey =
    (* 所有者数の確認から物理削除までを、同じblobの保存・他の削除と排他する *)
    Keyed_lock.with_lock locks sha256 @@ fun () ->
    (* 1. まずBlobが存在するか確認（存在しない場合は404） *)
    match Db.get db ~sha256 with
    | Error (Domain.Blob_not_found _) ->
        (* DBにない場合もファイルがあるか確認（後方互換性）
           ファイルはあるがDBにない場合は削除を許可（orphaned file） *)
        let* () = ensure_file_exists storage ~sha256 in
        let _ = Storage.unlink storage ~path:sha256 in
        Ok ()
    | Error e -> Error e
    | Ok _ ->
        (* 2. 所有者かどうか確認（所有者でない場合は拒否） *)
        let* is_owner = Db.has_owner db ~sha256 ~pubkey in
        let* () =
          if is_owner then Ok ()
          else Error (Domain.Forbidden "Not authorized to delete this blob")
        in
        (* 3. 所有関係を削除（所有者がいなくなった場合はblobの論理削除も同時に行う） *)
        let* removal = Db.remove_owner db ~sha256 ~pubkey in
        match removal with
        | Db_intf.Still_owned -> Ok ()
        | Db_intf.Deleted ->
            (* 4. DBに反映できた後でファイルを物理削除 *)
            match Storage.unlink storage ~path:sha256 with
            | Ok () -> Ok ()
            | Error (Domain.Blob_not_found _) ->
                (* ファイルが既に存在しない場合は成功扱い *)
                Ok ()
            | Error e ->
                (* エラーをログ出力して調査用に記録 *)
                Eio.traceln "WARNING: Failed to unlink file %s: %s" sha256
                  (match e with
                   | Domain.Storage_error msg -> msg
                   | Domain.Forbidden msg -> msg
                   | _ -> "Unknown error");
                Error e

  let mirror ~sw ~env ~storage ~db ~url ~uploader ~max_size ~validate =
    (* 1. リモートURLからblobをダウンロード *)
    match Http_client.fetch ~sw ~env url with
    | Error e -> Error e
    | Ok fetch_result ->
        (* 2. MIME type はバイト検査で決定される（saveで実行）
           フォールバックとして application/octet-stream を渡す
           BUD-04仕様: Content-Type/URL拡張子はバイト検査失敗時のフォールバックとして使用可能だが、
           現在はバイト検査を優先し、検出できない場合のみ octet-stream を使用 *)
        let fallback_mime_type = "application/octet-stream" in
        (* 3. 既存のsave関数を使用して保存（バイト検査はsave内で実行） *)
        save ~storage ~db ~body:fetch_result.body ~mime_type:fallback_mime_type ~uploader ~max_size ~validate
        |> Result.map_error (function
          (* ボディの送信元はリモートサーバーなので、クライアントのエラーにはしない *)
          | Domain.Body_error msg ->
              (* 接続エラーと同じく、詳細はログにだけ残す *)
              Eio.traceln "Failed to download %S: %S" url msg;
              Domain.Mirror_fetch_error "The remote blob could not be downloaded completely"
          | e -> e)
end
