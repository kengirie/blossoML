(** Eioベースのファイルシステム実装 *)

open Blossom_core

(** Eio実装 *)
module Impl : Storage_intf.S with type t = Eio.Fs.dir_ty Eio.Path.t = struct
  type t = Eio.Fs.dir_ty Eio.Path.t

  (** ストリーミング保存時の内部状態 *)
  type stream_state = {
    ctx: Digestif.SHA256.ctx;
    size: int;
    first_chunk: string option;
  }

  (** Eioの例外をドメインエラーに変換するヘルパー *)
  let catch_eio_error ~path f =
    try Ok (f ())
    with
    | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) ->
        Error (Domain.Blob_not_found path)
    | Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) ->
        Error (Domain.Storage_error "Permission denied")
    | exn ->
        Error (Domain.Storage_error (Printexc.to_string exn))

  (** サイズ超過を示す例外 *)
  exception Size_limit_exceeded of int

  (** ファイルの存在確認（内部用） *)
  let file_exists_internal path =
    try
      let _ = Eio.Path.stat ~follow:true path in
      Ok true
    with
    | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) ->
        Ok false
    | Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) ->
        Error (Domain.Storage_error "Permission denied")
    | exn ->
        Error (Domain.Storage_error (Printexc.to_string exn))

  (** 一時ファイルを削除する（失敗は無視する）。
      キャンセルされたファイバーからでも削除できるように保護する *)
  let remove_temp dir temp_name =
    Eio.Cancel.protect (fun () ->
      try Eio.Path.unlink Eio.Path.(dir / temp_name) with _ -> ())

  let receive dir ~body ~max_size =
    (* 一時ファイル名を生成 *)
    let temp_name = Printf.sprintf "tmp_%d_%d" (Random.int 1000000) (Random.int 1000000) in
    let temp_path = Eio.Path.(dir / temp_name) in
    let init = { ctx = Digestif.SHA256.init (); size = 0; first_chunk = None } in

    (* 一時ファイルに書き込みながらハッシュ計算（ストリーミング） *)
    let write_body file =
      match Piaf.Body.length body with
      | `Fixed 0L -> Ok init (* 空ボディは読み込まない（ブロック回避） *)
      | _ ->
          Piaf.Body.fold_string body ~init ~f:(fun state chunk ->
            let new_size = state.size + String.length chunk in
            (* サイズ制限チェック *)
            if new_size > max_size then
              raise (Size_limit_exceeded new_size);
            (* ファイルに書き込み *)
            Eio.Flow.copy_string chunk file;
            (* 状態を更新 *)
            {
              ctx = Digestif.SHA256.feed_string state.ctx chunk;
              size = new_size;
              first_chunk = if Option.is_none state.first_chunk then Some chunk else state.first_chunk;
            }
          )
    in
    match Eio.Path.with_open_out ~create:(`Or_truncate 0o644) temp_path write_body with
    | Ok state ->
        Ok {
          Storage_intf.temp_name;
          sha256 = Digestif.SHA256.(to_hex (get state.ctx));
          size = state.size;
          first_chunk = if state.size = 0 then None else state.first_chunk;
        }
    | Error e ->
        (* Piaf.Body.fold_string のエラー *)
        remove_temp dir temp_name;
        Error (Domain.Storage_error (Piaf.Error.to_string e))
    | exception Size_limit_exceeded size ->
        remove_temp dir temp_name;
        Error (Domain.Payload_too_large (size, max_size))
    | exception (Eio.Cancel.Cancelled _ as exn) ->
        remove_temp dir temp_name;
        raise exn
    | exception exn ->
        remove_temp dir temp_name;
        Error (Domain.Storage_error (Printexc.to_string exn))

  let commit dir (received : Storage_intf.received) =
    let final_path = Eio.Path.(dir / received.sha256) in
    match file_exists_internal final_path with
    | Error e -> Error e
    | Ok true -> Ok Storage_intf.Already_exists (* 冪等性 *)
    | Ok false ->
        try
          Eio.Path.rename Eio.Path.(dir / received.temp_name) final_path;
          Ok Storage_intf.Created
        with exn -> Error (Domain.Storage_error (Printexc.to_string exn))

  let discard dir (received : Storage_intf.received) =
    remove_temp dir received.temp_name

  let get_range ~sw ~watch dir ~path ~offset ~length =
    let chunk_size = 16384 in (* 16KB chunks *)
    let full_path = Eio.Path.(dir / path) in
    let file = ref None in
    let open_file () = file := Some (Eio.Path.open_in ~sw full_path) in
    let close_file () =
      match !file with
      | Some f -> file := None; (try Eio.Flow.close f with _ -> ())
      | None -> ()
    in
    let open_error = function
      | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) -> Domain.Blob_not_found path
      | Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) -> Domain.Storage_error "Permission denied"
      | exn -> Domain.Storage_error (Printexc.to_string exn)
    in
    (* 停止監視に登録（同時配信数の上限を超える場合はファイルを開かずに拒否）。
       しばらく取りに来られなければファイルを閉じる（[Stall_guard] を参照） *)
    match watch ~on_idle:close_file with
    | Error reason -> Error (Domain.Service_unavailable reason)
    | Ok (progress : Storage_intf.progress) ->
        match open_file () with
        | exception exn ->
            progress.finished ();
            Error (open_error exn)
        | () ->
            let pos = ref offset and remaining = ref length in
            let finish ~complete =
              close_file ();
              if complete then progress.finished () else progress.truncated ()
            in
            let ended_early reason =
              Eio.traceln "Response for %s ended early: %s" path reason;
              finish ~complete:false;
              None
            in
            (* 送信側が次のチャンクを要求したときにだけ offset から pread する
               （offset より前のバイトはディスクから読まない） *)
            let next_chunk () =
              progress.taken ();
              if !remaining <= 0 then (finish ~complete:true; None)
              else begin
                (* 取りに来られずファイルを閉じた後に再開された場合は開き直す *)
                (match !file with
                 | Some _ -> ()
                 | None ->
                     if progress.resume () then
                       (try open_file () with exn ->
                          Eio.traceln "Failed to reopen %s: %s" path (Printexc.to_string exn)));
                match !file with
                | None -> ended_early "file could not be reopened after an idle period"
                | Some f ->
                    let buf = Cstruct.create (min chunk_size !remaining) in
                    match Eio.File.pread f ~file_offset:(Optint.Int63.of_int !pos) [buf] with
                    | n when n > 0 ->
                        pos := !pos + n;
                        remaining := !remaining - n;
                        Some (Cstruct.to_string ~len:n buf)
                    | _ | exception End_of_file -> ended_early "unexpected end of file"
                    | exception (Eio.Cancel.Cancelled _ as exn) ->
                        close_file ();
                        raise exn
                    | exception exn -> ended_early (Printexc.to_string exn)
              end
            in
            Ok (Piaf.Body.of_string_stream ~length:(`Fixed (Int64.of_int length))
                  (Piaf.Stream.from ~f:next_chunk))

  let get ~sw ~watch dir ~path ~size =
    get_range ~sw ~watch dir ~path ~offset:0 ~length:size

  let exists dir ~path =
    let full_path = Eio.Path.(dir / path) in
    try
      let _ = Eio.Path.stat ~follow:true full_path in
      Ok true
    with
    | Eio.Io (Eio.Fs.E (Eio.Fs.Not_found _), _) ->
        Ok false
    | Eio.Io (Eio.Fs.E (Eio.Fs.Permission_denied _), _) ->
        Error (Domain.Storage_error "Permission denied")
    | exn ->
        Error (Domain.Storage_error (Printexc.to_string exn))

  let stat dir ~path =
    let full_path = Eio.Path.(dir / path) in
    catch_eio_error ~path (fun () ->
      let s = Eio.Path.stat ~follow:true full_path in
      Optint.Int63.to_int s.size
    )

  let unlink dir ~path =
    let full_path = Eio.Path.(dir / path) in
    catch_eio_error ~path (fun () ->
      Eio.Path.unlink full_path
    )

  let rename dir ~src ~dst =
    let src_path = Eio.Path.(dir / src) in
    let dst_path = Eio.Path.(dir / dst) in
    catch_eio_error ~path:src (fun () ->
      Eio.Path.rename src_path dst_path
    )
end
