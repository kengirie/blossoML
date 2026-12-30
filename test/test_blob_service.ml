open Alcotest
open Blossom_core
open Blossom_shell

(* 実際のファイルシステムと SQLite を使い、特定の操作の前後に処理を
   差し込めるようにした Blob_service。並行リクエストの割り込みを再現する *)
module Hooked_storage = struct
  include Storage_eio.Impl

  let after_commit : (unit -> unit) ref = ref ignore
  let unlink_fails = ref false

  let unlink storage ~path =
    if !unlink_fails then Error (Domain.Storage_error "Permission denied")
    else Storage_eio.Impl.unlink storage ~path

  let commit storage received =
    let result = Storage_eio.Impl.commit storage received in
    !after_commit ();
    result
end

module Hooked_db = struct
  include Blossom_db.Impl

  let before_save : (unit -> unit) ref = ref ignore
  let after_remove_owner : (unit -> unit) ref = ref ignore

  let save db ~sha256 ~size ~mime_type ~owner =
    !before_save ();
    Blossom_db.Impl.save db ~sha256 ~size ~mime_type ~owner

  let remove_owner db ~sha256 ~pubkey =
    let result = Blossom_db.Impl.remove_owner db ~sha256 ~pubkey in
    !after_remove_owner ();
    result
end

module Service = Blob_service.Make (Hooked_storage) (Hooked_db)

let reset_hooks () =
  Hooked_storage.after_commit := ignore;
  Hooked_storage.unlink_fails := false;
  Hooked_db.before_save := ignore;
  Hooked_db.after_remove_owner := ignore

type ctx = {
  env : Eio_unix.Stdenv.base;
  sw : Eio.Switch.t;
  clock : float Eio.Time.clock_ty Eio.Std.r;
  storage : Storage_eio.Impl.t;
  db : Blossom_db.t;
  open_db : unit -> (Blossom_db.t, Domain.error) result;  (** 同じ DB への別の接続 *)
}

let alice = String.make 64 'a'
let bob = String.make 64 'b'
let content = "shared content"
let sha256 = Digestif.SHA256.(to_hex (digest_string content))

let error_to_string = function
  | Domain.Blob_not_found _ -> "Blob_not_found"
  | Domain.Forbidden m -> "Forbidden: " ^ m
  | Domain.Storage_error m -> "Storage_error: " ^ m
  | Domain.Body_error m -> "Body_error: " ^ m
  | Domain.Payload_too_large _ -> "Payload_too_large"
  | _ -> "other error"

let ok what = function
  | Ok v -> v
  | Error e -> failf "%s failed: %s" what (error_to_string e)

(* テストごとに空のデータディレクトリと DB を用意する *)
let with_service f () =
  Eio_main.run @@ fun env ->
  let root = Eio.Path.(Eio.Stdenv.cwd env / "blob_service_test") in
  let cleanup () = Eio.Path.rmtree ~missing_ok:true root in
  cleanup ();
  Fun.protect ~finally:(fun () -> reset_hooks (); cleanup ()) @@ fun () ->
  let storage = Eio.Path.(root / "data") and db_dir = Eio.Path.(root / "db") in
  Eio.Path.mkdirs ~perm:0o755 storage;
  Eio.Path.mkdirs ~perm:0o755 db_dir;
  let clock = Eio.Stdenv.clock env in
  Eio.Switch.run @@ fun sw ->
  (* デッドロックした場合に CI が止まり続けないようにする。保存・削除の途中は
     キャンセルできないため、例外によるタイムアウトではなくプロセスを終了する *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Eio.Time.sleep clock 60.0;
    prerr_endline "blob service test timed out";
    exit 1);
  let open_db () = Blossom_db.init ~env ~sw ~dir:db_dir in
  f { env; sw; clock; storage; db = ok "init" (open_db ()); open_db }

(* 実際のリクエストと同じくストリームのボディを作る
   （Body.of_string のボディは Piaf.Body.fold_string が完了しない） *)
let body_of_string content =
  let stream, push = Piaf.Stream.create 2 in
  push (Some content);
  push None;
  Piaf.Body.of_string_stream stream

let accept ~sha256:_ ~mime_type:_ = Ok ()

let put ctx ?(body = body_of_string content) ?(max_size = 1024) ?(validate = accept) uploader =
  Service.save ~storage:ctx.storage ~db:ctx.db ~body
    ~mime_type:"text/plain" ~uploader ~max_size ~validate

let delete ctx pubkey =
  Service.delete ~storage:ctx.storage ~db:ctx.db ~sha256 ~pubkey

let read ctx =
  let open Syntax in
  let* body, _ =
    Service.get ~sw:ctx.sw ~watch:Storage_intf.no_watch ~storage:ctx.storage ~db:ctx.db ~sha256
  in
  Piaf.Body.to_string body
  |> Result.map_error (fun e -> Domain.Storage_error (Piaf.Error.to_string e))

let files ctx = List.sort compare (Eio.Path.read_dir ctx.storage)

let check_readable ctx = check string "blob content" content (ok "get" (read ctx))

(* [first] を [hook] の位置で止め、その間に [second] を走らせてから再開する。
   [second] が排他制御で待たされる場合は、[max_wait] 秒待ってから [first] を再開する *)
let interleave ?(max_wait = 0.2) ctx ~hook ~first ~second =
  let paused, set_paused = Eio.Promise.create () in
  let resumed, resume = Eio.Promise.create () in
  hook := (fun () ->
    hook := ignore;
    Eio.Promise.resolve set_paused ();
    Eio.Promise.await resumed);
  let first = Eio.Fiber.fork_promise ~sw:ctx.sw first in
  Eio.Promise.await paused;
  let second = Eio.Fiber.fork_promise ~sw:ctx.sw second in
  Eio.Fiber.first
    (fun () -> ignore (Eio.Promise.await second))
    (fun () -> Eio.Time.sleep ctx.clock max_wait);
  Eio.Promise.resolve resume ();
  let first = Eio.Promise.await_exn first in
  first, Eio.Promise.await_exn second

(* #14: 既存 blob の PUT 中に、唯一の所有者が DELETE する *)
let test_put_during_owner_delete ctx =
  let _ = ok "bob put" (put ctx bob) in
  let alice_put, bob_delete =
    interleave ctx ~hook:Hooked_db.before_save
      ~first:(fun () -> put ctx alice) ~second:(fun () -> delete ctx bob)
  in
  let _ = ok "alice put" alice_put in
  ok "bob delete" bob_delete;
  check_readable ctx

(* #14: ファイルの存在確認の直後に割り込まれる場合。
   存在確認も排他の範囲に含まれていないと防げない *)
let test_owner_delete_after_existence_check ctx =
  let _ = ok "bob put" (put ctx bob) in
  let alice_put, bob_delete =
    interleave ctx ~hook:Hooked_storage.after_commit
      ~first:(fun () -> put ctx alice) ~second:(fun () -> delete ctx bob)
  in
  let _ = ok "alice put" alice_put in
  ok "bob delete" bob_delete;
  check_readable ctx

(* #15: 新規 blob の PUT 中に、所有者でないユーザーが DELETE する *)
let test_delete_by_non_owner_during_put ctx =
  let alice_put, bob_delete =
    interleave ctx ~hook:Hooked_db.before_save
      ~first:(fun () -> put ctx alice) ~second:(fun () -> delete ctx bob)
  in
  let _ = ok "alice put" alice_put in
  check_readable ctx;
  match bob_delete with
  | Error (Domain.Forbidden _) -> ()
  | Ok () -> fail "non-owner DELETE succeeded"
  | Error e -> failf "expected Forbidden, got %s" (error_to_string e)

(* #16: 唯一の所有者の DELETE 中に、別のユーザーが PUT する *)
let test_put_during_delete ctx =
  let _ = ok "bob put" (put ctx bob) in
  let bob_delete, alice_put =
    interleave ctx ~hook:Hooked_db.after_remove_owner
      ~first:(fun () -> delete ctx bob) ~second:(fun () -> put ctx alice)
  in
  ok "bob delete" bob_delete;
  let _ = ok "alice put" alice_put in
  check_readable ctx

(* 複数ユーザーの PUT / DELETE をランダムに並行実行しても、
   成功した PUT の blob は本人が削除するまで読め、最後に DB とファイルが一致する *)
let test_random_interleavings ctx =
  let jitter () = Eio.Time.sleep ctx.clock (Random.float 0.002) in
  Hooked_storage.after_commit := jitter;
  Hooked_db.before_save := jitter;
  Hooked_db.after_remove_owner := jitter;
  List.init 4 (fun i -> String.make 64 (Char.chr (Char.code '0' + i)))
  |> Eio.Fiber.List.iter (fun user ->
    for _ = 1 to 5 do
      let _ = ok "put" (put ctx user) in
      check_readable ctx;
      jitter ();
      ok "delete" (delete ctx user)
    done);
  check (list string) "no files left" [] (files ctx);
  match read ctx with
  | Error (Domain.Blob_not_found _) -> ()
  | _ -> fail "blob should be gone after every owner deleted it"

let test_no_temp_files_left ctx =
  let _ = ok "new blob" (put ctx alice) in
  let _ = ok "existing blob" (put ctx bob) in
  (match put ctx ~max_size:3 ~body:(body_of_string "too large") alice with
   | Error (Domain.Payload_too_large _) -> ()
   | _ -> fail "expected Payload_too_large");
  check (list string) "only the blob" [ sha256 ] (files ctx)

(* 送信側が Content-Length より短く切断した場合は、サーバー内部のエラーと区別する *)
let test_truncated_body ({ env; _ } as ctx) =
  let listener = Eio.Net.listen ~sw:ctx.sw ~backlog:1 (Eio.Stdenv.net env)
    (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
  let port = match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> port
    | `Unix _ -> assert false
  in
  let body =
    Eio.Fiber.pair
      (fun () ->
        Eio.Switch.run @@ fun sw ->
        let flow, _ = Eio.Net.accept ~sw listener in
        let _ = Eio.Buf_read.(line (of_flow ~max_size:4096 flow)) in
        Eio.Flow.copy_string "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\nshort" flow)
      (fun () ->
        Piaf.Client.Oneshot.get ~sw:ctx.sw env
          (Uri.of_string (Printf.sprintf "http://127.0.0.1:%d/" port)))
    |> snd
    |> function
      | Ok response -> response.Piaf.Response.body
      | Error e -> failf "request failed: %s" (Piaf.Error.to_string e)
  in
  (match put ctx ~body alice with
   | Error (Domain.Body_error _) -> ()
   | Error e -> failf "expected Body_error, got %s" (error_to_string e)
   | Ok _ -> fail "PUT should fail");
  check (list string) "no files left" [] (files ctx)

(* 名前解決の結果を公開アドレスに固定し、接続先だけをローカルの [port] に差し替える。
   ローカルのアドレスからはミラーできない（SSRF 対策）ため、その内側でテストする *)
module Fake_net = struct
  type t = { real : [ `Unix | `Generic ] Eio.Net.ty Eio.Std.r; port : int }
  type tag = [ `Unix | `Generic ]

  let connect t ~sw _ =
    (Eio.Net.connect ~sw t.real (`Tcp (Eio.Net.Ipaddr.V4.loopback, t.port))
      :> tag Eio.Net.stream_socket_ty Eio.Std.r)
  let getaddrinfo _ ~service:_ _ = [ `Tcp (Eio.Net.Ipaddr.of_raw "\x01\x01\x01\x01", 80) ]
  let listen _ ~reuse_addr:_ ~reuse_port:_ ~backlog:_ ~sw:_ _ = assert false
  let datagram_socket _ ~reuse_addr:_ ~reuse_port:_ ~sw:_ _ = assert false
  let getnameinfo t addr = Eio.Net.getnameinfo t.real addr
end

let env_connecting_to (env : Eio_unix.Stdenv.base) ~port : Eio_unix.Stdenv.base =
  let net = Eio.Resource.T ({ Fake_net.real = env#net; port }, Eio.Net.Pi.network (module Fake_net)) in
  object
    method net = net
    method clock = env#clock
    method mono_clock = env#mono_clock
    method domain_mgr = env#domain_mgr
    method process_mgr = env#process_mgr
    method secure_random = env#secure_random
    method fs = env#fs
    method cwd = env#cwd
    method stdin = env#stdin
    method stdout = env#stdout
    method stderr = env#stderr
    method debug = env#debug
    method backend_id = env#backend_id
  end

(* #27: ミラーの失敗理由に、接続先のアドレスや内部のエラーを含めない *)
let test_mirror_errors_are_generic ctx =
  let mirror ~port url =
    match Service.mirror ~sw:ctx.sw ~env:(env_connecting_to ctx.env ~port)
            ~storage:ctx.storage ~db:ctx.db ~url ~uploader:alice ~max_size:1024 ~validate:accept with
    | Error (Domain.Mirror_fetch_error m) -> m
    | Error e -> failf "expected Mirror_fetch_error, got %s" (error_to_string e)
    | Ok _ -> fail "mirror should fail"
  in
  let listen sw =
    let listener = Eio.Net.listen ~sw ~backlog:1 (Eio.Stdenv.net ctx.env)
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0)) in
    match Eio.Net.listening_addr listener with
    | `Tcp (_, port) -> listener, port
    | `Unix _ -> assert false
  in
  (* 接続できない場合（閉じたポート） *)
  let closed_port = Eio.Switch.run (fun sw -> snd (listen sw)) in
  check string "connection refused" "Failed to fetch the remote blob"
    (mirror ~port:closed_port "http://blossom.example/x");
  (* 転送が途中で切れた場合 *)
  let listener, port = listen ctx.sw in
  let (), reason =
    Eio.Fiber.pair
      (fun () ->
        Eio.Switch.run @@ fun sw ->
        let flow, _ = Eio.Net.accept ~sw listener in
        let _ = Eio.Buf_read.(line (of_flow ~max_size:4096 flow)) in
        Eio.Flow.copy_string "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\nshort" flow)
      (fun () -> mirror ~port "http://blossom.example/x")
  in
  check string "truncated" "The remote blob could not be downloaded completely" reason;
  check (list string) "no files left" [] (files ctx)

let test_empty_blob ctx =
  let empty_sha256 = Digestif.SHA256.(to_hex (digest_string "")) in
  (* Content-Length: 0 と、長さ不明で中身が空の場合 *)
  List.iter (fun body ->
    let hash, size, mime_type = ok "put" (put ctx ~body alice) in
    check string "sha256" empty_sha256 hash;
    check int "size" 0 size;
    check string "falls back to the given MIME type" "text/plain" mime_type;
    check (list string) "only the blob" [ empty_sha256 ] (files ctx))
    [ Piaf.Body.empty; body_of_string "" ]

(* 受信中・ロック待ちの間にキャンセルされても、一時ファイルとロックを残さない *)
let test_cancelled_put ctx =
  let cancel_after_start put =
    Eio.Fiber.first
      (fun () -> let _ = put () in fail "PUT should not finish")
      (fun () -> Eio.Time.sleep ctx.clock 0.1)
  in
  let stream, push = Piaf.Stream.create 2 in
  push (Some "partial");
  cancel_after_start (fun () -> put ctx ~body:(Piaf.Body.of_string_stream stream) alice);
  check (list string) "cancelled while receiving" [] (files ctx);
  let _ = ok "bob put" (put ctx bob) in
  let bob_delete, () =
    (* [second] は必ず自分で終わるので、それより先に [first] を再開しない *)
    interleave ctx ~max_wait:30.0 ~hook:Hooked_db.after_remove_owner
      ~first:(fun () -> delete ctx bob)
      ~second:(fun () -> cancel_after_start (fun () -> put ctx alice);
        check (list string) "cancelled while waiting" [ sha256 ] (files ctx))
  in
  ok "bob delete" bob_delete;
  let _ = ok "alice put after cancellation" (put ctx alice) in
  check_readable ctx

(* 保存の途中でキャンセルされても、ファイルと DB の更新は最後まで行う *)
let test_cancelled_commit_completes ctx =
  let saving, set_saving = Eio.Promise.create () in
  Hooked_db.before_save := (fun () ->
    Eio.Promise.resolve set_saving ();
    Eio.Time.sleep ctx.clock 0.05);
  Eio.Fiber.first
    (fun () -> ignore (put ctx alice))
    (fun () -> Eio.Promise.await saving);
  check bool "alice is an owner" true
    (ok "has_owner" (Blossom_db.has_owner ctx.db ~sha256 ~pubkey:alice));
  check_readable ctx

let exec ctx sql =
  Blossom_db.with_connection (fun (module C : Caqti_eio.CONNECTION) ->
    C.exec Caqti.Templater.(static T.(unit -->. unit) sql) ()) ctx.db
  |> Result.map_error (fun e -> Domain.Storage_error (Caqti.Error.show e))
  |> ok "exec"

let check_storage_error what = function
  | Error (Domain.Storage_error _) -> ()
  | Error e -> failf "%s: expected Storage_error, got %s" what (error_to_string e)
  | Ok _ -> failf "%s should fail" what

(* [write]（例: "INSERT ON blobs"）が失敗する状態で [f] を実行する *)
let with_db_failure ctx ~write f =
  exec ctx (Printf.sprintf
    "CREATE TRIGGER fail_write BEFORE %s BEGIN SELECT RAISE(ABORT, 'injected'); END" write);
  f ();
  exec ctx "DROP TRIGGER fail_write"

(* 他のプロセスが DB を読んでいて COMMIT が失敗する状態で [f] を実行する *)
let with_failing_commit ctx f =
  let reader = { ctx with db = ok "open reader" (ctx.open_db ()) } in
  exec reader "BEGIN";
  let _ = ok "read" (Blossom_db.get reader.db ~sha256) in
  f ();
  exec reader "COMMIT";
  reader

let put_with_db_failure ctx ~table uploader =
  with_db_failure ctx ~write:("INSERT ON " ^ table) (fun () ->
    check_storage_error "PUT" (put ctx uploader))

let check_no_row ctx =
  match Blossom_db.get ctx.db ~sha256 with
  | Error (Domain.Blob_not_found _) -> ()
  | Ok _ -> fail "row should not exist"
  | Error e -> failf "expected Blob_not_found, got %s" (error_to_string e)

(* #17: DB 操作が失敗した PUT は、既にあったファイルや所有者を変えない *)
let test_failed_put_keeps_existing_blob ~table ctx =
  let _ = ok "bob put" (put ctx bob) in
  (* 別のユーザー・所有者自身のどちらの PUT が失敗しても同じ *)
  List.iter (fun uploader ->
    put_with_db_failure ctx ~table uploader;
    check_readable ctx;
    check (list string) "only bob is an owner" [ bob ]
      (ok "list_owners" (Blossom_db.list_owners ctx.db ~sha256)))
    [ alice; bob ];
  ok "bob can still delete" (delete ctx bob);
  check (list string) "no files left" [] (files ctx)

(* DB に行がない既存ファイル（後方互換）も、元の状態のまま残る *)
let test_failed_put_keeps_orphaned_file ~table ctx =
  Eio.Path.save ~create:(`Exclusive 0o644) Eio.Path.(ctx.storage / sha256) content;
  put_with_db_failure ctx ~table alice;
  check_readable ctx;
  check_no_row ctx;
  ok "can still be deleted" (delete ctx bob)

(* 新規・削除済みの blob の PUT が失敗した場合は、ファイルも行も残さない *)
let test_failed_put_leaves_nothing ~table ctx =
  let check_nothing_left () =
    put_with_db_failure ctx ~table alice;
    check (list string) "no files left" [] (files ctx);
    check_no_row ctx
  in
  check_nothing_left ();
  let _ = ok "retry" (put ctx alice) in
  check_readable ctx;
  ok "delete" (delete ctx alice);
  check_nothing_left ()

(* 他のプロセスが DB を読んでいる間は COMMIT が失敗する。その PUT だけが失敗し、
   後のリクエストには影響しない *)
let test_failed_commit_is_rolled_back ctx =
  let _ = ok "bob put" (put ctx bob) in
  let reader = with_failing_commit ctx (fun () ->
    check_storage_error "PUT" (put ctx alice)) in
  check_readable ctx;
  check (list string) "only bob is an owner" [ bob ]
    (ok "list_owners" (Blossom_db.list_owners ctx.db ~sha256));
  let _ = ok "alice put after the reader finished" (put ctx alice) in
  (* 別の接続からも見える = 本当にコミットされている *)
  check (list string) "both are owners" [ alice; bob ]
    (List.sort compare (ok "list_owners" (Blossom_db.list_owners reader.db ~sha256)))

(* #18: 検証で拒否された PUT は、既存の blob と所有者を変えない *)
let test_rejected_put_changes_nothing ctx =
  let reject ~sha256:hash ~mime_type =
    check string "sha256 of the received body" sha256 hash;
    check string "detected MIME type" "text/plain" mime_type;
    Error (Domain.Auth_error "rejected")
  in
  let check_rejected uploader =
    match put ctx ~validate:reject uploader with
    | Error (Domain.Auth_error _) -> ()
    | Error e -> failf "expected Auth_error, got %s" (error_to_string e)
    | Ok _ -> fail "PUT should be rejected"
  in
  let owners () = ok "list_owners" (Blossom_db.list_owners ctx.db ~sha256) in
  (* 新規 *)
  check_rejected alice;
  check (list string) "nothing stored" [] (files ctx);
  check (list string) "no owner" [] (owners ());
  (* 所有者自身・別ユーザーの再アップロード *)
  let _ = ok "alice put" (put ctx alice) in
  check_rejected alice;
  check_rejected bob;
  check_readable ctx;
  check (list string) "only the blob" [ sha256 ] (files ctx);
  check (list string) "alice is still the only owner" [ alice ] (owners ())

(* #23: DB 操作が失敗した DELETE は何も変えず、後からやり直せる *)
let test_failed_delete_changes_nothing ~fail_during ctx =
  let _ = ok "alice put" (put ctx alice) in
  fail_during ctx (fun () -> check_storage_error "DELETE" (delete ctx alice));
  check_readable ctx;
  check (list string) "alice is still the owner" [ alice ]
    (ok "list_owners" (Blossom_db.list_owners ctx.db ~sha256));
  ok "retry" (delete ctx alice);
  check (list string) "no files left" [] (files ctx);
  check_no_row ctx

(* #25: ファイルを削除できなかった DELETE は、やり直しても成功扱いにしない *)
let test_failed_unlink_is_reported_on_retry ctx =
  let _ = ok "alice put" (put ctx alice) in
  Hooked_storage.unlink_fails := true;
  check_storage_error "DELETE" (delete ctx alice);
  check_storage_error "retry" (delete ctx alice);
  check (list string) "file is still there" [ sha256 ] (files ctx);
  Hooked_storage.unlink_fails := false;
  ok "retry after recovery" (delete ctx alice);
  check (list string) "no files left" [] (files ctx)

let test_delete_by_one_of_two_owners ctx =
  let _ = ok "alice put" (put ctx alice) in
  let _ = ok "bob put" (put ctx bob) in
  ok "alice delete" (delete ctx alice);
  check_readable ctx;
  check (list string) "bob is still an owner" [ bob ]
    (ok "list_owners" (Blossom_db.list_owners ctx.db ~sha256));
  let _ = ok "row is still stored" (Blossom_db.get ctx.db ~sha256) in
  ok "bob delete" (delete ctx bob);
  check (list string) "no files left" [] (files ctx)

let tests = [
  test_case "PUT survives concurrent DELETE by the only owner" `Quick
    (with_service test_put_during_owner_delete);
  test_case "DELETE right after the existence check of a PUT" `Quick
    (with_service test_owner_delete_after_existence_check);
  test_case "non-owner DELETE cannot remove a blob being uploaded" `Quick
    (with_service test_delete_by_non_owner_during_put);
  test_case "DELETE keeps a blob uploaded meanwhile" `Quick
    (with_service test_put_during_delete);
  test_case "random concurrent PUT and DELETE" `Quick
    (with_service test_random_interleavings);
  test_case "no temporary files left" `Quick (with_service test_no_temp_files_left);
  test_case "mirror errors are generic" `Quick (with_service test_mirror_errors_are_generic);
  test_case "empty blob" `Quick (with_service test_empty_blob);
  test_case "truncated body" `Quick
    (with_service test_truncated_body);
  test_case "cancelled PUT leaves nothing behind" `Quick
    (with_service test_cancelled_put);
  test_case "cancellation does not interrupt the commit" `Quick
    (with_service test_cancelled_commit_completes);
  test_case "failed COMMIT does not affect later requests" `Quick
    (with_service test_failed_commit_is_rolled_back);
  test_case "failed DELETE changes nothing (blob_owners)" `Quick
    (with_service (test_failed_delete_changes_nothing
      ~fail_during:(with_db_failure ~write:"DELETE ON blob_owners")));
  test_case "failed DELETE changes nothing (blobs)" `Quick
    (with_service (test_failed_delete_changes_nothing
      ~fail_during:(with_db_failure ~write:"UPDATE ON blobs")));
  test_case "failed DELETE changes nothing (COMMIT)" `Quick
    (with_service (test_failed_delete_changes_nothing
      ~fail_during:(fun ctx f -> ignore (with_failing_commit ctx f))));
  test_case "failed unlink is reported on retry" `Quick
    (with_service test_failed_unlink_is_reported_on_retry);
  test_case "DELETE by one of two owners" `Quick
    (with_service test_delete_by_one_of_two_owners);
  test_case "rejected PUT changes nothing" `Quick
    (with_service test_rejected_put_changes_nothing);
]
@ List.concat_map (fun table ->
    List.map (fun (name, test) ->
      test_case (Printf.sprintf "%s (%s)" name table) `Quick (with_service (test ~table)))
      [ "failed PUT keeps an existing blob", test_failed_put_keeps_existing_blob;
        "failed PUT keeps an orphaned file", test_failed_put_keeps_orphaned_file;
        "failed PUT leaves nothing", test_failed_put_leaves_nothing ])
    [ "blobs"; "blob_owners" ]
