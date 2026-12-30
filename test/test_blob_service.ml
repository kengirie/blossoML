open Alcotest
open Blossom_core
open Blossom_shell

(* 実際のファイルシステムと SQLite を使い、特定の操作の前後に処理を
   差し込めるようにした Blob_service。並行リクエストの割り込みを再現する *)
module Hooked_storage = struct
  include Storage_eio.Impl

  let after_commit : (unit -> unit) ref = ref ignore

  let commit storage received =
    let result = Storage_eio.Impl.commit storage received in
    !after_commit ();
    result
end

module Hooked_db = struct
  include Blossom_db.Impl

  let before_save : (unit -> unit) ref = ref ignore
  let before_delete : (unit -> unit) ref = ref ignore

  let save db ~sha256 ~size ~mime_type =
    !before_save ();
    Blossom_db.Impl.save db ~sha256 ~size ~mime_type

  let delete db ~sha256 =
    !before_delete ();
    Blossom_db.Impl.delete db ~sha256
end

module Service = Blob_service.Make (Hooked_storage) (Hooked_db)

let reset_hooks () =
  Hooked_storage.after_commit := ignore;
  Hooked_db.before_save := ignore;
  Hooked_db.before_delete := ignore

type ctx = {
  sw : Eio.Switch.t;
  clock : float Eio.Time.clock_ty Eio.Std.r;
  storage : Storage_eio.Impl.t;
  db : Blossom_db.t;
}

let alice = String.make 64 'a'
let bob = String.make 64 'b'
let content = "shared content"
let sha256 = Digestif.SHA256.(to_hex (digest_string content))

let error_to_string = function
  | Domain.Blob_not_found _ -> "Blob_not_found"
  | Domain.Forbidden m -> "Forbidden: " ^ m
  | Domain.Storage_error m -> "Storage_error: " ^ m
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
  let db = ok "init" (Blossom_db.init ~env ~sw ~dir:db_dir) in
  f { sw; clock; storage; db }

(* 実際のリクエストと同じくストリームのボディを作る
   （Body.of_string のボディは Piaf.Body.fold_string が完了しない） *)
let body_of_string content =
  let stream, push = Piaf.Stream.create 2 in
  push (Some content);
  push None;
  Piaf.Body.of_string_stream stream

let put ctx ?(body = body_of_string content) ?(max_size = 1024) uploader =
  Service.save ~storage:ctx.storage ~db:ctx.db ~body
    ~mime_type:"text/plain" ~uploader ~max_size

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
    interleave ctx ~hook:Hooked_db.before_delete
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
  Hooked_db.before_delete := jitter;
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
    interleave ctx ~max_wait:30.0 ~hook:Hooked_db.before_delete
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
  test_case "empty blob" `Quick (with_service test_empty_blob);
  test_case "cancelled PUT leaves nothing behind" `Quick
    (with_service test_cancelled_put);
  test_case "cancellation does not interrupt the commit" `Quick
    (with_service test_cancelled_commit_completes);
]
