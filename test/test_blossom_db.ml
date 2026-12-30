open Alcotest
open Blossom_core
open Blossom_shell

let sha256 = String.make 64 'c'
let pubkey = String.make 64 'a'

let report : Report.t = {
  event_id = String.make 64 'e';
  reporter_pubkey = pubkey;
  entries = [ { sha256; report_type = Report.Spam } ];
  content = "";
  e_tag = None;
  p_tag = None;
  raw_event_json = "{}";
  created_at = 0L;
}

let run f (db : Blossom_db.t) =
  match f db with
  | Ok _ | Error (Domain.Blob_not_found _) -> ()
  | Error (Domain.Storage_error m) -> failf "storage error: %s" m
  | Error _ -> fail "unexpected error"

(* DB への全操作。追加した場合はここにも加えること *)
let operations : (string * (Blossom_db.t -> unit)) list = [
  "save", run (Blossom_db.save ~sha256 ~size:1 ~mime_type:"text/plain" ~owner:pubkey);
  "get", run (Blossom_db.get ~sha256);
  "has_owner", run (Blossom_db.has_owner ~sha256 ~pubkey);
  "count_owners", run (Blossom_db.count_owners ~sha256);
  "list_owners", run (Blossom_db.list_owners ~sha256);
  "list_by_pubkey", run (Blossom_db.list_by_pubkey ~pubkey ~since:0L ~until:Int64.max_int
                           ~cursor:None ~limit:10);
  "save_report", run (Blossom_db.save_report ~report ~received_at:0L);
  "remove_owner", run (Blossom_db.remove_owner ~sha256 ~pubkey);
  "delete", run (Blossom_db.delete ~sha256);
]

let with_db f () =
  Eio_main.run @@ fun env ->
  let clock = Eio.Stdenv.clock env in
  let dir = Eio.Path.(Eio.Stdenv.cwd env / "blossom_db_test") in
  let cleanup () = Eio.Path.rmtree ~missing_ok:true dir in
  cleanup ();
  Fun.protect ~finally:cleanup @@ fun () ->
  Eio.Path.mkdirs ~perm:0o755 dir;
  Eio.Switch.run @@ fun sw ->
  (* DB が止まると後片付けも終わらないので、プロセスごと終了する *)
  Eio.Fiber.fork_daemon ~sw (fun () ->
    Eio.Time.sleep clock 20.0;
    prerr_endline "database is blocked";
    exit 1);
  match Blossom_db.init ~env ~sw ~dir with
  | Ok db -> f ~clock db
  | Error _ -> fail "init failed"

(* 唯一の接続を [f] の実行中ずっと保持する *)
let while_connection_held db f =
  let held, set_held = Eio.Promise.create () in
  let release, set_release = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () ->
      Blossom_db.with_connection (fun _ ->
        Eio.Promise.resolve set_held ();
        Ok (Eio.Promise.await release)) db
      |> Result.iter_error (fun (_ : Caqti.Error.t) -> fail "could not hold the connection"))
    (fun () ->
      Eio.Promise.await held;
      f ~release:(fun () -> Eio.Promise.resolve set_release ()))

let cancel_while_waiting operation db =
  Eio.Fiber.first (fun () -> operation db; fail "should wait for the connection") Eio.Fiber.yield

(* #22: 接続を待っている操作はすぐにキャンセルでき、以後の DB 操作を止めない *)
let test_cancelled_while_waiting operation ~clock:_ db =
  while_connection_held db (fun ~release ->
    (* 接続が解放される前に戻ってくる = 待たずにキャンセルされる *)
    cancel_while_waiting operation db;
    release ());
  List.iter (fun (_, operation) -> operation db) operations

(* 実行を始めた操作は、キャンセルされても最後まで行い、接続を返す *)
let test_cancelled_while_running ~clock (db : Blossom_db.t) =
  let finished = ref false in
  Eio.Fiber.first
    (fun () ->
      ignore (Blossom_db.with_connection (fun _ ->
        Eio.Time.sleep clock 0.02; finished := true; Ok ()) db))
    Eio.Fiber.yield;
  check bool "finished" true !finished;
  List.iter (fun (_, operation) -> operation db) operations

(* 混雑していても、先に待ち始めた操作から順に実行する *)
let test_first_come_first_served ~clock:_ db =
  let order = ref [] in
  while_connection_held db (fun ~release ->
    Eio.Fiber.both
      (fun () ->
        List.init 20 Fun.id |> Eio.Fiber.List.iter (fun i ->
          ignore (Blossom_db.with_connection (fun _ -> order := i :: !order; Ok ()) db)))
      release);
  check (list int) "order" (List.init 20 Fun.id) (List.rev !order)

let tests =
  test_case "cancelled while running" `Quick (with_db test_cancelled_while_running)
  :: test_case "first come, first served" `Quick (with_db test_first_come_first_served)
  :: List.map (fun (name, operation) ->
    test_case (Printf.sprintf "%s cancelled while waiting for the connection" name) `Quick
      (with_db (test_cancelled_while_waiting operation)))
    operations
