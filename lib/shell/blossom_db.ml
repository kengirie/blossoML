open Blossom_core

module Db = struct
  open Caqti.Templater

  let create_blobs_table =
    static T.(unit -->. unit)
    {sql|
      CREATE TABLE IF NOT EXISTS blobs (
        sha256 TEXT(64) PRIMARY KEY,
        uploaded_at INTEGER NOT NULL,
        status TEXT NOT NULL DEFAULT 'stored' CHECK (status IN ('stored','deleted','quarantined')),
        remote_url TEXT,
        mime_type TEXT,
        size INTEGER
      )
    |sql}

  let create_blobs_uploaded_at_index =
    static T.(unit -->. unit)
    {sql|
      CREATE INDEX IF NOT EXISTS blobs_uploaded_at ON blobs(uploaded_at)
    |sql}

  let create_blob_owners_table =
    static T.(unit -->. unit)
    {sql|
      CREATE TABLE IF NOT EXISTS blob_owners (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        sha256 TEXT(64) NOT NULL,
        pubkey TEXT(64) NOT NULL,
        added_at INTEGER NOT NULL,
        UNIQUE(sha256, pubkey),
        FOREIGN KEY (sha256) REFERENCES blobs(sha256)
      )
    |sql}

  let create_blob_owners_sha256_index =
    static T.(unit -->. unit)
    {sql|
      CREATE INDEX IF NOT EXISTS blob_owners_sha256 ON blob_owners(sha256)
    |sql}

  let create_blob_owners_pubkey_index =
    static T.(unit -->. unit)
    {sql|
      CREATE INDEX IF NOT EXISTS blob_owners_pubkey ON blob_owners(pubkey)
    |sql}

  let create_blob_reports_table =
    static T.(unit -->. unit)
    {sql|
      CREATE TABLE IF NOT EXISTS blob_reports (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        event_id TEXT(64) NOT NULL,
        sha256 TEXT(64) NOT NULL,
        reporter_pubkey TEXT(64) NOT NULL,
        report_type TEXT NOT NULL,
        content TEXT NOT NULL DEFAULT '',
        e_tag TEXT,
        p_tag TEXT,
        raw_event_json TEXT NOT NULL,
        event_created_at INTEGER NOT NULL,
        received_at INTEGER NOT NULL,
        UNIQUE(event_id, sha256)
      )
    |sql}

  let create_blob_reports_sha256_index =
    static T.(unit -->. unit)
    {sql|
      CREATE INDEX IF NOT EXISTS blob_reports_sha256 ON blob_reports(sha256)
    |sql}

  (* レポートイベント本体（生JSON等）を1イベント1行で保持する。
     blob_reports は (event_id, sha256) ごとの対応のみを持ち、
     content / raw_event_json は空文字で保存する（x タグ数に比例した
     重複保存を避けるため）。過去の行は従来どおり blob_reports 側に本文を持つ *)
  let create_report_events_table =
    static T.(unit -->. unit)
    {sql|
      CREATE TABLE IF NOT EXISTS report_events (
        event_id TEXT(64) PRIMARY KEY,
        reporter_pubkey TEXT(64) NOT NULL,
        content TEXT NOT NULL DEFAULT '',
        e_tag TEXT,
        p_tag TEXT,
        raw_event_json TEXT NOT NULL,
        event_created_at INTEGER NOT NULL,
        received_at INTEGER NOT NULL
      )
    |sql}

  let save_blob =
    static T.(t3 string (option string) (option int64) -->. unit)
    {sql|
      INSERT INTO blobs (sha256, uploaded_at, mime_type, size)
      VALUES ($1, strftime('%s', 'now'), $2, $3)
      ON CONFLICT(sha256) DO UPDATE SET status = 'stored', uploaded_at = strftime('%s', 'now')
    |sql}

  let insert_report_event =
    static
      T.(t8 string string string (option string) (option string)
           string int64 int64 -->. unit)
    {sql|
      INSERT INTO report_events
        (event_id, reporter_pubkey, content, e_tag, p_tag,
         raw_event_json, event_created_at, received_at)
      VALUES ($1, $2, $3, $4, $5, $6, $7, $8)
      ON CONFLICT(event_id) DO NOTHING
    |sql}

  let insert_report_entry =
    static
      T.(t8 string string string string (option string) (option string)
           int64 int64 -->. unit)
    {sql|
      INSERT INTO blob_reports
        (event_id, sha256, reporter_pubkey, report_type, content,
         e_tag, p_tag, raw_event_json, event_created_at, received_at)
      VALUES ($1, $2, $3, $4, '', $5, $6, '', $7, $8)
      ON CONFLICT(event_id, sha256) DO NOTHING
    |sql}

  let get_blob =
    static T.(string -->? t4 string int64 (option string) (option int64))
    {sql|
      SELECT sha256, uploaded_at, mime_type, size
      FROM blobs
      WHERE sha256 = $1 AND status = 'stored'
    |sql}

  let delete_blob =
    static T.(string -->. unit)
    {sql|
      UPDATE blobs SET status = 'deleted' WHERE sha256 = $1
    |sql}

  let add_owner =
    static T.(t2 string string -->. unit)
    {sql|
      INSERT INTO blob_owners (sha256, pubkey, added_at)
      VALUES ($1, $2, strftime('%s', 'now'))
      ON CONFLICT(sha256, pubkey) DO NOTHING
    |sql}

  let has_owner =
    static T.(t2 string string -->? int)
    {sql|
      SELECT 1 FROM blob_owners WHERE sha256 = $1 AND pubkey = $2
    |sql}

  let remove_owner =
    static T.(t2 string string -->. unit)
    {sql|
      DELETE FROM blob_owners WHERE sha256 = $1 AND pubkey = $2
    |sql}

  let count_owners =
    static T.(string -->! int)
    {sql|
      SELECT COUNT(*) FROM blob_owners WHERE sha256 = $1
    |sql}

  let list_owners =
    static T.(string -->* string)
    {sql|
      SELECT pubkey FROM blob_owners WHERE sha256 = $1
    |sql}

  (* list_blobs_by_pubkey: BUD-12 cursor-based pagination.
     Args: pubkey, since, until, cursor_uploaded (0 = no cursor sentinel),
           cursor_sha256, limit.
     Returns: (sha256, uploaded_at, mime_type, size) sorted DESC. *)
  let list_blobs_by_pubkey =
    static T.(t6 string int64 int64 int64 string int
              -->* t4 string int64 (option string) (option int64))
    {sql|
      SELECT b.sha256, b.uploaded_at, b.mime_type, b.size
      FROM blobs b
      JOIN blob_owners o ON o.sha256 = b.sha256
      WHERE o.pubkey = $1
        AND b.status = 'stored'
        AND b.uploaded_at >= $2
        AND b.uploaded_at <= $3
        AND ( $4 = 0
           OR b.uploaded_at < $4
           OR (b.uploaded_at = $4 AND b.sha256 < $5) )
      ORDER BY b.uploaded_at DESC, b.sha256 DESC
      LIMIT $6
    |sql}
end

type t = {
  pool : (Caqti_eio.connection, Caqti.Error.t) Caqti_eio.Pool.t;
  turn : Eio.Mutex.t;  (** 接続を使う順番。[with_connection] を参照 *)
}

(** 接続を借りて [f] を実行する。DB へのアクセスは必ずこれを通すこと。

    SQLite の接続は1本だけなので、順番待ちが必要になる。Caqti 3.0.0 の
    プールの順番待ちには次の問題があるため、手前の [turn] で待つ:

    - 待っているファイバーがキャンセルされるとプール内部のロックが解放されず、
      以後の DB 操作がすべて止まる
    - 先着順ではないため、混雑している間ずっと待たされ続けることがある

    [turn] は先着順で、待っている間はキャンセルできる。順番が来た後は
    接続とトランザクションを途中の状態で残さないよう、最後まで実行する *)
let with_connection f { pool; turn } =
  Eio.Mutex.use_ro turn (fun () ->
    Eio.Cancel.protect (fun () -> Caqti_eio.Pool.use f pool))

let init ~env ~sw ~dir =
  let db_path = Eio.Path.(dir / "blossom.db") in
  let uri = Uri.of_string ("sqlite3:" ^ (Eio.Path.native_exn db_path)) in

  match Caqti_eio_unix.connect_pool ~sw ~stdenv:(env :> Caqti_eio.stdenv) uri with
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))
  | Ok pool ->
      let db = { pool; turn = Eio.Mutex.create () } in
      let init_result =
        with_connection (fun (module C : Caqti_eio.CONNECTION) ->
          Result.bind (C.exec Db.create_blobs_table ()) @@ fun () ->
          Result.bind (C.exec Db.create_blobs_uploaded_at_index ()) @@ fun () ->
          Result.bind (C.exec Db.create_blob_owners_table ()) @@ fun () ->
          Result.bind (C.exec Db.create_blob_owners_sha256_index ()) @@ fun () ->
          Result.bind (C.exec Db.create_blob_owners_pubkey_index ()) @@ fun () ->
          Result.bind (C.exec Db.create_blob_reports_table ()) @@ fun () ->
          Result.bind (C.exec Db.create_blob_reports_sha256_index ()) @@ fun () ->
          C.exec Db.create_report_events_table ()
        ) db
      in
      match init_result with
      | Ok () -> Ok db
      | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

(** [f] を1つのトランザクションで実行する。失敗した場合は必ずロールバックする。

    Caqti の [with_transaction] は、COMMIT 自体が失敗したとき（他のプロセスが
    DB を読んでいる場合など）にロールバックしない。SQLite の接続は1本を
    使い回すため、トランザクションが開いたまま残ると以後の書き込みがすべて失敗する *)
let in_transaction (module C : Caqti_eio.CONNECTION) f =
  match C.with_transaction f with
  | Ok _ as ok -> ok
  | Error _ as error ->
      (* 既にロールバック済みならエラーになるだけなので無視してよい *)
      ignore (C.rollback ());
      error

let save db ~sha256 ~size ~mime_type ~owner =
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      in_transaction (module C) (fun () ->
        let open Syntax in
        let* () = C.exec Db.save_blob (sha256, Some mime_type, Some (Int64.of_int size)) in
        C.exec Db.add_owner (sha256, owner))
    ) db
  in
  match result with
  | Ok () -> Ok ()
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

let get db ~sha256 =
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      C.find_opt Db.get_blob sha256
    ) db
  in
  match result with
  | Ok (Some (sha, uploaded_at, mime, size)) ->
      Ok {
        Domain.sha256 = sha;
        size = Option.value ~default:0 (Option.map Int64.to_int size);
        mime_type = Option.value ~default:"application/octet-stream" mime;
        uploaded = uploaded_at;
        url = "/"; (* URL construction is handled by Http_server *)
      }
  | Ok None -> Error (Domain.Blob_not_found sha256)
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

let delete db ~sha256 =
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      C.exec Db.delete_blob sha256
    ) db
  in
  match result with
  | Ok () -> Ok ()
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

let has_owner db ~sha256 ~pubkey =
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      C.find_opt Db.has_owner (sha256, pubkey)
    ) db
  in
  match result with
  | Ok (Some _) -> Ok true
  | Ok None -> Ok false
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

let remove_owner db ~sha256 ~pubkey =
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      C.exec Db.remove_owner (sha256, pubkey)
    ) db
  in
  match result with
  | Ok () -> Ok ()
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

let count_owners db ~sha256 =
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      C.find Db.count_owners sha256
    ) db
  in
  match result with
  | Ok count -> Ok count
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

let list_owners db ~sha256 =
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      C.collect_list Db.list_owners sha256
    ) db
  in
  match result with
  | Ok owners -> Ok owners
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

let list_by_pubkey db ~pubkey ~since ~until ~cursor ~limit =
  let cursor_uploaded, cursor_sha256 = match cursor with
    | None -> 0L, ""
    | Some (u, s) -> u, s
  in
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      C.collect_list Db.list_blobs_by_pubkey
        (pubkey, since, until, cursor_uploaded, cursor_sha256, limit)
    ) db
  in
  match result with
  | Ok rows ->
      let descriptors = List.map (fun (sha, uploaded_at, mime, size) ->
        {
          Domain.sha256 = sha;
          size = Option.value ~default:0 (Option.map Int64.to_int size);
          mime_type = Option.value ~default:"application/octet-stream" mime;
          uploaded = uploaded_at;
          url = "/"; (* URL is filled in by Http_server *)
        }) rows
      in
      Ok descriptors
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

let save_report db ~(report : Report.t) ~received_at =
  let result =
    with_connection (fun (module C : Caqti_eio.CONNECTION) ->
      in_transaction (module C) (fun () ->
        let open Syntax in
        let* () =
          C.exec Db.insert_report_event
            (report.event_id, report.reporter_pubkey, report.content,
             report.e_tag, report.p_tag, report.raw_event_json,
             report.created_at, received_at)
        in
        List.fold_left (fun acc (entry : Report.entry) ->
          let* () = acc in
          C.exec Db.insert_report_entry
            (report.event_id, entry.sha256, report.reporter_pubkey,
             Report.report_type_to_string entry.report_type,
             report.e_tag, report.p_tag, report.created_at, received_at)
        ) (Ok ()) report.entries)
    ) db
  in
  match result with
  | Ok () -> Ok ()
  | Error e -> Error (Domain.Storage_error (Caqti.Error.show e))

(** Db_intf.S を満たすモジュール *)
module Impl : Db_intf.S with type t = t = struct
  type nonrec t = t
  let save = save
  let get = get
  let delete = delete
  let has_owner = has_owner
  let remove_owner = remove_owner
  let count_owners = count_owners
  let list_owners = list_owners
  let list_by_pubkey = list_by_pubkey
  let save_report = save_report
end
