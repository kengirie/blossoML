(** キーごとの排他制御

    同じキーの処理は1つずつ順番に実行し、異なるキーの処理は互いに待たせない。
    使われていないキーのロックは保持しない。

    状態は単一ドメイン（Piaf の既定 domains = 1）で操作される前提。
    同じデータディレクトリを共有する別プロセスとの排他はできない。 *)

type entry = {
  mutex : Eio.Mutex.t;
  mutable users : int;  (** ロックを保持している・待っているファイバーの数 *)
}

type t = (string, entry) Hashtbl.t

let create () : t = Hashtbl.create 16

(** [key] のロックを取得して [f] を実行する。

    ロックを待っている間はキャンセルできるが、[f] は途中でキャンセルされない
    （クライアントの切断などで、ファイルと DB の更新が片方だけで終わらないように
    するため）。[f] が例外を投げた場合もロックは解放される。

    同じキーで入れ子に呼び出すとデッドロックする。 *)
let with_lock (t : t) key f =
  let entry =
    match Hashtbl.find_opt t key with
    | Some entry -> entry
    | None ->
        let entry = { mutex = Eio.Mutex.create (); users = 0 } in
        Hashtbl.add t key entry;
        entry
  in
  entry.users <- entry.users + 1;
  Fun.protect
    ~finally:(fun () ->
      entry.users <- entry.users - 1;
      if entry.users = 0 then Hashtbl.remove t key)
    (fun () ->
      (* [use_rw] は例外時にロックを使用不能にするため [use_ro] を使う *)
      Eio.Mutex.use_ro entry.mutex (fun () -> Eio.Cancel.protect f))
