open Alcotest
module L = Blossom_shell.Keyed_lock

let run f () = Eio_mock.Backend.run (fun () -> f (L.create ()))

let test_same_key_is_exclusive locks =
  let running = ref 0 and order = ref [] in
  List.init 5 Fun.id |> Eio.Fiber.List.iter (fun i ->
    L.with_lock locks "a" (fun () ->
      incr running;
      check int "only one at a time" 1 !running;
      Eio.Fiber.yield ();
      decr running;
      order := i :: !order));
  check (list int) "first come, first served" [ 0; 1; 2; 3; 4 ] (List.rev !order)

let test_different_keys_are_independent locks =
  L.with_lock locks "a" (fun () ->
    check int "does not wait" 1 (L.with_lock locks "b" (fun () -> 1)))

let test_exception_releases_lock locks =
  (match L.with_lock locks "a" (fun () -> failwith "boom") with
   | () -> fail "expected exception"
   | exception Failure m -> check string "exception propagates" "boom" m);
  check int "lock is usable again" 1 (L.with_lock locks "a" (fun () -> 1))

let test_exception_does_not_affect_waiter locks =
  let result = ref 0 in
  Eio.Fiber.both
    (fun () ->
      try L.with_lock locks "a" (fun () -> Eio.Fiber.yield (); failwith "boom")
      with Failure _ -> ())
    (fun () -> L.with_lock locks "a" (fun () -> result := 1));
  check int "waiter ran" 1 !result

let test_cancelled_waiter locks =
  let release, set_release = Eio.Promise.create () in
  Eio.Fiber.both
    (fun () -> L.with_lock locks "a" (fun () -> Eio.Promise.await release))
    (fun () ->
      Eio.Fiber.first
        (fun () -> L.with_lock locks "a" (fun () -> fail "cancelled waiter ran"))
        (fun () -> Eio.Fiber.yield ());
      Eio.Promise.resolve set_release ());
  check int "lock is usable again" 1 (L.with_lock locks "a" (fun () -> 1));
  check int "no lock retained" 0 (Hashtbl.length locks)

let test_unused_locks_are_removed locks =
  List.init 10 string_of_int |> Eio.Fiber.List.iter (fun key ->
    L.with_lock locks key Eio.Fiber.yield);
  check int "no lock retained" 0 (Hashtbl.length locks)

let tests = [
  test_case "same key is exclusive" `Quick (run test_same_key_is_exclusive);
  test_case "different keys are independent" `Quick (run test_different_keys_are_independent);
  test_case "exception releases the lock" `Quick (run test_exception_releases_lock);
  test_case "exception does not affect waiters" `Quick (run test_exception_does_not_affect_waiter);
  test_case "cancelled waiter" `Quick (run test_cancelled_waiter);
  test_case "unused locks are removed" `Quick (run test_unused_locks_are_removed);
]
