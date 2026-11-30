(* OCaml 5-only domain-parallelism witness: race two domains on identical cold selectors and cold
   Ctypes.fn signatures to exercise concurrent cache slot reservation and publication, then verify
   the first post-join lookup of every raced signature hits the cache cleanly. *)
open Ctypes

let bytes_per_word = float_of_int (Sys.word_size / 8)
let max_overhead_words = 40.0
let min_rebuild_overhead_words = 150.0

let ref_send_vo =
  Foreign.foreign "objc_msgSend"
    (Runtime.Objc.id @-> Runtime.Objc._SEL @-> returning Runtime.Objc.id)

let drain_gc () =
  Gc.full_major ();
  Gc.full_major ()

let words_per_call ~iters f =
  drain_gc ();
  let b0 = Gc.allocated_bytes () in
  for i = 0 to iters - 1 do
    f i
  done;
  let b1 = Gc.allocated_bytes () in
  (b1 -. b0) /. bytes_per_word /. float_of_int iters

(* Two-domain round-by-round barrier that observes failure from either domain so a worker or main
   exception aborts immediately rather than deadlocking the peer. *)
let run_barrier_race ~rounds ~on_worker ~on_main =
  let ready = Atomic.make 0 in
  let go = Atomic.make 0 in
  let aborted = Atomic.make false in
  let first_err = Atomic.make None in
  let record_err exn =
    ignore (Atomic.compare_and_set first_err None (Some exn));
    Atomic.set aborted true
  in
  let dom =
    Domain.spawn (fun () ->
        try
          for i = 0 to rounds - 1 do
            if Atomic.get aborted then raise Exit;
            Atomic.incr ready;
            while (not (Atomic.get aborted)) && Atomic.get go <= i do
              Domain.cpu_relax ()
            done;
            if Atomic.get aborted then raise Exit;
            on_worker i
          done
        with
        | Exit -> ()
        | exn -> record_err exn)
  in
  (try
     for i = 0 to rounds - 1 do
       while (not (Atomic.get aborted)) && Atomic.get ready <= i do
         Domain.cpu_relax ()
       done;
       if Atomic.get aborted then raise Exit;
       Atomic.set go (i + 1);
       on_main i
     done
   with
  | Exit -> ()
  | exn -> record_err exn);
  Domain.join dom;
  match Atomic.get first_err with None -> () | Some exn -> raise exn

exception Injected_failure

(* Verify the barrier terminates promptly and propagates exceptions from either side. *)
let test_barrier_failure_propagation () =
  let worker_failed =
    try
      run_barrier_race ~rounds:10
        ~on_worker:(fun i -> if i = 0 then raise Injected_failure)
        ~on_main:(fun _ -> ());
      false
    with Injected_failure -> true
  in
  if not worker_failed then failwith "worker failure was not propagated by barrier";
  let main_failed =
    try
      run_barrier_race ~rounds:10
        ~on_worker:(fun _ -> ())
        ~on_main:(fun i -> if i = 0 then raise Injected_failure);
      false
    with Injected_failure -> true
  in
  if not main_failed then failwith "main failure was not propagated by barrier"

let make_sealed_struct prefix i =
  let st : unit structure typ = structure (Printf.sprintf "%s_%d" prefix i) in
  let _ = field st "x" ulong in
  seal st;
  st

let assert_same_address ~ctx ~round p expected_addr =
  let got = raw_address_of_ptr (to_voidp p) in
  if not (Nativeint.equal got expected_addr) then
    failwith
      (Printf.sprintf "%s (round %d): expected receiver address %nx, got %nx" ctx round
         expected_addr got)

let () =
  test_barrier_failure_propagation ();
  let obj = Runtime.new_object "NSObject" in
  let obj_addr = raw_address_of_ptr (to_voidp obj) in
  let self_sel = Runtime.selector "self" in
  let rounds = 100 in
  let cold_structs = Array.init rounds (make_sealed_struct "Domain_cold") in
  let untouched_structs = Array.init rounds (make_sealed_struct "Domain_untouched") in
  let worker_sels = Array.make rounds None in
  let main_sels = Array.make rounds None in
  let run_round ~is_worker i =
    let sel_name = Printf.sprintf "ocamlMetalDomainColdSel_%d" i in
    let st = cold_structs.(i) in
    let sel = Runtime.selector sel_name in
    if is_worker then worker_sels.(i) <- Some sel else main_sels.(i) <- Some sel;
    let p = Runtime.Objc.msg_send ~self:obj ~cmd:self_sel ~typ:(returning (ptr st)) in
    assert_same_address ~ctx:"domain race" ~round:i p obj_addr
  in
  run_barrier_race ~rounds ~on_worker:(run_round ~is_worker:true)
    ~on_main:(run_round ~is_worker:false);
  (* Both domains must observe the exact same published selector after the race settles. *)
  for i = 0 to rounds - 1 do
    match (main_sels.(i), worker_sels.(i)) with
    | Some s1, Some s2 ->
        if s1 != s2 then
          failwith (Printf.sprintf "domain race produced distinct selectors on round %d" i)
    | _ -> failwith "missing selector result"
  done;
  let w_ref =
    words_per_call ~iters:rounds (fun i ->
        let p = ref_send_vo obj self_sel in
        assert_same_address ~ctx:"pre-bound baseline" ~round:i p obj_addr)
  in
  (* Measure the FIRST post-join lookup of each raced signature so a missed publication cannot be
     masked by subsequent cache hits on the same signature. *)
  let w_first_hit =
    words_per_call ~iters:rounds (fun i ->
        let p =
          Runtime.Objc.msg_send ~self:obj ~cmd:self_sel ~typ:(returning (ptr cold_structs.(i)))
        in
        assert_same_address ~ctx:"post-join hit" ~round:i p obj_addr)
  in
  (* Cold control: untouched signatures must pay full FFI construction on their first lookup. *)
  let w_cold_control =
    words_per_call ~iters:rounds (fun i ->
        let p =
          Runtime.Objc.msg_send ~self:obj ~cmd:self_sel ~typ:(returning (ptr untouched_structs.(i)))
        in
        assert_same_address ~ctx:"cold control" ~round:i p obj_addr)
  in
  ignore (Sys.opaque_identity obj);
  Printf.eprintf
    "domain first post-join hit words/call: %.2f, cold control: %.2f (pre-bound baseline: %.2f)\n%!"
    w_first_hit w_cold_control w_ref;
  if w_first_hit > w_ref +. max_overhead_words then
    failwith
      (Printf.sprintf
         "first post-join lookup missed cache (%.2f words/call vs baseline %.2f + %.2f)"
         w_first_hit w_ref max_overhead_words);
  if w_cold_control < w_ref +. min_rebuild_overhead_words then
    failwith
      (Printf.sprintf
         "cold control did not show expected rebuild cost (%.2f words/call vs baseline %.2f)"
         w_cold_control w_ref)
