(* OCaml 5-only domain-parallelism witness: race two domains on identical cold selectors and cold
   Ctypes.fn signatures to exercise concurrent cache slot reservation and publication, then verify
   every single raced signature hits the cache on its first post-join lookup. *)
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

let words_of_single_call f =
  let b0 = Gc.allocated_bytes () in
  f ();
  let b1 = Gc.allocated_bytes () in
  (b1 -. b0) /. bytes_per_word

let words_per_call ~iters f =
  drain_gc ();
  let b0 = Gc.allocated_bytes () in
  for i = 0 to iters - 1 do
    f i
  done;
  let b1 = Gc.allocated_bytes () in
  (b1 -. b0) /. bytes_per_word /. float_of_int iters

(* Two-domain round-by-round barrier that observes failure from either domain so a worker or main
   exception (including [Exit]) aborts immediately rather than deadlocking the peer. *)
let run_barrier_race ~rounds ~on_worker ~on_main =
  let exception Barrier_aborted in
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
            if Atomic.get aborted then raise Barrier_aborted;
            Atomic.incr ready;
            while (not (Atomic.get aborted)) && Atomic.get go <= i do
              Domain.cpu_relax ()
            done;
            if Atomic.get aborted then raise Barrier_aborted;
            on_worker i
          done
        with
        | Barrier_aborted -> ()
        | exn -> record_err exn)
  in
  (try
     for i = 0 to rounds - 1 do
       while (not (Atomic.get aborted)) && Atomic.get ready <= i do
         Domain.cpu_relax ()
       done;
       if Atomic.get aborted then raise Barrier_aborted;
       Atomic.set go (i + 1);
       on_main i
     done
   with
  | Barrier_aborted -> ()
  | exn -> record_err exn);
  Domain.join dom;
  match Atomic.get first_err with None -> () | Some exn -> raise exn

exception Injected_failure

(* Verify the barrier terminates promptly and propagates arbitrary exceptions (including [Exit])
   from either side. *)
let test_barrier_failure_propagation () =
  let check_propagates label expected_exn fn =
    let caught =
      try
        fn ();
        false
      with exn when exn = expected_exn -> true
    in
    if not caught then failwith (label ^ " was not propagated by barrier")
  in
  check_propagates "worker Injected_failure" Injected_failure (fun () ->
      run_barrier_race ~rounds:10
        ~on_worker:(fun i -> if i = 0 then raise Injected_failure)
        ~on_main:(fun _ -> ()));
  check_propagates "main Injected_failure" Injected_failure (fun () ->
      run_barrier_race ~rounds:10
        ~on_worker:(fun _ -> ())
        ~on_main:(fun i -> if i = 0 then raise Injected_failure));
  check_propagates "worker Exit" Exit (fun () ->
      run_barrier_race ~rounds:10
        ~on_worker:(fun i -> if i = 0 then raise Exit)
        ~on_main:(fun _ -> ()));
  check_propagates "main Exit" Exit (fun () ->
      run_barrier_race ~rounds:10
        ~on_worker:(fun _ -> ())
        ~on_main:(fun i -> if i = 0 then raise Exit))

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
  (* Check EVERY individual first post-join lookup so even a single missed publication fails its
     round immediately rather than being averaged away across 100 rounds. *)
  drain_gc ();
  let max_hit_words = ref 0.0 in
  for i = 0 to rounds - 1 do
    let st = cold_structs.(i) in
    let w =
      words_of_single_call (fun () ->
          let p = Runtime.Objc.msg_send ~self:obj ~cmd:self_sel ~typ:(returning (ptr st)) in
          assert_same_address ~ctx:"post-join hit" ~round:i p obj_addr)
    in
    if w > !max_hit_words then max_hit_words := w;
    if w > w_ref +. max_overhead_words then
      failwith
        (Printf.sprintf
           "round %d first post-join lookup missed cache (%.2f words vs baseline %.2f + %.2f)" i w
           w_ref max_overhead_words)
  done;
  (* Cold control: every single untouched signature must fail the hit bound and show the full FFI
     rebuild cost on its first lookup. *)
  drain_gc ();
  let min_cold_words = ref Float.infinity in
  for i = 0 to rounds - 1 do
    let st = untouched_structs.(i) in
    let w =
      words_of_single_call (fun () ->
          let p = Runtime.Objc.msg_send ~self:obj ~cmd:self_sel ~typ:(returning (ptr st)) in
          assert_same_address ~ctx:"cold control" ~round:i p obj_addr)
    in
    if w < !min_cold_words then min_cold_words := w;
    if w < w_ref +. min_rebuild_overhead_words then
      failwith
        (Printf.sprintf
           "cold control round %d did not show expected rebuild cost (%.2f words vs baseline %.2f)"
           i w w_ref)
  done;
  ignore (Sys.opaque_identity obj);
  Printf.eprintf
    "domain per-round first post-join max words: %.2f, cold control min words: %.2f (pre-bound \
     baseline: %.2f)\n\
     %!"
    !max_hit_words !min_cold_words w_ref
