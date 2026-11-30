(* OCaml 5-only domain-parallelism witness: race two domains on identical cold selectors and cold
   Ctypes.fn signatures to exercise concurrent cache slot reservation and publication, then verify
   the published entry hits the cache cleanly. *)
open Ctypes

let bytes_per_word = float_of_int (Sys.word_size / 8)
let max_overhead_words = 40.0

let ref_send_vo =
  Foreign.foreign "objc_msgSend"
    (Runtime.Objc.id @-> Runtime.Objc._SEL @-> returning Runtime.Objc.id)

let drain_gc () =
  Gc.full_major ();
  Gc.full_major ()

let words_per_call ~iters f =
  drain_gc ();
  let b0 = Gc.allocated_bytes () in
  for _ = 1 to iters do
    f ()
  done;
  let b1 = Gc.allocated_bytes () in
  (b1 -. b0) /. bytes_per_word /. float_of_int iters

let () =
  let obj = Runtime.new_object "NSObject" in
  let self_sel = Runtime.selector "self" in
  let rounds = 100 in
  let cold_structs =
    Array.init rounds (fun i ->
        let st : unit structure typ = structure (Printf.sprintf "Domain_cold_%d" i) in
        let _ = field st "x" ulong in
        seal st;
        st)
  in
  let ready = Atomic.make 0 in
  let go = Atomic.make 0 in
  let worker_sels = Array.make rounds None in
  let main_sels = Array.make rounds None in
  let worker_err = Atomic.make None in
  let run_round ~is_worker i =
    let sel_name = Printf.sprintf "ocamlMetalDomainColdSel_%d" i in
    let st = cold_structs.(i) in
    let sel = Runtime.selector sel_name in
    if is_worker then worker_sels.(i) <- Some sel else main_sels.(i) <- Some sel;
    let p = Runtime.Objc.msg_send ~self:obj ~cmd:self_sel ~typ:(returning (ptr st)) in
    if is_null p then failwith (Printf.sprintf "domain round %d returned null" i)
  in
  let dom =
    Domain.spawn (fun () ->
        try
          for i = 0 to rounds - 1 do
            Atomic.incr ready;
            while Atomic.get go <= i do
              Domain.cpu_relax ()
            done;
            run_round ~is_worker:true i
          done
        with exn -> ignore (Atomic.compare_and_set worker_err None (Some exn)))
  in
  for i = 0 to rounds - 1 do
    while Atomic.get ready <= i do
      Domain.cpu_relax ()
    done;
    Atomic.set go (i + 1);
    run_round ~is_worker:false i
  done;
  Domain.join dom;
  (match Atomic.get worker_err with None -> () | Some exn -> raise exn);
  (* Both domains must observe the exact same published selector after the race settles. *)
  for i = 0 to rounds - 1 do
    match (main_sels.(i), worker_sels.(i)) with
    | Some s1, Some s2 ->
        if s1 != s2 then
          failwith (Printf.sprintf "domain race produced distinct selectors on round %d" i)
    | _ -> failwith "missing selector result"
  done;
  (* Verify the concurrently published signature hits the cache on subsequent calls. *)
  let last_st = cold_structs.(rounds - 1) in
  let w_ref = words_per_call ~iters:1000 (fun () -> ignore (ref_send_vo obj self_sel)) in
  let w_hit =
    words_per_call ~iters:1000 (fun () ->
        let p = Runtime.Objc.msg_send ~self:obj ~cmd:self_sel ~typ:(returning (ptr last_st)) in
        if is_null p then failwith "post-race hit returned null")
  in
  ignore (Sys.opaque_identity obj);
  Printf.eprintf "domain-published signature words/call: %.2f (pre-bound baseline: %.2f)\n%!" w_hit
    w_ref;
  if w_hit > w_ref +. max_overhead_words then
    failwith
      (Printf.sprintf
         "domain-published signature did not hit cache (%.2f words/call vs baseline %.2f + %.2f)"
         w_hit w_ref max_overhead_words)
