open Ctypes

let bytes_per_word = float_of_int (Sys.word_size / 8)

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

let failures = ref []
let check cond msg = if not cond then failures := msg :: !failures

let assert_no_failures () =
  match List.rev !failures with
  | [] -> ()
  | msgs -> failwith (String.concat "\n" msgs)

(* Rebuilding a ctypes Foreign.foreign binding allocates ~250-340 extra words (two libffi callspecs
   plus closures) per call above a pre-bound Foreign.foreign baseline. Comparing against a pre-bound
   reference binding keeps the assertion independent of OCaml / ctypes per-call marshaling sizes. *)
let max_overhead_words = 40.0
let min_rebuild_overhead_words = 150.0
let max_words_per_selector = 4.0

let ref_send_void =
  Foreign.foreign "objc_msgSend" (Runtime.Objc.id @-> Runtime.Objc._SEL @-> returning void)

let ref_send_vo =
  Foreign.foreign "objc_msgSend"
    (Runtime.Objc.id @-> Runtime.Objc._SEL @-> returning Runtime.Objc.id)

let ref_send_ulong =
  Foreign.foreign "objc_msgSend" (Runtime.Objc.id @-> Runtime.Objc._SEL @-> returning ulong)

let ref_send_id_bool =
  Foreign.foreign "objc_msgSend"
    (Runtime.Objc.id @-> Runtime.Objc._SEL @-> Runtime.Objc.id @-> returning bool)

let ref_send_ulong_suspended =
  Foreign.foreign ~release_runtime_lock:true "objc_msgSend"
    (Runtime.Objc.id @-> Runtime.Objc._SEL @-> returning ulong)

let ref_send_super_vo =
  Foreign.foreign "objc_msgSendSuper"
    (ptr Runtime.Objc.Objc_super.t @-> Runtime.Objc._SEL @-> returning Runtime.Objc.id)

(* Create an owned NSString via alloc + initWithUTF8String: so the OCaml gc_autorelease finaliser
   owns the single +1 retain count even for heap-backed strings on worker threads. *)
let make_owned_nsstring s =
  let raw = Runtime.alloc_object "NSString" in
  Runtime.Objc.msg_send ~self:raw
    ~cmd:(Runtime.selector "initWithUTF8String:")
    ~typ:(string @-> returning Runtime.Objc.id)
    s
  |> Runtime.gc_autorelease

let test_selector_memoization () =
  let s1 = Runtime.selector "release" in
  let s2 = Runtime.selector "release" in
  check (s1 == s2) "Runtime.selector did not return the same cached selector";
  let w =
    words_per_call ~iters:2000 (fun () -> ignore (Sys.opaque_identity (Runtime.selector "release")))
  in
  Printf.eprintf "selector words/call: %.2f\n%!" w;
  check (w <= max_words_per_selector)
    (Printf.sprintf "Runtime.selector allocated %.2f words/call (limit %.2f)" w
       max_words_per_selector)

let test_retain_release_alloc () =
  let obj = Runtime.alloc_object "NSObject" |> Runtime.init in
  let sel_retain = Runtime.selector "retain" in
  let sel_release = Runtime.selector "release" in
  ignore (Runtime.retain obj);
  Runtime.release obj;
  let w_ref =
    words_per_call ~iters:2000 (fun () ->
        ignore (ref_send_vo obj sel_retain);
        ref_send_void obj sel_release)
  in
  let w =
    words_per_call ~iters:2000 (fun () ->
        ignore (Runtime.retain obj);
        Runtime.release obj)
  in
  Runtime.release obj;
  Printf.eprintf "retain+release words/pair: %.2f (pre-bound baseline: %.2f)\n%!" w w_ref;
  check (w <= w_ref +. max_overhead_words)
    (Printf.sprintf "retain+release allocated %.2f words/pair (baseline %.2f + %.2f)" w w_ref
       max_overhead_words)

let test_finaliser_release_alloc () =
  (* Warm up NSObject alloc/init/release bindings. *)
  ignore (Sys.opaque_identity (Runtime.new_object "NSObject"));
  drain_gc ();
  let obj = Runtime.alloc_object "NSObject" |> Runtime.init in
  let sel_retain = Runtime.selector "retain" in
  let sel_release = Runtime.selector "release" in
  let w_ref =
    words_per_call ~iters:2000 (fun () ->
        ignore (ref_send_vo obj sel_retain);
        ref_send_void obj sel_release)
    -. words_per_call ~iters:2000 (fun () -> ignore (ref_send_vo obj sel_retain))
  in
  for _ = 1 to 2000 do
    ref_send_void obj sel_release
  done;
  ref_send_void obj sel_release;
  let n = 1000 in
  let finalised = ref 0 in
  (* Keep all [n] fixtures strongly reachable until measurement begins so none can be collected
     early during allocation. *)
  let live =
    ref
      (Array.init n (fun _ ->
           let o = Runtime.new_object "NSObject" in
           Gc.finalise (fun _ -> incr finalised) o;
           o))
  in
  drain_gc ();
  let before_count = !finalised in
  check (before_count = 0)
    (Printf.sprintf "expected 0 finalised NSObjects before drop, got %d" before_count);
  let b0 = Gc.allocated_bytes () in
  ignore (Sys.opaque_identity !live);
  live := [||];
  drain_gc ();
  let b1 = Gc.allocated_bytes () in
  let count = !finalised in
  check (count = n) (Printf.sprintf "expected %d finalised NSObjects, got %d" n count);
  let w = (b1 -. b0) /. bytes_per_word /. float_of_int n in
  Printf.eprintf "gc_autorelease finaliser words/object: %.2f (pre-bound baseline: %.2f)\n%!" w
    w_ref;
  check (w <= w_ref +. max_overhead_words)
    (Printf.sprintf "release finaliser allocated %.2f words/object (baseline %.2f + %.2f)" w w_ref
       max_overhead_words)

let test_msg_send_alloc () =
  let s = make_owned_nsstring "hello" in
  let len_sel = Runtime.selector "length" in
  let eq_sel = Runtime.selector "isEqualToString:" in
  (* Warm up *)
  let _ = Runtime.Objc.msg_send ~self:s ~cmd:len_sel ~typ:(returning ulong) in
  let _ = Runtime.Objc.msg_send ~self:s ~cmd:eq_sel ~typ:(Runtime.Objc.id @-> returning bool) s in
  let _ = Runtime.Objc.msg_send_suspended ~self:s ~cmd:len_sel ~typ:(returning ulong) in
  let w_ref_len =
    words_per_call ~iters:2000 (fun () ->
        let n = ref_send_ulong s len_sel in
        check (Unsigned.ULong.to_int n = 5) "unexpected ref NSString length")
  in
  let w_len =
    words_per_call ~iters:2000 (fun () ->
        let n = Runtime.Objc.msg_send ~self:s ~cmd:len_sel ~typ:(returning ulong) in
        check (Unsigned.ULong.to_int n = 5) "unexpected NSString length")
  in
  let w_ref_eq =
    words_per_call ~iters:2000 (fun () ->
        let ok = ref_send_id_bool s eq_sel s in
        check ok "expected ref NSString isEqualToString: self to be true")
  in
  let w_eq =
    words_per_call ~iters:2000 (fun () ->
        let ok =
          Runtime.Objc.msg_send ~self:s ~cmd:eq_sel ~typ:(Runtime.Objc.id @-> returning bool) s
        in
        check ok "expected NSString isEqualToString: self to be true")
  in
  let w_ref_susp =
    words_per_call ~iters:2000 (fun () ->
        let n = ref_send_ulong_suspended s len_sel in
        check (Unsigned.ULong.to_int n = 5) "unexpected ref suspended NSString length")
  in
  let w_susp =
    words_per_call ~iters:2000 (fun () ->
        let n = Runtime.Objc.msg_send_suspended ~self:s ~cmd:len_sel ~typ:(returning ulong) in
        check (Unsigned.ULong.to_int n = 5) "unexpected suspended NSString length")
  in
  ignore (Sys.opaque_identity s);
  Printf.eprintf "msg_send(length) words/call: %.2f (pre-bound baseline: %.2f)\n%!" w_len w_ref_len;
  Printf.eprintf "msg_send(isEqualToString:) words/call: %.2f (pre-bound baseline: %.2f)\n%!" w_eq
    w_ref_eq;
  Printf.eprintf "msg_send_suspended(length) words/call: %.2f (pre-bound baseline: %.2f)\n%!" w_susp
    w_ref_susp;
  check (w_len <= w_ref_len +. max_overhead_words)
    (Printf.sprintf "msg_send(length) allocated %.2f words/call (baseline %.2f + %.2f)" w_len
       w_ref_len max_overhead_words);
  check (w_eq <= w_ref_eq +. max_overhead_words)
    (Printf.sprintf "msg_send(isEqualToString:) allocated %.2f words/call (baseline %.2f + %.2f)"
       w_eq w_ref_eq max_overhead_words);
  check (w_susp <= w_ref_susp +. max_overhead_words)
    (Printf.sprintf "msg_send_suspended(length) allocated %.2f words/call (baseline %.2f + %.2f)"
       w_susp w_ref_susp max_overhead_words)

let test_msg_send_super_and_stret () =
  let s = make_owned_nsstring "hello" in
  let self_sel = Runtime.selector "self" in
  let len_sel = Runtime.selector "length" in
  (* Warm up *)
  let _ = Runtime.Objc.msg_send_super ~self:s ~cmd:self_sel ~typ:(returning Runtime.Objc.id) in
  let _ =
    Runtime.Objc.msg_send_stret ~self:s ~cmd:len_sel ~typ:(returning ulong) ~return_type:ulong
  in
  let w_ref_super =
    words_per_call ~iters:1000 (fun () ->
        let sup = Runtime.Objc.Objc_super.make s in
        let r = ref_send_super_vo sup self_sel in
        check (ptr_compare r s = 0) "ref msg_send_super self mismatch")
  in
  let w_super =
    words_per_call ~iters:1000 (fun () ->
        let r =
          Runtime.Objc.msg_send_super ~self:s ~cmd:self_sel ~typ:(returning Runtime.Objc.id)
        in
        check (ptr_compare r s = 0) "msg_send_super self mismatch")
  in
  let w_stret =
    words_per_call ~iters:1000 (fun () ->
        let n =
          Runtime.Objc.msg_send_stret ~self:s ~cmd:len_sel ~typ:(returning ulong) ~return_type:ulong
        in
        check (Unsigned.ULong.to_int n = 5) "msg_send_stret length mismatch")
  in
  let w_ref_len =
    words_per_call ~iters:1000 (fun () ->
        let n = ref_send_ulong s len_sel in
        check (Unsigned.ULong.to_int n = 5) "ref length mismatch")
  in
  ignore (Sys.opaque_identity s);
  Printf.eprintf "msg_send_super(self) words/call: %.2f (pre-bound baseline: %.2f)\n%!" w_super
    w_ref_super;
  Printf.eprintf "msg_send_stret(length) words/call: %.2f (pre-bound baseline: %.2f)\n%!" w_stret
    w_ref_len;
  check (w_super <= w_ref_super +. max_overhead_words)
    (Printf.sprintf "msg_send_super allocated %.2f words/call (baseline %.2f + %.2f)" w_super
       w_ref_super max_overhead_words);
  check (w_stret <= w_ref_len +. max_overhead_words)
    (Printf.sprintf "msg_send_stret allocated %.2f words/call (baseline %.2f + %.2f)" w_stret
       w_ref_len max_overhead_words)

let test_same_selector_different_signatures () =
  let s = make_owned_nsstring "hello" in
  let utf8_sel = Runtime.selector "UTF8String" in
  for _ = 1 to 50 do
    let as_str = Runtime.Objc.msg_send ~self:s ~cmd:utf8_sel ~typ:(returning string) in
    check (String.equal as_str "hello") ("expected \"hello\", got " ^ as_str);
    let as_ptr = Runtime.Objc.msg_send ~self:s ~cmd:utf8_sel ~typ:(returning (ptr char)) in
    let from_ptr = string_from_ptr as_ptr ~length:5 in
    check (String.equal from_ptr "hello") ("expected \"hello\" from ptr, got " ^ from_ptr)
  done;
  ignore (Sys.opaque_identity s)

let test_distinct_views_and_reclamation () =
  let s = make_owned_nsstring "hello" in
  let len_sel = Runtime.selector "length" in
  let plus_100 =
    view
      ~read:(fun u -> Unsigned.ULong.to_int u + 100)
      ~write:(fun i -> Unsigned.ULong.of_int (i - 100))
      ulong
  in
  let plus_200 =
    view
      ~read:(fun u -> Unsigned.ULong.to_int u + 200)
      ~write:(fun i -> Unsigned.ULong.of_int (i - 200))
      ulong
  in
  for _ = 1 to 50 do
    let raw = Runtime.Objc.msg_send ~self:s ~cmd:len_sel ~typ:(returning ulong) in
    let v1 = Runtime.Objc.msg_send ~self:s ~cmd:len_sel ~typ:(returning plus_100) in
    let v2 = Runtime.Objc.msg_send ~self:s ~cmd:len_sel ~typ:(returning plus_200) in
    check (Unsigned.ULong.to_int raw = 5) "raw ulong mismatch";
    check (v1 = 105) (Printf.sprintf "view plus_100 returned %d" v1);
    check (v2 = 205) (Printf.sprintf "view plus_200 returned %d" v2)
  done;
  (* A caller-defined view closing over a caller resource must not be pinned by the global cache. *)
  let reclaimed = ref false in
  let invoke_with_ephemeral_view () =
    let resource = Bytes.make 64 'x' in
    Gc.finalise (fun _ -> reclaimed := true) resource;
    let v =
      view
        ~read:(fun u -> Unsigned.ULong.to_int u + Bytes.length resource)
        ~write:(fun i -> Unsigned.ULong.of_int (i - Bytes.length resource))
        ulong
    in
    let res = Runtime.Objc.msg_send ~self:s ~cmd:len_sel ~typ:(returning v) in
    check (res = 69) (Printf.sprintf "ephemeral view returned %d" res)
  in
  invoke_with_ephemeral_view ();
  drain_gc ();
  check !reclaimed "caller-defined Ctypes.view resource was retained by the global cache";
  ignore (Sys.opaque_identity s)

let test_concurrent_threads () =
  let n_threads = 4 in
  let iters = 400 in
  let errors = Atomic.make None in
  let record_err exn = ignore (Atomic.compare_and_set errors None (Some exn)) in
  let tcheck cond msg = if not cond then failwith msg in
  let threads =
    Array.init n_threads (fun tid ->
        Thread.create
          (fun () ->
            try
              (* Long enough (> 15 bytes) to force heap-backed NSString allocation on arm64. *)
              let text = Printf.sprintf "worker-owned-heap-string-%02d" tid in
              let s = make_owned_nsstring text in
              let expected_len = String.length text in
              let len_sel = Runtime.selector "length" in
              let utf8_sel = Runtime.selector "UTF8String" in
              for i = 1 to iters do
                let n = Runtime.Objc.msg_send ~self:s ~cmd:len_sel ~typ:(returning ulong) in
                tcheck (Unsigned.ULong.to_int n = expected_len) "concurrent length mismatch";
                let n2 =
                  Runtime.Objc.msg_send_suspended ~self:s ~cmd:len_sel ~typ:(returning ulong)
                in
                tcheck (Unsigned.ULong.to_int n2 = expected_len)
                  "concurrent suspended length mismatch";
                let str = Runtime.Objc.msg_send ~self:s ~cmd:utf8_sel ~typ:(returning string) in
                tcheck (String.equal str text) "concurrent UTF8String mismatch";
                if i mod 20 = 0 then (
                  let tmp = Runtime.new_object "NSObject" in
                  ignore (Sys.opaque_identity tmp);
                  Gc.minor ())
              done;
              ignore (Sys.opaque_identity s)
            with exn -> record_err exn)
          ())
  in
  Array.iter Thread.join threads;
  drain_gc ();
  match Atomic.get errors with
  | None -> ()
  | Some exn -> raise exn

let test_bounded_cache_capacity () =
  let s = make_owned_nsstring "hello" in
  let self_sel = Runtime.selector "self" in
  let len_sel = Runtime.selector "length" in
  (* Saturate the 1024-entry msg_send cache with distinct cacheable pointer-to-struct signatures. *)
  let make_distinct_ret i =
    let st : unit structure typ = structure (Printf.sprintf "Memo_cap_%d" i) in
    returning (ptr st)
  in
  for i = 1 to 1080 do
    let typ = make_distinct_ret i in
    let p = Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ in
    check (not (is_null p)) "unexpected null from saturated msg_send"
  done;
  (* Previously cached hot signatures must still hit the cache after saturation. *)
  let w_ref =
    words_per_call ~iters:1000 (fun () ->
        let n = ref_send_ulong s len_sel in
        check (Unsigned.ULong.to_int n = 5) "post-saturation ref length mismatch")
  in
  let w_after =
    words_per_call ~iters:1000 (fun () ->
        let n = Runtime.Objc.msg_send ~self:s ~cmd:len_sel ~typ:(returning ulong) in
        check (Unsigned.ULong.to_int n = 5) "post-saturation length mismatch")
  in
  check (w_after <= w_ref +. max_overhead_words)
    (Printf.sprintf "post-saturation msg_send(length) allocated %.2f words/call (baseline %.2f + %.2f)"
       w_after w_ref max_overhead_words);
  (* A signature created past the capacity limit must NOT be cached (enforcing the bound). *)
  let overflow_typ = make_distinct_ret 1099 in
  ignore (Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:overflow_typ);
  let w_overflow =
    words_per_call ~iters:200 (fun () ->
        let p = Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:overflow_typ in
        check (not (is_null p)) "overflow msg_send returned null")
  in
  ignore (Sys.opaque_identity s);
  Printf.eprintf "post-saturation overflow words/call: %.2f (pre-bound baseline: %.2f)\n%!"
    w_overflow w_ref;
  check (w_overflow >= w_ref +. min_rebuild_overhead_words)
    (Printf.sprintf
       "overflow signature appeared cached (%.2f words/call vs baseline %.2f); capacity bound not enforced"
       w_overflow w_ref)

let () =
  test_selector_memoization ();
  test_retain_release_alloc ();
  test_finaliser_release_alloc ();
  test_msg_send_alloc ();
  test_msg_send_super_and_stret ();
  test_same_selector_different_signatures ();
  test_distinct_views_and_reclamation ();
  test_concurrent_threads ();
  test_bounded_cache_capacity ();
  assert_no_failures ()
