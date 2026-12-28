open Ctypes

let bytes_per_word = float_of_int (Sys.word_size / 8)

let drain_gc () =
  Gc.full_major ();
  Gc.full_major ()

let words_per_call ?(drain_finalisers = false) ~iters f =
  drain_gc ();
  let b0 = Gc.allocated_bytes () in
  for _ = 1 to iters do
    f ()
  done;
  if drain_finalisers then drain_gc ();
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

let check_alloc name measured baseline =
  Printf.eprintf "%s words/call: %.2f (pre-bound baseline: %.2f)\n%!" name measured baseline;
  check (measured <= baseline +. max_overhead_words)
    (Printf.sprintf "%s allocated %.2f words/call (baseline %.2f + %.2f)" name measured baseline
       max_overhead_words)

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

let ref_get_ivar =
  Foreign.foreign "object_getIvar"
    (Runtime.Objc.id @-> Runtime.Objc._Ivar @-> returning Runtime.Objc.id)

let ref_set_ivar =
  Foreign.foreign "object_setIvar"
    (Runtime.Objc.id @-> Runtime.Objc._Ivar @-> Runtime.Objc.id @-> returning void)

let ref_set_instance_variable =
  Foreign.foreign "object_setInstanceVariable"
    (Runtime.Objc.id @-> string @-> ptr void @-> returning Runtime.Objc._Ivar)

let ref_add_ivar =
  Foreign.foreign "class_addIvar"
    (Runtime.Objc._Class @-> string @-> size_t @-> uint8_t @-> Runtime.Objc._Enc @-> returning bool)

let ref_allocate_class =
  Foreign.foreign "objc_allocateClassPair"
    (Runtime.Objc._Class @-> string @-> size_t @-> returning Runtime.Objc._Class)

let ref_malloc_size = Foreign.foreign "malloc_size" (ptr void @-> returning size_t)

let ref_create_system_default =
  Foreign.foreign "MTLCreateSystemDefaultDevice" (void @-> returning Runtime.Objc.id)

let ref_copy_all_devices = Foreign.foreign "MTLCopyAllDevices" (void @-> returning Runtime.Objc.id)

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

(* Verify via an Objective-C subclass overriding -dealloc that gc_autorelease genuinely invokes the
   native release path when OCaml objects are collected (so removing Gc.finalise release would fail
   this test loudly rather than passing vacuously). *)
let test_native_dealloc_finaliser () =
  let dealloc_count = ref 0 in
  let sel_dealloc = Runtime.selector "dealloc" in
  let cls_name = "OcamlMetalTestDeallocCounter" in
  let _cls =
    Runtime.Class.define cls_name
      ~methods:
        [
          Runtime.Method.define ~cmd:sel_dealloc ~args:Runtime.Objc_type.noargs
            ~return:Runtime.Objc_type.void (fun self _cmd ->
              incr dealloc_count;
              Runtime.Objc.msg_send_super ~self ~cmd:sel_dealloc ~typ:(returning void));
        ]
  in
  let k = 50 in
  let live = ref (Array.init k (fun _ -> Runtime.new_object cls_name)) in
  drain_gc ();
  let before_count = !dealloc_count in
  check (before_count = 0)
    (Printf.sprintf "expected 0 native -dealloc calls while live, got %d" before_count);
  ignore (Sys.opaque_identity !live);
  live := [||];
  drain_gc ();
  let after_count = !dealloc_count in
  Printf.eprintf "native -dealloc calls observed: %d / %d\n%!" after_count k;
  check (after_count = k)
    (Printf.sprintf "expected %d native -dealloc calls after drop, got %d" k after_count)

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
  check (w >= 0.5 *. w_ref)
    (Printf.sprintf
       "release finaliser allocated only %.2f words/object (expected >= %.2f; did release run?)"
       w (0.5 *. w_ref));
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
  let self_sel = Runtime.selector "self" in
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
  (* 1. Direct caller-defined view closing over a caller resource must be reclaimed. *)
  let reclaimed_direct = ref false in
  let invoke_with_ephemeral_view () =
    let resource = Bytes.make 64 'x' in
    Gc.finalise (fun _ -> reclaimed_direct := true) resource;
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
  check !reclaimed_direct "caller-defined Ctypes.view resource was retained by the global cache";
  (* 2. Sealed struct containing a caller-defined view field reached via [ptr st]. *)
  let reclaimed_sealed_struct = ref false in
  let invoke_with_sealed_struct_view () =
    let resource = Bytes.make 64 'y' in
    Gc.finalise (fun _ -> reclaimed_sealed_struct := true) resource;
    let v =
      view
        ~read:(fun u -> Unsigned.ULong.to_int u + Bytes.length resource)
        ~write:(fun i -> Unsigned.ULong.of_int (i - Bytes.length resource))
        ulong
    in
    let st : unit structure typ = structure "Ephemeral_sealed_struct" in
    let _ = field st "v" v in
    seal st;
    let p = Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr st)) in
    check (not (is_null p)) "sealed struct view ptr returned null"
  in
  invoke_with_sealed_struct_view ();
  drain_gc ();
  check !reclaimed_sealed_struct
    "caller-defined Ctypes.view inside sealed struct field was retained by the global cache";
  (* 3. Unsealed struct (later mutated to hold a view) reached via [ptr st]. *)
  let reclaimed_unsealed_struct = ref false in
  let invoke_with_unsealed_struct_view () =
    let resource = Bytes.make 64 'z' in
    Gc.finalise (fun _ -> reclaimed_unsealed_struct := true) resource;
    let st : unit structure typ = structure "Ephemeral_unsealed_struct" in
    let p = Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr st)) in
    check (not (is_null p)) "unsealed struct ptr returned null";
    let v =
      view
        ~read:(fun u -> Unsigned.ULong.to_int u + Bytes.length resource)
        ~write:(fun i -> Unsigned.ULong.of_int (i - Bytes.length resource))
        ulong
    in
    let _ = field st "v" v in
    seal st
  in
  invoke_with_unsealed_struct_view ();
  drain_gc ();
  check !reclaimed_unsealed_struct
    "unsealed struct descriptor was retained by the global cache and pinned a later view field";
  (* 4. Sealed union containing a caller-defined view field reached via [ptr u]. *)
  let reclaimed_union = ref false in
  let invoke_with_union_view () =
    let resource = Bytes.make 64 'u' in
    Gc.finalise (fun _ -> reclaimed_union := true) resource;
    let v =
      view
        ~read:(fun u -> Unsigned.ULong.to_int u + Bytes.length resource)
        ~write:(fun i -> Unsigned.ULong.of_int (i - Bytes.length resource))
        ulong
    in
    let u : unit union typ = union "Ephemeral_union" in
    let _ = field u "v" v in
    seal u;
    let p = Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr u)) in
    check (not (is_null p)) "union view ptr returned null"
  in
  invoke_with_union_view ();
  drain_gc ();
  check !reclaimed_union
    "caller-defined Ctypes.view inside union field was retained by the global cache";
  (* 5. Self-referential sealed struct (cycle detection in field inspection) terminates and caches. *)
  let cyclic : unit structure typ = structure "Cyclic_cacheable_node" in
  let _ = field cyclic "next" (ptr cyclic) in
  let _ = field cyclic "value" ulong in
  seal cyclic;
  ignore (Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr cyclic)));
  let w_ref =
    words_per_call ~iters:500 (fun () -> ignore (ref_send_vo s self_sel))
  in
  let w_cyclic =
    words_per_call ~iters:500 (fun () ->
        let p = Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr cyclic)) in
        check (not (is_null p)) "cyclic struct ptr returned null")
  in
  check (w_cyclic <= w_ref +. max_overhead_words)
    (Printf.sprintf "cyclic sealed struct allocated %.2f words/call (baseline %.2f + %.2f)"
       w_cyclic w_ref max_overhead_words);
  (* 6. Deep shared-child diamond DAG (25 levels, 2^25 paths) must expand each descriptor at most
     once, cache cleanly when leaf is cacheable, and still reject + reclaim when leaf holds a
     custom view. *)
  let build_diamond_dag ~prefix ~depth leaf_typ =
    let rec loop level child =
      if level = 0 then child
      else
        let st : unit structure typ = structure (Printf.sprintf "%s_%d" prefix level) in
        let _ = field st "left" (ptr child) in
        let _ = field st "right" (ptr child) in
        seal st;
        loop (level - 1) st
    in
    let leaf : unit structure typ = structure (prefix ^ "_leaf") in
    let _ = field leaf "v" leaf_typ in
    seal leaf;
    loop depth leaf
  in
  let dag_cacheable = build_diamond_dag ~prefix:"Diamond_ok" ~depth:25 ulong in
  ignore (Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr dag_cacheable)));
  let w_dag =
    words_per_call ~iters:500 (fun () ->
        let p = Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr dag_cacheable)) in
        check (not (is_null p)) "diamond DAG struct ptr returned null")
  in
  check (w_dag <= w_ref +. max_overhead_words)
    (Printf.sprintf "diamond DAG struct allocated %.2f words/call (baseline %.2f + %.2f)" w_dag
       w_ref max_overhead_words);
  let reclaimed_dag = ref false in
  let invoke_with_diamond_view () =
    let resource = Bytes.make 64 'd' in
    Gc.finalise (fun _ -> reclaimed_dag := true) resource;
    let v =
      view
        ~read:(fun u -> Unsigned.ULong.to_int u + Bytes.length resource)
        ~write:(fun i -> Unsigned.ULong.of_int (i - Bytes.length resource))
        ulong
    in
    let dag_view = build_diamond_dag ~prefix:"Diamond_view" ~depth:25 v in
    let p = Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr dag_view)) in
    check (not (is_null p)) "diamond view DAG ptr returned null"
  in
  invoke_with_diamond_view ();
  drain_gc ();
  check !reclaimed_dag
    "caller-defined Ctypes.view at leaf of shared-child diamond DAG was retained by the cache";
  ignore (Sys.opaque_identity s)

let test_concurrent_threads () =
  let n_threads = 4 in
  let iters = 400 in
  let errors = Atomic.make None in
  let record_err exn = ignore (Atomic.compare_and_set errors None (Some exn)) in
  let tcheck cond msg = if not cond then failwith msg in
  let cold_st : unit structure typ = structure "Thread_cold_struct" in
  let _ = field cold_st "x" ulong in
  seal cold_st;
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
              let self_sel = Runtime.selector "self" in
              (* Also exercise cold selector registration from worker threads. *)
              let cold_sel_name = Printf.sprintf "ocamlMetalColdThreadSel_%d" tid in
              let cold_sel_1 = Runtime.selector cold_sel_name in
              let cold_sel_2 = Runtime.selector cold_sel_name in
              tcheck (cold_sel_1 == cold_sel_2) "cold thread selector not memoized";
              for i = 1 to iters do
                let p =
                  Runtime.Objc.msg_send ~self:s ~cmd:self_sel ~typ:(returning (ptr cold_st))
                in
                tcheck (not (is_null p)) "concurrent cold struct ptr returned null";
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
  (* Saturate the 1024-entry msg_send cache with distinct cacheable sealed pointer-to-struct
     signatures. *)
  let make_distinct_ret i =
    let st : unit structure typ = structure (Printf.sprintf "Memo_cap_%d" i) in
    let _ = field st "x" ulong in
    seal st;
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

let test_prebound_runtime_helpers () =
  let superclass = Runtime.Objc.get_class "NSObject" in
  let cls_name = "OcamlMetalTestPrebindIvar" in
  let cls = Runtime.Objc.allocate_class ~superclass cls_name in
  if is_null cls then failwith "Objc.allocate_class returned null for fresh class";
  let base_cls_sz = Unsigned.Size_t.to_int (ref_malloc_size (to_voidp cls)) in
  let id_size = Unsigned.Size_t.of_int (sizeof Runtime.Objc.id) in
  let id_enc = Runtime.Objc_type.encode_value Runtime.Objc_type.id in
  let ivar_name = "test_obj_ivar" in
  check
    (Runtime.Class.add_ivar ~self:cls ~name:ivar_name ~size:id_size ~enc:id_enc)
    "Class.add_ivar failed for fresh ivar";
  check
    (not (Runtime.Class.add_ivar ~self:cls ~name:ivar_name ~size:id_size ~enc:id_enc))
    "Class.add_ivar unexpectedly succeeded for duplicate ivar";
  Runtime.Objc.register_class cls;
  let extra_bytes_n = 512 in
  let extra_bytes = Unsigned.Size_t.of_int extra_bytes_n in
  let zero_bytes = Unsigned.Size_t.of_int 0 in
  let extra_cls =
    Runtime.Objc.allocate_class ~extra_bytes ~superclass "OcamlMetalTestPrebindExtraBytes"
  in
  if is_null extra_cls then
    failwith "Objc.allocate_class ~extra_bytes returned null for fresh class";
  let extra_cls_sz = Unsigned.Size_t.to_int (ref_malloc_size (to_voidp extra_cls)) in
  Runtime.Objc.register_class extra_cls;
  let ref_cls_0 = ref_allocate_class superclass "OcamlMetalTestPrebindRefBase" zero_bytes in
  if is_null ref_cls_0 then failwith "ref objc_allocateClassPair(0) returned null";
  let ref_cls_0_sz = Unsigned.Size_t.to_int (ref_malloc_size (to_voidp ref_cls_0)) in
  Runtime.Objc.register_class ref_cls_0;
  let ref_cls_extra = ref_allocate_class superclass "OcamlMetalTestPrebindRefExtra" extra_bytes in
  if is_null ref_cls_extra then failwith "ref objc_allocateClassPair(extra) returned null";
  let ref_cls_extra_sz = Unsigned.Size_t.to_int (ref_malloc_size (to_voidp ref_cls_extra)) in
  Runtime.Objc.register_class ref_cls_extra;
  Printf.eprintf "allocate_class malloc_size: default=%d (ref %d), extra_bytes(%d)=%d (ref %d)\n%!"
    base_cls_sz ref_cls_0_sz extra_bytes_n extra_cls_sz ref_cls_extra_sz;
  if ref_cls_0_sz <> ref_cls_extra_sz then (
    check (base_cls_sz = ref_cls_0_sz)
      (Printf.sprintf "Objc.allocate_class default malloc_size=%d differed from ref %d" base_cls_sz
         ref_cls_0_sz);
    check (extra_cls_sz = ref_cls_extra_sz)
      (Printf.sprintf "Objc.allocate_class ~extra_bytes:%d malloc_size=%d differed from ref %d"
         extra_bytes_n extra_cls_sz ref_cls_extra_sz));
  let inst = Runtime.new_object cls_name in
  let ivar = Runtime.Class.get_instance_variable cls ivar_name in
  if is_null ivar then failwith "Class.get_instance_variable returned null for registered ivar";
  check
    (is_null (Runtime.Object.get_ivar ~self:inst ~ivar))
    "freshly allocated instance ivar was not nil";
  let v1 = Runtime.new_object "NSObject" in
  let v2 = Runtime.new_object "NSObject" in
  let v1_voidp = to_voidp v1 in
  Runtime.Object.set_ivar ~self:inst ~ivar v1;
  check
    (ptr_compare (Runtime.Object.get_ivar ~self:inst ~ivar) v1 = 0)
    "Object.get_ivar did not return v1 after Object.set_ivar";
  Runtime.Object.set_ivar ~self:inst ~ivar v2;
  check
    (ptr_compare (Runtime.Object.get_ivar ~self:inst ~ivar) v2 = 0)
    "Object.get_ivar did not return v2 after Object.set_ivar";
  let ret_ivar = Runtime.Object.set_instance_variable ~self:inst ~name:ivar_name ~value:v1_voidp in
  check (ptr_compare ret_ivar ivar = 0) "Object.set_instance_variable returned wrong Ivar";
  check
    (ptr_compare (Runtime.Object.get_ivar ~self:inst ~ivar) v1 = 0)
    "Object.get_ivar did not return v1 after Object.set_instance_variable";
  let w_ref_get_ivar =
    words_per_call ~iters:2000 (fun () ->
        let got = ref_get_ivar inst ivar in
        check (ptr_compare got v1 = 0) "ref object_getIvar mismatch")
  in
  let w_get_ivar =
    words_per_call ~iters:2000 (fun () ->
        let got = Runtime.Object.get_ivar ~self:inst ~ivar in
        check (ptr_compare got v1 = 0) "Object.get_ivar loop mismatch")
  in
  let w_ref_set_ivar = words_per_call ~iters:2000 (fun () -> ref_set_ivar inst ivar v1) in
  let w_set_ivar =
    words_per_call ~iters:2000 (fun () -> Runtime.Object.set_ivar ~self:inst ~ivar v1)
  in
  let w_ref_siv =
    words_per_call ~iters:2000 (fun () ->
        let r = ref_set_instance_variable inst ivar_name v1_voidp in
        check (ptr_compare r ivar = 0) "ref object_setInstanceVariable mismatch")
  in
  let w_siv =
    words_per_call ~iters:2000 (fun () ->
        let r = Runtime.Object.set_instance_variable ~self:inst ~name:ivar_name ~value:v1_voidp in
        check (ptr_compare r ivar = 0) "Object.set_instance_variable loop mismatch")
  in
  let align = Unsigned.UInt8.of_int 3 in
  let w_ref_add_ivar =
    words_per_call ~iters:2000 (fun () ->
        check
          (not (ref_add_ivar cls "late_ivar" id_size align id_enc))
          "ref class_addIvar succeeded on registered class")
  in
  let w_add_ivar =
    words_per_call ~iters:2000 (fun () ->
        check
          (not (Runtime.Class.add_ivar ~self:cls ~name:"late_ivar" ~size:id_size ~enc:id_enc))
          "Class.add_ivar succeeded on registered class")
  in
  let w_ref_alloc_cls =
    words_per_call ~iters:2000 (fun () ->
        check
          (is_null (ref_allocate_class superclass "NSObject" zero_bytes))
          "ref objc_allocateClassPair succeeded for existing class NSObject")
  in
  let w_alloc_cls =
    words_per_call ~iters:2000 (fun () ->
        check
          (is_null (Runtime.Objc.allocate_class ~superclass "NSObject"))
          "Objc.allocate_class succeeded for existing class NSObject")
  in
  Runtime.Object.set_ivar ~self:inst ~ivar (from_voidp Runtime.Objc.objc_object null);
  ignore (Sys.opaque_identity (inst, v1, v2));
  check_alloc "Object.get_ivar" w_get_ivar w_ref_get_ivar;
  check_alloc "Object.set_ivar" w_set_ivar w_ref_set_ivar;
  check_alloc "Object.set_instance_variable" w_siv w_ref_siv;
  check_alloc "Class.add_ivar" w_add_ivar w_ref_add_ivar;
  check_alloc "Objc.allocate_class" w_alloc_cls w_ref_alloc_cls

let test_prebound_metal_device_helpers () =
  let sel_release = Runtime.selector "release" in
  let probe = ref_create_system_default () in
  if Runtime.is_nil probe then (
    Printf.eprintf "no Metal device available; skipping Metal.Device allocation checks\n%!";
    let got_expected_error =
      try
        ignore (Metal.Device.create_system_default ());
        false
      with Failure msg ->
        String.equal msg "Failed to create object via MTLCreateSystemDefaultDevice"
    in
    check got_expected_error "Metal.Device.create_system_default did not raise expected nil failure")
  else (
    ref_send_void probe sel_release;
    let dev1 = Metal.Device.create_system_default () in
    let dev2 = Metal.Device.create_system_default () in
    let attrs1 = Metal.Device.get_attributes dev1 in
    let attrs2 = Metal.Device.get_attributes dev2 in
    check (String.length attrs1.name > 0)
      "Metal.Device.create_system_default returned device with empty name";
    check
      (Unsigned.ULLong.compare attrs1.registry_id attrs2.registry_id = 0
      && String.equal attrs1.name attrs2.name)
      "Metal.Device.create_system_default returned inconsistent device attributes across calls";
    let devices1 = Metal.Device.copy_all_devices () in
    let devices2 = Metal.Device.copy_all_devices () in
    check (Array.length devices1 > 0) "Metal.Device.copy_all_devices returned empty array";
    let sel_count = Runtime.selector "count" in
    let sel_object_at_index = Runtime.selector "objectAtIndex:" in
    let sel_registry_id = Runtime.selector "registryID" in
    let sorted_registry_ids_of_devices ds =
      let ids = Array.map (fun d -> (Metal.Device.get_attributes d).registry_id) ds in
      Array.sort Unsigned.ULLong.compare ids;
      ids
    in
    let ref_arr = ref_copy_all_devices () in
    if Runtime.is_nil ref_arr then failwith "ref MTLCopyAllDevices returned nil";
    let ref_count =
      Unsigned.Size_t.to_int
        (Runtime.Objc.msg_send ~self:ref_arr ~cmd:sel_count ~typ:(returning size_t))
    in
    let ref_ids =
      Array.init ref_count (fun i ->
          let d =
            Runtime.Objc.msg_send ~self:ref_arr ~cmd:sel_object_at_index
              ~typ:(ulong @-> returning Runtime.Objc.id)
              (Unsigned.ULong.of_int i)
          in
          Runtime.Objc.msg_send ~self:d ~cmd:sel_registry_id ~typ:(returning ullong))
    in
    ref_send_void ref_arr sel_release;
    Array.sort Unsigned.ULLong.compare ref_ids;
    let equal_ids a b =
      Array.length a = Array.length b
      && Array.for_all2 (fun x y -> Unsigned.ULLong.compare x y = 0) a b
    in
    check
      (equal_ids (sorted_registry_ids_of_devices devices1) ref_ids)
      "Metal.Device.copy_all_devices registry IDs differed from raw MTLCopyAllDevices";
    check
      (equal_ids (sorted_registry_ids_of_devices devices2) ref_ids)
      "Metal.Device.copy_all_devices registry IDs differed on second call";
    let has_default =
      Array.exists
        (fun d ->
          let a = Metal.Device.get_attributes d in
          Unsigned.ULLong.compare a.registry_id attrs1.registry_id = 0
          && String.equal a.name attrs1.name)
        devices1
    in
    check has_default "Metal.Device.copy_all_devices did not include the system default device";
    let sel_retain = Runtime.selector "retain" in
    let expected_count = Array.length devices1 in
    let iters = 500 in
    let w_ref_default =
      words_per_call ~iters (fun () ->
          let d = ref_create_system_default () in
          if Runtime.is_nil d then failwith "ref MTLCreateSystemDefaultDevice returned nil";
          ref_send_void d sel_release)
    in
    let w_default =
      words_per_call ~drain_finalisers:true ~iters (fun () ->
          let d = Metal.Device.create_system_default () in
          ignore (Sys.opaque_identity d))
    in
    let w_ref_all =
      words_per_call ~iters (fun () ->
          let arr = ref_copy_all_devices () in
          if Runtime.is_nil arr then failwith "ref MTLCopyAllDevices returned nil";
          let n =
            Unsigned.Size_t.to_int
              (Runtime.Objc.msg_send ~self:arr ~cmd:sel_count ~typ:(returning size_t))
          in
          check (n = expected_count) "ref MTLCopyAllDevices count mismatch";
          let xs =
            Array.init n (fun i ->
                let device =
                  Runtime.Objc.msg_send ~self:arr ~cmd:sel_object_at_index
                    ~typ:(ulong @-> returning Runtime.Objc.id)
                    (Unsigned.ULong.of_int i)
                in
                ref_send_vo device sel_retain)
          in
          ref_send_void arr sel_release;
          Array.iter (fun device -> ref_send_void device sel_release) xs)
    in
    let w_all =
      words_per_call ~drain_finalisers:true ~iters (fun () ->
          let xs = Metal.Device.copy_all_devices () in
          check
            (Array.length xs = expected_count)
            "Metal.Device.copy_all_devices loop count mismatch")
    in
    check_alloc "Metal.Device.create_system_default" w_default w_ref_default;
    check_alloc "Metal.Device.copy_all_devices" w_all w_ref_all)

let () =
  test_selector_memoization ();
  test_retain_release_alloc ();
  test_native_dealloc_finaliser ();
  test_finaliser_release_alloc ();
  test_msg_send_alloc ();
  test_msg_send_super_and_stret ();
  test_same_selector_different_signatures ();
  test_distinct_views_and_reclamation ();
  test_concurrent_threads ();
  (* Run before test_bounded_cache_capacity so from_nsarray's msg_send signatures cache cleanly. *)
  test_prebound_metal_device_helpers ();
  test_bounded_cache_capacity ();
  test_prebound_runtime_helpers ();
  assert_no_failures ()
