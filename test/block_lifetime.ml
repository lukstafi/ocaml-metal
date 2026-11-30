open Ctypes
open Foreign
open Metal

let failf fmt = Printf.ksprintf failwith fmt
let check cond msg = if not cond then failwith msg

let drain_gc () =
  for _ = 1 to 4 do
    Gc.full_major ()
  done

(* Allocate and poison ctypes buffers of [Block_literal_1] size (32 bytes) to overwrite C heap
   slots freed when a block struct is prematurely collected. *)
let poison_c_heap () =
  let bufs = Array.init 2048 (fun _ -> allocate_n uint8_t ~count:32) in
  for i = 0 to Array.length bufs - 1 do
    let p = bufs.(i) in
    for j = 0 to 31 do
      p +@ j <-@ Unsigned.UInt8.of_int 0xde
    done
  done;
  ignore (Sys.opaque_identity bufs);
  Gc.full_major ();
  Gc.compact ()

let wait_until ~timeout_s pred =
  let deadline = Unix.gettimeofday () +. timeout_s in
  let rec loop () =
    if pred () then true
    else if Unix.gettimeofday () >= deadline then false
    else (
      Thread.delay 0.001;
      loop ())
  in
  loop ()

(* Wait for a weak cell to clear across major GCs, yielding via [Thread.delay] so a Metal thread
   that just ran a deallocator can finish its post-return root release. *)
let wait_until_collected ~timeout_s weak =
  wait_until ~timeout_s (fun () ->
      Gc.full_major ();
      not (Weak.check weak 0))

let block_copy = foreign "_Block_copy" (ptr void @-> returning (ptr void))
let block_release = foreign "_Block_release" (ptr void @-> returning void)
let getpagesize = foreign "getpagesize" (void @-> returning int)

let posix_memalign =
  foreign "posix_memalign" (ptr (ptr void) @-> size_t @-> size_t @-> returning int)

let c_free = foreign "free" (ptr void @-> returning void)

let alloc_page_aligned () =
  let page_size = getpagesize () in
  let out = allocate (ptr void) null in
  let rc =
    posix_memalign out (Unsigned.Size_t.of_int page_size) (Unsigned.Size_t.of_int page_size)
  in
  check (rc = 0 && not (is_null !@out)) (Printf.sprintf "posix_memalign failed with rc=%d" rc);
  (!@out, page_size)

let invoke_int_block raw_addr arg =
  let copied = block_copy (ptr_of_raw_address raw_addr) in
  check
    (Nativeint.equal (raw_address_of_ptr copied) raw_addr)
    "expected _Block_copy on a BLOCK_IS_GLOBAL block to return the original pointer";
  let blk = !@(from_voidp Runtime.Block.t copied) in
  let invoke_ptr = getf blk Runtime.Block.invoke in
  let invoke_fn =
    coerce (ptr void) (funptr ~runtime_lock:true (ptr void @-> int @-> returning int)) invoke_ptr
  in
  let res = invoke_fn copied arg in
  block_release copied;
  res

(* 1. Heap-allocated closure: block struct stays live while the closure is live across GC +
   C-heap poisoning, and both the closure and block struct are reclaimed once the closure dies. *)
let test_block_struct_lifetime_heap_closure () =
  let w_block = Weak.create 1 in
  let w_closure = Weak.create 1 in
  let calls = ref 0 in
  let raw_addr = ref Nativeint.zero in
  let make_closure () =
    let bias = ref 100 in
    let f _block x =
      incr calls;
      !bias + x
    in
    let blk =
      Runtime.Block.make f ~args:Runtime.Objc_type.[ int ] ~return:Runtime.Objc_type.int
    in
    Weak.set w_block 0 (Some blk);
    Weak.set w_closure 0 (Some f);
    raw_addr := raw_address_of_ptr blk;
    f
  in
  let live_f = ref (Some (make_closure ())) in
  (* Drop local references to [blk]; only [live_f] stays reachable. *)
  drain_gc ();
  poison_c_heap ();
  drain_gc ();
  check (Weak.check w_block 0)
    "Runtime.Block struct was collected while its closure was still live";
  let res = invoke_int_block !raw_addr 23 in
  check (res = 123 && !calls = 1)
    (Printf.sprintf "expected block invocation result 123 (calls=1), got %d (calls=%d)" res !calls);
  (* Drop the closure and confirm neither closure nor block struct leaks. *)
  ignore (Sys.opaque_identity !live_f);
  live_f := None;
  drain_gc ();
  check (not (Weak.check w_closure 0)) "block closure was not reclaimed after drop";
  check (not (Weak.check w_block 0)) "block struct was not reclaimed after closure drop"

(* Top-level static function (no free variables): in native code [Gc.finalise] raises
   [Invalid_argument], exercising the static-block fallback root list. *)
let static_block_fn _block x = x + 42

(* 2. Statically allocated top-level function: block struct stays alive across GC + poisoning. *)
let test_block_struct_lifetime_static_function () =
  let w_block = Weak.create 1 in
  let raw_addr = ref Nativeint.zero in
  let create () =
    let blk =
      Runtime.Block.make static_block_fn ~args:Runtime.Objc_type.[ int ] ~return:Runtime.Objc_type.int
    in
    Weak.set w_block 0 (Some blk);
    raw_addr := raw_address_of_ptr blk
  in
  create ();
  drain_gc ();
  poison_c_heap ();
  drain_gc ();
  check (Weak.check w_block 0)
    "Runtime.Block struct for static top-level function was collected";
  let res = invoke_int_block !raw_addr 7 in
  check (res = 49) (Printf.sprintf "expected static block result 49, got %d" res)

(* 3. CommandBuffer.add_scheduled_handler / add_completed_handler survive GC + C-heap churn before
   commit, and [wait_until_completed] keeps [self] live even when it is the last use of the
   command buffer. *)
let test_command_buffer_handlers_under_gc_churn device =
  let queue = CommandQueue.on_device device in
  let rounds = 16 in
  for round = 1 to rounds do
    let scheduled = Atomic.make false in
    let completed = Atomic.make false in
    let cb = CommandBuffer.on_queue queue in
    CommandBuffer.add_scheduled_handler cb (fun _ -> Atomic.set scheduled true);
    CommandBuffer.add_completed_handler cb (fun _ -> Atomic.set completed true);
    (* Collect and poison freed 32-byte blocks before Metal schedules or invokes the handlers. *)
    drain_gc ();
    poison_c_heap ();
    CommandBuffer.commit cb;
    CommandBuffer.wait_until_completed cb;
    let ok = wait_until ~timeout_s:5.0 (fun () -> Atomic.get scheduled && Atomic.get completed) in
    ignore (Sys.opaque_identity cb);
    check ok
      (Printf.sprintf "round %d: timed out waiting for handlers (scheduled=%b completed=%b)" round
         (Atomic.get scheduled) (Atomic.get completed))
  done;
  (* Last-use check: [wait_until_completed] is the final use of [cb], while a systhread runs a
     major GC + C-heap poisoning while the command buffer is blocked on an unsignaled SharedEvent. *)
  let ev = SharedEvent.on_device device in
  let w_cb = Weak.create 1 in
  let entered_wait = Atomic.make false in
  let cb_live_during_wait = Atomic.make false in
  let completed = Atomic.make false in
  let helper =
    Thread.create
      (fun () ->
        ignore (wait_until ~timeout_s:5.0 (fun () -> Atomic.get entered_wait));
        Thread.delay 0.02;
        drain_gc ();
        poison_c_heap ();
        Atomic.set cb_live_during_wait (Weak.check w_cb 0);
        SharedEvent.set_signaled_value ev Unsigned.ULLong.one)
      ()
  in
  let run_last_use () =
    let cb = CommandBuffer.on_queue queue in
    Weak.set w_cb 0 (Some cb);
    CommandBuffer.encode_wait_for_event cb (SharedEvent.super ev) Unsigned.ULLong.one;
    CommandBuffer.add_completed_handler cb (fun _ -> Atomic.set completed true);
    CommandBuffer.commit cb;
    Atomic.set entered_wait true;
    CommandBuffer.wait_until_completed cb
  in
  run_last_use ();
  Thread.join helper;
  check (Atomic.get cb_live_during_wait)
    "CommandBuffer.t was collected while wait_until_completed was suspended";
  check
    (wait_until ~timeout_s:5.0 (fun () -> Atomic.get completed))
    "completed handler did not run when wait_until_completed was the last use of CommandBuffer.t"

(* 4. SharedEvent.notify_listener survives GC + C-heap churn before the value is signaled. *)
let test_shared_event_notify_listener_under_gc_churn device =
  let event = SharedEvent.on_device device in
  let listener = SharedEvent.SharedEventListener.init () in
  let rounds = 10 in
  for i = 1 to rounds do
    let target = Unsigned.ULLong.of_int i in
    let seen = Atomic.make None in
    SharedEvent.notify_listener event listener ~value:target (fun _ev v -> Atomic.set seen (Some v));
    drain_gc ();
    poison_c_heap ();
    SharedEvent.set_signaled_value event target;
    let ok = wait_until ~timeout_s:5.0 (fun () -> Option.is_some (Atomic.get seen)) in
    check ok (Printf.sprintf "round %d: timed out waiting for SharedEvent.notify_listener" i);
    match Atomic.get seen with
    | Some v when Unsigned.ULLong.equal v target -> ()
    | Some v ->
        failf "round %d: expected signaled value %s, got %s" i
          (Unsigned.ULLong.to_string target) (Unsigned.ULLong.to_string v)
    | None -> assert false
  done;
  ignore (Sys.opaque_identity (event, listener))

(* 5. Buffer.on_device_with_bytes_no_copy with ~deallocator:
   (a) synchronous release when Buffer.t is GC'd after GC churn + poisoning;
   (b) delayed release when Metal still retains MTLBuffer past OCaml GC collection;
   (c) failed creation (misaligned pointer) does not invoke or leak the deallocator. *)
let test_no_copy_buffer_deallocator device =
  (* (a) Synchronous release from GC finaliser *)
  let bytes_a, len_a = alloc_page_aligned () in
  let dealloc_a = Atomic.make 0 in
  let w_dealloc_a = Weak.create 1 in
  let make_buf_a () =
    let d () =
      Atomic.incr dealloc_a;
      c_free bytes_a
    in
    Weak.set w_dealloc_a 0 (Some d);
    Buffer.on_device_with_bytes_no_copy device ~bytes:bytes_a ~length:len_a ~deallocator:d
      ResourceOptions.storage_mode_shared
  in
  let buf_a = ref (Some (make_buf_a ())) in
  drain_gc ();
  poison_c_heap ();
  check (Atomic.get dealloc_a = 0)
    (Printf.sprintf "deallocator fired while buffer was still live (%d)" (Atomic.get dealloc_a));
  ignore (Sys.opaque_identity !buf_a);
  buf_a := None;
  drain_gc ();
  check (Atomic.get dealloc_a = 1)
    (Printf.sprintf "expected 1 deallocator call after buffer drop, got %d" (Atomic.get dealloc_a));
  check
    (wait_until_collected ~timeout_s:5.0 w_dealloc_a)
    "deallocator closure leaked after synchronous release";

  (* (b) Metal command buffer retains MTLBuffer past OCaml Buffer.t collection *)
  let queue = CommandQueue.on_device device in
  let cb = ref (Some (CommandBuffer.on_queue queue)) in
  let bytes_b, len_b = alloc_page_aligned () in
  let dealloc_b = Atomic.make 0 in
  let saw_gpu_fill = Atomic.make false in
  let w_dealloc_b = Weak.create 1 in
  let encode_and_drop () =
    let d () =
      let first_byte = Unsigned.UInt8.to_int !@(coerce (ptr void) (ptr uint8_t) bytes_b) in
      if first_byte = 0x5a then Atomic.set saw_gpu_fill true;
      Atomic.incr dealloc_b;
      c_free bytes_b
    in
    Weak.set w_dealloc_b 0 (Some d);
    let buf =
      Buffer.on_device_with_bytes_no_copy device ~bytes:bytes_b ~length:len_b ~deallocator:d
        ResourceOptions.storage_mode_shared
    in
    let blit = BlitCommandEncoder.on_buffer (Option.get !cb) in
    BlitCommandEncoder.fill_buffer blit buf { Range.location = 0; length = len_b } ~value:0x5a;
    BlitCommandEncoder.end_encoding blit
  in
  encode_and_drop ();
  (* OCaml Buffer.t is now unreachable and finalised, while [cb] still retains the MTLBuffer. *)
  drain_gc ();
  poison_c_heap ();
  check (Atomic.get dealloc_b = 0)
    (Printf.sprintf "deallocator fired while uncommitted command buffer retained buffer (%d)"
       (Atomic.get dealloc_b));
  let cb_val = Option.get !cb in
  CommandBuffer.commit cb_val;
  CommandBuffer.wait_until_completed cb_val;
  ignore (Sys.opaque_identity cb_val);
  cb := None;
  drain_gc ();
  check
    (wait_until ~timeout_s:5.0 (fun () -> Atomic.get dealloc_b = 1))
    (Printf.sprintf "expected 1 deallocator call after command buffer finished, got %d"
       (Atomic.get dealloc_b));
  check (Atomic.get saw_gpu_fill) "GPU blit fill did not write expected byte before deallocation";
  check
    (wait_until_collected ~timeout_s:5.0 w_dealloc_b)
    "deallocator closure leaked after deferred Metal release";

  (* (c) Discarding an uncommitted CommandBuffer that retains a no-copy buffer: its finalizer drops
     the last retain on MTLBuffer and must not deadlock when invoking the deallocator. *)
  let cb_uncommitted = ref (Some (CommandBuffer.on_queue queue)) in
  let bytes_u, len_u = alloc_page_aligned () in
  let dealloc_u = Atomic.make 0 in
  let w_dealloc_u = Weak.create 1 in
  let encode_uncommitted () =
    let d () =
      Atomic.incr dealloc_u;
      c_free bytes_u
    in
    Weak.set w_dealloc_u 0 (Some d);
    let buf =
      Buffer.on_device_with_bytes_no_copy device ~bytes:bytes_u ~length:len_u ~deallocator:d
        ResourceOptions.storage_mode_shared
    in
    let blit = BlitCommandEncoder.on_buffer (Option.get !cb_uncommitted) in
    BlitCommandEncoder.fill_buffer blit buf { Range.location = 0; length = len_u } ~value:0x33;
    BlitCommandEncoder.end_encoding blit
  in
  encode_uncommitted ();
  drain_gc ();
  poison_c_heap ();
  check (Atomic.get dealloc_u = 0)
    (Printf.sprintf "deallocator fired while uncommitted command buffer was still live (%d)"
       (Atomic.get dealloc_u));
  (* Discard the uncommitted command buffer without committing it. *)
  ignore (Sys.opaque_identity !cb_uncommitted);
  cb_uncommitted := None;
  drain_gc ();
  check
    (wait_until ~timeout_s:5.0 (fun () -> Atomic.get dealloc_u = 1))
    (Printf.sprintf "expected 1 deallocator call after discarding uncommitted command buffer, got %d"
       (Atomic.get dealloc_u));
  check
    (wait_until_collected ~timeout_s:5.0 w_dealloc_u)
    "deallocator closure leaked after uncommitted command buffer drop";

  (* (d) Failed creation (null pointer / zero length) must neither call nor leak the deallocator *)
  let dealloc_c = Atomic.make 0 in
  let w_dealloc_c = Weak.create 1 in
  let try_invalid () =
    let d () = Atomic.incr dealloc_c in
    Weak.set w_dealloc_c 0 (Some d);
    match
      Buffer.on_device_with_bytes_no_copy device ~bytes:null ~length:0 ~deallocator:d
        ResourceOptions.storage_mode_shared
    with
    | _ -> failwith "expected null/zero-length newBufferWithBytesNoCopy to fail"
    | exception Failure _ -> ()
  in
  try_invalid ();
  drain_gc ();
  check (Atomic.get dealloc_c = 0) "deallocator unexpectedly called on failed buffer creation";
  check (not (Weak.check w_dealloc_c 0)) "deallocator closure leaked after failed buffer creation";

  (* (e) Raising debug_msg_send hook must neither call nor leak the deallocator *)
  let bytes_e, len_e = alloc_page_aligned () in
  let dealloc_e = Atomic.make 0 in
  let w_dealloc_e = Weak.create 1 in
  let saved_hook = !Metal.debug_msg_send in
  Fun.protect
    ~finally:(fun () ->
      Metal.debug_msg_send := saved_hook;
      c_free bytes_e)
    (fun () ->
      let exception Debug_hook_failed in
      Metal.debug_msg_send := Some (fun ~select:_ -> raise Debug_hook_failed);
      let try_raising_hook () =
        let d () = Atomic.incr dealloc_e in
        Weak.set w_dealloc_e 0 (Some d);
        match
          Buffer.on_device_with_bytes_no_copy device ~bytes:bytes_e ~length:len_e ~deallocator:d
            ResourceOptions.storage_mode_shared
        with
        | _ -> failwith "expected raising debug_msg_send hook to abort buffer creation"
        | exception Debug_hook_failed -> ()
      in
      try_raising_hook ());
  drain_gc ();
  check (Atomic.get dealloc_e = 0) "deallocator unexpectedly called when debug_msg_send raised";
  check (not (Weak.check w_dealloc_e 0)) "deallocator closure leaked when debug_msg_send raised"

let () =
  test_block_struct_lifetime_heap_closure ();
  test_block_struct_lifetime_static_function ();
  let device = Device.create_system_default () in
  test_command_buffer_handlers_under_gc_churn device;
  test_shared_event_notify_listener_under_gc_churn device;
  test_no_copy_buffer_deallocator device;
  Printf.eprintf "block_lifetime: all checks passed\n%!"
