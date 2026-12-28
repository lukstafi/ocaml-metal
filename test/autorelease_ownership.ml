(* Objects that OCaml releases from a GC finaliser must carry a +1 reference owned by the wrapper.
   Convenience constructors ([stringWithUTF8String:]) and Metal's [commandBuffer] /
   [computeCommandEncoder] / [blitCommandEncoder] return autoreleased objects instead: wrapping those
   directly lets the enclosing autorelease pool (an explicit pool, or a worker thread's implicit
   pool at thread exit) drop the only reference while OCaml still uses the object, and the finaliser
   then over-releases it.

   The runtest rule sets NSZombieEnabled=YES, so any message sent to a deallocated object aborts the
   process deterministically instead of silently corrupting memory. *)

open Metal

(* Longer than any tagged-pointer NSString, so it is a real heap object with a meaningful retain
   count. *)
let long_text = "a heap-backed NSString, longer than any tagged pointer string"
let length_sel = Runtime.selector "length"

let ns_length s =
  Runtime.Objc.msg_send ~self:s ~cmd:length_sel ~typ:Ctypes.(returning ulong)
  |> Unsigned.ULong.to_int

let retain_count_sel = Runtime.selector "retainCount"

let retain_count obj =
  Runtime.Objc.msg_send ~self:obj ~cmd:retain_count_sel ~typ:Ctypes.(returning ulong)
  |> Unsigned.ULong.to_int

type created = {
  str : Runtime.Objc.object_t;
  cb : CommandBuffer.t;
  cb_unretained : CommandBuffer.t;
  compute : ComputeCommandEncoder.t;
  compute_concurrent : ComputeCommandEncoder.t;
  blit : BlitCommandEncoder.t;
}

let create queue =
  let str = Runtime.new_string long_text in
  let cb = CommandBuffer.on_queue queue in
  let cb_unretained = CommandBuffer.on_queue_with_unretained_references queue in
  let compute = ComputeCommandEncoder.on_buffer cb in
  ComputeCommandEncoder.end_encoding compute;
  let compute_concurrent =
    ComputeCommandEncoder.on_buffer_with_dispatch_type cb
      ComputeCommandEncoder.DispatchType.Concurrent
  in
  ComputeCommandEncoder.end_encoding compute_concurrent;
  let blit = BlitCommandEncoder.on_buffer cb in
  BlitCommandEncoder.end_encoding blit;
  { str; cb; cb_unretained; compute; compute_concurrent; blit }

(* Sends messages to every object after the pool that saw their creation has drained. *)
let use ~where c =
  let fail what = failwith (Printf.sprintf "%s: %s" where what) in
  if ns_length c.str <> String.length long_text then fail "NSString length mismatch";
  ComputeCommandEncoder.set_label c.compute "compute";
  if ComputeCommandEncoder.get_label c.compute <> "compute" then fail "compute label mismatch";
  ComputeCommandEncoder.set_label c.compute_concurrent "concurrent";
  if ComputeCommandEncoder.get_label c.compute_concurrent <> "concurrent" then
    fail "concurrent label mismatch";
  BlitCommandEncoder.set_label c.blit "blit";
  if BlitCommandEncoder.get_label c.blit <> "blit" then fail "blit label mismatch";
  List.iter
    (fun cb ->
      CommandBuffer.set_label cb where;
      if CommandBuffer.get_label cb <> where then fail "command buffer label mismatch";
      CommandBuffer.commit cb;
      CommandBuffer.wait_until_completed cb)
    [ c.cb; c.cb_unretained ]

let drain_gc () =
  Gc.full_major ();
  Gc.full_major ()

(* The built-in device survives even a missing retain. Observe it through a separate owned
   reference, before creating any queues that might also retain it. *)
let test_copy_all_devices () =
  let default =
    Foreign.foreign "MTLCreateSystemDefaultDevice" Ctypes.(void @-> returning Runtime.Objc.id) ()
  in
  if Runtime.is_nil default then failwith "no default Metal device";
  Fun.protect
    ~finally:(fun () -> Runtime.release default)
    (fun () ->
      let copy () = Runtime.with_autorelease_pool Device.copy_all_devices in
      (* Warm up device enumeration before taking the baseline. *)
      ignore (copy ());
      drain_gc ();
      let baseline = retain_count default in
      let expect where delta =
        let actual = retain_count default - baseline in
        if actual <> delta then
          failwith
            (Printf.sprintf "copy_all_devices: %s: retain count change %+d, expected %+d" where
               actual delta)
      in
      let probe = Runtime.retain default in
      expect "manual retain" 1;
      Runtime.release probe;
      expect "manual release" 0;
      let check_held () =
        let devices = copy () in
        (* Only the OCaml elements should still own references after the NSArray is collected. *)
        drain_gc ();
        expect "result held" 1;
        ignore (Sys.opaque_identity devices)
      in
      check_held ();
      drain_gc ();
      expect "result collected" 0)

(* [Runtime.new_string] must not leave a pending autorelease behind: draining a pool that encloses
   its creation must not lower its retain count. *)
let test_new_string_retain_count () =
  let s, in_pool =
    Runtime.with_autorelease_pool (fun () ->
        let s = Runtime.new_string long_text in
        (s, retain_count s))
  in
  let after = retain_count s in
  if after <> in_pool then
    failwith
      (Printf.sprintf "Runtime.new_string: retain count %d inside the pool, %d after it drained"
         in_pool after);
  ignore (Sys.opaque_identity s)

let test_explicit_pool queue =
  let c = Runtime.with_autorelease_pool (fun () -> create queue) in
  use ~where:"explicit pool" c

(* Objects created on a worker thread and used from the main thread. Each worker drains its own
   pool before publishing its result: [Thread.join] returns before the native thread exits, so
   relying on the implicit pool that drains at thread exit would let the main thread use the
   objects while that pool still holds them, and the over-release would go unseen. *)
let test_worker_threads queue =
  let n = 4 in
  let results = Array.make n None in
  let errors = Atomic.make None in
  let threads =
    Array.init n (fun i ->
        Thread.create
          (fun () ->
            try
              let c = Runtime.with_autorelease_pool (fun () -> create queue) in
              results.(i) <- Some c
            with exn -> ignore (Atomic.compare_and_set errors None (Some exn)))
          ())
  in
  Array.iter Thread.join threads;
  (match Atomic.get errors with Some exn -> raise exn | None -> ());
  Array.iter (function Some c -> use ~where:"worker thread" c | None -> ()) results

let () =
  test_copy_all_devices ();
  let device = Device.create_system_default () in
  let queue = CommandQueue.on_device device in
  test_new_string_retain_count ();
  for _ = 1 to 3 do
    test_explicit_pool queue;
    test_worker_threads queue;
    (* The finalisers release the objects created above: an over-release aborts under zombies. *)
    drain_gc ()
  done;
  drain_gc ();
  print_endline "autorelease_ownership: all checks passed"
