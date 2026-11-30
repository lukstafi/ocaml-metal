open Ctypes
open Metal

let msg_send ~self ~select ~typ = Runtime.Objc.msg_send ~self ~cmd:(Runtime.selector select) ~typ

let nsstring_of_ocaml s =
  let ns = Runtime.alloc_object "NSString" in
  let len = String.length s in
  let buf = allocate_n char ~count:(max 1 len) in
  for i = 0 to len - 1 do
    buf +@ i <-@ s.[i]
  done;
  let ns_utf8_string_encoding = Unsigned.ULong.of_int 4 in
  let res =
    msg_send ~self:ns ~select:"initWithBytes:length:encoding:"
      ~typ:(ptr char @-> ulong @-> ulong @-> returning Runtime.Objc.id)
      buf (Unsigned.ULong.of_int len) ns_utf8_string_encoding
    |> Runtime.gc_autorelease
  in
  ignore (Sys.opaque_identity buf);
  res

let ocaml_string_of_nsstring ns =
  if Runtime.is_nil ns then "" else msg_send ~self:ns ~select:"UTF8String" ~typ:(returning string)

let make_nserror ~domain ~code ?description () =
  let domain_ns = nsstring_of_ocaml domain in
  let user_info =
    match description with
    | None -> Runtime.nil
    | Some desc ->
        let dict_cls = Runtime.Objc.get_class "NSDictionary" in
        let key_ns = nsstring_of_ocaml "NSLocalizedDescription" in
        let val_ns = nsstring_of_ocaml desc in
        let dict =
          msg_send ~self:dict_cls ~select:"dictionaryWithObject:forKey:"
            ~typ:(Runtime.Objc.id @-> Runtime.Objc.id @-> returning Runtime.Objc.id)
            val_ns key_ns
        in
        ignore (Sys.opaque_identity (key_ns, val_ns));
        dict
  in
  let err =
    msg_send ~self:(Runtime.alloc_object "NSError") ~select:"initWithDomain:code:userInfo:"
      ~typ:(Runtime.Objc.id @-> long @-> Runtime.Objc.id @-> returning Runtime.Objc.id)
      domain_ns (Signed.Long.of_int64 code) user_info
    |> Runtime.gc_autorelease
  in
  ignore (Sys.opaque_identity (domain_ns, user_info));
  err

let failf fmt = Printf.ksprintf failwith fmt

let contains_substring ~needle haystack =
  let nlen = String.length needle in
  let hlen = String.length haystack in
  let rec loop i =
    if i + nlen > hlen then false
    else if String.equal (String.sub haystack i nlen) needle then true
    else loop (i + 1)
  in
  loop 0

let test_completed_command_buffer () =
  let device = Device.create_system_default () in
  let queue = CommandQueue.on_device device in
  let cmd_buffer = CommandBuffer.on_queue queue in
  CommandBuffer.commit cmd_buffer;
  CommandBuffer.wait_until_completed cmd_buffer;
  (match CommandBuffer.get_status cmd_buffer with
  | CommandBuffer.Status.Completed -> ()
  | status ->
      failf "expected Completed status, got %s"
        (Sexplib0.Sexp.to_string (CommandBuffer.Status.sexp_of_t status)));
  (match CommandBuffer.get_error cmd_buffer with
  | None -> ()
  | Some desc -> failf "expected no error description, got %S" desc);
  (match CommandBuffer.get_error_info cmd_buffer with
  | None -> ()
  | Some err ->
      failf "expected no error info, got %s"
        (Sexplib0.Sexp.to_string (CommandBuffer.Error.sexp_of_t err)));
  ignore (CommandBuffer.sexp_of_t cmd_buffer)

let test_error_domain_matches_metal_symbol () =
  let sym_ptr = Runtime.Objc.foreign_value_or_null "MTLCommandBufferErrorDomain" Runtime.Objc.id in
  if is_null sym_ptr then failwith "MTLCommandBufferErrorDomain symbol not found";
  let domain = ocaml_string_of_nsstring !@sym_ptr in
  if not (String.equal domain CommandBuffer.Error.error_domain) then
    failf "error_domain mismatch: binding has %S, Metal.framework has %S"
      CommandBuffer.Error.error_domain domain

let test_nil_nserror () =
  match CommandBuffer.Error.from_objc Runtime.nil with
  | None -> ()
  | Some err ->
      failf "expected None for nil NSError, got %s"
        (Sexplib0.Sexp.to_string (CommandBuffer.Error.sexp_of_t err))

let test_foundation_nserror_accessors () =
  let page_fault =
    make_nserror ~domain:CommandBuffer.Error.error_domain ~code:3L
      ~description:"GPU address fault test" ()
  in
  Gc.full_major ();
  (match CommandBuffer.Error.from_objc page_fault with
  | None -> failwith "expected Some for page fault NSError"
  | Some ({ domain; code; localized_description } as err) ->
      if not (String.equal domain CommandBuffer.Error.error_domain) then
        failf "expected domain %S, got %S" CommandBuffer.Error.error_domain domain;
      if not (Int64.equal code 3L) then failf "expected code 3, got %Ld" code;
      if not (String.equal localized_description "GPU address fault test") then
        failf "expected localized_description %S, got %S" "GPU address fault test"
          localized_description;
      if CommandBuffer.Error.Code.from_int64 code <> CommandBuffer.Error.Code.PageFault then
        failwith "expected code 3 to map to PageFault";
      let sexp = Sexplib0.Sexp.to_string (CommandBuffer.Error.sexp_of_t err) in
      let expected_sexp =
        "((domain MTLCommandBufferErrorDomain)(code 3)(localized_description\"GPU address fault \
         test\"))"
      in
      if not (String.equal sexp expected_sexp) then
        failf "unexpected Error.sexp_of_t: got %s, expected %s" sexp expected_sexp);

  let timeout = make_nserror ~domain:CommandBuffer.Error.error_domain ~code:2L () in
  (match CommandBuffer.Error.from_objc timeout with
  | None -> failwith "expected Some for timeout NSError"
  | Some { domain; code; localized_description } ->
      if not (String.equal domain CommandBuffer.Error.error_domain) then
        failf "expected domain %S, got %S" CommandBuffer.Error.error_domain domain;
      if not (Int64.equal code 2L) then failf "expected code 2, got %Ld" code;
      if CommandBuffer.Error.Code.from_int64 code <> CommandBuffer.Error.Code.Timeout then
        failwith "expected code 2 to map to Timeout";
      if String.length localized_description = 0 then
        failwith "expected non-empty default localized_description for timeout NSError");

  let negative = make_nserror ~domain:"com.example.metal-test" ~code:(-42L) () in
  (match CommandBuffer.Error.from_objc negative with
  | None -> failwith "expected Some for negative-code NSError"
  | Some { domain; code; localized_description } ->
      if not (String.equal domain "com.example.metal-test") then
        failf "expected custom domain, got %S" domain;
      if not (Int64.equal code (-42L)) then failf "expected negative code -42, got %Ld" code;
      if CommandBuffer.Error.Code.from_int64 code <> CommandBuffer.Error.Code.Unknown (-42L) then
        failwith "expected -42 to map to Unknown (-42)";
      if String.length localized_description = 0 then
        failwith "expected non-empty default localized_description for custom NSError");

  (* Full 64-bit NSInteger bounds: NSIntegerMax must not narrow to -1. *)
  List.iter
    (fun extreme_code ->
      let err = make_nserror ~domain:"com.example.extreme" ~code:extreme_code () in
      match CommandBuffer.Error.from_objc err with
      | None -> failf "expected Some for extreme code %Ld" extreme_code
      | Some { code; _ } ->
          if not (Int64.equal code extreme_code) then
            failf "expected full 64-bit code %Ld, got %Ld" extreme_code code)
    [ Int64.max_int; Int64.min_int ];

  (* Embedded NUL bytes in domain and localizedDescription must be preserved. *)
  let nul_domain = "com.example\000suffix" in
  let nul_desc = "before\000after" in
  let with_nul = make_nserror ~domain:nul_domain ~code:7L ~description:nul_desc () in
  match CommandBuffer.Error.from_objc with_nul with
  | None -> failwith "expected Some for NUL-containing NSError"
  | Some { domain; code; localized_description } ->
      if not (String.equal domain nul_domain) then
        failf "embedded NUL lost in domain: got %S, expected %S" domain nul_domain;
      if not (Int64.equal code 7L) then failf "expected code 7, got %Ld" code;
      if not (String.equal localized_description nul_desc) then
        failf "embedded NUL lost in localized_description: got %S, expected %S"
          localized_description nul_desc

let test_real_metal_nserror () =
  let device =
    Foreign.foreign "MTLCreateSystemDefaultDevice" (void @-> returning Runtime.Objc.id) ()
    |> Runtime.gc_autorelease
  in
  let source = nsstring_of_ocaml "kernel void broken(this_is_a_syntax_error) {}" in
  let err_ptr = allocate Runtime.Objc.id Runtime.nil in
  let lib =
    msg_send ~self:device ~select:"newLibraryWithSource:options:error:"
      ~typ:
        (Runtime.Objc.id @-> Runtime.Objc.id @-> ptr Runtime.Objc.id @-> returning Runtime.Objc.id)
      source Runtime.nil err_ptr
  in
  ignore (Sys.opaque_identity (device, source));
  if not (Runtime.is_nil lib) then (
    Runtime.release lib;
    failwith "expected invalid Metal shader compilation to fail");
  match CommandBuffer.Error.from_objc !@err_ptr with
  | None -> failwith "expected Metal compiler failure to populate NSError"
  | Some { domain; code; localized_description } ->
      if not (String.equal domain "MTLLibraryErrorDomain") then
        failf "expected MTLLibraryErrorDomain, got %S" domain;
      if not (Int64.equal code 3L) then
        failf "expected MTLLibraryErrorCompileFailure (3), got %Ld" code;
      if String.length localized_description = 0 then
        failwith "expected non-empty localized_description from Metal compiler error"

let test_error_code_roundtrip () =
  let open CommandBuffer.Error.Code in
  let cases =
    [
      (0L, NoError, "NoError");
      (1L, Internal, "Internal");
      (2L, Timeout, "Timeout");
      (3L, PageFault, "PageFault");
      (4L, AccessRevoked, "AccessRevoked");
      (7L, NotPermitted, "NotPermitted");
      (8L, OutOfMemory, "OutOfMemory");
      (9L, InvalidResource, "InvalidResource");
      (10L, Memoryless, "Memoryless");
      (11L, DeviceRemoved, "DeviceRemoved");
      (12L, StackOverflow, "StackOverflow");
      (5L, Unknown 5L, "(Unknown 5)");
      (6L, Unknown 6L, "(Unknown 6)");
      (13L, Unknown 13L, "(Unknown 13)");
      (-1L, Unknown (-1L), "(Unknown -1)");
      (Int64.max_int, Unknown Int64.max_int, "(Unknown 9223372036854775807)");
      (Int64.min_int, Unknown Int64.min_int, "(Unknown -9223372036854775808)");
    ]
  in
  List.iter
    (fun (n, expected, expected_sexp) ->
      let actual = from_int64 n in
      if actual <> expected then
        failf "Code.from_int64 %Ld mismatch: got %s, expected %s" n
          (Sexplib0.Sexp.to_string (sexp_of_t actual))
          expected_sexp;
      if not (Int64.equal (to_int64 actual) n) then
        failf "Code.to_int64 roundtrip mismatch for %Ld" n;
      let sexp = Sexplib0.Sexp.to_string (sexp_of_t actual) in
      if not (String.equal sexp expected_sexp) then
        failf "Code.sexp_of_t mismatch for %Ld: got %s, expected %s" n sexp expected_sexp)
    cases

let test_command_buffer_get_error_info_non_nil () =
  let device = Device.create_system_default () in
  let queue = CommandQueue.on_device device in
  let cmd_buffer = CommandBuffer.on_queue queue in
  CommandBuffer.commit cmd_buffer;
  CommandBuffer.wait_until_completed cmd_buffer;

  let raw_device =
    Foreign.foreign "MTLCreateSystemDefaultDevice" (void @-> returning Runtime.Objc.id) ()
    |> Runtime.gc_autorelease
  in
  let raw_queue =
    msg_send ~self:raw_device ~select:"newCommandQueue" ~typ:(returning Runtime.Objc.id)
    |> Runtime.gc_autorelease
  in
  let raw_cmd_buf =
    msg_send ~self:raw_queue ~select:"commandBuffer" ~typ:(returning Runtime.Objc.id)
  in
  let cls = Runtime.Object.get_class raw_cmd_buf in
  ignore (Sys.opaque_identity (raw_device, raw_queue));
  let meth = Runtime.Class.get_instance_method cls (Runtime.selector "error") in
  if is_null meth then failwith "could not locate MTLCommandBuffer -error method";

  let page_fault =
    make_nserror ~domain:CommandBuffer.Error.error_domain ~code:3L
      ~description:"GPU address fault test" ()
  in
  let module Error_imp =
    (val Foreign.dynamic_funptr (Runtime.Objc.id @-> Runtime.Objc._SEL @-> returning Runtime.Objc.id))
  in
  let stub = Error_imp.of_fun (fun _self _cmd -> page_fault) in
  let set_imp =
    Foreign.foreign "method_setImplementation"
      (Runtime.Objc._Method @-> Error_imp.t @-> returning Runtime.Objc._IMP)
  in
  let restore_imp =
    Foreign.foreign "method_setImplementation"
      (Runtime.Objc._Method @-> Runtime.Objc._IMP @-> returning Runtime.Objc._IMP)
  in
  let old_imp = set_imp meth stub in
  Fun.protect
    ~finally:(fun () ->
      ignore (restore_imp meth old_imp);
      Error_imp.free stub)
    (fun () ->
      Gc.full_major ();
      (match CommandBuffer.get_error_info cmd_buffer with
      | None -> failwith "expected Some from CommandBuffer.get_error_info"
      | Some { domain; code; localized_description } ->
          if not (String.equal domain CommandBuffer.Error.error_domain) then
            failf "get_error_info domain mismatch: got %S" domain;
          if not (Int64.equal code 3L) then failf "get_error_info code mismatch: got %Ld" code;
          if not (String.equal localized_description "GPU address fault test") then
            failf "get_error_info description mismatch: got %S" localized_description);
      (match CommandBuffer.get_error cmd_buffer with
      | Some "GPU address fault test" -> ()
      | other ->
          failf "expected legacy get_error to match, got %s"
            (match other with None -> "None" | Some s -> Printf.sprintf "Some %S" s));
      let sexp = Sexplib0.Sexp.to_string (CommandBuffer.sexp_of_t cmd_buffer) in
      let expected_fragment =
        "(error(((domain MTLCommandBufferErrorDomain)(code 3)(localized_description\"GPU address \
         fault test\"))))"
      in
      if not (contains_substring ~needle:expected_fragment sexp) then
        failf "CommandBuffer.sexp_of_t missing structured error: %s" sexp);
  ignore (Sys.opaque_identity page_fault);
  match CommandBuffer.get_error_info cmd_buffer with
  | None -> ()
  | Some err ->
      failf "expected None after restoring error IMP, got %s"
        (Sexplib0.Sexp.to_string (CommandBuffer.Error.sexp_of_t err))

let () =
  test_completed_command_buffer ();
  test_error_domain_matches_metal_symbol ();
  test_nil_nserror ();
  test_foundation_nserror_accessors ();
  test_real_metal_nserror ();
  test_error_code_roundtrip ();
  test_command_buffer_get_error_info_non_nil ()
