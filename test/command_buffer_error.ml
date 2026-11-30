open Ctypes
open Metal

let msg_send ~self ~select ~typ = Runtime.Objc.msg_send ~self ~cmd:(Runtime.selector select) ~typ

let nsstring_of_ocaml s =
  let ns = Runtime.alloc_object "NSString" in
  msg_send ~self:ns ~select:"initWithUTF8String:" ~typ:(string @-> returning Runtime.Objc.id) s
  |> Runtime.gc_autorelease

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
      domain_ns (Signed.Long.of_int code) user_info
    |> Runtime.gc_autorelease
  in
  ignore (Sys.opaque_identity (domain_ns, user_info));
  err

let failf fmt = Printf.ksprintf failwith fmt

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
    make_nserror ~domain:CommandBuffer.Error.error_domain ~code:3
      ~description:"GPU address fault test" ()
  in
  Gc.full_major ();
  (match CommandBuffer.Error.from_objc page_fault with
  | None -> failwith "expected Some for page fault NSError"
  | Some ({ domain; code; localized_description } as err) ->
      if not (String.equal domain CommandBuffer.Error.error_domain) then
        failf "expected domain %S, got %S" CommandBuffer.Error.error_domain domain;
      if code <> 3 then failf "expected code 3, got %d" code;
      if not (String.equal localized_description "GPU address fault test") then
        failf "expected localized_description %S, got %S" "GPU address fault test"
          localized_description;
      if CommandBuffer.Error.Code.from_int code <> CommandBuffer.Error.Code.PageFault then
        failwith "expected code 3 to map to PageFault";
      let sexp = Sexplib0.Sexp.to_string (CommandBuffer.Error.sexp_of_t err) in
      let expected_sexp =
        "((domain MTLCommandBufferErrorDomain)(code 3)(localized_description\"GPU address fault \
         test\"))"
      in
      if not (String.equal sexp expected_sexp) then
        failf "unexpected Error.sexp_of_t: got %s, expected %s" sexp expected_sexp);

  let timeout = make_nserror ~domain:CommandBuffer.Error.error_domain ~code:2 () in
  (match CommandBuffer.Error.from_objc timeout with
  | None -> failwith "expected Some for timeout NSError"
  | Some { domain; code; localized_description } ->
      if not (String.equal domain CommandBuffer.Error.error_domain) then
        failf "expected domain %S, got %S" CommandBuffer.Error.error_domain domain;
      if code <> 2 then failf "expected code 2, got %d" code;
      if CommandBuffer.Error.Code.from_int code <> CommandBuffer.Error.Code.Timeout then
        failwith "expected code 2 to map to Timeout";
      if String.length localized_description = 0 then
        failwith "expected non-empty default localized_description for timeout NSError");

  let negative = make_nserror ~domain:"com.example.metal-test" ~code:(-42) () in
  match CommandBuffer.Error.from_objc negative with
  | None -> failwith "expected Some for negative-code NSError"
  | Some { domain; code; localized_description } ->
      if not (String.equal domain "com.example.metal-test") then
        failf "expected custom domain, got %S" domain;
      if code <> -42 then failf "expected negative code -42, got %d" code;
      if CommandBuffer.Error.Code.from_int code <> CommandBuffer.Error.Code.Unknown (-42) then
        failwith "expected -42 to map to Unknown (-42)";
      if String.length localized_description = 0 then
        failwith "expected non-empty default localized_description for custom NSError"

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
      if code <> 3 then failf "expected MTLLibraryErrorCompileFailure (3), got %d" code;
      if String.length localized_description = 0 then
        failwith "expected non-empty localized_description from Metal compiler error"

let test_error_code_roundtrip () =
  let open CommandBuffer.Error.Code in
  let cases =
    [
      (0, NoError, "NoError");
      (1, Internal, "Internal");
      (2, Timeout, "Timeout");
      (3, PageFault, "PageFault");
      (4, AccessRevoked, "AccessRevoked");
      (7, NotPermitted, "NotPermitted");
      (8, OutOfMemory, "OutOfMemory");
      (9, InvalidResource, "InvalidResource");
      (10, Memoryless, "Memoryless");
      (11, DeviceRemoved, "DeviceRemoved");
      (12, StackOverflow, "StackOverflow");
      (5, Unknown 5, "(Unknown 5)");
      (6, Unknown 6, "(Unknown 6)");
      (13, Unknown 13, "(Unknown 13)");
      (-1, Unknown (-1), "(Unknown -1)");
    ]
  in
  List.iter
    (fun (n, expected, expected_sexp) ->
      let actual = from_int n in
      if actual <> expected then
        failf "Code.from_int %d mismatch: got %s, expected %s" n
          (Sexplib0.Sexp.to_string (sexp_of_t actual))
          expected_sexp;
      if to_int actual <> n then failf "Code.to_int roundtrip mismatch for %d" n;
      let sexp = Sexplib0.Sexp.to_string (sexp_of_t actual) in
      if not (String.equal sexp expected_sexp) then
        failf "Code.sexp_of_t mismatch for %d: got %s, expected %s" n sexp expected_sexp)
    cases

let () =
  test_completed_command_buffer ();
  test_error_domain_matches_metal_symbol ();
  test_nil_nserror ();
  test_foundation_nserror_accessors ();
  test_real_metal_nserror ();
  test_error_code_roundtrip ()
