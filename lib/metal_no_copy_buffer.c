/* Native Objective-C block wrapper for
   -[MTLDevice newBufferWithBytesNoCopy:length:options:deallocator:].

   A ctypes Runtime.Block sets BLOCK_IS_GLOBAL so Metal's Block_copy keeps the pointer to the
   GC-managed Block_literal_1 struct. Releasing the OCaml root from inside the callback itself
   would let GC reclaim the block struct and libffi trampoline before the trampoline finishes
   returning and before Metal calls _Block_release on the block.

   Wrapping the call in a Clang stack block (copied by Metal to the ObjC heap) avoids both
   windows: the block literal and its .text invoke function are owned by Metal and the binary
   rather than OCaml's GC, and the per-buffer Ctypes.Root is released only after the per-buffer
   libffi trampoline has completely returned, via a single process-lifetime root-releaser
   function pointer. */

#include <Block.h>
#include <objc/message.h>
#include <objc/runtime.h>
#include <stdint.h>

#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>

value ocaml_metal_new_buffer_with_bytes_no_copy(
    value device_addr, value bytes_addr, value length_val, value options_val,
    value invoke_addr, value release_root_addr, value root_addr) {
  CAMLparam5(device_addr, bytes_addr, length_val, options_val, invoke_addr);
  CAMLxparam2(release_root_addr, root_addr);
  CAMLlocal1(res);
  /* Pre-allocate the return box before objc_msgSend so no OCaml allocation can raise after Metal
     has created the buffer and taken ownership of the deallocator block. */
  res = caml_copy_nativeint(0);
  id device = (id)(intptr_t)Nativeint_val(device_addr);
  void *bytes = (void *)(intptr_t)Nativeint_val(bytes_addr);
  unsigned long length = (unsigned long)Int64_val(length_val);
  unsigned long options = (unsigned long)Int64_val(options_val);
  void (*invoke_fn)(void *, unsigned long) =
      (void (*)(void *, unsigned long))(intptr_t)Nativeint_val(invoke_addr);
  void (*release_root_fn)(void *) =
      (void (*)(void *))(intptr_t)Nativeint_val(release_root_addr);
  void *root = (void *)(intptr_t)Nativeint_val(root_addr);

  /* Stack block: newBufferWithBytesNoCopy: copies it to the ObjC heap, capturing the function
     pointers and root address by value. */
  void (^deallocator)(void *, unsigned long) = ^(void *ptr, unsigned long len) {
    invoke_fn(ptr, len);
    release_root_fn(root);
  };
  id buf = ((id (*)(id, SEL, void *, unsigned long, unsigned long,
                    void (^)(void *, unsigned long)))objc_msgSend)(
      device,
      sel_registerName("newBufferWithBytesNoCopy:length:options:deallocator:"),
      bytes, length, options, deallocator);
  Nativeint_val(res) = (intnat)(intptr_t)buf;
  CAMLreturn(res);
}

value ocaml_metal_new_buffer_with_bytes_no_copy_bc(value *argv, int argn) {
  (void)argn;
  return ocaml_metal_new_buffer_with_bytes_no_copy(
      argv[0], argv[1], argv[2], argv[3], argv[4], argv[5], argv[6]);
}
