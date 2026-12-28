## [Unreleased]

### Fixed

- Each device returned by `Device.copy_all_devices` now owns a reference that survives collection of the temporary `NSArray`. `Library.get_function_names` uses the same ownership rule while copying the names (#26).

## [0.1.2] -- 2026-12-01

### Added

- `CommandBuffer.Error` and `CommandBuffer.get_error_info`: expose `NSError`'s `domain`, `code`, and `localizedDescription` on `MTLCommandBuffer.error` alongside `MTLCommandBufferError` code definitions (`CommandBuffer.Error.Code`) and `CommandBuffer.Error.error_domain`, while keeping `CommandBuffer.get_error` backwards-compatible (#12).

- `LogState.add_buffered_log_handler` and `LogState.drain_log_buffer`: a native (C) `MTLLogState` handler that copies shader log messages into a mutex-protected buffer, drained on the host thread. No OCaml code runs on Metal's dispatch threads (ahrefs/ocannl#1594).

- `Runtime.with_autorelease_pool`, `Runtime.autorelease_pool_push` / `autorelease_pool_pop` (bindings to `objc_autoreleasePoolPush` / `objc_autoreleasePoolPop`), and `Runtime.own_autoreleased`, which turns an autoreleased (non-owned) result into a +1 reference by retaining it inside a local autorelease pool.

### Changed

- `LogState.add_log_handler`'s documentation steers callers to `add_buffered_log_handler`: it runs the OCaml handler on a Metal dispatch thread. It is deliberately not `[@@ocaml.deprecated]`, so clients that build with alerts as errors keep compiling.

### Fixed

- `Runtime.new_string` created its `NSString` with `+stringWithUTF8String:`, which returns an autoreleased (non-owned) object, and then attached a release finaliser to it. Heap-backed strings (too long for a tagged pointer) were released twice once an enclosing autorelease pool drained: an explicit pool, or a worker thread's implicit pool at thread exit. It now uses `alloc` + `initWithUTF8String:`, so the finaliser owns the only reference (#17).

- The same over-release affected `CommandBuffer.on_queue`, `CommandBuffer.on_queue_with_unretained_references`, `ComputeCommandEncoder.on_buffer`, `ComputeCommandEncoder.on_buffer_with_dispatch_type`, and `BlitCommandEncoder.on_buffer`: Metal returns these objects autoreleased. `IndirectCommandBuffer.indirect_compute_command_at_index` released a reference it never owned. All of them now create the object inside a local autorelease pool and retain it before the pool drains. Code that creates them inside an autorelease pool or on a worker thread no longer crashes or corrupts memory, and code with no pool still does not leak. A new regression test, `test/autorelease_ownership.ml`, runs under `NSZombieEnabled=YES`.

- Moved the `-framework CoreGraphics` / `-framework Metal` link flags from `(flags (-ccopt ...))` to `(c_library_flags ...)`. `dllmetal_stubs.so` now links the frameworks itself, so plain bytecode programs (`(modes byte)`, loading the stubs dynamically) get Metal loaded. Builds no longer print `clang: warning: -framework ...: 'linker' input unused` (#18).

- `test/coverage_tests.ml` read its command-buffer handler flags right after `wait_until_completed`, which can return before the completion handler has finished. The handlers now only set `Atomic.t` flags, and the test waits for both on the main thread before printing (#19).

- Added explicit `(modules <name>)` fields to all `(executable)` stanzas in `test/dune` so each test executable owns only its own module rather than sharing `:standard` across all 12 test files, fixing missing `.cmi` interface errors during `dune build @check` / `dune build @check @install` and module-overlap errors in `dune describe` (#11).

- `Runtime.Block.make'` now keeps the ctypes-managed `Block_literal_1` struct alive for the lifetime of its OCaml closure (via `Gc.finalise`, with a lock-free `Atomic` root list fallback for statically allocated top-level functions), preventing premature struct reclamation while a `CommandBuffer` or `SharedEvent` owner remains live across GC (callers of those deferred-trampoline APIs still need to keep the owner reachable past Metal's last use/release of the block). Audited all remaining `Runtime.Block` users: wrapped `Buffer.on_device_with_bytes_no_copy`'s deallocator in a native Clang block (`lib/metal_no_copy_buffer.c`) matching Metal's `(void *, NSUInteger)` ABI that releases the callback's `Ctypes.Root` only after the libffi trampoline returns (with an explicitly rooted shared root-releaser for bytecode safety), dropped the OCaml runtime lock in `Metal`'s pre-bound object release finalizers so synchronous deallocation from any finalized Metal owner (including uncommitted command buffers) cannot deadlock, kept `self` reachable across `wait_until_scheduled` / `wait_until_completed` / `wait_until_signaled_value`, and documented the foreign-thread and retention caveats on each callback API (#9).

- `Runtime.release`, `Runtime.selector`, and `Runtime.Objc.msg_send` (along with `msg_send_suspended`, `msg_send_super`, `msg_send_stret`, and the core `Runtime` lifecycle helpers) no longer rebuild ctypes `Foreign.foreign` bindings or re-register selectors on every call: `Runtime.selector` is memoized per selector name and `msg_send*` bindings are memoized per `Ctypes.fn` signature using lock-free bounded `Atomic` hash tables, while `release` / `autorelease` / `alloc` / `retain` / `init` / `new_string` are pre-bound at module initialisation (#5).

- `SharedEvent.wait_until_signaled_value` releases the OCaml runtime lock while waiting, allowing other OCaml threads and stop-the-world GC sections to proceed (ahrefs/ocannl#2090).

- `LogState.add_log_handler` kept only its OCaml closure alive, not the ctypes block literal Metal holds a pointer to (Metal's `Block_copy` of a global-flagged block keeps the original pointer). Once the GC reclaimed the struct, the next log message crashed the process (SEGV or bus error, 6 of 6 runs under GC churn). The block is now kept in the log state's lifetime.

## [0.1.1.1] -- 2025-07-18

### Changed

- Removed dependency on `ppx_sexp_conv` and its large JaneStreet dependency cone (`base`, `ppx_jane`, etc.). Still depends on `sexplib0`.

## [0.1.1] -- 2025-07-17

### Added

- Bound `Runtime.Objc.id` to `id`.
- `send_msg_suspended` in vendored Runtime code.

### Changed

- Vendored `camlkit-base.Runtime` with modifications; removed dependency on `camlkit-base`. Removed static configuration.
- Migrated tests away from `ppx_expect`.
- Removed text files copied from official Metal documentation.

### Fixed

- Restored joint behavior for `Foreign.funptr` config for `Block` (camlkit issues #9 and #10).
- Corrected `os_log` max args warning.

## [0.1.0.1] -- 2025-05-07

### Added

- Running tests in opam repo CI.

### Fixed

- Don't rely on device name in tests; list properties of all devices.
- Graceful handling on older-than-supported systems (partial functionality without hard failure).
- Syntax for opam `with-test`.

## [0.1.0] -- 2025-05-06

### Added

- Coverage of most of the general computation related parts of the Metal framework (mostly Gemini-generated with Claude-generated tests).
- Careful lifetime management.
- GitHub actions.
- `MTLCopyAllDevices`
- More complete coverage for `MTLCompileOptions`.
- README (Claude-generated)
- `MTLCommandQueueDescriptor`
- Logging from inside kernels: `LogState` etc.
- Debug logging of all msg_send calls.

### Fixed

- Lifetime for logging handlers.
