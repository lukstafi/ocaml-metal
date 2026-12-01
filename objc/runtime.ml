open C.Types
open Ctypes
open Foreign
open Unsigned
module Protocol = C.Functions.Protocol
module Inspect = Inspect
module Objc_type = Objc_type
module Define = Define

module Sel = struct
  include C.Functions.Sel

  let register_typed_name = fun _ _ -> assert false
end

module Object = struct
  include C.Functions.Object

  (** Reads the value of an Id instance variable in an object. *)
  let get_ivar =
    let raw = foreign "object_getIvar" (id @-> _Ivar @-> returning id) in
    fun ~self ~ivar -> raw self ivar

  (** Sets the value of an instance variable in an object. object_setIvar is faster than
      object_setInstanceVariable if the Ivar for the instance variable is already known. *)
  let set_ivar =
    let raw = foreign "object_setIvar" (id @-> _Ivar @-> id @-> returning void) in
    fun ~self ~ivar value -> raw self ivar value

  (** Obtains the value of an instance variable of a class instance. *)
  let get_instance_variable ~self ~name ~value_ptr ~typ =
    foreign "object_getInstanceVariable"
      (id @-> string @-> ptr typ @-> returning _Ivar)
      self name value_ptr

  (** Changes the value of an instance variable of a class instance. *)
  let set_instance_variable =
    let raw =
      foreign "object_setInstanceVariable" (id @-> string @-> ptr void @-> returning _Ivar)
    in
    fun ~self ~name ~value -> raw self name value

  (** Returns pointer to an ivar in object [self] *)
  let ivar_ptr ~self ~ivar_name =
    C.Functions.Class.get_instance_variable (get_class self) ivar_name
    |> C.Functions.Ivar.get_offset |> Ptrdiff.to_nativeint
    |> Nativeint.add (self |> to_voidp |> raw_address_of_ptr)
    |> ptr_of_raw_address

  (** Returns the ivar name capitalized, prefixed by "set", suffixed by ":" *)
  let setter_name_of_ivar ivar_name = "set" ^ String.capitalize_ascii ivar_name ^ ":"
end

(** Registers a method with the Objective-C runtime system, maps the method name to a selector, and
    returns the selector value. If the method name has already been registered, this function simply
    returns the selector. *)
let selector =
  let num_buckets = 256 in
  let mask = num_buckets - 1 in
  let max_entries = 4096 in
  let buckets = Array.init num_buckets (fun _ -> Atomic.make []) in
  let count = Atomic.make 0 in
  let rec assoc_find name = function
    | [] -> None
    | (k, v) :: rest -> if String.equal k name then Some v else assoc_find name rest
  in
  let rec lookup name bucket = function
    | [] ->
        let sel = Sel.register_name name in
        let rec insert reserved =
          let old = Atomic.get bucket in
          match assoc_find name old with
          | Some existing ->
              if reserved then Atomic.decr count;
              existing
          | None ->
              let reserved = reserved || Cache_util.try_reserve_slot count ~max_entries in
              if not reserved then sel
              else if Atomic.compare_and_set bucket old ((name, sel) :: old) then sel
              else insert true
        in
        insert false
    | (k, v) :: rest -> if String.equal k name then v else lookup name bucket rest
  in
  fun name ->
    let bucket = buckets.(Hashtbl.hash name land mask) in
    lookup name bucket (Atomic.get bucket)

(** Returns the selector name as string. *)
let string_of_selector = Sel.get_name

let to_selector p = to_voidp p |> coerce (ptr void) _SEL

module Objc = struct
  include C.Functions.Objc
  include C.Types
  include Ctypes
  include Unsigned
  include Signed

  (** This module extends Ctypes with types and functions specific to Objective-C. *)

  module Objc_super = struct
    type t

    let t : t structure typ = structure "objc_super"
    let receiver = field t "receiver" id
    let super_class = field t "super_class" _Class
    let () = seal t

    let make self =
      let self_class = Object.get_class self in
      let sup_cls = C.Functions.Class.get_superclass self_class and d = make t in
      setf d receiver self;
      (if C.Functions.Class.is_meta_class self_class then Object.get_class sup_cls else sup_cls)
      |> setf d super_class;
      allocate t d
  end

  include (
    struct
      (* Memoize Foreign.foreign bindings by Ctypes.fn signature rather than by selector alone:
         Objective-C selectors are untyped across classes (and callers may view the same selector
         at different ctypes signatures), whereas objc_msgSend's libffi callspec depends only on
         the signature and dispatch variant. Lock-free Atomic buckets avoid a threads dependency
         (for OCaml 4.14 compatibility) and cannot deadlock if a GC finaliser runs mid-update.
         Only standard built-in Ctypes views and sealed aggregates whose fields are recursively
         cache-safe (plus the six opaque ObjC runtime structs) are strongly cached, so
         caller-defined views closing over caller-owned resources—directly or inside aggregate
         fields—remain reclaimable by the GC. *)
      let std_views =
        let repr_of : type a. a Ctypes_static.typ -> Obj.t option = function
          | Ctypes_static.View v -> Some (Obj.repr v)
          | _ -> None
        in
        List.filter_map
          (fun (Ctypes_static.BoxedType t) -> repr_of t)
          [
            Ctypes_static.BoxedType Ctypes.string;
            Ctypes_static.BoxedType Ctypes.string_opt;
            Ctypes_static.BoxedType Ctypes.intptr_t;
            Ctypes_static.BoxedType Ctypes.uintptr_t;
            Ctypes_static.BoxedType Ctypes.ptrdiff_t;
          ]

      let std_opaque_structs =
        let repr_of : type a. a Ctypes_static.typ -> Obj.t option = function
          | Ctypes_static.Struct s -> Some (Obj.repr s)
          | _ -> None
        in
        List.filter_map
          (fun (Ctypes_static.BoxedType t) -> repr_of t)
          [
            Ctypes_static.BoxedType objc_class;
            Ctypes_static.BoxedType objc_object;
            Ctypes_static.BoxedType objc_method;
            Ctypes_static.BoxedType objc_selector;
            Ctypes_static.BoxedType objc_ivar;
            Ctypes_static.BoxedType objc_protocol;
          ]

      (* Validate cacheability on cache misses with a single shared [visited] set across the whole
         signature so each aggregate descriptor's fields are expanded at most once (avoiding
         exponential re-traversal on shared-child DAGs). Soundness: validation is a strict
         conjunction over all reachable descriptors, so a descriptor can only be re-encountered if
         no earlier node failed, and any in-progress ancestor still validates its remaining fields
         before the root can return [true]. *)
      let is_cacheable_fn (type a) (fn : a Ctypes_static.fn) : bool =
        let visited = ref [] in
        let rec check_typ : type b. b Ctypes_static.typ -> bool =
         fun t ->
          (match t with
          | Ctypes_static.Void -> true
          | Ctypes_static.Primitive _ -> true
          | Ctypes_static.Pointer inner -> check_typ inner
          | Ctypes_static.Funptr f -> check_fn f
          | Ctypes_static.Struct s -> (
              let rs = Obj.repr s in
              if List.memq rs !visited || List.memq rs std_opaque_structs then true
              else
                match s.Ctypes_static.spec with
                | Ctypes_static.Incomplete _ -> false
                | Ctypes_static.Complete _ ->
                    visited := rs :: !visited;
                    List.for_all
                      (fun (Ctypes_static.BoxedField f) -> check_typ f.Ctypes_static.ftype)
                      s.Ctypes_static.fields)
          | Ctypes_static.Union u -> (
              let ru = Obj.repr u in
              if List.memq ru !visited then true
              else
                match u.Ctypes_static.uspec with
                | None -> false
                | Some _ ->
                    visited := ru :: !visited;
                    List.for_all
                      (fun (Ctypes_static.BoxedField f) -> check_typ f.Ctypes_static.ftype)
                      u.Ctypes_static.ufields)
          | Ctypes_static.Abstract _ -> true
          | Ctypes_static.View v -> List.memq (Obj.repr v) std_views
          | Ctypes_static.Array (inner, _) -> check_typ inner
          | Ctypes_static.OCaml _ -> true
          | Ctypes_static.Bigarray _ -> false
          | _ -> false)
            [@warning "-11"]
        and check_fn : type b. b Ctypes_static.fn -> bool = function
          | Ctypes_static.Returns t -> check_typ t
          | Ctypes_static.Function (a, r) -> check_typ a && check_fn r
        in
        check_fn fn

      let combine_hash h x = (h * 65599) + x

      let rec hash_typ : type a. a Ctypes_static.typ -> int =
       fun t ->
        (match t with
        | Ctypes_static.Void -> 1
        | Ctypes_static.Primitive p -> combine_hash 2 (Hashtbl.hash p)
        | Ctypes_static.Pointer inner -> combine_hash 3 (hash_typ inner)
        | Ctypes_static.Funptr f -> combine_hash 4 (hash_fn f)
        | Ctypes_static.Struct s -> combine_hash 5 (Hashtbl.hash s.Ctypes_static.tag)
        | Ctypes_static.Union u -> combine_hash 6 (Hashtbl.hash u.Ctypes_static.utag)
        | Ctypes_static.Abstract a -> combine_hash 7 (Hashtbl.hash a.Ctypes_static.aname)
        | Ctypes_static.View v -> combine_hash 8 (hash_typ v.Ctypes_static.ty)
        | Ctypes_static.Array (inner, n) -> combine_hash (combine_hash 11 n) (hash_typ inner)
        | Ctypes_static.OCaml Ctypes_static.String -> 12
        | Ctypes_static.OCaml Ctypes_static.Bytes -> 13
        | Ctypes_static.OCaml Ctypes_static.FloatArray -> 14
        | Ctypes_static.Bigarray _ -> 15
        | _ -> 16)
          [@warning "-11"]

      and hash_fn : type a. a Ctypes_static.fn -> int = function
        | Ctypes_static.Returns t -> combine_hash 17 (hash_typ t)
        | Ctypes_static.Function (a, r) -> combine_hash (combine_hash 19 (hash_typ a)) (hash_fn r)

      let rec eq_typ : type a b. a Ctypes_static.typ -> b Ctypes_static.typ -> bool =
       fun t1 t2 ->
        match (t1, t2) with
        | Ctypes_static.Void, Ctypes_static.Void -> true
        | Ctypes_static.Primitive p1, Ctypes_static.Primitive p2 -> Obj.repr p1 == Obj.repr p2
        | Ctypes_static.Pointer p1, Ctypes_static.Pointer p2 -> eq_typ p1 p2
        | Ctypes_static.Funptr f1, Ctypes_static.Funptr f2 -> eq_fn f1 f2
        | Ctypes_static.Struct s1, Ctypes_static.Struct s2 -> Obj.repr s1 == Obj.repr s2
        | Ctypes_static.Union u1, Ctypes_static.Union u2 -> Obj.repr u1 == Obj.repr u2
        | Ctypes_static.Abstract a1, Ctypes_static.Abstract a2 -> Obj.repr a1 == Obj.repr a2
        | Ctypes_static.View v1, Ctypes_static.View v2 -> Obj.repr v1 == Obj.repr v2
        | Ctypes_static.Array (t1, n1), Ctypes_static.Array (t2, n2) ->
            Int.equal n1 n2 && eq_typ t1 t2
        | Ctypes_static.OCaml Ctypes_static.String, Ctypes_static.OCaml Ctypes_static.String
        | Ctypes_static.OCaml Ctypes_static.Bytes, Ctypes_static.OCaml Ctypes_static.Bytes
        | ( Ctypes_static.OCaml Ctypes_static.FloatArray,
            Ctypes_static.OCaml Ctypes_static.FloatArray ) ->
            true
        | Ctypes_static.Bigarray _, Ctypes_static.Bigarray _ -> false
        | _, _ -> false

      and eq_fn : type a b. a Ctypes_static.fn -> b Ctypes_static.fn -> bool =
       fun f1 f2 ->
        match (f1, f2) with
        | Ctypes_static.Returns t1, Ctypes_static.Returns t2 -> eq_typ t1 t2
        | Ctypes_static.Function (a1, r1), Ctypes_static.Function (a2, r2) ->
            eq_typ a1 a2 && eq_fn r1 r2
        | _, _ -> false

      type 'recv entry =
        | Entry : {
            hash : int;
            typ : 'a Ctypes_static.fn;
            fn : 'recv -> selector_t -> 'a;
          }
            -> 'recv entry

      type 'recv cache = {
        buckets : 'recv entry list Atomic.t array;
        count : int Atomic.t;
        build : 'a. 'a Ctypes_static.fn -> 'recv -> selector_t -> 'a;
      }

      let num_buckets = 128
      let mask = num_buckets - 1
      let max_entries = 1024
      let make_buckets () = Array.init num_buckets (fun _ -> Atomic.make [])

      let rec find_opt :
          type a recv.
          int -> a Ctypes_static.fn -> recv entry list -> (recv -> selector_t -> a) option =
       fun h typ -> function
        | [] -> None
        | Entry e :: rest ->
            if Int.equal e.hash h && eq_fn e.typ typ then
              (* Sound: [eq_fn e.typ typ] witnesses that [e.typ] and [typ] denote the exact same
                 [Ctypes.fn] type ['a], including identical views, structs, and primitives. *)
              Some (Obj.magic e.fn : recv -> selector_t -> a)
            else find_opt h typ rest

      let cache_get : type a recv. recv cache -> a Ctypes_static.fn -> recv -> selector_t -> a =
       fun cache typ ->
        let h = hash_fn typ in
        let bucket = cache.buckets.(h land mask) in
        let rec lookup = function
          | [] ->
              let fn = cache.build typ in
              (* Validate only on cache miss: every entry already in the bucket passed
                 [is_cacheable_fn] before publication. *)
              if not (is_cacheable_fn typ) then fn
              else
                let entry = Entry { hash = h; typ; fn } in
                let rec insert reserved =
                  let old = Atomic.get bucket in
                  match find_opt h typ old with
                  | Some existing ->
                      if reserved then Atomic.decr cache.count;
                      existing
                  | None ->
                      let reserved =
                        reserved || Cache_util.try_reserve_slot cache.count ~max_entries
                      in
                      if not reserved then fn
                      else if Atomic.compare_and_set bucket old (entry :: old) then fn
                      else insert true
                in
                insert false
          | Entry e :: rest ->
              if Int.equal e.hash h && eq_fn e.typ typ then
                (Obj.magic e.fn : recv -> selector_t -> a)
              else lookup rest
        in
        lookup (Atomic.get bucket)

      let msg_send_cache : object_t cache =
        {
          buckets = make_buckets ();
          count = Atomic.make 0;
          build = (fun typ -> foreign "objc_msgSend" (id @-> _SEL @-> typ));
        }

      let msg_send_suspended_cache : object_t cache =
        {
          buckets = make_buckets ();
          count = Atomic.make 0;
          build =
            (fun typ -> foreign ~release_runtime_lock:true "objc_msgSend" (id @-> _SEL @-> typ));
        }

      let msg_send_super_cache : Objc_super.t structure ptr cache =
        {
          buckets = make_buckets ();
          count = Atomic.make 0;
          build = (fun typ -> foreign "objc_msgSendSuper" (ptr Objc_super.t @-> _SEL @-> typ));
        }

      let msg_send_stret_cache : object_t cache =
        {
          buckets = make_buckets ();
          count = Atomic.make 0;
          build = (fun typ -> foreign "objc_msgSend_stret" (id @-> _SEL @-> typ));
        }

      let msg_send ~self ~cmd ~typ = cache_get msg_send_cache typ self cmd
      let msg_send_suspended ~self ~cmd ~typ = cache_get msg_send_suspended_cache typ self cmd

      let msg_send_super ~self ~cmd ~typ =
        let objc_super = Objc_super.make self in
        cache_get msg_send_super_cache typ objc_super cmd

      let msg_send_vo =
        let fn = cache_get msg_send_cache (returning id) in
        fun ~self ~cmd -> fn self cmd

      let msg_send_ov =
        let fn = cache_get msg_send_cache (id @-> returning void) in
        fun ~self ~cmd -> fn self cmd

      let msg_send_stret ~self ~cmd ~typ ~return_type =
        match Arch.current with
        | Amd64 -> (
            match sizeof return_type with
            | 2 | 4 | 8 | 16 -> msg_send ~self ~cmd ~typ
            | _ -> cache_get msg_send_stret_cache typ self cmd)
        | Arm64 -> msg_send ~self ~cmd ~typ
    end :
      sig
        (** Sends a message with a simple return value to an instance of a class. *)
        val msg_send : self:object_t -> cmd:selector_t -> typ:'a fn -> 'a

        (** Sends a message with a simple return value to an instance of a class, releasing the
            runtime lock to avoid blocking other threads. *)
        val msg_send_suspended : self:object_t -> cmd:selector_t -> typ:'a fn -> 'a

        (** Sends a message with a simple return value to the superclass of an instance of a class.
        *)
        val msg_send_super : self:object_t -> cmd:selector_t -> typ:'a fn -> 'a

        (** Shortcut for type [void @-> id] *)
        val msg_send_vo : self:object_t -> cmd:selector_t -> object_t

        (** Shortcut for type [id @-> void] *)
        val msg_send_ov : self:object_t -> cmd:selector_t -> object_t -> unit

        (** Sends a message with a data-structure return value to an instance of a class. *)
        val msg_send_stret :
          self:object_t -> cmd:selector_t -> typ:'a fn -> return_type:'b typ -> 'a
      end)

  (** Returns a pointer to the C value named by [name] or [null] if the symbol cannot be resolved.
  *)
  let foreign_value_or_null name ty = try foreign_value name ty with _ -> from_voidp ty null
end

let nsstring_class = Objc.get_class "NSString"
let nil = coerce (ptr void) Objc.id null
let is_nil = is_null

(** Returns a new instance of the receiving class. *)
let alloc =
  let cmd = selector "alloc" in
  fun self -> Objc.msg_send_vo ~self ~cmd

(** Allocates a new instance of the receiving class, sends it an init message, and returns the
    initialized object. *)
let _new_ =
  let cmd = selector "new" in
  fun self -> Objc.msg_send_vo ~self ~cmd

(** Implemented by subclasses to initialize a new object (the receiver) immediately after memory for
    it has been allocated. *)
let init =
  let cmd = selector "init" in
  fun self -> Objc.msg_send_vo ~self ~cmd

(** Returns the object returned by copyWithZone: *)
let _copy_ =
  let cmd = selector "copy" in
  fun self -> Objc.msg_send_vo ~self ~cmd

(** Increments the receiver’s reference count. *)
let retain =
  let cmd = selector "retain" in
  fun self -> Objc.msg_send_vo ~self ~cmd

include (
  struct
    (* Pre-bind once at module initialisation so GC finalisers never touch any cache or allocate
       ctypes FFI descriptors during collection. *)
    let send_void = foreign "objc_msgSend" (id @-> _SEL @-> returning void)
    let sel_release = selector "release"
    let sel_autorelease = selector "autorelease"
    let release self = send_void self sel_release
    let autorelease self = send_void self sel_autorelease
  end :
    sig
      (** Decrements the receiver’s reference count. *)
      val release : object_t -> unit

      (** Decrements the receiver’s retain count at the end of the current autorelease pool block.
      *)
      val autorelease : object_t -> unit
    end)

(** Release ObjC object when OCaml ptr is garbage collected. *)
let gc_autorelease self =
  Gc.finalise release self;
  self

(** Allocates an object given a class name. *)
let alloc_object class_name = alloc (Objc.get_class class_name)

(** Allocates an object and sends it [init] and [gc_autorelease]. *)
let new_object class_name = alloc_object class_name |> init |> gc_autorelease

(** Creates a new NSString object released by OCaml's GC.

    The string is created with [alloc] + [initWithUTF8String:], so the GC finaliser owns its single
    +1 reference. (A convenience constructor such as [stringWithUTF8String:] returns an autoreleased,
    non-owned object: releasing it from a finaliser over-releases it once the enclosing autorelease
    pool drains.) *)
let new_string =
  let send = foreign "objc_msgSend" (id @-> _SEL @-> string @-> returning id) in
  let cmd = selector "initWithUTF8String:" in
  fun str -> send (alloc nsstring_class) cmd str |> gc_autorelease

(** Pushes a new autorelease pool, returning a token for {!autorelease_pool_pop}.

    Autorelease pools form a stack on the native thread, not on the OCaml fiber or systhread
    abstraction above it: pop each token on the thread that pushed it, in LIFO order. *)
let autorelease_pool_push = foreign "objc_autoreleasePoolPush" (void @-> returning (ptr void))

(** Pops (drains) the autorelease pool identified by the token from {!autorelease_pool_push}.

    Draining can drop the last reference to an object whose deallocation calls back into OCaml
    (e.g. a no-copy [MTLBuffer]'s deallocator block), so the OCaml runtime lock is released for the
    duration of the call. *)
let autorelease_pool_pop =
  foreign ~release_runtime_lock:true "objc_autoreleasePoolPop" (ptr void @-> returning void)

(** [with_autorelease_pool f] runs [f ()] inside a fresh autorelease pool that is drained when [f]
    returns or raises.

    [f] must not suspend to a scheduler that interleaves other fibers on the same native thread
    (e.g. an effects-based scheduler): another fiber's pool pushed meanwhile would be drained when
    this one is popped. *)
let with_autorelease_pool f =
  let pool = autorelease_pool_push () in
  Fun.protect ~finally:(fun () -> autorelease_pool_pop pool) f

(** [own_autoreleased f] runs [f ()], which returns an autoreleased (non-owned) object, inside a
    local autorelease pool, and retains the result before the pool drains. The returned object
    carries a +1 reference owned by the caller (e.g. for {!gc_autorelease}), whatever autorelease
    pool, if any, the calling thread has in place. *)
let own_autoreleased f =
  with_autorelease_pool (fun () ->
      let obj = f () in
      if is_nil obj then obj else retain obj)

(** Sends a message with a simple return value to an instance of a class. *)
let msg_send cmd ~self ~args ~return =
  let typ = Objc_type.method_typ ~args return in
  Objc.msg_send ~self ~cmd ~typ

(** Sends a message with a simple return value to the superclass of an instance of a class. *)
let msg_super cmd ~self ~args ~return =
  let typ = Objc_type.method_typ ~args return in
  Objc.msg_send_super ~self ~cmd ~typ

(** Returns the value of an ivar reading it directly. *)
let get_ivar : type a. string -> a Objc_type.t -> object_t -> a =
 fun ivar_name t self ->
  match t with
  | Objc_type.Id ->
      let ivar = C.Functions.Class.get_instance_variable (Object.get_class self) ivar_name in
      Object.get_ivar ~self ~ivar
  | _ ->
      let typ = Objc_type.value_typ t in
      !@(Object.ivar_ptr ~self ~ivar_name |> coerce (ptr void) (ptr typ))

(** Sets the value of an ivar writing it directly. *)
let set_ivar : type a. string -> a -> a Objc_type.t -> object_t -> unit =
 fun ivar_name value t self ->
  match t with
  | Objc_type.Id ->
      let ivar = C.Functions.Class.get_instance_variable (Object.get_class self) ivar_name
      and typ = Objc_type.value_typ t in
      Object.set_ivar ~self ~ivar (coerce typ id value)
  | _ ->
      let typ = Objc_type.value_typ t in
      Object.ivar_ptr ~self ~ivar_name |> from_voidp typ <-@ value

let get_property prop_name typ self =
  Objc.(msg_send ~self ~cmd:(selector prop_name) ~typ:(returning typ))

let set_property prop_name value typ self =
  let cmd = selector (Object.setter_name_of_ivar prop_name) in
  Objc.(msg_send ~self ~cmd ~typ:(typ @-> returning void)) value

module Property = struct
  open Objc
  open Object
  open Define

  (** Get the value of a property. *)
  let get prop_name typ = get_property prop_name (Objc_type.value_typ typ)

  (** Set the value of a property. *)
  let set prop_name value typ = set_property prop_name value (Objc_type.value_typ typ)

  (** Getter for non-object values. *)
  let getter ~typ ~enc ivar_name =
    let cmd = selector ivar_name
    and imp self _cmd = !@(ivar_ptr ~self ~ivar_name |> from_voidp typ) in
    method_spec ~cmd ~typ:(returning typ) ~enc imp

  (** Setter for non-object values. *)
  let setter ?(notify_change = false) ~typ ~enc ivar_name =
    let cmd = selector (setter_name_of_ivar ivar_name) and key = new_string ivar_name in
    let imp self _cmd value =
      if notify_change then msg_send_ov ~self ~cmd:(selector "willChangeValueForKey:") key;

      ivar_ptr ~self ~ivar_name |> from_voidp typ <-@ value;

      if notify_change then msg_send_ov ~self ~cmd:(selector "didChangeValueForKey:") key
    in
    method_spec ~cmd ~typ:(typ @-> returning void) ~enc imp

  (** Getter for object values. *)
  let obj_getter ~typ ~enc ivar_name =
    let cmd = selector ivar_name
    and imp self _cmd =
      let ivar = C.Functions.Class.get_instance_variable (Object.get_class self) ivar_name in
      Object.get_ivar ~self ~ivar
    in
    method_spec ~cmd ~typ:(returning typ) ~enc imp

  (** Setter for object values. *)
  let obj_setter ?(assign = false) ?(copy = false) ?(notify_change = false) ~typ ~enc ivar_name =
    let cmd = selector (setter_name_of_ivar ivar_name) and key = new_string ivar_name in
    let imp self _cmd value =
      if (not assign) && not copy then value |> retain |> ignore;

      (* release old object *)
      let ivar = C.Functions.Class.get_instance_variable (Object.get_class self) ivar_name in
      assert (not (is_null ivar));
      Object.get_ivar ~self ~ivar |> release;

      if notify_change then msg_send_ov ~self ~cmd:(selector "willChangeValueForKey:") key;

      Object.set_ivar ~self ~ivar (if copy then _copy_ value else value);

      if notify_change then msg_send_ov ~self ~cmd:(selector "didChangeValueForKey:") key
    in
    method_spec ~cmd ~typ:(typ @-> returning void) ~enc imp

  (** Define a property getter and setter (unless [readonly] is [true]). *)
  let accessor_methods : type a.
      ?assign:bool ->
      ?copy:bool ->
      ?readonly:bool ->
      ?notify_change:bool ->
      string ->
      a Objc_type.t ->
      method_spec' list =
   fun ?(assign = false) ?(copy = false) ?(readonly = false) ?(notify_change = false) ivar_name t ->
    let typ = Objc_type.value_typ t and enc = Objc_type.encode_value t in
    match t with
    | Objc_type.Id ->
        if readonly then [ obj_getter ~typ ~enc ivar_name ]
        else
          [
            obj_getter ~typ ~enc ivar_name;
            obj_setter ~assign ~copy ~notify_change ~typ ~enc ivar_name;
          ]
    | _ ->
        if readonly then [ getter ~typ ~enc ivar_name ]
        else [ getter ~typ ~enc ivar_name; setter ~typ ~enc ~notify_change ivar_name ]

  (** Define a property with an ivar, getter, and setter (unless [readonly] is [true]). *)
  let define ?(retain = true) ?(copy = false) ?(readonly = false) ?(notify_change = false) name typ
      =
    prop_spec ~retain ~copy ~readonly ~notify_change ~typ name
end

module Class = struct
  include C.Functions.Class

  (* keep alive OCaml closures for defined methods *)
  let defined_method_roots = ref []

  let alignment_of_size size =
    let open Float in
    Size_t.to_int size |> of_int |> log2 |> round |> to_int |> UInt8.of_int

  let create_instance ?(extra_bytes = Size_t.of_int 0) cls = create_instance cls extra_bytes

  (** Adds a new method to a class with a given name and implementation. *)
  let add_method ~self ~cmd ~typ ~enc ?(runtime_lock = false) ?(thread_registration = false) imp =
    let method_t = id @-> _SEL @-> typ in
    let ty =
      _Class @-> _SEL
      @-> funptr ~runtime_lock ~thread_registration method_t
      @-> _Enc @-> returning bool
    in
    foreign "class_addMethod" ty self cmd imp enc

  (** Adds a new instance variable to a class. *)
  let add_ivar =
    let raw =
      foreign "class_addIvar" (_Class @-> string @-> size_t @-> uint8_t @-> _Enc @-> returning bool)
    in
    fun ~self ~name ~size ~enc -> raw self name size (alignment_of_size size) enc

  (** Defines a new class and registers it with the Objective-C runtime. *)
  let define ?(superclass = C.Functions.Objc.get_class "NSObject") ?(protocols = []) ?(ivars = [])
      ?(properties = []) ?(methods = []) ?(class_methods = []) name =
    let self = C.Functions.Objc.allocate_class ~superclass name in
    let add_method' (Define.MethodSpec { cmd; typ; imp; enc; runtime_lock; thread_registration }) =
      assert (add_method ~self ~runtime_lock ~thread_registration ~cmd ~typ ~enc imp);
      defined_method_roots := Root.create imp :: !defined_method_roots
    in
    assert (not (is_null self));

    methods |> List.iter add_method';

    properties
    |> List.iter (fun (Define.PropSpec { name; typ = t; retain; copy; readonly; notify_change }) ->
           let typ = Objc_type.value_typ t
           and enc = Objc_type.encode_value t
           and assign = not retain in
           let size = Size_t.of_int (sizeof typ) in
           assert (add_ivar ~self ~name ~size ~enc);
           Property.accessor_methods ~assign ~copy ~readonly ~notify_change name t
           |> List.iter add_method');

    protocols
    |> List.iter (fun proto ->
           assert (not (is_null proto));
           assert (add_protocol self proto));

    ivars
    |> List.iter (fun (Define.IvarSpec { name; typ; enc }) ->
           let size = Size_t.of_int (sizeof typ) in
           assert (add_ivar ~self ~name ~size ~enc));

    C.Functions.Objc.register_class self;

    if List.length class_methods > 0 then (
      let metaclass = C.Functions.Objc.get_meta_class name in
      assert (not (is_null metaclass));
      class_methods
      |> List.iter
         @@ fun (Define.MethodSpec { cmd; typ; imp; enc; runtime_lock; thread_registration }) ->
         assert (add_method ~self:metaclass ~runtime_lock ~thread_registration ~cmd ~typ ~enc imp);
         defined_method_roots := Root.create imp :: !defined_method_roots);

    self
end

module Bitmask = struct
  (** Represents a set of options or flags using a single integer value. *)

  let of_list = List.fold_left Int.logor Int.zero
  let of_list' = List.fold_left ULLong.logor ULLong.zero
  let ( + ) = Int.logor
end

module Block_descriptor = struct
  type t

  let t : t structure typ = structure "Block_descriptor"
  let reserved = field t "reserved" ullong
  let size = field t "size" ullong
  let () = seal t

  let make sz =
    let d = make t in
    setf d reserved (ULLong.of_int 0);
    setf d size (ULLong.of_int sz);
    d
end

module Block = struct
  (** Represents a single task or unit of behavior. Blocks are Objective-C objects, which means they
      can be added to collections like [NSArray] or [NSDictionary]. *)

  type t

  let t : t structure typ = structure "Block_literal_1"
  let isa = field t "isa" _Class
  let flags = field t "flags" int
  let reserved = field t "reserved" int
  let invoke = field t "invoke" (ptr void)
  let descriptor = field t "descriptor" (ptr Block_descriptor.t)
  let () = seal t
  let size = sizeof t
  let desc_ptr = allocate Block_descriptor.t (Block_descriptor.make size)
  let block_is_global = Int.(shift_left one 28)
  let self = Objc.get_class "__NSStackBlock__"

  include (
    struct
      (* Because [flags] carries [BLOCK_IS_GLOBAL], Objective-C's [Block_copy] returns the pointer
         unchanged instead of copying the literal to the ObjC heap. Tie the ctypes-managed struct's
         lifetime to [f] (mirroring ctypes's own [keep_alive] for the underlying libffi closure):
         heap-allocated closures hold the struct via [Gc.finalise]; statically allocated top-level
         functions cannot take a finaliser and live for the process, so their blocks are rooted in
         a lock-free [Atomic] list (domain-safe and without a [threads] dependency for OCaml 4.14).
      *)
      let static_blocks : Obj.t list Atomic.t = Atomic.make []

      let rec push_static_block blk =
        let old = Atomic.get static_blocks in
        if not (Atomic.compare_and_set static_blocks old (blk :: old)) then push_static_block blk

      let keep_alive_with ~owner block_ptr =
        try Gc.finalise (fun _ -> ignore (Sys.opaque_identity block_ptr)) owner
        with Invalid_argument _ -> push_static_block (Obj.repr block_ptr)

      let make' f ~typ =
        let b = make t in
        setf b isa self;
        setf b descriptor desc_ptr;
        setf b invoke (coerce (funptr ~runtime_lock:true ~thread_registration:true typ) (ptr void) f);
        setf b flags block_is_global;
        let block_ptr = addr b |> coerce (ptr t) (ptr void) in
        keep_alive_with ~owner:f block_ptr;
        block_ptr
    end :
      sig
        (** Create a global block from [f] using an explicit ctypes function signature [typ] (whose
            first argument is the implicit block [id]). Keeps the block literal struct alive for as
            long as [f] remains live (or for the process lifetime if [f] is a statically allocated
            function); callers must keep [f] alive while Objective-C may invoke the block. *)
        val make' : ('a -> 'b) -> typ:('a -> 'b) fn -> unit ptr
      end)

  (** Create a global block which encapsulates the code for execution at a later time. Keeps the
      block literal struct alive for as long as [f] remains live (or for the process lifetime if [f]
      is a statically allocated function); callers must keep [f] alive while Objective-C may invoke
      the block. *)
  let make f ~args ~return =
    let typ = Objc_type.method_typ ~args:(Objc_type.id :: args) return in
    make' f ~typ
end

module Method = struct
  include C.Functions.Method

  let invoke ~typ ~self m = foreign "method_invoke" (id @-> _Method @-> typ) self m

  let define ~cmd ~args ~return ?(runtime_lock = false) ?(thread_registration = false) imp =
    let typ = Objc_type.method_typ ~args return and enc = Objc_type.encode_method ~args return in
    Define.method_spec ~cmd ~typ ~enc ~runtime_lock ~thread_registration imp
end

module Ivar = struct
  include C.Functions.Ivar

  let define name typ =
    let typ = Objc_type.value_typ typ and enc = Objc_type.encode_value typ in
    Define.ivar_spec ~name ~typ ~enc
end

(* Exception handling *)

exception CamlNSException of string * string

(** Changes the top-level error handler. *)
let set_uncaught_exception_handler =
  foreign ~stub:true "NSSetUncaughtExceptionHandler"
    (funptr (id @-> returning void) @-> returning void)

let default_uncaught_exception_handler ex =
  let open Objc in
  let name = msg_send ~self:ex ~cmd:(selector "name") ~typ:(returning id)
  and reason = msg_send ~self:ex ~cmd:(selector "reason") ~typ:(returning id)
  and to_string self = msg_send ~self ~cmd:(selector "UTF8String") ~typ:(returning string) in
  Printf.eprintf "CamlNSException: %s -- %s\n%!" (to_string name) (to_string reason);
  raise @@ CamlNSException (to_string name, to_string reason)

let () =
  match Sys.backend_type with
  | Native -> (
      try set_uncaught_exception_handler default_uncaught_exception_handler with _ -> ())
  | _ -> ()
