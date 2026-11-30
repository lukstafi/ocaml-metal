(* Lock-free bounded slot reservation shared by the selector and msg_send caches. *)
let try_reserve_slot count ~max_entries =
  let rec loop () =
    let n = Atomic.get count in
    if n >= max_entries then false
    else if Atomic.compare_and_set count n (n + 1) then true
    else loop ()
  in
  loop ()
