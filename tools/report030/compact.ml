(* One private integer input per named leaf. The same index addresses
   its sole reader for the lifetime of this graph. No input lookup,
   rebinding, projections, history or changing the set of readers. *)
type input = { mutable raw : int }

let adapton () =
  let sources = Array.map (fun raw -> {raw}) initial in
  let make id f x = bind (thunk_name (thunk (Symbol.nat id) f x)) in
  let leaf s = quantize s.raw in
  let leaves = Array.mapi (fun i s -> make (n+1+i) leaf s) sources in
  let edit (i,v) =
    let src = sources.(i) in
    if src.raw <> v then (
      let s = target leaves.(i) in
      src.raw <- v;
      let t = thunk_of s in
      (* Coalesce writes before demand. The old observed value remains
         on the parent's edge until repair. *)
      if Option.is_some t.result then (
        t.result <- None;
        signal s None no_id)) in
