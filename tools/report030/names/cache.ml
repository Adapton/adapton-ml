(* Per replay. Hashes select buckets only. Full symbol structure decides equality. *)
module Intern = Hashtbl.Make(struct
  type t = kind
  let equal a b = a = b
  let hash = function
    | Nat n -> n land max_int
    | Text s -> Hashtbl.hash s
    | Call (a,b) -> (a.h lxor (b.h * 31)) land max_int
    | Tag (a,b) -> (a.h lxor (b.h * 31) lxor 1) land max_int
end)
let cache = lazy (Intern.create SIZE)
let active = ref false
let make kind =
 match kind with
 | CASES when !active ->
   let table=Lazy.force cache in
   (match Intern.find_opt table kind with
    | Some s -> s
    | None -> let s=construct kind in Intern.add table kind s; s)
 | _ -> construct kind
