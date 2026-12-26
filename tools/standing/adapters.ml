(* Fixed graph controls for the Report 030 peer code. Create a new
   instance inside the timed constructor. Both use the peer's operators,
   output representation and wiring, including the environment chain. *)
open Adapton

module Fixed () = struct
  let next = ref 0
  let name () = incr next; Symbol.nat !next
  module Var = struct
    let create x = cell (name ()) x
    let watch v = thunk (name ()) get v
    let set = put
  end
  let const v = thunk (name ()) Fun.id v
  let map x ~f = thunk (name ()) (fun () -> f (force x)) ()
  let map2 x y ~f = thunk (name ()) (fun () ->
    let a = force x in f a (force y)) ()
  let all xs = thunk (name ()) (fun () -> Stdlib.List.map force xs) ()
  let structural t = t (* The ordinary engine compares structurally. *)
  let observe t = t
  let stabilize () = ()
  module Observer = struct let value_exn = force end
end

module Scheduled () = struct
  let r = Standing.create ~clock:(Symbol.text "clock")
  let group = Standing.group ()
  module Var = struct
    let create v = Standing.input r v
    let watch = Standing.watch
    let set = Standing.set
  end
  let const v = Var.watch (Var.create v)
  let map = Standing.map
  let map2 = Standing.map2
  let all = Standing.all
  let structural t = Standing.set_equal t (fun a b -> compare a b = 0); t
  let observe t = Standing.observe group (Standing.thunk ~name:(Symbol.text "result") t)
  let stabilize () = Standing.stabilize group
  module Observer = struct let value_exn = Standing.value end
end
