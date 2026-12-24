(* Experimental handles for a single block of integer inputs named 1..n.
   A handle stores only an identity. Slots belong to the current graph.
   Scratch inherits the identity but remaps slots and copies packed values. *)
module Inputs : sig
  type t
  val create : packed:bool -> int array -> t
  val read : t -> int -> int
  val write : t -> int -> int -> unit
end = struct
  type t = unit ref

  let create ~packed initial =
    let n = Array.length initial in
    if !e.stack <> [] || !e.space <> None || !g.bank <> None ||
       ST.length !g.slots <> 0 then invalid_arg "expected empty outer graph";
    let owner = ref () in
    let packed = packed && not (history_mode ()) in
    let raw, cells =
      if packed then (
        !g.nodes <- n;
        !e.meta <- !e.meta + n;
        if !counting then st.puts <- st.puts + n;
        Array.copy initial, Array.make n nowhere)
      else (
        g := { !g with slots = ST.create (n+48) };
        [||], Array.mapi (fun i v ->
          let s = install ~poke:false (Symbol.nat (i+1)) (N_cell (Obj.repr v)) in
          if !counting then st.puts <- st.puts + 1;
          s) initial)
    in
    !g.bank <- Some { owner; raw; cells };
    owner

  let current h =
    match !g.bank with
    | Some b when h == b.owner -> b
    | _ -> invalid_arg "stale input block"

  let read h i =
    let b = current h in
    let s = b.cells.(i) in
    if not (observing ()) then get (cell_at (Symbol.nat (i+1)))
    else (
      !e.meta <- !e.meta + 1;
      if !counting then st.gets <- st.gets + 1;
      if s == nowhere then b.raw.(i)
      else match s.node with N_cell v -> Obj.obj v | _ -> fail "expected input cell")

  let write h i v =
    let b = current h in
    let s = b.cells.(i) in
    if not (observing ()) then put (cell_at (Symbol.nat (i+1))) v
    else (
      if s == nowhere then (
        (* Neither a reader nor an allocation edge can exist before promotion. *)
        b.raw.(i) <- v;
        !e.meta <- !e.meta + 1)
      else ignore (install_slot ~poke:false s.name (N_cell (Obj.repr v)) s);
      if !counting then st.puts <- st.puts + 1)
end

let check_inputs packed =
  let rejects f = match f () with
    | exception Invalid_argument _ -> ()
    | _ -> failwith "accepted invalid handle" in
  set_mode Performance;
  let h = Inputs.create ~packed [|3;4;5|] in
  assert (graph_size () = (3,0));
  rejects (fun () -> Inputs.create ~packed [|0|]);
  rejects (fun () -> Inputs.read h 3);
  let c = cell_at (Symbol.nat 1) in
  let watch = thunk (Symbol.text "watch") (fun () -> Inputs.read h 0) () in
  assert (force watch = 3);
  put c 7; assert (force watch = 7);
  Inputs.write h 0 8; assert (force watch = 8 && get c = 8);
  within_space (Symbol.text "other") (fun () ->
    ignore (cell (Symbol.nat 1) 42); assert (Inputs.read h 0 = 8));
  scratch (fun () ->
    Inputs.write h 0 9; Inputs.write h 1 10;
    assert (force watch = 9 && get (cell_at (Symbol.nat 2)) = 10);
    scratch (fun () -> Inputs.write h 1 11; assert (Inputs.read h 1 = 11));
    assert (Inputs.read h 1 = 10));
  assert (force watch = 8 && Inputs.read h 1 = 4);
  let escaped = scratch (fun () -> reset (); Inputs.create ~packed [|12|]) in
  rejects (fun () -> Inputs.write escaped 0 0);
  reset ();
  let fresh = Inputs.create ~packed [|6|] in
  rejects (fun () -> Inputs.read h 0);
  rejects (fun () -> Inputs.write h 0 0);
  assert (Inputs.read fresh 0 = 6);
  let log use_handles =
    set_mode History;
    rejects (fun () -> Inputs.read fresh 0);
    let read, write =
      if use_handles then (
        let x = Inputs.create ~packed [|1|] in
        (fun () -> Inputs.read x 0), Inputs.write x 0)
      else (
        let x = cell (Symbol.nat 1) 1 in
        (fun () -> get x), put x) in
    assert (read () = 1); write 1; write 2; assert (read () = 2);
    history ()
  in
  let expected = log false in
  assert (log true = expected)
