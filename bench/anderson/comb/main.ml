(* Fixed comb with unit spine links. See docs/anderson/suite/CHUNKS.md. *)
open Adapton

external now : unit -> int = "anderson_ns"

(* Alternating spine and pendant weights. With all links present, composing
   the transfers x -> weight + x reduces to addition. *)
let scan vertices =
  let result = ref 0 in
  for i = 0 to Array.length vertices / 2 - 1 do
    result := !result + vertices.(2*i) + vertices.(2*i+1)
  done;
  !result

let rake c = scan (get c)
let compress (a,b) =
  let left = force a in
  left + force b

let rec tree cells id lo len =
  let name = Symbol.nat id in
  if len = 1 then thunk name rake cells.(lo) else
  let half = len / 2 in
  let a = tree cells (id*2) lo half in
  let b = tree cells (id*2+1) (lo+half) half in
  thunk name compress (a,b)

let () =
  let width = int_of_string Sys.argv.(1) in
  let next () = int_of_string (read_line ()) in
  let n = next () in
  assert (n > 0 && n land (n-1) = 0);
  assert (width >= 0 && width <= n && width land (width-1) = 0);
  let vertices = Array.make (2*n) 1 in
  let trace = Array.init (next ()) (fun _ ->
    Array.init (next ()) (fun _ -> let i = next () in i, next ())) in
  set_mode Timing;
  let chunk i = Array.sub vertices (2*i*width) (2*width) in
  let graph = lazy (
    let cells = Array.init (n/width) (fun i -> cell (Symbol.nat (2*n+i)) (chunk i)) in
    cells, tree cells 1 0 (n/width)) in
  let samples = Array.map (fun batch ->
    let start = now () in
    Array.iter (fun (i,v) -> vertices.(2*i+1) <- v) batch;
    let answer =
      if width = 0 then scan vertices else (
        let cells, root = Lazy.force graph in
        (* Sorted writes let us commit each touched chunk once. *)
        let previous = ref (-1) in
        Array.iter (fun (i,_) ->
          let j = i / width in
          if j <> !previous then (
            put cells.(j) (chunk j);
            previous := j)) batch;
        force root) in
    now () - start, answer) trace in
  Array.iter (fun (ns,answer) -> Printf.printf "%d,%d\n" ns answer) samples
