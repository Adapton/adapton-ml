(* Sequential benchmark driver. See docs/anderson for the replay protocol. *)
open Adapton

external now : unit -> int = "anderson_ns"
let target = "incrementalreuse"
let mask = 0xffff_ffff

let distance word offset =
  let row = Array.init 17 Fun.id in
  for i = 0 to 15 do
    let diagonal = ref row.(0) in
    row.(0) <- i + 1;
    for j = 0 to 15 do
      let old = row.(j+1) in
      let mismatch = Bool.to_int (word.[offset+i] <> target.[j]) in
      row.(j+1) <- Int.min (!diagonal + mismatch) (1 + Int.min old row.(j));
      diagonal := old
    done
  done;
  row.(16)

let fingerprint data =
  let h = ref 0 in
  for i = 0 to String.length data - 1 do
    h := (257 * !h + Char.code data.[i]) land mask
  done;
  !h

let spell_min data =
  let best = ref max_int in
  for i = 0 to String.length data / 16 - 1 do
    best := Int.min !best (distance data (16*i))
  done;
  !best

let spell_leaf c = spell_min (get c)
let hash_leaf c = fingerprint (get c)

(* A zero multiplier selects minimum. Powers of 257 are always odd. *)
let join (a, b, p) =
  let x = force a in
  let y = force b in
  if p = 0 then Int.min x y else (x * p + y) land mask

let rec power n =
  if n = 0 then 1 else
  let x = power (n / 2) in
  (x * x * (if n mod 2 = 0 then 1 else 257)) land mask

let rec build cells spell width id lo len =
  let name = Symbol.nat id in
  if len = 1 then thunk name (if spell then spell_leaf else hash_leaf) cells.(lo) else
  let half = len / 2 in
  let a = build cells spell width (2*id) lo half in
  let b = build cells spell width (2*id+1) (lo+half) half in
  thunk name join (a, b, if spell then 0 else power (width*half))

let () =
  let spell = Sys.argv.(1) = "spell" in
  let n = int_of_string Sys.argv.(2) in
  assert (n >= 16 && n land (n-1) = 0);
  let size = if spell then 16 else 256 in
  let data = Bytes.init (n*size) (fun i ->
    let x = (i * 2654435761) land mask in
    Char.chr (97 + (x lsr 16) mod 26)) in
  if spell then Bytes.blit_string target 0 data 0 size;
  let group = if Array.length Sys.argv > 4 then int_of_string Sys.argv.(4) else 1 in
  assert (group > 0 && group <= n && group land (group-1) = 0);
  let width = size * group in
  let block i = Bytes.sub_string data (i*width) width in
  let fresh () =
    let input = Bytes.unsafe_to_string data in
    if spell then spell_min input else fingerprint input in
  set_mode Timing;
  let graph = lazy (
    let cells = Array.init (n / group) (fun i -> cell (Symbol.nat (2*n+i)) (block i)) in
    cells, build cells spell width 1 0 (n / group)) in
  let edits = if n > 4096 then 16 else 128 in
  let samples = Array.init (edits + 1) (fun step ->
    let start = now () in
    let b = if spell && step mod 4 = 0 then 0 else (step * 7919) mod n in
    if step > 0 then (
      let i = b * size + (if spell && b = 0 then 0 else step mod size) in
      let x = Bytes.get data i in
      Bytes.set data i (Char.chr (Char.code x lxor 1)));
    let answer =
      if Sys.argv.(3) = "fresh" then fresh () else
      let cells, root = Lazy.force graph in
      let chunk = b / group in
      if step > 0 then put cells.(chunk) (block chunk);
      force root in
    now () - start, answer) in
  Array.iter (fun (ns, answer) -> Printf.printf "%d,%d\n" ns answer) samples
