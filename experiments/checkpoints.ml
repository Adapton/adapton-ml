(* Interpret the bounded benchmark plans emitted by tools/check_settled.py. *)
open Adapton
module L = Stdlib.List
let sym = Symbol.text
let demand name : int list = force (thunk_at (sym name))
let read name : int list = get (cell_at (sym name))
let write name xs = ignore (cell (sym name) xs)
let join a b =
  let left = demand a in
  left @ demand b
let compute = function
  | ["leaf"; x] -> read x
  | ["merge"; a; b] ->
      let left = demand a in
      L.merge Int.compare left (demand b)
  | ["range"; x; lo; hi] ->
      L.filter (fun n -> int_of_string lo <= n && n < int_of_string hi) (demand x)
  | ["join"; a; b] -> join a b
  | ["end"; a] -> [int_of_string a]
  | ["choose"; a; b] -> demand (if read "present" = [1] then a else b)
  | ["gate"; x; a; b] -> if read "present" = [1] then join a b else [int_of_string x]
  | ["publish"; x] ->
      let xs = demand x in write "published" xs; xs
  | ["first"] -> [L.hd (read "published")]
  | ["wrap"; x] -> demand x
  | ["observe"; x; y] -> let xs = demand x in ignore (demand y); xs
  | _ -> failwith "bad task"

let () =
  set_mode History;
  let input = open_in Sys.argv.(1) in
  (try while true do
    match String.split_on_char ' ' (input_line input) with
    | "cell" :: x :: vs -> write x (L.map int_of_string vs)
    | "task" :: x :: op -> ignore (thunk (sym x) compute op)
    | ["demand"; x] ->
        let xs = demand x in
        if Sys.argv.(3) = "on" then checkpoint (thunk_at (sym x));
        Printf.printf "OUT [%s]\n" (String.concat "," (L.map string_of_int xs));
        Printf.printf "COUNTS [%s]\n" (String.concat "," (L.map string_of_int (Array.to_list (count_vector_v8 ()))))
    | _ -> failwith "bad command"
  done with End_of_file -> close_in input);
  let output = open_out Sys.argv.(2) in
  output_string output (History.to_json (history ()));
  close_out output
