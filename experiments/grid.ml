(* Bounded general-chunking programs. Each body runs inside a native thunk. *)
open Adapton

type value = N of int | P of value * value | Ref of Symbol.t

let execute line =
  let words = Array.of_list (String.split_on_char ' ' line) in
  let regs = Array.make (Array.length words) (N 0) in
  let pos = ref 2 and dst = ref 0 in
  let word () = let x = words.(!pos) in incr pos; x in
  let read () = regs.(int_of_string (word ())) in
  let number () = match read () with N x -> x | _ -> failwith "expected number" in
  while !pos < Array.length words do
    let v = match word () with
      | "N" -> N (int_of_string (word ()))
      | "P" -> let a = read () in P (a,read ())
      | "F" -> (match read () with P (a,_) -> a | _ -> failwith "fst")
      | "S" -> (match read () with P (_,b) -> b | _ -> failwith "snd")
      | "A" -> let a = number () in N (a + number ())
      | "C" ->
          let a = read () in let b = read () in
          let x = read () in let y = read () in if a=b then x else y
      | "R" -> Ref (Symbol.text (word ()))
      | "G" -> (match read () with Ref s -> get (cell_at s) | _ -> failwith "get")
      | "W" -> let s = Symbol.text (word ()) in ignore (cell s (read ())); Ref s
      | _ -> failwith "unknown instruction"
    in
    regs.(!dst) <- v; incr dst
  done;
  regs.(int_of_string words.(1))

let run path output =
  set_mode History;
  let name id = Symbol.text ("chunk" ^ id) in
  let rec collect = function
    | N 0 -> []
    | P (N x,rest) -> string_of_int x :: collect rest
    | _ -> failwith "invalid row"
  in
  In_channel.with_open_text path (fun ic ->
    let process line =
      match String.split_on_char ' ' line with
      | "I" :: _ -> ignore (execute line)
      | "D" :: ids ->
          let row = Stdlib.List.concat_map (fun id -> collect (force (thunk_at (name id)))) ids in
          Printf.printf "OUT [%s]\n" (String.concat "," row)
      | id :: _ -> ignore (thunk (name id) execute line)
      | [] -> failwith "empty instruction"
    in
    let rec loop () =
      match In_channel.input_line ic with
      | None -> ()
      | Some line -> process line; loop ()
    in
    loop ());
  Out_channel.with_open_text output (fun oc -> output_string oc (History.to_json (history ())))
