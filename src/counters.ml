(* Named counters a library bumps as it works (Fumola's Counters): outside the graph, so counting changes nothing a
   computation depends on. Report 92's bench counts the elements sorted in leaf chunks and merged into output chunks. *)

let table : (string, int) Hashtbl.t = Hashtbl.create 8
let add name n = Hashtbl.replace table name (n + Option.value ~default:0 (Hashtbl.find_opt table name))
let inc name = add name 1
let get name = Option.value ~default:0 (Hashtbl.find_opt table name)
let clear () = Hashtbl.reset table
