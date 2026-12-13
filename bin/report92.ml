(* Hazel report 92's bench, in OCaml over adapton_ml: the same input, chunks, sort, demand and removals as adapton-rs's
   src/bin/report92.rs (and the Fumola program before it), printing one JSON row in the same shape.

     report92 demand N K DEMAND STICKY_ABOVE ROUND at:p,q,...     (DEMAND: one | all | frac:F | count:M)
     report92 min N K STICKY_ABOVE ROUND at:p,q,...

   Each removal runs in scratch from the first run, the root's first. Every result is checked, after its clock stops,
   against a sort from scratch of the edited input. The counts per removal (thunks run fresh, thunks re-evaluated,
   elements sorted in leaves, elements merged) and the graph's size are the engine's, so they can be compared with
   adapton-rs's, row for row (tools/agree.py). *)

open Adapton_ml
open Adapton
module Lt = Level_tree

(* ---- the plain baseline: an array merge sort *)

let merge_into (l : int array) (r : int array) =
  let nl = Array.length l and nr = Array.length r in
  let acc = Array.make (nl + nr) 0 in
  let i = ref 0 and j = ref 0 and o = ref 0 in
  while !i < nl && !j < nr do
    if l.(!i) <= r.(!j) then (acc.(!o) <- l.(!i); incr i) else (acc.(!o) <- r.(!j); incr j);
    incr o
  done;
  Array.blit l !i acc !o (nl - !i);
  Array.blit r !j acc (!o + nl - !i) (nr - !j);
  acc

let rec plain_sort a =
  let n = Array.length a in
  if n <= 1 then Array.copy a else merge_into (plain_sort (Array.sub a 0 (n / 2))) (plain_sort (Array.sub a (n / 2) (n - (n / 2))))

let plain_min a = Array.fold_left min a.(0) a

(* ---- the DCG program *)

let nat_le (a : int) b = a <= b

let parse_demand d =
  let pre p = String.length d > String.length p && String.sub d 0 (String.length p) = p in
  let after p = String.sub d (String.length p) (String.length d - String.length p) in
  if d = "one" then Lt.One
  else if d = "all" then Lt.All
  else if pre "frac:" then Lt.Fraction (float_of_string (after "frac:"))
  else if pre "count:" then Lt.Count (int_of_string (after "count:"))
  else failwith "demand: one, all, frac:F or count:M"

let out_tree_body (sorted, demand, total, k) =
  within_space (Symbol.text "outputTree") (fun () -> Lt.chunk_stream_tree_demand (force sorted) (parse_demand demand) total k)

let chunk_min _ (c : int Lt.in_chunk) = Array.fold_left (fun m (_, x) -> match m with None -> Some x | Some y -> Some (min x y)) None c
let min2 _ a b = match (a, b) with None, _ -> b | _, None -> a | Some x, Some y -> Some (min x y)
let min_body t = match force t with None -> None | Some t -> Lt.reduce_up (get t) None chunk_min min2
let tree_body head = within_space (Symbol.text "inputTree") (fun () -> Lt.from_list (get head))

let rss_kb () =
  try
    let ic = open_in "/proc/self/statm" in
    let l = input_line ic in
    close_in ic;
    int_of_string (Stdlib.List.nth (String.split_on_char ' ' l) 1) * 4
  with _ -> 0

let now = Unix.gettimeofday
let us t0 = int_of_float ((now () -. t0) *. 1e6)

let root_at (raw : (Symbol.t * int) array) =
  let best = ref 1 and bl = ref 0 in
  Array.iteri (fun i (s, _) -> if i >= 1 && Symbol.level s > !bl then (best := i; bl := Symbol.level s)) raw;
  !best

let sorted_without vals p =
  let v = Array.of_list (Stdlib.List.filteri (fun i _ -> i <> p) (Array.to_list vals)) in
  Array.sort compare v;
  v

let is_prefix got want =
  let n = Array.length got in
  n > 0 && n <= Array.length want && Array.sub want 0 n = got

let demand_or_min ~min n k demand sticky_above round positions =
  let wall = now () in
  reset ();
  reset_stats ();
  Counters.clear ();
  Lt.set_sticky_level (k + sticky_above);
  let raw = Array.map (fun (i, x) -> (Symbol.nat i, x)) (Random.generate_random_input 10 n) in
  let raw_vals = Array.map snd raw in
  let root = root_at raw in
  let t = now () in
  let pm = plain_min raw_vals in
  let pmin = us t in
  let t = now () in
  let plain_sorted = plain_sort raw_vals in
  let plain = us t in
  (* the first run with a DCG *)
  let tb = now () in
  let chunks = Lt.chunk_input (Lt.sticky_input raw) k in
  let total = Array.length chunks in
  let dlevel = Option.value ~default:0 (Lt.demand_level (parse_demand (if min then "one" else demand)) total k) in
  let head = within_space (Symbol.text "inputList") (fun () -> cell (Symbol.text "inputHead") (List.of_array chunks)) in
  let tree = thunk (Symbol.text "LevelTreeFromList") tree_body head in
  let sorted = within_space (Symbol.text "mergeSort") (fun () -> Lt.balanced_chunk_sort_by head k nat_le) in
  let min_t = thunk (Symbol.text "MinTree") min_body tree in
  let out_tree = thunk (Symbol.text "OutTree") out_tree_body (sorted, demand, total, k) in
  let delems, ok0 =
    if min then (1, force min_t = Some pm)
    else
      let out0 = Lt.chunk_tree_vals (force out_tree) in
      (Array.length out0, is_prefix out0 plain_sorted)
  in
  let build = us tb in
  let nodes = fst (graph_size ()) in
  let leaves, depth, root_left = Lt.tree_shape (force tree) in
  let rss0 = rss_kb () in
  let wrong = ref false in
  let reps =
    Stdlib.List.map
      (fun p ->
        let s = Lt.sticky_symbol (fst raw.(p)) in
        scratch (fun () ->
            let s0 = stats () in
            let e0 = Counters.get "chunkElements" and g0 = Counters.get "chunkMerged" in
            let t0 = now () in
            Lt.chunk_remove head s;
            let tr, good =
              if min then
                let got = force min_t in
                let tr = us t0 in
                (tr, got = Some (sorted_without raw_vals p).(0))
              else
                let got = Lt.chunk_tree_vals (force out_tree) in
                let tr = us t0 in
                (tr, is_prefix got (sorted_without raw_vals p))
            in
            if not good then wrong := true;
            let s1 = stats () in
            ( tr,
              Printf.sprintf "[%d, %d, %d, %d]" (s1.misses - s0.misses) (s1.reevaluations - s0.reevaluations)
                (Counters.get "chunkElements" - e0)
                (Counters.get "chunkMerged" - g0) )))
      (root :: positions)
  in
  let ok = ok0 && not !wrong in
  let join f = String.concat ", " (Stdlib.List.map f reps) in
  Printf.sprintf
    "{\"n\": %d, \"K\": %d, \"mode\": \"ocaml\", \"round\": %d, \"cmp\": \"nat\", \"shape\": \"balanced\", %s%s%s\"ok\": %b, \
     \"exit\": 0, \"wrong\": %b, \"wall_s\": %.2f, \"rss_kb\": %d, \"dlevel\": %d, \"delems\": %d, \"chunks\": %d, \
     \"cells\": 0, \"nodes\": %d, \"plain\": %d, \"pmin\": %d, \"ptmin\": 0, \"ptsort\": 0, \"plazy\": 0, \"native\": 0, \
     \"build\": %d, \"leaves\": %d, \"depth\": %d, \"root_left\": %d, \"repair_us\": [%s], \"stream_us\": [%s], \"counts\": \
     [%s], \"err\": \"\"}"
    n k round
    (if min then "" else Printf.sprintf "\"frac\": \"%s\", " demand)
    (if min then "\"min\": true, " else "")
    (if sticky_above <> 3 then Printf.sprintf "\"sticky_above\": %d, " sticky_above else "")
    ok !wrong (now () -. wall) rss0 dlevel delems total nodes plain pmin build leaves depth root_left
    (join (fun (t, _) -> string_of_int t))
    (join (fun (t, _) -> string_of_int t))
    (join snd)

let positions arg =
  if String.length arg < 3 || String.sub arg 0 3 <> "at:" then failwith "at:p,q,...";
  Stdlib.List.filter_map
    (fun s -> if s = "" then None else Some (int_of_string s))
    (String.split_on_char ',' (String.sub arg 3 (String.length arg - 3)))

let usage = "report92 demand N K DEMAND STICKY_ABOVE ROUND at:p,q,... | min N K STICKY_ABOVE ROUND at:p,q,..."

let () =
  let a = Sys.argv in
  let p i = if i < Array.length a then a.(i) else (prerr_endline usage; exit 2) in
  let i j = int_of_string (p j) in
  print_endline
    (match p 1 with
    | "demand" -> demand_or_min ~min:false (i 2) (i 3) (p 4) (i 5) (i 6) (positions (p 7))
    | "min" -> demand_or_min ~min:true (i 2) (i 3) "one" (i 4) (i 5) (positions (p 6))
    | _ ->
        prerr_endline usage;
        exit 2)
