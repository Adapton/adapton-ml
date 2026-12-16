(* Hazel report 92's bench, in OCaml over adapton_ml: the same input, chunks, sort, demand and removals as adapton-rs's
   src/bin/report92.rs (and the Fumola program before it), printing one JSON row in the same shape.

     report92 demand N K DEMAND STICKY_ABOVE ROUND at:p,q,...     (DEMAND: one | all | frac:F | count:M)
     report92 min N K STICKY_ABOVE ROUND at:p,q,...
     report92 mem ARM N K STICKY_ABOVE ROUND at:p,q,...           (ARM: plain | one | frac:F | all)

   Each removal runs in scratch from the first run, the root's first. Every result is checked, after its clock stops,
   against a sort from scratch of the edited input. The counts per removal (thunks run fresh, thunks re-evaluated,
   elements sorted in leaves, elements merged) and the graph's size are the engine's, so they can be compared with
   adapton-rs's, row for row (tools/agree.py). *)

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

(* the GC's counts, read outside the clock: words allocated (minor heap, and straight to the major heap), words
   promoted, minor and major collections *)
type gcs = { minor : float; major : float; promoted : float; minors : int; majors : int }

let gc () =
  let q = Gc.quick_stat () in
  { minor = q.minor_words; major = q.major_words -. q.promoted_words; promoted = q.promoted_words; minors = q.minor_collections; majors = q.major_collections }

let gc_since g0 =
  let g = gc () in
  Printf.sprintf "[%.0f, %.0f, %.0f, %d, %d]" (g.minor -. g0.minor) (g.major -. g0.major) (g.promoted -. g0.promoted) (g.minors - g0.minors) (g.majors - g0.majors)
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
  let gb = gc () in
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
  let build_gc = gc_since gb in
  let nodes = fst (graph_size ()) in
  let leaves, depth, root_left = Lt.tree_shape (force tree) in
  let rss0 = rss_kb () in
  let wrong = ref false in
  let reps =
    Stdlib.List.map
      (fun p ->
        let s = Lt.sticky_symbol (fst raw.(p)) in
        scratch (fun () ->
            let gr0 = gc () in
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
            let gcr = gc_since gr0 in
            ( tr, gcr,
              Printf.sprintf "[%d, %d, %d, %d]" (s1.misses - s0.misses) (s1.reevaluations - s0.reevaluations)
                (Counters.get "chunkElements" - e0)
                (Counters.get "chunkMerged" - g0) )))
      (root :: positions)
  in
  let ok = ok0 && not !wrong in
  let join f = String.concat ", " (Stdlib.List.map f reps) in
  let gc_json = Printf.sprintf "\"build_gc\": %s, \"gc\": [%s], " build_gc (join (fun (_, g, _) -> g)) in
  Printf.sprintf
    "{\"n\": %d, \"K\": %d, \"mode\": \"ocaml\", \"round\": %d, \"cmp\": \"nat\", \"shape\": \"balanced\", %s%s%s\"ok\": %b, \
     \"exit\": 0, \"wrong\": %b, \"wall_s\": %.2f, \"rss_kb\": %d, \"dlevel\": %d, \"delems\": %d, \"chunks\": %d, \
     \"cells\": 0, \"nodes\": %d, \"plain\": %d, \"pmin\": %d, \"ptmin\": 0, \"ptsort\": 0, \"plazy\": 0, \"native\": 0, \
     \"build\": %d, \"leaves\": %d, \"depth\": %d, \"root_left\": %d, \"repair_us\": [%s], \"stream_us\": [%s], \"counts\": \
     [%s], %s\"err\": \"\"}"
    n k round
    (if min then "" else Printf.sprintf "\"frac\": \"%s\", " demand)
    (if min then "\"min\": true, " else "")
    (if sticky_above <> 3 then Printf.sprintf "\"sticky_above\": %d, " sticky_above else "")
    ok !wrong (now () -. wall) rss0 dlevel delems total nodes plain pmin build leaves depth root_left
    (join (fun (t, _, _) -> string_of_int t))
    (join (fun (t, _, _) -> string_of_int t))
    (join (fun (_, _, c) -> c))
    gc_json

(* Report 92's memory sweep (adapton-rs's `mem`): removals kept one after another, no scratch, each edit's time,
   the graph's nodes and resident memory after it; the live heap (after a full major collection, outside the clock)
   after the first run and after the last edit, the bench's input alive at both. Every kept edit is checked against
   the sort of what remains. *)
let mem arm n k sticky_above round positions =
  let wall = now () in
  reset ();
  reset_stats ();
  Counters.clear ();
  Lt.set_sticky_level (k + sticky_above);
  let raw = Array.map (fun (i, x) -> (Symbol.nat i, x)) (Random.generate_random_input 10 n) in
  let raw_vals = Array.map snd raw in
  let removed = Hashtbl.create 16 in
  let want () =
    let v = Array.of_list (Stdlib.List.filteri (fun i _ -> not (Hashtbl.mem removed i)) (Array.to_list raw_vals)) in
    Array.sort compare v;
    v
  in
  let wrong = ref false and edits = ref [] in
  let live () = Gc.full_major (); (Gc.stat ()).live_words in
  let plain, build, nodes, rss0, live0 =
    if arm = "plain" then begin
      let t = now () in
      ignore (plain_sort raw_vals);
      let plain = us t in
      let rss0 = rss_kb () in
      let live0 = live () in
      let cur = ref (Array.to_list raw) in
      Stdlib.List.iter
        (fun p ->
          let t0 = now () in
          cur := Stdlib.List.filter (fun (s, _) -> not (Symbol.equal s (fst raw.(p)))) !cur;
          let last = plain_sort (Array.of_list (Stdlib.List.map snd !cur)) in
          let t = us t0 in
          edits := Printf.sprintf "[%d, %d, %d]" t (Array.length last) (rss_kb ()) :: !edits;
          Hashtbl.replace removed p ();
          if last <> want () then wrong := true)
        positions;
      (plain, 0, 0, rss0, live0)
    end
    else begin
      let tb = now () in
      let chunks = Lt.chunk_input (Lt.sticky_input raw) k in
      let total = Array.length chunks in
      let head = within_space (Symbol.text "inputList") (fun () -> cell (Symbol.text "inputHead") (List.of_array chunks)) in
      let sorted = within_space (Symbol.text "mergeSort") (fun () -> Lt.balanced_chunk_sort_by head k nat_le) in
      let out_tree = thunk (Symbol.text "OutTree") out_tree_body (sorted, arm, total, k) in
      let out () = Lt.chunk_tree_vals (force out_tree) in
      if not (is_prefix (out ()) (want ())) then wrong := true;
      let build = us tb in
      let nodes = fst (graph_size ()) in
      let rss0 = rss_kb () in
      let live0 = live () in
      Stdlib.List.iter
        (fun p ->
          let s = Lt.sticky_symbol (fst raw.(p)) in
          let t0 = now () in
          Lt.chunk_remove head s;
          let got = out () in
          let t = us t0 in
          edits := Printf.sprintf "[%d, %d, %d]" t (fst (graph_size ())) (rss_kb ()) :: !edits;
          Hashtbl.replace removed p ();
          if not (is_prefix got (want ())) then wrong := true)
        positions;
      (0, build, nodes, rss0, live0)
    end
  in
  let live1 = live () in
  (* The bench's own input is kept alive to here, so that both samples count it. The edit loop is its last other use:
     without this the first sample counted it and the last did not, which subtracted its words from the measured
     growth (for [raw], 4n words while the chunks held copies of the input's pairs, n since they share them; for
     [raw_vals], n). *)
  ignore (Sys.opaque_identity (raw, raw_vals));
  let name =
    match arm with
    | "plain" -> "plain"
    | "one" -> "sort one chunk"
    | "all" -> "sort all"
    | a when String.length a > 5 && String.sub a 0 5 = "frac:" -> "sort fraction " ^ String.sub a 5 (String.length a - 5)
    | a -> a
  in
  Printf.sprintf
    "{\"arm\": \"%s\", \"K\": %d, \"round\": %d, \"ok\": %b, \"wrong\": %b, \"exit\": 0, \"wall_s\": %.1f, \"peak_kb\": null, \
     \"chunks\": 0, \"nodes\": %d, \"plain\": %d, \"build\": %d, \"rss0\": %d, \"live_words0\": %d, \"live_words1\": %d, \
     \"edits\": [%s], \"err\": \"\"}"
    name k round (not !wrong) !wrong (now () -. wall) nodes plain build rss0 live0 live1
    (String.concat ", " (Stdlib.List.rev !edits))

let positions arg =
  if String.length arg < 3 || String.sub arg 0 3 <> "at:" then failwith "at:p,q,...";
  Stdlib.List.filter_map
    (fun s -> if s = "" then None else Some (int_of_string s))
    (String.split_on_char ',' (String.sub arg 3 (String.length arg - 3)))

let usage =
  "report92 demand N K DEMAND STICKY_ABOVE ROUND at:p,q,... | min N K STICKY_ABOVE ROUND at:p,q,... | mem ARM N K \
   STICKY_ABOVE ROUND at:p,q,..."

let () =
  let a = Sys.argv in
  let p i = if i < Array.length a then a.(i) else (prerr_endline usage; exit 2) in
  let i j = int_of_string (p j) in
  print_endline
    (match p 1 with
    | "demand" -> demand_or_min ~min:false (i 2) (i 3) (p 4) (i 5) (i 6) (positions (p 7))
    | "min" -> demand_or_min ~min:true (i 2) (i 3) "one" (i 4) (i 5) (positions (p 6))
    | "mem" -> mem (p 2) (i 3) (i 4) (i 5) (i 6) (positions (p 7))
    | _ ->
        prerr_endline usage;
        exit 2)
