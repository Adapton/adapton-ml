(* The type-checking experiment in adapton-ml: a toy version of Hazel report 98's (hazelgrove/hazel#3248), the statics of
   a program of top-level definitions kept up to date across edits to one definition at a time.

   The language: definitions [x = e], in order, each seeing the ones before it.

     e ::= n | f | x | e + e | e - e | e * e | e > e | if e then e else e        (n an integer, f a float)
     types: Int | Float | Bool | Unknown (a variable not yet defined)

   Checking a definition gives its type and its count of errors:
     - a literal: Int or Float, no error; a variable: its type from the context, or Unknown and 1 error if unbound;
     - [+ - *]: each operand Float or Bool is 1 error (Int and Unknown are not); the type is Int;
     - [>]: the same for its operands; the type is Bool;
     - [if]: a condition that is Int or Float is 1 error; branches of different types, neither Unknown, are 1 error;
       the type is the first branch's, or the second's if the first is Unknown.
   As in Hazel, an error is marked where it is and the type carries on: [b = a + 1] with [a] a Float is an Int, with
   one error.

   The incremental program (each piece as in the Hazel experiment):
     - the context is a hash trie (adapton-ml's Hash_trie), its key a variable's name, its value the variable's type; the
       context after definition [x] is the trie version named [ctx-x];
     - the definitions are the steps of a Loop (adapton-ml's Loop): a level tree of thunks over them, chunked at whole
       level K, each step getting the version before it from a cell and making its own;
     - each definition's check is a thunk of its own, [check-x], given the version before it: it looks up each variable
       its definition uses (projected gets, path then key), checks the definition against what it found, and returns
       the type and the errors; the step adds [x] and the type to the trie, as version [ctx-x], and puts the errors in
       the cell [errors(x)];
     - an edit replaces one definition's expression: [Loop.replace], then [Loop.run] forces the root, which repairs only
       what the change reached.

     typecheck.exe history NAME SHAPE N K EDITS history.json
         N pairs of definitions [a_i = i; b_i = ...], SHAPE small or large, chunked at K; EDITS a list of i:kind
         (kind same, new or orig), each made then repaired. History mode. After the first run and after each repair,
         prints "OUT [...]": for each definition in order, its type's code times 100 plus its errors (Int 0, Float 1,
         Bool 2, Unknown 3), as tools/typecheck_ref.py computes it from scratch. Writes the history to the file named.

     typecheck.exe study SHAPE N K (trie|shallow|direct) [CYCLES]
         Performance study with a full output check per observation. See tools/tc3.

     typecheck.exe bench SHAPE N K [DEPTH]
         (SHAPE small, large, or chain: each b_i has b_(i-1)'s type, so a new type at a_0 reaches every definition)
         Performance mode, no history: one JSON line per edit, with the definitions re-checked, the repair's time, and
         the time to check the whole edited program from scratch without Adapton (an association list as the context,
         in one pass), for scale. *)

open Adapton
module H = Hash_trie

type ty = TInt | TFloat | TBool | TUnknown
type exp = Int of int | Float of float | Var of string | Bin of string * exp * exp | Gt of exp * exp | If of exp * exp * exp

let ty_code = function TInt -> 0 | TFloat -> 1 | TBool -> 2 | TUnknown -> 3

(* ---- the checker: a definition's type and errors, from a lookup of its variables *)

let rec check (look : string -> ty option) (e : exp) : ty * int =
  let arith t = match t with TFloat | TBool -> 1 | TInt | TUnknown -> 0 in
  match e with
  | Int _ -> (TInt, 0)
  | Float _ -> (TFloat, 0)
  | Var x -> ( match look x with Some t -> (t, 0) | None -> (TUnknown, 1))
  | Bin (_, a, b) ->
      let ta, ea = check look a in
      let tb, eb = check look b in
      (TInt, ea + eb + arith ta + arith tb)
  | Gt (a, b) ->
      let ta, ea = check look a in
      let tb, eb = check look b in
      (TBool, ea + eb + arith ta + arith tb)
  | If (c, a, b) ->
      let tc, ec = check look c in
      let ta, ea = check look a in
      let tb, eb = check look b in
      let ecnd = match tc with TInt | TFloat -> 1 | TBool | TUnknown -> 0 in
      let ebr = if ta <> tb && ta <> TUnknown && tb <> TUnknown then 1 else 0 in
      ((if ta = TUnknown then tb else ta), ec + ea + eb + ecnd + ebr)

(* the variables an expression uses, once each, in the order first used *)
let vars_of e =
  let rec go acc = function
    | Int _ | Float _ -> acc
    | Var x -> if Stdlib.List.mem x acc then acc else x :: acc
    | Bin (_, a, b) | Gt (a, b) -> go (go acc a) b
    | If (c, a, b) -> go (go (go acc c) a) b
  in
  Stdlib.List.rev (go [] e)

(* ---- the programs and the edits *)

(* b_i's definition: small, [a_i + b_{i-1}]; large, six conditional terms over them, summed (as Hazel report 98's) *)
let chain = ref false (* bench only: the chain shape, b_i = if a_i > 0 then b_(i-1) else b_(i-1), b_0 = a_0 *)

let b_body large i =
  let a = Var (Printf.sprintf "a%d" i) and prev = if i = 0 then Int 0 else Var (Printf.sprintf "b%d" (i - 1)) in
  (* the chain: each b has its predecessor's type, so a type change at a_0 reaches every b after it *)
  if !chain then (if i = 0 then a else If (Gt (a, Int 0), prev, prev))
  else if not large then Bin ("+", a, prev)
  else
    let term j = If (Gt (a, Int j), Bin ("-", Bin ("*", a, Int (j + 2)), prev), Bin ("+", prev, Int j)) in
    Stdlib.List.fold_left (fun acc j -> Bin ("+", acc, term j)) (term 0) [ 1; 2; 3; 4; 5 ]

let program large n =
  Array.init (2 * n) (fun j ->
      let i = j / 2 in
      if j mod 2 = 0 then (Printf.sprintf "a%d" i, Int i) else (Printf.sprintf "b%d" i, b_body large i))

(* an edit to a_i: [same] keeps its type (i + 1000), [new] makes it a Float (1.5), [orig] puts back [i] *)
let edit_exp i = function
  | "same" -> Bin ("+", Int i, Int 1000)
  | "new" -> Float 1.5
  | "orig" -> Int i
  | k -> failwith ("typecheck: no edit kind " ^ k)

(* ---- the incremental program *)

let checks = ref 0
let version_name x = Symbol.text ("ctx-" ^ x)
let version depth x : ty H.t = { H.name = version_name x; depth; root = cell_at (H.node_name (version_name x) "/") }

let check_def ((trie, e) : ty H.t * exp) : ty * int =
  incr checks;
  let found = Stdlib.List.map (fun x -> (x, H.find trie (Symbol.text x))) (vars_of e) in
  check (fun x -> match Stdlib.List.assoc_opt x found with Some r -> r | None -> None) e

let step (before : ty H.t cell) (_ : Symbol.t) ((x, e) : string * exp) : ty H.t =
  let prev = get before in
  let t, errs = memo (Symbol.text ("check-" ^ x)) check_def (prev, e) in
  put (cell_at (Symbol.call (Symbol.text "errors") (Symbol.text x))) errs;
  ignore (H.add prev ~name:(version_name x) (Symbol.text x) t);
  version prev.depth x

type run = { defs : (string * exp) array; lp : (string * exp, ty H.t) Loop.t }

let trie_depth = ref None (* bench only: the trie's depth, in place of depth_for's *)

let setup ~k defs =
  let depth = match !trie_depth with Some d -> d | None -> H.depth_for (Array.length defs) in
  let empty = H.empty ~name:(Symbol.text "ctx") ~depth in
  let items = Array.map (fun (x, e) -> (Symbol.text ("def-" ^ x), (x, e))) defs in
  let lp = Loop.make ~name:(Symbol.text "defs") ~k items ~init:empty step in
  ignore (Loop.run lp);
  { defs; lp }

let edit r j e =
  r.defs.(j) <- (fst r.defs.(j), e);
  Loop.replace r.lp j r.defs.(j);
  ignore (Loop.run r.lp)

(* the context after the last definition, and each definition's errors, read through the graph *)
let out r =
  let last = get (Loop.value_after r.lp (Array.length r.defs - 1)) in
  let codes =
    Array.map
      (fun (x, _) ->
        let t = match H.find last (Symbol.text x) with Some t -> t | None -> TUnknown in
        let errs : int = get (cell_at (Symbol.call (Symbol.text "errors") (Symbol.text x))) in
        string_of_int ((100 * ty_code t) + errs))
      r.defs
  in
  print_endline ("OUT [" ^ String.concat ", " (Array.to_list codes) ^ "]")

(* ---- from scratch, without Adapton: one pass, the context an association list *)

let scratch defs =
  Array.fold_left
    (fun (ctx, errs) (x, e) ->
      let t, er = check (fun y -> Stdlib.List.assoc_opt y ctx) e in
      ((x, t) :: ctx, errs + er))
    ([], 0) defs

let parse_edits s =
  Stdlib.List.filter_map
    (fun p -> match String.split_on_char ':' p with [ i; kind ] -> Some (int_of_string i, kind) | _ -> None)
    (String.split_on_char ',' s)

(* Study the fixed-scope workload without changing the history or bench commands.
   Each name is unique and every reference is to an earlier definition. The only
   replacements are closed expressions, so the binding graph stays valid. *)
let binding x : ty cell =
  cell_at (Loop.value_name (Symbol.text "defs") (Symbol.text ("def-" ^ x)))

let direct_check e =
  incr checks;
  let found = Stdlib.List.map (fun x -> (x, get (binding x))) (vars_of e) in
  check (fun x -> Stdlib.List.assoc_opt x found) e

let direct_step _ _ (x, e) =
  let t, errs = memo (Symbol.text ("check-" ^ x)) direct_check e in
  put (cell_at (Symbol.call (Symbol.text "errors") (Symbol.text x))) errs;
  t

(* A plain, non-incremental check. Collect all types and errors, as in report 002. *)
let fresh defs =
  let env = Hashtbl.create (Array.length defs) in
  Array.map
    (fun (x, e) ->
      let t, n = check (Hashtbl.find_opt env) e in
      Hashtbl.replace env x t;
      100 * ty_code t + n)
    defs

let study shape n k variant cycles =
  if n < 2 || cycles < 1 || not (Stdlib.List.mem shape ["small"; "large"]) then invalid_arg "study shape or size";
  set_mode Performance;
  let defs = program (shape = "large") n in
  let start = Unix.gettimeofday () in
  let depth = H.depth_for (Array.length defs) in
  let replace, read, chunks =
    match variant with
    | "direct" ->
        let items = Array.map (fun (x, e) -> (Symbol.text ("def-" ^ x), (x, e))) defs in
        let lp = Loop.make ~name:(Symbol.text "defs") ~k items ~init:TUnknown direct_step in
        ignore (Loop.run lp);
        ((fun j -> Loop.replace lp j defs.(j); ignore (Loop.run lp)),
         (fun j -> get (Loop.value_after lp j)), Loop.chunk_count lp)
    | "trie" | "shallow" ->
        if variant = "shallow" then trie_depth := Some (max 0 (depth - 3));
        let r = setup ~k defs in
        ((fun j -> edit r j (snd defs.(j))),
         (fun j ->
           let ctx = get (Loop.value_after r.lp (Array.length defs - 1)) in
           Option.get (H.find ctx (Symbol.text (fst defs.(j))))), Loop.chunk_count r.lp)
    | _ -> invalid_arg "study variant"
  in
  let record start =
    let elapsed = Unix.gettimeofday () -. start in
    let count = !checks in
    let t = Unix.gettimeofday () in
    let codes = fresh defs in
    let plain = Unix.gettimeofday () -. t in
    Array.iteri (fun j (x, _) ->
      let err = get (cell_at (Symbol.call (Symbol.text "errors") (Symbol.text x))) in
      if 100 * ty_code (read j) + err <> codes.(j) then failwith ("inconsistent " ^ x)) defs;
    Printf.printf "%.0f %.0f %d %d " (elapsed *. 1e9) (plain *. 1e9) count chunks;
    Array.iter (Printf.printf "%d,") codes;
    print_newline ()
  in
  record start;
  for _ = 1 to cycles do
    Stdlib.List.iter (fun i ->
      Stdlib.List.iter (fun op ->
        checks := 0;
        let e = edit_exp i op in
        let t = Unix.gettimeofday () in
        defs.(2*i) <- (fst defs.(2*i), e);
        replace (2*i);
        record t) ["same"; "new"; "orig"]) [0; n/2; n-1]
  done

(* A source occurrence records the resolved slot and its current spelling.
   The generated language has unique binders and only backward references. *)
type operand = int * int
type rhs = Integer | Real | Plus of operand * operand

let slot i = Symbol.text ("slot" ^ string_of_int i)
let rename_loop = Symbol.text "rename"

let read_operand (i, spelling) =
  let actual, code = get (cell_at (Loop.value_name rename_loop (slot i))) in
  if actual <> spelling then failwith "stale spelling";
  if code >= 100 then TFloat else TInt

let check_rhs rhs =
  incr checks;
  match rhs with
  | Integer -> 0
  | Real -> 100
  | Plus (a, b) ->
      let left = read_operand a in
      let right = read_operand b in
      let _, errors = check (fun x -> Some (if x = "l" then left else right))
          (Bin ("+", Var "l", Var "r")) in
      errors

let rename_step _ s (name, rhs) =
  (name, memo (Symbol.tag s "check") check_rhs rhs)

let rename spec k edits output =
  let perf = output = "-" in
  set_mode (if perf then Performance else History);
  let parse = function
    | "I" -> Integer | "F" -> Real
    | term ->
        let use s = let i = int_of_string s in (i, i+1) in
        match String.split_on_char '.' term with
        | [a;b] -> Plus (use a, use b) | _ -> invalid_arg term
  in
  let defs = Array.mapi (fun j s -> j+1, parse s)
      (Array.of_list (String.split_on_char ',' spec)) in
  let start = Unix.gettimeofday () in
  let lp = Loop.make ~name:rename_loop ~k ~init:(0,0)
      (Array.mapi (fun i d -> slot i, d) defs) rename_step in
  let observe rewrite t =
    ignore (Loop.run lp);
    let elapsed = Unix.gettimeofday () -. t in
    if perf then (
      let t0 = Unix.gettimeofday () in
      let env = Hashtbl.create (Array.length defs) in
      let codes = Array.map (fun (name, rhs) ->
        let ty, errors = match rhs with
          | Integer -> TInt, 0 | Real -> TFloat, 0
          | Plus ((_,a),(_,b)) ->
              let l = Hashtbl.find env a and r = Hashtbl.find env b in
              check (fun x -> Some (if x = "l" then l else r)) (Bin ("+",Var "l",Var "r"))
        in
        Hashtbl.add env name ty;
        100 * ty_code ty + errors) defs in
      let plain = Unix.gettimeofday () -. t0 in
      Array.iteri (fun i code ->
        if snd (get (Loop.value_after lp i)) <> code then failwith "fresh mismatch") codes;
      Printf.printf "TIME %.0f %.0f %.0f %d\n" (rewrite *. 1e9) (elapsed *. 1e9) (plain *. 1e9) !checks);
    let rows = Array.mapi (fun i (spelling,rhs) ->
      let name,code = get (Loop.value_after lp i) in
      if spelling <> name then failwith "stale binder";
      let a,b = match rhs with Plus ((_,a),(_,b)) -> a,b | _ -> 0,0 in
      Printf.sprintf "%d,%d,%d,%d" name a b code) defs in
    Printf.printf "OUT [%s]\n" (String.concat "," (Array.to_list rows))
  in
  observe 0. start;
  String.split_on_char ',' edits |> Stdlib.List.iteri (fun turn index ->
    checks := 0;
    let t = Unix.gettimeofday () in
    let target = int_of_string index in
    let old = fst defs.(target) and fresh = Array.length defs + turn + 1 in
    let update (i,x) = i, (if x = old then fresh else x) in
    let changed = ref [] in
    Array.iteri (fun j (x,rhs) ->
      let body = match rhs with Plus (a,b) -> Plus (update a,update b) | _ -> rhs in
      if j = target || body <> rhs then (
        defs.(j) <- (if j = target then fresh else x), body;
        changed := j :: !changed)) defs;
    let t2 = Unix.gettimeofday () in
    Stdlib.List.iter (fun j -> Loop.replace lp j defs.(j)) (Stdlib.List.rev !changed);
    observe (t2 -. t) t2);
  if not perf then (
    let oc = open_out output in
    output_string oc (History.to_json (history ()));
    close_out oc)

(* Scope fixture. The only spelling read is x. Carry its binder identity
   and type, even when shadowing preserves the type. See SCOPE.md. *)
let scope_step before _ tag =
  let (id, ty), _ = get before in
  let cost = if ty = 1 then 0 else 1 in
  let keep = id,ty in
  match tag with
  | 0 | 7 -> keep, (tag,0,0,0)
  | 1 | 2 -> (tag,1), (tag,0,0,0)
  | 3 -> (2,2), (tag,0,0,100)
  | 4 -> keep, (tag,id,id,2 * cost)
  | 5 -> (3,1), (tag,id,0,cost)
  | 6 -> keep, (tag,id,0,(if id = 0 then 301 else (ty-1)*100))
  | _ -> invalid_arg "scope tag"

let scope spec k output =
  set_mode History;
  let states = String.split_on_char ',' spec in
  let tags s = Array.init (String.length s) (fun i -> int_of_char s.[i] - 48) in
  let defs = tags (Stdlib.List.hd states) in
  let lp = Loop.make ~name:(Symbol.text "scope") ~k ~init:((0,0),(0,0,0,0))
    (Array.mapi (fun i d -> slot i, d) defs) scope_step in
  Stdlib.List.iter (fun state ->
    Array.iteri (fun i tag ->
      if tag <> defs.(i) then (Loop.replace lp i tag; defs.(i) <- tag)) (tags state);
    ignore (Loop.run lp);
    let rows = Array.mapi (fun i _ ->
      let _,(tag,a,b,code) = get (Loop.value_after lp i) in
      Printf.sprintf "%d,%d,%d,%d" tag a b code) defs in
    Printf.printf "OUT [%s]\n" (String.concat "," (Array.to_list rows))) states;
  Out_channel.with_open_text output (fun oc -> output_string oc (History.to_json (history ())))

let () =
  let a = Sys.argv in
  match a.(1) with
  | "grid" -> Grid.run a.(2) a.(3)
  | "scope" -> scope a.(2) (int_of_string a.(3)) a.(4)
  | "rename" -> rename a.(2) (int_of_string a.(3)) a.(4) a.(5)
  | "study" -> study a.(2) (int_of_string a.(3)) (int_of_string a.(4)) a.(5)
      (if Array.length a > 6 then int_of_string a.(6) else 1)
  | "history" ->
      let large = a.(3) = "large" and n = int_of_string a.(4) and k = int_of_string a.(5) in
      set_mode History;
      let r = setup ~k (program large n) in
      out r;
      Stdlib.List.iter
        (fun (i, kind) ->
          edit r (2 * i) (edit_exp i kind);
          out r)
        (parse_edits a.(6));
      let oc = open_out a.(7) in
      output_string oc (History.to_json (history ()));
      close_out oc
  | "bench" ->
      let shape = a.(2) and n = int_of_string a.(3) and k = int_of_string a.(4) in
      chain := shape = "chain";
      if Array.length a > 5 then trie_depth := Some (int_of_string a.(5));
      set_mode Performance;
      let defs = program (shape = "large") n in
      let t0 = Unix.gettimeofday () in
      let r = setup ~k (Array.copy defs) in
      let build = Unix.gettimeofday () -. t0 in
      let us s = int_of_float (s *. 1e6) in
      Stdlib.List.iter
        (fun (i, kind) ->
          checks := 0;
          reset_stats ();
          let t0 = Unix.gettimeofday () in
          edit r (2 * i) (edit_exp i kind);
          let es = stats () in
          let repair = Unix.gettimeofday () -. t0 in
          let rechecked = !checks in
          let t0 = Unix.gettimeofday () in
          ignore (Sys.opaque_identity (scratch r.defs));
          let scr = Unix.gettimeofday () -. t0 in
          Printf.printf
            "{\"shape\": \"%s\", \"defs\": %d, \"k\": %d, \"depth\": %d, \"chunks\": %d, \"edit\": \"%d:%s\", \"build_us\": %d, \"rechecked\": %d, \"repair_us\": %d, \"scratch_us\": %d, \"reevaluations\": %d, \"forces\": %d, \"gets\": %d, \"puts\": %d}\n%!"
            shape (2 * n) k (match !trie_depth with Some d -> d | None -> H.depth_for (2 * n)) (Loop.chunk_count r.lp) i kind (us build) rechecked (us repair) (us scr) es.reevaluations es.forces es.gets es.puts)
        (Stdlib.List.concat_map (fun i -> [ (i, "same"); (i, "new"); (i, "orig") ]) [ 0; n / 2; n - 1 ])
  | m -> failwith ("typecheck: no mode " ^ m)
