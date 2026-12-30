open Adapton
module S = Standing
external now : unit -> int = "anderson_ns"

let run reduce mode k w period edits data =
  set_mode Timing;
  let count = String.starts_with ~prefix:"count-" mode in
  let mode = if count then String.sub mode 6 (String.length mode - 6) else mode in
  let leaves = ref 0 and joins = ref 0 in
  let block bytes = reduce bytes k (fun () -> assert false) in
  let leaf b = if count then incr leaves; block b in
  let combine (a,p) (b,q) = (a*q+b) land 0x3fffffff, (p*q) land 0x3fffffff in
  let join a b = if count then incr joins; combine a b in
  let read c = leaf (get c) in
  let merge (l,r) = let a = force l in join a (force r) in
  let n = Bytes.length data in
  let chunk j = Bytes.sub data (j*w) w in
  let half = n/w/2 in
  let samples = Array.make (Array.length edits+1) (0,0,0,0,0) in
  let start = now () in
  let write, query = match mode with
  | "fresh" ->
    ignore, (fun _ show ->
      let l = block (Bytes.sub data 0 (n/2)) in
      let r = block (Bytes.sub data (n/2) (n/2)) in
      fst (combine l r), if show then fst l else -1)
  | "direct" | "group" ->
    let cells = Array.init (n/w) (fun i -> cell (Symbol.nat (n+1+i)) (chunk i)) in
    let rec build id first len =
      if len = 1 then thunk (Symbol.nat id) read cells.(first)
      else (
        let a = build (2*id) first (len/2) in
        let b = build (2*id+1) (first+len/2) (len/2) in
        thunk (Symbol.nat id) merge (a,b)) in
    let left = build 2 0 half and right = build 3 half half in
    let root = thunk (Symbol.nat 1) merge (left,right) in
    let whole = if mode = "direct" then (fun _ -> force root)
      else (
        let g = S.group () in
        let o = S.observe g root in
        fun step -> if step > 0 then S.stabilize g; S.value o) in
    (fun j -> put cells.(j) (chunk j)),
    (fun step show -> let full = whole step in fst full, if show then fst (force left) else -1)
  | "region" | "pair" ->
    let r = S.create ~clock:(Symbol.nat 0) in
    let inputs = Array.init (n/w) (fun i -> S.input r (chunk i)) in
    let rec build first len =
      let result =
        if len = 1 then S.map (S.watch inputs.(first)) ~f:leaf
        else S.map2 (build first (len/2)) (build (first+len/2) (len/2)) ~f:join in
      S.set_equal result (=);
      result in
    let left = build 0 half and right = build half half in
    let query =
      if mode = "pair" then (
        let all = S.map2 left right ~f:join in
        let a,b = S.pair ~left:(Symbol.nat 1) ~right:(Symbol.nat 2) all left in
        fun _ show -> let x = force a in fst x, if show then fst (force b) else -1)
      else (
        let both = S.map2 left right ~f:(fun l h -> join l h,l) in
        let g = S.group () in
        let o = S.observe_local g both in
        fun step show ->
          if step>0 then S.stabilize g;
          let x,l = S.value o in fst x, if show then fst l else -1) in
    (fun j -> S.set inputs.(j) (chunk j)), query
  | _ -> invalid_arg "policy" in
  for step=0 to Array.length edits do
    let show = step>0 && step mod period = 0 in
    let t = if step=0 then start else now () in
    if step>0 then (
      let i,v = edits.(step-1) in
      Bytes.set data i (Char.chr v);
      write (i/w));
    let full,part = query step show in
    samples.(step) <- now () - t, full, part, !leaves, !joins;
    leaves := 0; joins := 0
  done;
  Array.iter (fun (ns,a,b,l,j) -> Printf.printf "%d,%d,%d,%d,%d\n" ns a b l j) samples

(* Independent roots, with one local region per root. Input segmentation is
   common to all policies, so Fresh can scan a view without a slice copy. *)
let selective reduce policy k w visible edits data =
  let count = String.starts_with ~prefix:"count-" policy in
  let policy = if count then String.sub policy 6 (String.length policy-6) else policy in
  let moving,mode = match String.split_on_char '-' policy with
    | ["fixed";m] -> false,m
    | ["moving";m] when m <> "visible" -> true,m
    | _ -> invalid_arg "schedule" in
  let roots = 100 and n = Bytes.length data in
  let span = n / roots in
  if visible<1 || visible>roots || span<w || n<>roots*span || span mod w<>0 then
    invalid_arg "layout";
  let blocks = span/w in
  let inputs = Array.init roots (fun i -> Bytes.sub data (i*span) span) in
  let chunk j = Bytes.sub inputs.(j/blocks) ((j mod blocks)*w) w in
  let leaves = ref 0 and joins = ref 0 in
  let scan b = reduce b k (fun () -> assert false) in
  let leaf b = if count then incr leaves; scan b in
  let join (a,p) (b,q) =
    if count then incr joins;
    (a*q+b) land 0x3fffffff, (p*q) land 0x3fffffff in
  let read c = leaf (get c) in
  let merge (l,r) = let a = force l in join a (force r) in
  let steps = Array.length edits in
  let answers = Array.make_matrix (steps+1) visible 0 in
  let samples = Array.make (steps+1) (0,0,0) in
  set_mode Timing;
  let start = now () in
  let write, query = match mode with
  | "fresh" -> ignore, (fun i -> scan inputs.(i))
  | "direct" | "group" | "visible" ->
    let cells = Array.init (n/w) (fun j -> cell (Symbol.nat (n+1+j)) (chunk j)) in
    let rec build id first len =
      if len = 1 then thunk (Symbol.nat id) read cells.(first)
      else (
        let a = build (2*id) first (len/2) in
        let b = build (2*id+1) (first+len/2) (len-len/2) in
        thunk (Symbol.nat id) merge (a,b)) in
    let trees = Array.init roots (fun i -> build (128+i) (i*blocks) blocks) in
    let set j = put cells.(j) (chunk j) in
    if mode="direct" then set, (fun i -> force trees.(i))
    else (
      let g = S.group () in
      let length = if mode="visible" then visible else roots in
      let obs = Array.init length (fun i -> S.observe g trees.(i)) in
      (fun j -> set j; S.stabilize g), (fun i -> S.value obs.(i)))
  | "region" | "deferred" ->
    let regions = Array.init roots (fun i ->
      let r = S.create ~clock:(Symbol.nat i) in
      let cs = Array.init blocks (fun j -> S.input r (chunk (i*blocks+j))) in
      let rec build first len =
        let result = if len=1 then S.map (S.watch cs.(first)) ~f:leaf
          else S.map2 (build first (len/2)) (build (first+len/2) (len-len/2)) ~f:join in
        S.set_equal result (=);
        result in
      let g = S.group () in
      let obs = S.observe_local g (build 0 blocks) in
      cs,g,obs) in
    (fun j ->
      let cs,g,_ = regions.(j/blocks) in
      S.set cs.(j mod blocks) (chunk j);
      if mode="region" then S.stabilize g),
    (fun i -> let _,_,obs = regions.(i) in S.value obs)
  | _ -> invalid_arg "policy" in
  Array.iteri (fun step row ->
    let first = if moving then (step/4 mod 2)*(roots/2) else 0 in
    let t = if step=0 then start else now () in
    if step>0 then (
      let i,v = edits.(step-1) in
      Bytes.set inputs.(i/span) (i mod span) (Char.chr v);
      write (i/w));
    for offset=0 to visible-1 do
      row.(offset) <- fst (query ((first+offset) mod roots))
    done;
    samples.(step) <- now ()-t, !leaves, !joins;
    leaves := 0; joins := 0) answers;
  Array.iteri (fun i (ns,l,j) ->
    Printf.printf "%d,%d,%d" ns l j;
    Array.iter (Printf.printf ",%d") answers.(i);
    print_newline ()) samples
