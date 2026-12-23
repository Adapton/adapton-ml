(* Experimental alternatives for fractional demand only. *)
module Buffered = struct
  open Level_tree

  (* The buffer belongs to one invocation. A force can reenter merge.
     Preserve chunk boundaries, tie order, and the order of all forces. *)
  let rec merge (xs, i, ys, j, k, nil, le) =
    let bound = k * Symbol.level_unit in
    let remaining stream p = match stream with
      | None -> 0 | Some c -> Array.length c.chunk - p in
    let emit buf len next =
      Counters.add "chunkMerged" len;
      let chunk = if len = Array.length buf then buf else Array.sub buf 0 len in
      Some {chunk; name = snd chunk.(0); next} in
    let rec loop x i y j buf len =
      match x, y with
      | None, None -> if len = 0 then None else emit buf len nil
      | _ ->
        let left = match x,y with
          | Some a, Some b -> le (fst a.chunk.(i)) (fst b.chunk.(j))
          | Some _, None -> true | _ -> false in
        let c = Option.get (if left then x else y) in
        let p = if left then i else j in
        let item = c.chunk.(p) in
        if len > 0 && Symbol.level (snd item) >= bound then
          emit buf len (thunk (snd item) merge (x,i,y,j,k,nil,le))
        else (
          let buf =
            if len < Array.length buf then buf
            else (
              let size = if len = 0 then remaining x i + remaining y j else 2*len in
              let a = Array.make size item in
              Array.blit buf 0 a 0 len;
              a) in
          buf.(len) <- item;
          if p+1 < Array.length c.chunk then
            if left then loop x (p+1) y j buf (len+1)
            else loop x i y (p+1) buf (len+1)
          else
            let rest = force c.next in
            if left then loop rest 0 y j buf (len+1)
            else loop x i rest 0 buf (len+1))
    in
    loop xs i ys j [||] 0

  let join _ symbol l r =
    within_space (Symbol.call (Symbol.text "cmerge") symbol)
      (fun () -> merge (l,0,r,0,k,thunk_at LT.nil_name,Filter.le))

  let sort (stop,t) =
    let ask name bound = within_space (Symbol.text name) (fun () ->
      let stream = LT.reduce_env (get t) bound None Filter.sort_leaf join in
      match stream with None -> None | Some _ -> T.limited_prefix stream rank (k+1)) in
    match ask "filtered" stop with
    | Some _ as answer -> answer
    | None -> ask "fallback" infinity
end

(* One fixed prefix per session. Reuse the first-chunk client's array
   merge, filtering at the same rank bound as the stream. *)
module Runs = struct
  let filter (b,limit) =
    let kept = Dynarray.create () in
    iter_leaf b (fun _ (s,x) ->
      if pack x (Filter.slot s) < limit then Dynarray.add_last kept (x,s));
    let a = Dynarray.to_array kept in
    T.sort_by_le (fun x y -> x <= y) a;
    a

  let leaf limit s b = memo (Symbol.tag s "leafSort") filter (b,limit)

  let ask t name bound = within_space (Symbol.text name) (fun () ->
    LT.reduce_env (get t) bound [||] leaf First.join)

  let finish t a =
    let a = if Array.length a < rank then ask t "fallback" infinity else a in
    let key i = let x,s = a.(i) in pack x (Filter.slot s) in
    let pivot = key (rank-1) in
    let stop = Array.fold_left (fun best c ->
      if c > pivot then min best c else best) infinity cuts in
    let len = ref rank in
    while !len < Array.length a && key !len < stop do incr len done;
    let out = if !len = Array.length a then a else Array.sub a 0 !len in
    let s = snd out.(0) in
    Some (cell (Symbol.tag s "oelement") (T.Element (s,out)))

  let sort (limit,t) = finish t (ask t "filtered" limit)

  (* Replacements preserve tree shape. Wire the input cells to permanent
     leaf thunks. A filtered-out edit now stops before the parent join. *)
  let read (t,limit) = match get t with
    | T.Element (_,b) -> filter (b,limit)
    | _ -> assert false

  let merge a b =
    let m = Array.length a and n = Array.length b in
    if m=0 then b else if n=0 then a else (
      if args.(4)="check" then Counters.add "chunkMerged" (m+n);
      let out = Array.make (m+n) a.(0) in
      let rec loop i j =
        if i=m then Array.blit b j out (i+j) (n-j)
        else if j=n then Array.blit a i out (i+j) (m-i)
        else if First.before a.(i) b.(j) then (
          out.(i+j) <- a.(i); loop (i+1) j)
        else (out.(i+j) <- b.(j); loop i (j+1)) in
      loop 0 0;
      out)

  let combine (l,r,fast) =
    let a = force l in
    let b = force r in
    if fast then merge a b else First.join () () a b

  let publish (t,root) = finish t (force root)

  let wire name t limit fast =
    let rec build node = match get node with
      | T.Element (s,_) -> thunk (Symbol.tag s "leafSort") read (node,limit)
      | T.Binary {symbol; left; right; _} ->
          let l = build left in
          let r = build right in
          thunk symbol combine (l,r,fast)
      | T.Empty -> assert false in
    let root = within_space (Symbol.text "filtered") (fun () -> build t) in
    thunk name publish (t,root)
end
