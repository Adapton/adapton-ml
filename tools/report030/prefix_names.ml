(* Inserted into a disposable Symbol module for the benchmark only.
   The tables live for one process/page. Hits require equal constructors,
   even when two distinct symbols hash to the same slot. *)
let cache_text = ref false
let cache_pairs = ref false
let recording = ref false
let requests = ref 0
let misses = ref 0
let words = ref [||]
let pairs = ref [||]
let start_names mode check =
  recording := check;
  cache_text := mode="texts" || mode="names";
  cache_pairs := mode="names";
  if !cache_text then words := Array.make 256 None;
  if !cache_pairs then pairs := Array.make 16384 None

let construct kind =
  if !recording then incr misses;
  make kind

let text s =
  if !recording then incr requests;
  if not !cache_text then construct (Text s)
  else
    let i = Hashtbl.hash s land 255 in
    match !words.(i) with
    | Some ({kind=Text old;_} as v) when String.equal old s -> v
    | _ ->
        let v = construct (Text s) in
        !words.(i) <- Some v;
        v

let compound tag f a =
  if !recording then incr requests;
  let kind () = if tag then Tag(f,a) else Call(f,a) in
  if not !cache_pairs then construct (kind ())
  else
    let i = (f.h * 65599 + a.h + Bool.to_int tag) land 16383 in
    match !pairs.(i) with
    | Some ({kind=Call(x,y);_} as v) when not tag && equal f x && equal a y -> v
    | Some ({kind=Tag(x,y);_} as v) when tag && equal f x && equal a y -> v
    | _ ->
        let v = construct (kind ()) in
        !pairs.(i) <- Some v;
        v

let call f a = compound false f a
let tag f s = compound true f (text s)
