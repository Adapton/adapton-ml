(* Inserted after the stock scope editor by scope_equality.py. This client
   has one writer per boundary and a single demand after each batch. *)
let equal_env (a:int array) (b:int array) =
  let n = Array.length a in
  let rec loop i = i=n || (a.(i)=b.(i) && loop (i+1)) in
  let same = a==b || (n=Array.length b && loop 0) in
  if testing then assert (same=(a=b));
  same

(* Coalesce the small batches (one write or the two ends of a move).
   Compare only edited slots with their original values. A no-op must
   neither trigger a binding flush nor acquire a new version. *)
let changed_editor strategy =
  let input,update,validate = editor strategy in
  let published = Array.init m input in
  let apply send changes =
    let _,net = Stdlib.List.fold_right (fun (p,v) (seen,net) ->
      if Stdlib.List.mem p seen then seen,net else
      let a,body,_ = published.(owner.(p)) in
      p::seen,(if body.(p-a)=v then net else (p,v)::net)) changes ([],[]) in
    if net<>[] then update (fun j ((_,body,limit) as x) ->
      let _,old,bound = published.(j) in
      (* Immutable chunk bodies are copied only on a net slot change.
         Limit updates may cancel before the editor publishes them. *)
      let changed = body!=old || limit<>bound in
      if testing then assert (changed=(x<>published.(j)));
      if changed then (published.(j)<-x; send j x)) net in
  input,apply,validate

let () =
  if testing then (
    assert (equal_env [|1;2|] [|1;2|]);
    assert (not (equal_env [|1|] [|1;0|]));
    assert (not (equal_env [|1;2|] [|1;-2|]));
    Stdlib.List.iter (fun policy ->
      let _,apply,validate = changed_editor policy in
      let reject _ _ = failwith "no-op reached the graph" in
      apply reject [0,program.(0)];
      apply reject [0,blank;1,blank;0,program.(0);1,program.(1)];
      validate program) ["plain";"lazy"])
