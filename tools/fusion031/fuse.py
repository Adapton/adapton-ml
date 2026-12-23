"""Pass a failed check's observation to just the current reevaluation frame."""
def fuse(path,change):
    def sub(a,b): change(path,a,b)
    sub('type frame = {','''type repair_result =
  | Aligned_trace | Retry
  | Forward_get of slot * value * int
  | Forward_force of slot * value * int

type frame = {
  mutable forward : repair_result;''')
    sub('let signal (target : slot) (fresh : value option) (from : History.node_id) =',
        '''let epoch = ref 0
let signal (target : slot) (fresh : value option) (from : History.node_id) =
  incr epoch;''')
    sub('    (not (any_signaled trace) || repair_trace trace 0)',
        '    (if any_signaled trace then repair_trace trace 0 else Aligned_trace)')
    sub('    if not edge.live then false','    if not edge.live then Retry')
    sub('      let holds =','      let verdict =')
    sub('        | Put a -> alloc_same a edge.target.node',
        '        | Put a -> if alloc_same a edge.target.node then Aligned_trace else Retry')
    sub('''                | [] -> same_value now seen
                | _ -> ( match Proj.apply p now with Some x -> same_value x seen | None -> false))
            | _ -> false)''','''                | [] -> if same_value now seen then Aligned_trace
                        else Forward_get (edge.target,now,!epoch)
                | _ -> (match Proj.apply p now with Some x when same_value x seen -> Aligned_trace | _ -> Retry))
            | _ -> Retry)''')
    sub('''                (match p with [] -> same_value v seen | _ -> ( match Proj.apply p v with Some x -> same_value x seen | None -> false))
                && not (thunk_dirty edge.target)
            | _ -> false)
        | Forcing _ -> false
      in
      holds
      && begin
           set_signaled edge false;
           repair_trace trace (i + 1)
         end''','''                let equal = match p with [] -> same_value v seen
                  | _ -> (match Proj.apply p v with Some x -> same_value x seen | None -> false) in
                if equal && not (thunk_dirty edge.target) then Aligned_trace
                else if p=[] && edge.live && not edge.signaled then
                  Forward_force (edge.target,v,!epoch)
                else Retry
            | _ -> Retry)
        | Forcing _ -> Retry
      in
      match verdict with
      | Aligned_trace ->
           set_signaled edge false;
           repair_trace trace (i + 1)
      | other -> other''')
    sub('  if repair_trace trace 0 then begin','''  let verdict = repair_trace trace 0 in
  if verdict == Aligned_trace then begin''')
    sub('      evaluate s demand\n','      evaluate s demand Retry\n')
    sub('    evaluate s demand\n','    evaluate s demand verdict\n')
    sub('and evaluate (s : slot) (demand : edge) : value =','and evaluate (s : slot) (demand : edge) forward : value =')
    sub('{ node = s; version = (if','{ forward; node = s; version = (if')
    sub('''  let v =
    match s.node with
    | N_cell v -> v
    | N_thunk _ -> fail "get''','''  let v = match !e.stack with
    | {forward=Forward_get (target,v,stamp); _} as f :: _ when target == s && stamp = !epoch && p=[] ->
        f.forward <- Retry;
        v
    | _ -> match s.node with
    | N_cell v -> v
    | N_thunk _ -> fail "get'''.replace('{forward=Forward_get (target,v,stamp); _} as f ::','({forward=Forward_get (target,v,stamp); _} as f) ::'))
    sub('let bind_memo name','''(* Only reached after the ordinary put. Force completion either cleared
   the old demand or re-signaled it. Any intervening signal cancels reuse. *)
let force_bound s =
  match !e.stack with
  | ({forward=Forward_force (target,v,stamp); _} as f) :: _
    when target == s && stamp = !epoch ->
      f.forward <- Retry;
      let t = thunk_of s in
      !e.meta <- !e.meta + 1;
      let demand = new_edge s !e.meta force_all v in
      if !e.history_on then begin
        ev (History.Force_begin (demand.id, Some t.result_meta));
        ev (History.Force_end demand.id)
      end;
      if !counting then st.reuses <- st.reuses + 1;
      v
  | _ -> force_slot s (thunk_of s)

let bind_memo name''')
    sub('      let v = force_slot s (thunk_of s) in\n      if !counting then st.forces <- st.forces + 1;\n      Obj.obj v\n    end\n\n(* Only',
        '      let v = force_bound s in\n      if !counting then st.forces <- st.forces + 1;\n      Obj.obj v\n    end\n\n(* Only')
