open Adapton
module S = Standing
module B = S.Byte_blocks

let () =
  set_mode History;
  let r = S.create ~clock:(Symbol.nat 20) in
  assert ((history ()).standing = []);
  assert (B.create r ~data:"" ~width:0 = Error B.Empty);
  assert (B.create r ~data:"a" ~width:0 = Error B.Invalid_width);
  let a = Result.get_ok (B.create r ~data:"abc" ~width:2) in
  let b = Result.get_ok (B.create r ~data:"d" ~width:max_int) in
  assert (B.publish a [||] = Error B.Unsealed);
  let left = S.all (Array.to_list (B.leaves a)) in
  let both = S.map2 left (B.leaves b).(0) ~f:(fun xs s -> String.concat "" xs ^ s) in
  let g = S.group () in
  let read,obs = S.observe_reader g both in
  let panel = thunk (Symbol.nat 21) read () in
  let first = force panel in
  Result.get_ok (B.publish a [|2,'X';1,'Y';2,'c';0,'Z'|]);
  Result.get_ok (B.publish b [|0,'!'|]);
  Result.get_ok (B.publish a [||]);
  assert (B.publish a [|0,'x';3,'a'|] = Error (B.Invalid_index 3));
  assert (B.publish a [|-1,'x'|] = Error (B.Invalid_index (-1)));
  assert (force panel = "ZYc!");
  let snapshot = history () in
  let saved = History.to_json snapshot in
  assert (Stdlib.List.exists (function
    | _,1,History.Block_publish (1,[2;1;2;0],[1;0],[1]) -> true
    | _ -> false) snapshot.standing);
  Result.get_ok (B.publish a [|1,'b'|]);
  S.stabilize g;
  assert (S.value obs = "Zbc!");
  assert (first = "abcd" && History.to_json snapshot = saved);
  reset ();
  assert ((history ()).standing = []);
  (match B.publish a [||] with exception Invalid_argument _ -> () | _ -> assert false)

let () =
  set_mode Timing;
  let cases = ref 0 in
  for width = 1 to 4 do
    let r = S.create ~clock:(Symbol.nat width) in
    let w = Result.get_ok (B.create r ~data:"010" ~width) in
    let g = S.group () in
    let obs = S.observe_local g (S.all (Array.to_list (B.leaves w))) in
    let bound = ref 1 in
    for len = 0 to 4 do
      for code = 0 to !bound - 1 do
        let digits = ref code in
        let edits = Array.init len (fun _ ->
          let d = !digits mod 6 in
          digits := !digits / 6;
          d/2, (if d mod 2 = 0 then '0' else '1')) in
        for split = 0 to len do
          Result.get_ok (B.publish w [|0,'0';1,'1';2,'0'|]);
          let bytes = Bytes.of_string "010" in
          Stdlib.List.iter (fun batch ->
            Array.iter (fun (i,v) -> Bytes.set bytes i v) batch;
            Result.get_ok (B.publish w batch);
            assert (String.concat "" (S.value obs) = Bytes.to_string bytes))
            [Array.sub edits 0 split; Array.sub edits split (len-split)];
          incr cases
        done
      done;
      bound := !bound * 6
    done
  done;
  assert (!cases = 29860 && (history ()).standing = [])
