module I = Incremental.Make ()
let seed = int_of_string Sys.argv.(1)
let n = int_of_string Sys.argv.(2)
let case = Sys.argv.(3)
let client = Sys.argv.(4)
let check = Sys.argv.(5) = "check"
let () = Adapton.set_mode Adapton.Timing
let start () = Gc.full_major (); Mtime_clock.elapsed_ns ()
let run start steps edit ask verify =
  let times = Array.make (steps+1) 0L in
  for step=0 to steps do
    if step>0 then edit ((step-1)/2) (step mod 2=1);
    let root=ask () in
    times.(step) <- Int64.sub (Mtime_clock.elapsed_ns ()) start;
    if check then verify step root
  done;
  Array.iter (Printf.printf "%Ld ") times;
  print_newline ()
let observe root =
  let obs=I.observe root in
  fun () -> I.stabilize (); I.Observer.value_exn obs
