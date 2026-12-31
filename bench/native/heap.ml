let live () = Gc.full_major (); (Gc.stat ()).live_words * (Sys.word_size / 8)
let heap_session held construct =
  let base = live () in
  let repair = construct () in
  let first = live () in
  repair ();
  let last = live () in
  ignore (Sys.opaque_identity (held,repair));
  Printf.printf "[%d,%d,%d]" base first last
