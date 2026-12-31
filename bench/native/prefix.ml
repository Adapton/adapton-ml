let args = Sys.argv
let now () = Mtime.Span.to_float_ns (Mtime_clock.elapsed ()) *. 1e-9
let publish = print_endline
