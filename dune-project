(lang dune 3.0)
(name adapton)
(generate_opam_files true)
(license Apache-2.0)
(authors "Matthew Hammer")
(maintainers "Matthew Hammer <matthew.hammer@gmail.com>")
(source (github Adapton/adapton-ml))
(homepage "https://adapton.org")
(package
 (name adapton)
 (synopsis "Incremental computation in OCaml with named thunks, change propagation and Standing Demand")
 (description "Adapton tracks dependencies between named cells and thunks in a demanded computation graph. After an edit, force a root on demand or keep a group of roots current at batch boundaries with Standing Demand. Includes projected reads, incremental hash tries, loops, reductions and merge sort. Implements Adapton standard v10 with the v8 repair counters and settled checkpoints.")
 (depends (ocaml (>= 4.14))))

(package
 (name adapton-bench)
 (synopsis "Executable Adapton benchmarks and independent answer checks")
 (description "Native benchmark drivers for sorted demand, scope, reversal, matrices, point trees, QuickHull and the Anderson suite.")
 (depends
  (ocaml (>= 5.2))
  (adapton (= :version))
  (incremental (>= v0.17.0))
  (mtime (>= 2.2.0))))
