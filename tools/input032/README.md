# Edited input chunks · Report 032

The sort client visits unchanged spans in the original array. It stably sorts newest-first patches by offset and skips older duplicates. First and partial demand filter directly. Full demand writes the sort buffer, keeping a sticky marker for a moved boundary. The old output publication and separate engine edges remain in place.

From the port root use Python 3, patch and native OCaml 5.3. The stock subdirectory means the unmodified engine in each build. Use a checkout containing the base commit.

    d=$(mktemp -d)
    mkdir "$d/old"
    git archive f8738a0306626b24d94f04984190b0c5ca8c0604 | tar -x -C "$d/old"
    python3 "$d/old/tools/contract032/build.py" "$d/base"
    python3 tools/contract032/build.py "$d/trial"
    cp tools/input032/repeat.ml "$d/trial/stock/"
    (cd "$d/trial/stock" && ocamlopt -I +unix unix.cmxa siphash.cmx symbol.cmx proj.cmx history.cmx engine.cmx counters.cmx random.cmx list.cmx level_tree.cmx list_tree.cmx hash_trie.cmx loop.cmx adapton.cmx mtime_clock.cmx sorts.cmx repeat.ml -o repeat && ./repeat 12345 10)
    python3 tools/input032/replay.py "$d/base/stock" "$d/trial/stock" > samples.jsonl

The published first and 10% runs preceded the full-demand helper hoist. For the exact earlier build apply prefix-build.patch to a disposable copy of tools/report030/demand/sorts.ml before building the trial, then pass first 10 after the two directories. Only the full-demand function differs. Run 100 with the unpatched trial.

Each trace has 128 accumulated indexed replacements and 129 checks against stable order outside timing. Output fields are language, demand, seed, repetition, variant and either process allocation in bytes (−1, includes initialization and formatting) or cumulative CPU nanoseconds derived from Sys.time. The disposable build also retains the Fresh selector and single-name scope driver for the dashboard replay.

For the original isolated input comparison use 699678aea441a4cf0776c19ac3535c36dfcb5de4.
Current library builds also combine nested memo edges and the demand
benchmark shares intact output chunks. See tools/contract032/README.md.
