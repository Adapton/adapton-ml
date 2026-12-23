# Generated operations with separate edges

Run python3 tools/separate031/separate.py A and repeat with B in a committed checkout with the workflow dependencies. Uses the fixed OCaml matrix region from tools/arena031. The two levels of storage and the two operation choices form four clients.

* Separate and Unrolled store observations on separate edge objects. Unrolled emits the pending transition and short-circuit dirty test for each width, and expands flag updates at signaling and repair sites. Individual field accesses are already direct.
* Packed and Direct store edges inside the trace. Direct uses the existing tools/direct031 generator. It can also eliminate repeated decoding of owner and position, a cost absent from Separate.

The two generators have different opportunities. Within each storage choice, compare its generated and ordinary operations. Compare Unrolled to Direct to choose between the generated implementations. Ordinary Adapton supplies the history reference outside timing. All engines are disposable. No installed API changes.

Keep the same inputs, seeds, strip partition, editor, demand, full oracle and compiler settings. The prior three-way and four-way scripts retain their original clients. Check all results and step-level counters, then compare byte-identical histories on the first seed at both sizes per side. Time each build twelve times per seed, following the same balanced Latin square as tools/direct031. Emit SIZE and LINK records in that format. Compare opening, repair and whole session independently. The experiment does not isolate individual generated operations or cover changing trace widths.
