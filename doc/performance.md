# Performance

Run the reproducible JVM comparison with:

```sh
clojure -M:bench
```

The synthetic input is about 239 KB: 5,000 lines with 50 distributed
replacements. On the development machine (GraalVM JDK 25), representative warm
medians were:

| Operation | Median |
|---|---:|
| Geschichte line-vector Myers kernel | 20–28 ms |
| Geschichte unified renderer | 3–5 ms |
| Geschichte text-to-unified end to end | 13–21 ms |
| Native `git diff --no-index` end to end | 13–25 ms |

The first renderer took roughly 49 ms because every hunk rescanned its entire
prefix. Prefix consumption tables reduced that component to about 4 ms. The
portable line scanner then proved to be the remaining JVM bottleneck: using the
JDK's optimized string splitter while retaining the final-newline field reduced
end-to-end time from 40–48 ms to 13–21 ms. On this input Geschichte is now in
the same range as a complete native Git subprocess. JVM scheduling and GC make
the small sample noisy, so these figures are a performance checkpoint rather
than a general claim that the algorithms have equal throughput.

Further optimization should preserve `geschichte.diff` as the portable
semantics/reference implementation while allowing platform kernels:

- JVM: byte-oriented scanning and a primitive-array Myers/bisect kernel only if
  larger corpora show the JDK splitter or retained-frontier algorithm dominating;
- JavaScript: typed-array CLJS first, then WASM only if browser benchmarks justify
  the boundary cost;
- all kernels: differential fixtures against native Git and the portable result.

The current result is sufficient to continue in Clojure at the API/model layer;
Java or WASM is no longer justified by this input alone. Pack delta selection
still needs a separate dataset and benchmark because line-review deltas and
byte-level wire deltas optimize different things.

## Large Git pack checkpoint

The native CLI was exercised against the canonical Linux kernel repository on
2026-07-19. The GitHub response contained 9,476,437 delta objects in a roughly
6.6 GiB pack. A streaming receive kept RSS near 40–50 MiB. Compact object
discovery and delta resolution peaked at 1,830,656 KiB RSS under the 3 GiB native
heap ceiling.

The first breadth-oriented resolver retained the unresolved dependency width and
grew a reusable spill file beyond 7 GiB. The depth-first resolver retained only
the active chain and bounded siblings: this kernel run created no spill file at
all with a 256 MiB in-memory frontier. It resolved all deltas and published the
16 compact store-ref index shards successfully.

The memory result is the durable win; timing is still being optimized. The
current bounded primitive resolver (default since 87c92f2) runs the kernel
import with no memory, spill, or disk alarm at any point. On a representative
recent run the phases were roughly: receive ~20m33s, object discovery ~10m32s,
and delta resolution proceeding steadily through the 9.4 M objects under the
fixed frontier — while an ordinary default-sized clone finishes end to end in
~4.6 s at ~224% CPU and ~230 MiB peak RSS.

The progress curve shows independent root fronts help, but dense subtrees still
cause load imbalance — one active node's chain starves the others. **Dynamic
subtree work-stealing is the next performance step.** The bound to preserve
throughout is memory: correctness and flat RSS first, wall-clock second.

Next large-pack work, in order:

- dynamic work-stealing across independent bounded DFS fronts so dense subtrees
  don't serialize on one core, retaining the global frontier cap;
- profile and optimize `inflate-at` and Git COPY/INSERT byte application,
  reaching for a small Java kernel only where measurement justifies it;
- report resolved-object progress periodically on large packs;
- keep `clone --no-checkout` as the ingestion boundary so checkout failures can
  be diagnosed without discarding a successfully published pack.

## Reading a whole history

`clojure -M:bench-objects /path/to/git/repository` imports a repository and
reads every object reachable from HEAD, the work a Git server does for a clone.
On Datahike's repository (19,080 objects, 208 MB inflated, 2026-12-21), a walk
took about 10.4 s while each object read dereferenced the Datahike connection
to learn its store id, and about 2.0 s once the object store captured that id
and its opened pack sources. Native `git rev-list --objects` lists the same
objects in about 50 ms without reading blob contents.

A clone only reads commits and trees to list its objects, then copies most of
them compressed as they are stored. The same benchmark, on 2026-12-22:

| | Datahike | PyMC |
|---|---:|---:|
| Objects | 19,080 | 72,203 |
| List objects | 0.6 s | 3.3 s |
| Write pack | 1.0 s | 4.3 s |
| Pack size | 13.5 MiB | 536 MiB |
| Entries compressed anew | 242 | 23 |

Compressing every object anew took 8 s and 57.8 MiB for Datahike. Entries are
compressed anew when their delta base is not part of the pack. Writing any
object of a pack reads that pack's whole index, which favors large requests:
sending one object out of about 30,000 takes 11–18 ms.

## Memory of whole-repository operations

`clojure -J-Xmx256m -M:bench-memory` runs an import, an object listing or
concurrent clones in a JVM with a fixed heap; see the namespace for its steps.
PyMC's history is 72,203 objects, 1.9 GiB inflated and 536 MiB packed. On
2026-12-22, times including JVM and database start:

| Operation | Heap | Time |
|---|---:|---:|
| Import | 256 MiB | 24.3 s |
| One clone | 1 GiB | 9.3 s |
| One clone | 256 MiB | 8.7 s |
| Four clones at once | 256 MiB | 18.8 s |
| Eight clones at once | 512 MiB | 11.7 s |

With 192 MiB, loading Datahike already fails. Heap use follows the object
store's cache limits (64 MiB of pack chunks and 96 MiB of objects by default)
and the number of objects listed, not their size. Clones that share an object
store share its caches. A push is the exception: the client holds the finished
pack in memory before sending it.

Served over HTTP to a native `git clone --bare` on the same machine, with a heap
of 256 MiB. The time includes the client's own indexing of the pack, which alone
takes 0.5 s for Datahike and 7.5 s for PyMC:

| Operation | Datahike | PyMC |
|---|---:|---:|
| Clone | 1.6 s | 12.7 s |
| The same clone served by Git (`file://`) | 0.6 s | 9.1 s |
| Four clones at once | 2.9 s | 28.2 s |
| Clone with `--depth 1` | 0.3 s | 0.3 s |
| Fetch with nothing new | 0.1 s | 0.1 s |
| Fetch after one commit made in Geschichte | 0.5 s | 0.6 s |

Native pushes into an empty repository on the same server, also with 256 MiB:

| Operation | Datahike | PyMC |
|---|---:|---:|
| Push the whole history | 8.4 s | 19.9 s |
| Push all tags (523 and 138) | 8.2 s | 3.7 s |
| Push one commit | 1.0 s | 0.9 s |
| Push nothing new | under 0.1 s | under 0.1 s |

Each ref takes a transaction of its own. A single commit costs time in
proportion to the recorded history, not to the size of the change.

Four PyMC clones at once spend about half their time collecting garbage in
256 MiB.

Pack chunks are read whole into the chunk cache, about 3 ms for 4 MiB through
Konserve. A prototype that memory-mapped the chunk files instead was no faster
end to end, because inflating and hashing dominate; it would keep that cache
outside the heap.

## Node CLJS checkpoint

`clojure -M:cljs-bench` and `node target/node-bench.js` compile with advanced
optimizations and exercise the same synthetic 239 KB input. The initial Node results were:

| Operation | Node CLJS median |
|---|---:|
| Text-to-unified diff | 19.5 ms |
| Native Node SHA-1 of 239 KB Git blob | 0.53 ms |
| Encode and decode 1,000 pkt-lines | 5.4 ms |

The diff result is within the observed JVM 13–21 ms range. Node hashing delegates
to native `crypto`, while buffers remain `Uint8Array` throughout the Git codecs.
