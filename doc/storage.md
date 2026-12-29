# Storage, deltas, and large files

Paths and commits reference logical content IDs. Physical representation is an
implementation choice and never changes file identity.

```text
path/tree entry → logical content ID → full | line delta | chunk manifest
                                      → Datahike store ref
                                      → Konserve blob value
```

## Text

Valid UTF-8 text without NUL bytes is eligible for Myers line deltas. Delta chains
are bounded, so reconstruction cost cannot grow without limit. Unified Git-style
diff rendering uses the same portable line semantics on JVM and CLJS.

## Binary and large files

Binary data is byte-exact. Content-defined chunking finds stable boundaries, so
inserting bytes near the beginning of a large file does not shift every subsequent
chunk as fixed-size chunking would. Identical ranges reuse chunk IDs and store
payloads. Already-compressed formats may still change globally and therefore
deduplicate poorly; Geschichte does not run expensive format-specific transforms.

Payload writes are guarded until the store-ref transaction succeeds. A crash may
leave an unreferenced blob eligible for GC, but not a published dangling reference.

Git clients are sent the same chunks, one at a time, so a large file made here is not
stored again as a Git object. Chunks that hardly shrink, as those of videos, are sent
uncompressed, which is much faster. The SHA-1 of the file is checked on
the way; a pack with a damaged or missing chunk stays without its end and no client
accepts it. Files that arrive in a Git pack are read as a whole and, once checked out,
are stored both in the pack and in chunks.

Replication must copy store-ref targets as well as Datahike indices. This is the
remaining integration requirement for complete large-file transport through
Datahike/Konserve synchronization.

## Reading byte ranges

`geschichte.content/consume-range-by-id!` accepts a logical content ID, offset,
length and consumer. It captures one immutable database snapshot and validates
the complete chunk manifest before fetching only the overlapping payloads. Each
selected payload is hash- and size-checked; a sparse read does not recompute the
whole logical file hash. Offsets and lengths must be nonnegative integers within
the file, and safe integers in ClojureScript. Empty ranges validate metadata
without loading payloads.

The consumer receives bounded byte slices in order. Returning
`content/stop-consumption` prevents later payload reads. On ClojureScript,
`:async-consumer? true` awaits each partial-CPS consumer before proceeding.
Full or delta representations reconstruct the complete value before slicing;
historical or custom-threshold values can therefore require more memory. The
caller remains responsible for authorization, operation lifetime and retaining
the referenced content against garbage collection.

## Files beside the history

What is in the history stays there. Files that may have to be erased, like recordings,
can be kept beside it: the history gets a pointer in the format of Git LFS, and
`geschichte.lfs.store` the bytes.

```clojure
(require '[geschichte.lfs :as lfs] '[geschichte.lfs.store :as large])

(def files (large/open! (large/beside config)))    ; config of the repository
(def file (large/put! files in size))              ; {:oid "…" :size …}, reads a chunk at a time
(lfs/pointer file)                                 ; the text to commit
(lfs/attributes "*.mp4")                           ; the line for .gitattributes
(large/open-stream files (:oid file) offset length)
(large/erase! files (:oid file) {:by "ada" :reason "asked to"})
```

The store is a Datahike database of its own, without history, for all branches of a
repository. Whoever replicates the repository gets only the pointers. Its files are in
content-defined chunks, which files share.

`erase!` retracts a file, collects the garbage of the store, and checks that its chunks
are gone, but for those that other files have as well. If it is interrupted, `open!`
finishes it. The commits with the pointer stay valid, a note of who erased it when stays,
and the file is not taken again. It does not reach backups, clones, or what the disk
below keeps of deleted files.

One process may have a store open at a time, through one handle. It must be on disk or
remote: Datahike does not collect the garbage of a store in memory. Copy it with the
repository. What a failed upload leaves is removed. Files that no pointer leads to are not removed by themselves; `files` lists
all there are. Pointers are never merged line by line: if both sides changed one, it is a
conflict.
