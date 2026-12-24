# ClojureScript

Geschichte shares repository, filesystem, query, content, diff, Git object,
pack, protocol, revision, and merge semantics between Clojure and ClojureScript.
Node uses `Uint8Array` and its native crypto implementation rather than converting
binary data to persistent Clojure vectors.

Compile and run the Node gate with:

```sh
clojure -M:cljs-test
node target/node-test.js
```

Datahike database creation, connection, transactions, versioning, and store-ref
operations are asynchronous on Node/browser platforms. Geschichte exposes these
effects through partial-CPS. JVM callers retain direct synchronous values.

Host facilities are separate capabilities:

- repository and query APIs do not require Muschel;
- browser filesystem/CLI behavior requires a host filesystem adapter;
- JVM smart HTTP and SSH process transports are not implicitly available in a
  browser sandbox;
- Node hosts may inject their own permitted transport implementation.

The Git-shaped interpretation and Datalog query views are therefore usable for a
browser UI even when clone/push and host filesystem projection remain server-side.

Files checked out from Git are read from their pack, which only the JVM can do so
far. Pass `:copy-contents? true` to `geschichte.git.http/clone!` or
`geschichte.git.checkout/materialize!` to store copies that ClojureScript can read.

## Merging

`geschichte.merge/plan` and `prepare!` work without a JVM, including edits to
different lines of one file, conflicts and planning budgets. They return
partial-CPS computations:

```clojure
(async
  (let [ours (:geschichte.commit/id (repo/head-commit conn))
        {:keys [kind]} (await (merge/plan conn ours theirs))]
    (if (= :fast-forward kind)
      (await (repo/fast-forward! conn theirs))
      (await (merge/prepare! conn ours theirs {:keep-conflicts? true})))))
```

The commits of both sides must be in the local store. Commits imported from Git
whose files have not been loaded yet need a JVM to load them first.

## Reading cold snapshots

The existing arities of `geschichte.query` views and `content/info` return
direct values and require resident indexes. Pass a final `{:sync? false}`
to compose a partial-CPS read. For example, in a CLJS `async` body with
`db` bound to one immutable Datahike value, use

```clojure
(let [conn (atom db)
      tree (await (query/worktree db {:sync? false}))
      id   (get-in tree ["notes.txt" :content])]
  (when id
    (await (content/consume-range-by-id! conn id 0 12 consume!))))
```

A list reads metadata. A chunked range validates the manifest and fetches
only overlapping chunks. Full representations and deltas reconstruct the
whole file. For a known path use `repo/read` or `repo/read-at` directly to
avoid listing the tree. `repo/source-view` and `repo/tree` explicitly
materialize tree metadata. These operations follow platform defaults.
On the JVM the optional CPS view wraps a direct Datahike query.

The host opens the store, supplies the authorized snapshot and keeps the
store and reachable commits alive for the entire read. Datahike 0.8.2035
awaits cold schema metadata for checkpoint reads. Konserve 0.9.424 honors
IndexedDB binary offsets. A mutable branch
name can be stale in a frontend-first cache. Resolve the commit ID at
the authority before reading. Status, log, checkpoint verification, merge
budgets and mutation paths still need locally available indexes.
