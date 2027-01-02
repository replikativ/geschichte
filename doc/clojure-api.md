# Clojure API

Geschichte deliberately exposes small namespaces rather than one generated API.

| Namespace | Responsibility |
|---|---|
| `geschichte.repo` | repository lifecycle, worktree/index, commits, refs, merge and history |
| `geschichte.fs` | directory-aware byte filesystem over the current worktree |
| `geschichte.workspace` | structurally shared Datahike workspaces and publication |
| `geschichte.query` | portable read views over Datahike database values |
| `geschichte.git.local` | native `.git` discovery and object/ref import |
| `geschichte.git.http` | injectable smart-HTTP clone/fetch/push/pull |
| `geschichte.git.http-backend` | Ring handler for native `git clone`, `git fetch` and `git push` |
| `geschichte.git.transport` | JVM HTTP/SSH transport selection |

## Import a public Git repository without a physical checkout

The JVM host supplies and owns a fresh initialized Datahike repository. The Git
transport writes files and exact Git objects directly into Geschichte; neither a
`.git` directory nor a native Git process is needed for HTTP import.

```clojure
(require '[geschichte.repo :as repo]
         '[geschichte.git.transport :as transport]
         '[geschichte.git.client :as client])

;; `conn` is an exclusively owned, initialized, empty Geschichte repository.
(def url "https://github.com/octocat/Hello-World.git")
(def imported
  (transport/clone! {:conn conn :remote "origin" :url url}))

(keys (repo/worktree conn))              ; => ("README")
(String. ^bytes (repo/read conn "README") "UTF-8")
(repo/configuration conn)                ; saved origin and branch upstream

;; Fetch changes without publishing them into the current worktree.
(def fetched
  (transport/fetch! {:conn conn :remote "origin" :url url}))

;; Apply separately, after the host has checked its permissions and policy.
(client/apply-pull! conn "origin" fetched
                    {:policy :ff-only
                     :branch (subs (:ref imported) (count "refs/heads/"))})
```

A fetch transfers only what is missing. It names the history held here to the
server, and asks for nothing when all advertised refs are held (`:up-to-date?`).

Everything reachable from a verified ref is stored. A fetch checks this for the
new refs before publishing the pack and refs together. If the server left
something out, it throws `:geschichte.git.client/incomplete-fetch` and changes
nothing. `:geschichte.git.ref/connected` records the OID at which a ref was last
checked. Refs recorded without a check, by older versions or by a local import,
are checked once by the next fetch; if their history is incomplete, they are
not relied on.

`:haves` overrides the commits named to the server; everything reachable from
them must be held. Fetches with an `:import-budget` neither check nor derive
anything: they transfer everything unless given `:haves`.
Callers own the connection/object-store lifetime and coordinate garbage
collection during these operations.

Of an imported history, only the commit that was checked out has its files in
Geschichte's own form. Those of any other commit are loaded when something reads
them through a connection, such as `repo/tree`, a diff or a merge, and are kept
from then on. That adds to the database, but changes neither refs nor index nor
worktree. Call `geschichte.git.checkout/load-files!` to do it beforehand, for
example with an `:import-budget`. Budgeted merges need that, as they read one
fixed state of the database.

Fetch imports objects and updates remote-tracking refs; it preserves the local
worktree and index. Applying a pull requires a clean worktree/index and defaults
to fast-forward only. Divergence is refused rather than overwriting local work;
the lower-level API also supports explicit merge preparation. `:no-checkout?`
clones retain the remote configuration without selecting a branch upstream.
Clone failures can leave an unpublished partial repository; its host owns
cleanup, publication and retries. A clone is not a permission grant or an
instruction to load imported code.

`transport/clone!` chooses the ordinary JVM HTTP/SSH adapter and saves repository
configuration. For custom authentication or network policy, inject a host-owned
request function into `geschichte.git.http/clone!` / `fetch!` instead. These
lower-level transport functions do not configure the origin for the caller.
Keep credentials out of repository URLs/configuration. Embedded sandboxes must
not receive the default host transport implicitly. GitHub shorthand, connection
permissions, recurring synchronization, webhook handling and UI belong to the
embedding application.

## Serve a repository to Git clients

`geschichte.git.http-backend/handler` returns a Ring handler that native
`git clone` and `git fetch` can use:

```clojure
(require '[geschichte.git.http-backend :as http-backend]
         '[geschichte.git.store :as git-store])

(def objects (git-store/open conn))           ; shared by all requests: it holds the caches
(def git-handler (http-backend/handler objects))
;; Mount it below any path, e.g. /ada/project.git, in a Ring server.
;; Close `objects` after the last request.
```

Served are the repository's own branches and tags, including fetched annotated
tags, but no remote-tracking refs. Commits made in Geschichte are stored in
their Git form when a client first lists a ref to them, so the connection must
be able to write and the first clone after many new commits takes longer.

The host decides who may read. That decision covers the whole database: as with
Git's own protocol-v2 server, a client that knows an object's OID can fetch it
even when no served ref leads to it, including objects fetched from a private
remote.

Packs are streamed from an `InputStream` body, which the web server must close
when the client goes away. An error while a pack is being written reaches the
client as a failed transfer, and the host through the thread's uncaught
exception handler. All versions of Git's protocol are spoken, so that libraries
such as go-git and libgit2 work too. Shallow clones have all of Git's options
(`--depth`, `--deepen`, `--shallow-since`, `--shallow-exclude`, `--unshallow`),
and partial clones all its filters (`--filter=blob:none`, `blob:limit=1m`,
`tree:0`) except `sparse:oid`.

### Accepting pushes

Pushes are refused unless the host passes `:authorize-push`:

```clojure
(http-backend/handler
 objects
 {:max-pack-bytes (* 256 1024 1024)
  :authorize-push
  (fn [{:keys [request ref kind old new fast-forward? push-options object-store]}]
    (cond
      (not (may-write? (user-of request))) "you may not write here"
      (and (= ref "refs/heads/main") (or (= kind :delete) (not fast-forward?)))
      "main cannot be rewritten"
      :else true))})
```

It is called for every ref, before anything of the push is published. `:kind` is
`:create`, `:update` or `:delete`. Only `true` allows the update; a string is
the reason shown to the client. `:push-options` are the strings given with `git
push -o`, for example a title for a proposal. The host also has to authenticate the request:
Git asks for credentials when it gets a 401 response with `WWW-Authenticate`.

To decide by what is in the files, read them from the `:object-store`. It has the
pushed objects while the function runs, and they are gone if nothing is allowed:

```clojure
(defn too-large [objects old new]
  (let [tree #(when % (:tree (reachable/commit objects %)))]
    (some (fn [[path [_ blob]]]
            (when (and blob (< 1000000 (alength (store/read-payload objects blob))))
              (str path " is too large")))
          (code/changed-files objects (constantly true) (tree old) (tree new)))))
```

`:on-push` is called with the `:updates` that were made. What it returns, a string
or several, is shown to whoever pushed, for example where to go on:

```console
$ git push origin plan
remote: Proposal opened: https://example.org/proposals/12
```

A pushed branch appears as an ordinary Geschichte branch, and its files are
loaded when they are first read, which only the JVM can do. All refs of a push
move in one transaction. With `git push --atomic` a ref that is refused keeps
the others from moving, too.

If the branch is the one checked out on the serving connection, its files are
updated with it, or the push is refused when that would lose uncommitted work.
The rules are those of
[publishing](workspaces.md#publishing-into-a-checked-out-ref), including
`core.bare`, which is what a repository that is only pushed to should have.
Pushed tags are kept like fetched ones, outside `repo/refs`.

### Exchanging commits without a Git transport

Peers with a transport of their own can send the pack that `git push` would
send, and receive it under the same rules:

```clojure
(require '[geschichte.git.pack-write :as pack-write]
         '[geschichte.git.reachable :as reachable]
         '[geschichte.git.receive-pack-server :as receive-pack])

;; What a peer that has the OID `have` lacks of `tip`, as a thin pack:
(let [{:keys [oids known?]} (reachable/missing objects [tip] [have])]
  (pack-write/write! objects oids out {:known known?}))

;; On the other side. Without `:pack`, the objects must be stored already.
(receive-pack/update-refs! objects
                           [{:ref "refs/heads/proposal" :old nil :new tip}]
                           {:pack in :max-pack-bytes (* 256 1024 1024)})
;; => {:updates [{:ref ... :old nil :new tip}]}, with an :error if refused
```

In one process, `geschichte.git.transfer/copy!` takes the objects from one object
store to the other without a file between them. Among branches of one Datahike
store, large files made in Geschichte are then not written again:

```clojure
(transfer/copy! destination objects oids {:known known?})
;; => {:shared 1 :copied 12}
```

`:old` is the OID the ref must have. `:authorize` works as `:authorize-push`
above. Without it every update is allowed, also one that is no fast-forward.
With `:atomic? true` all updates are made or none.

## Incoming synchronization

`transport/pull!` uses the checked-out local branch's saved upstream when it
matches the requested remote. An explicit `:options {:branch "docs"}` overrides
that source selection. The remote source branch is independent of an optional
local destination `:ref`; changing the remote's default HEAD does not retarget an
existing clone. If the selected branch disappears from the fetched advertisement,
pull refuses rather than using a stale tracking ref or falling back to HEAD.

```clojure
(transport/pull! {:conn conn :remote "origin" :url url
                  :options {:policy :ff-only}})
```

Success includes `:pull/status` of `:initialized`, `:up-to-date`, `:fast-forward`
or `:local-ahead`. The default policy does not merge divergent histories or push
local commits. Expected refusals expose `:pull/status` in `ex-data`:
`:local-changes`, `:diverged`, `:missing-branch` or `:unsupported-upstream`.
Fetch may update remote-tracking metadata even when applying the pull is refused;
the local worktree/index remain unchanged on these precondition refusals.

`transport/push!` publishes one commit. It stores the Git objects of native
commits and records their OIDs, so each commit is projected once and keeps its
OID; the connection must be writable. Only objects missing from the history of
the advertised refs are sent, and `:up-to-date?` reports that nothing was. An
existing ref only moves forward: otherwise the push throws
`:geschichte.git.client/not-fast-forward` with `:reason` `:diverged`, or
`:unknown-remote-commit` when the remote's commit was never fetched. `:force?`
overrides both and discards the remote's commits.

These APIs require exclusive caller ownership of the mutable repository during
application. Checkout/materialization can replace files in multiple transactions;
it is **not an atomic publication API for a concurrently edited live Memory**.
For a collaborative host, prepare downloads/checkouts in a privately owned
workspace and publish through a separately guarded merge/proposal operation.
Host permissions, source revision checks, cleanup, resource limits and incoming
sync scheduling remain explicit responsibilities. An exception after
materialization starts may leave partial private preparation; it must not be
advertised as a published sync or replayed blindly. No push authorization is
implied by fetching or successfully applying an incoming update.

JVM HTTPS imports can share an explicit operation-local `:import-budget` across
discovery, pack ingestion, checkout and lazy reconstruction. See
[Git import budgets](git-import-budgets.md) for counter units, cooperative
deadline/cancellation, supported transports and the private-publication contract.

## Filesystem API

```clojure
(require '[geschichte.fs :as fs])

(fs/mkdir! conn "/src")
(fs/write! conn "/src/demo.clj" (.getBytes "(ns demo)\n" "UTF-8"))
(fs/stat conn "/src/demo.clj")
(fs/list-dir conn "/src")
(fs/rename! conn "/src/demo.clj" "/src/core.clj")
(fs/delete! conn "/src/core.clj")
```

Directory entities are worktree state. Git/Geschichte commits contain files;
empty directories are not committed.

## Checked JVM stream ingestion

`geschichte.content/transact-stream!` ingests a borrowed, finite binary
`InputStream` using content-defined chunks and bounded heap. Supply its exact
nonnegative byte size and a callback returning the metadata transaction data:

```clojure
(require '[geschichte.content :as content])

(with-open [source (clojure.java.io/input-stream finalized-file)]
  (content/transact-stream! conn source expected-size
    (fn [id] [{:attachment/id attachment-id
               :attachment/content [:geschichte.content/id id]}])
    {:expected-content inspected-content-id}))
```

The optional expected content UUID, complete hash, and actual byte count must
agree before the callback runs or metadata is published, even when the content
already exists. A source longer than declared consumes at most one extra byte
before refusal. The API does not close the caller's source. The caller retains
the source's exclusive finalized-file ownership and the database/GC lifetime
through the synchronous call. This does not provide an authority gate or a
worktree compare-and-swap: include the appropriate guard in the callback's
transaction data. Failure can leave unreferenced payloads for ordinary GC.
Existing file/byte ingestion APIs retain their representation-selection rules.

## Datalog

The query namespace returns stable maps for common UI/application needs, while
ordinary Datahike queries can combine repository facts with application data:

```clojure
(require '[datahike.api :as d]
         '[geschichte.query :as gq])

(gq/repository @conn)
(gq/refs @conn)
(gq/commits @conn)
(gq/worktree @conn)

(d/q '[:find ?path ?size
       :where
       [?entry :geschichte.work/path ?path]
       [?entry :geschichte.work/size ?size]]
     @conn)
```

Payload bytes are intentionally store refs, not indexed inline values. Query
metadata first and load bytes through `repo/read`, `repo/read-entry`, or Konserve
blob access only when required.

## Advancing an inspected workspace

`workspace/advance!` imports a committed source tip into a clean target workspace
and guards its captured target state inside the publication transaction. A host
which inspected the target earlier can also pass its physical Datahike checkpoint:

```clojure
(workspace/advance! incoming target
                    {:expected-checkpoint inspected-target-checkpoint})
```

Capture `inspected-target-checkpoint` with `d/commit-id` from the exact target DB
that was reviewed. A mismatch refuses with `::workspace/stale-advance` before
preparation or writes, including changes which preserve logical HEAD. The
existing writer guard then protects that same captured DB until publication.
Omitting the option retains ordinary advance behavior. An explicitly supplied
token must be a UUID; unknown options and malformed tokens refuse with
`::workspace/invalid-advance-options`. Only `:ref` and `:expected-checkpoint` are
accepted. This precondition does not confer authority, retain history, or replace
the host's store/room identity and lifetime checks.

## Committing files in one step

`commit-files!` commits a map from paths to their new bytes, nil to delete a
file. Nothing else has to be written or staged before:

```clojure
(repo/commit-files! conn {"brief.md" bytes, "old.md" nil}
                    {:message "Update the brief" :author "Ada"
                     :basis head-id})   ; optional: refuse if the branch moved on
```

It returns the commit, or nil if nothing changes. Local changes to other files
stay in the working tree. Changes to other files in the index are refused, since
they would be committed too. On the JVM it takes two transactions, however many
files there are.

`prepare-files` does all but the last transaction and returns the plan that
`prepared-commit-tx` takes, so an application can publish its own data with the
commit, as below. If it stops in between, the files are left staged. An
application whose repository serves only such commits passes
`:discard-changes? true`, by which the next one undoes what is left.

For an application that must check permission again before any write,
`plan-files` computes the prospective index without staging. It takes the
same arguments as `prepare-files`. Discarding the result leaves no branch,
payload or transaction. On the JVM an owner can use it like this.

```clojure
(let [{:keys [index stage!]} (repo/plan-files conn files opts)
      facts (project files index)]
  (locking owner
    (check-permission!)
    (let [plan (stage! conn)]
      (d/transact conn [[:db.fn/call publish plan facts]]))))
```

Here `publish` calls `prepared-commit-tx` as below. Check for a prior
receipt under the same guard before staging a retry. Every writer to the
workspace must respect the guard. Staging refuses a changed checkpoint or
another physical workspace, even for a no-op. The plan copies its input
bytes and keeps a database value alive in memory. It cannot protect history
from collection. Use it promptly and keep the connection open.

## Atomic publication with application receipts

`prepare-commit` captures one immutable repository DB after staging. It returns
a short-lived plan for an ordinary commit or a validated no-op; it does not
transact. Amend and pending merges are refused.

Call `prepared-commit-tx` **inside** a Datahike transaction function and append
application receipt data to its returned vector. Commit, logical ref, and receipt
then publish together. For idempotent recovery, look up the operation receipt
first: a duplicate must return the winning receipt without revalidating an old
plan. Authorization still belongs to the host application.

The plan binds its store identity and physical workspace branch, not only the
logical Git ref: a freshly forked workspace can share the same checkpoint.
The first API deliberately requires the exact physical Datahike checkpoint and
transaction number to remain current. The latter also distinguishes provisional
transactions within a writer batch that still share checkpoint metadata.
Any intervening transaction invalidates the plan, including
unrelated metadata changes. Finish schema, file writes, staging, and application
metadata before preparing. Existing unstaged files are preserved. A no-op returns
no commit/ref datoms, but still validates the same basis and can carry a receipt.
Plans are not durable queued work or history-retention pins; do not persist one
and assume its historical content survives future garbage collection.

## Merges with conflicts

`geschichte.merge/prepare!` returns a conflicting plan and changes nothing. With
`:keep-conflicts?` it does what `git merge` does: everything that merged is
staged, text changed on both sides gets conflict markers in the worktree, and the
paths stay open until someone decides.

```clojure
(merge/prepare! conn ours theirs {:keep-conflicts? true
                                  :message "Merge the budget"
                                  :labels {:theirs "budget"}})

(repo/pending-merge conn)
;; {:parent #uuid "…" :message "Merge the budget"
;;  :unmerged {"plan.md" {:kind :both-modified
;;                        :base {:content …} :ours {…} :theirs {…}}}}

(repo/read-entry conn (get-in (repo/unmerged conn) ["plan.md" :theirs]))

(repo/checkout-side! conn ["plan.md"] :theirs) ; or edit it with write!
(repo/stage! conn ["plan.md"])                 ; decides
(repo/commit! conn {:author "Ada"})            ; two parents, the merge's message
```

Office documents and other binary files get no markers. The worktree keeps our
version, `:open` in the result says `:unmarked :binary`, and `read-entry` gives all
three versions to compare or combine. `commit!` and `checkout!` refuse with
`::repo/unmerged-files` while a path is open.

A merge can start next to unstaged changes and untracked files. It refuses with
`::repo/local-changes` if it would overwrite one, or if anything is staged; the
paths are in `:local`, `:untracked` and `:directories`. `repo/fast-forward!` moves
to a descendant of HEAD in the same way and also keeps staged changes, and so does
`repo/checkout!` when it switches branches.

`repo/abort-merge!` goes back to HEAD, keeps changes to files the merge did not
touch, and refuses if it would lose an edit to a staged file.

## Pending merge cancellation

`repo/reset!` follows Git's pending-merge policy: `:soft` refuses without
changing the workspace; `:mixed` clears merge intent and resets the index while
preserving the worktree; `:hard` additionally resets the tracked worktree.
Both also forget unmerged paths.
`repo/checkout!` refuses while a merge is pending, as `git switch` does. With
`:force?` it clears merge intent in the same transaction as the checkout,
including that of the current branch. Refused operations preserve the complete
workspace and pending merge. Subsequent ordinary commits therefore use only
their current HEAD as parent, rather than inheriting a cancelled merge parent.

## Bounded merge planning

`geschichte.merge/plan` accepts `:merge-budget`, a shared operation created by
`geschichte.budget/create`. Start with `merge/recommended-budget-policy` and
verify `merge/budget-profile` when selecting a runtime dynamically. All required
finite dimensions and a positive deadline must be present before source access.
The planner leaves refs, index and worktree unchanged, but its content resolver
may store immutable merged content in the caller-owned private connection.
See [the resource and publication contract](bounded-merge.md) for exact units,
partial preparation, cancellation and the initial Node stream limitation.

## Async portability

JVM calls return direct values. Effectful CLJS calls return partial-CPS awaitable
values where Datahike/Konserve are asynchronous; pure query, diff, tree-merge planning over
given trees (`geschichte.merge.core`), Git object, and protocol operations remain synchronous.
