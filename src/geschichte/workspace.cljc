(ns geschichte.workspace
  "Structurally shared, isolated Geschichte workspaces over Datahike branches.

  A Datahike branch owns one mutable worktree/index/ref catalog. Logical Git
  refs remain data inside that branch, so many workspaces may independently
  check out `refs/heads/main`. Publication copies only immutable Geschichte
  commit metadata and atomically advances one canonical ref; the workspace's
  worktree, index, configuration, and other refs stay private."
  (:refer-clojure :exclude [await list remove])
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [datahike.api :as d]
            [datahike.index.audit :as audit]
            [datahike.index.interface :as index]
            [datahike.store :as store]
            [datahike.versioning :as versioning]
            [geschichte.async :as execution]
            [geschichte.content :as content]
            #?@(:clj [[geschichte.git.reachable :as reachable]
                      [geschichte.git.store :as git-store]])
            [geschichte.merge.core :as graph]
            [geschichte.query :as query]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema]
            [geschichte.tree :as path-tree]
            [is.simm.partial-cps.async :refer [await]])
  #?(:cljs (:require-macros [geschichte.macros :refer [platform-async]]))
  #?(:clj (:require [geschichte.macros :refer [platform-async]])))

(def canonical-branch :db)

(defn branch-key
  "Return a Datahike branch keyword for a workspace name. Existing keywords
  remain unchanged; strings use the `geschichte.workspace` namespace."
  [name]
  (if (keyword? name)
    name
    (keyword "geschichte.workspace" (str name))))

(defn- normalize-ref [ref]
  (let [ref (or ref (throw (ex-info "A logical ref is required" {})))]
    (if (str/starts-with? ref "refs/") ref (str "refs/heads/" ref))))

(defn- io-result [value]
  (execution/io-result value execution/default-opts))

(defn fork!
  "Fork `conn`'s current immutable Datahike snapshot into an isolated physical
  workspace branch. Forking is O(1) in logical repository size because the
  persistent indices and store-ref payloads remain structurally shared."
  [conn name]
  (repo/fork-workspace! conn (branch-key name)))

(defn checkpoint-origin?
  "Closed portable identity of an exact repository database state. An origin
   conveys neither authorization nor GC retention. Logical commits use refs."
  [value]
  (and (map? value) (= #{:version :kind :commit :source} (set (keys value)))
       (= 1 (:version value)) (= :datahike (:kind value)) (uuid? (:commit value))
       (map? (:source value)) (= #{:store :repository} (set (keys (:source value))))
       (every? uuid? ((juxt :store :repository) (:source value)))))

(defn- checkpoint-opts! [opts]
  (when-not (and (or (nil? opts) (map? opts))
                 (every? #{:sync?} (keys opts))
                 (or (not (contains? opts :sync?))
                     (= (:sync? execution/default-opts) (:sync? opts))))
    (throw (ex-info "Unsupported checkpoint execution mode" {:type ::invalid-checkpoint-mode}))))

(defn- checkpoint-roots [db]
  ;; Compare a constant number of persisted addresses. In identity-preserving
  ;; memory stores a shared immutable root object is sufficient. No datom scan.
  (into {}
        (for [key (cond-> [:eavt :aevt :avet]
                    (get-in db [:config :keep-history?])
                    (into [:temporal-eavt :temporal-aevt :temporal-avet]))
              :let [tree (get db key)
                    supported? (and (satisfies? audit/IAuditable tree) (satisfies? index/IIndex tree))
                    address (when supported? (audit/-merkle-root tree))
                    root (when (and supported? (nil? address)) (index/-root-node tree))]]
          (do (when-not (or address root)
                (throw (ex-info "Checkpoint index has no verifiable root"
                                {:type ::checkpoint-index-unavailable})))
              [key {:address address :root root}]))))

(defn- same-checkpoint-roots? [before after]
  (and (= (set (keys before)) (set (keys after)))
       (every? (fn [[key {:keys [address root]}]]
                 (let [other (get after key)]
                   (if address (= address (:address other))
                       (and (nil? (:address other)) (identical? root (:root other)))))) before)))

(defn- checkpoint-source! [conn origin db]
  (when-not (and (checkpoint-origin? origin) db
                 (= (:commit origin) (d/commit-id db))
                 (= (get-in origin [:source :store])
                    (store/store-identity (get-in @conn [:config :store]))
                    (store/store-identity (get-in db [:config :store])))
                 (= (get-in origin [:source :repository])
                    (:geschichte.repo/id (query/repository @conn))
                    (:geschichte.repo/id (query/repository db))))
    (throw (ex-info "Geschichte checkpoint source is unavailable" {:type ::checkpoint-unavailable})))
  ;; Datahike drops unfinished secondary generations when branching. Such a
  ;; normalization cannot satisfy the exact-workspace contract.
  (when (some #(= :building (:db.secondary/status %)) (vals (:schema db)))
    (throw (ex-info "Checkpoint has a building secondary index" {:type ::checkpoint-building-index})))
  (checkpoint-roots db)
  db)

(defn resolve-checkpoint
  "Read and validate an exact origin without allocating a branch, connecting
   a writer or retaining evidence. Returns the native immutable DB, not a
   portable proof or capability. Caller owns source lifetime and retention.
   JVM sync / CLJS CPS; an explicit unsupported mode refuses before source IO."
  ([conn origin] (resolve-checkpoint conn origin nil))
  ([conn origin opts]
   (platform-async
    (checkpoint-opts! opts)
    (when-not (checkpoint-origin? origin)
      (throw (ex-info "Invalid Geschichte checkpoint origin" {:type ::invalid-checkpoint})))
    (checkpoint-source! conn origin
                        (await (execution/io-result
                                (versioning/commit-as-db conn (:commit origin) execution/default-opts)
                                execution/default-opts))))))

(defn fork-at-checkpoint!
  "Allocate ONLY a named physical workspace from an already resolved native
   DB. Source/origin correspondence is rechecked; a plain map is not a proof.
   Return immediately after allocation ACK, before connect/child verification.
   Caller must own construction cleanup before invoking: a thrown allocation
   can have created the branch. Never infer absence or blindly replay it.
   Resolve before acquiring allocation ownership, then connect the acknowledged
   branch and call verify-checkpoint-workspace!. No parent checkout/reset."
  ([conn name origin db] (fork-at-checkpoint! conn name origin db nil))
  ([conn name origin db opts]
   (platform-async
    (checkpoint-opts! opts)
    (checkpoint-source! conn origin db)
    (let [branch (branch-key name)]
      (when (= canonical-branch branch)
        (throw (ex-info "Cannot allocate over the canonical workspace" {:type ::invalid-checkpoint-destination})))
      (await (execution/io-result
              (versioning/branch! conn (d/commit-id db) branch execution/default-opts)
              execution/default-opts))
      branch))))

(defn verify-checkpoint-workspace!
  "Pure connected-child verification against the resolved immutable DB.
   A new physical branch identity is intentional; repository data, source
   configuration and index generations must remain exact. No files are read."
  [db child branch]
  (let [state #(select-keys % [:hash :max-tx :max-eid :op-count :schema :secondary-index-keys])]
    (when-not (and (= (d/commit-id db) (d/commit-id child))
                   (= (state db) (state child))
                   (same-checkpoint-roots? (checkpoint-roots db) (checkpoint-roots child))
                   (= (query/snapshot-config db) (query/snapshot-config child))
                   (= (branch-key branch) (get-in child [:config :branch])))
      (throw (ex-info "Checkpoint child changed during construction" {:type ::checkpoint-child-changed}))))
  child)

(defn prepare-checkout!
  "Prepare a newly forked workspace for Git-shaped `worktree add` options.
  `target-commit` must already be resolved in the source workspace. Detached
  checkouts are deliberately rejected; independent named-ref checkouts are the
  Geschichte workspace model."
  [conn target-commit {:keys [target new-branch reset-branch? detach?]}]
  (platform-async
   (when detach?
     (throw (ex-info
             "detached Geschichte workspaces are not implemented; use a named branch"
             {:requires :detached-head})))
   (if new-branch
     (let [ref (str "refs/heads/" new-branch)
           existing (get (repo/refs conn) ref)]
       (cond
         (and existing (not reset-branch?))
         (throw (ex-info (str "a branch named '" new-branch "' already exists")
                         {:branch new-branch}))

         (= ref (repo/current-ref conn))
         (await (repo/reset! conn target-commit {:mode :hard}))

         existing
         (do (await (repo/set-ref! conn ref target-commit))
             (await (repo/checkout! conn ref {:force? true})))

         :else
         (do (await (repo/create-ref! conn ref target-commit))
             (await (repo/checkout! conn ref {:force? true})))))
     (when target
       (let [ref (if (str/starts-with? target "refs/")
                   target (str "refs/heads/" target))]
         (when-not (contains? (repo/refs conn) ref)
           (throw (ex-info
                   "a commit may only be checked out in a named Geschichte workspace branch"
                   {:target target :requires :detached-head})))
         (await (repo/checkout! conn ref {:force? true})))))))

(defn list
  "List physical workspace branch keywords. The canonical `:db` branch is not
  included unless a different `:canonical` branch is supplied."
  ([conn] (list conn {}))
  ([conn {:keys [canonical] :or {canonical canonical-branch}}]
   (platform-async
    (disj (set (await (io-result (d/branches conn)))) canonical))))

(defn remove!
  "Delete a physical workspace branch. Published snapshots remain reachable
  through canonical Datahike merge ancestry; unpublished unique data becomes
  eligible for Datahike garbage collection."
  [conn name]
  (platform-async
   (let [branch (branch-key name)]
     (when (= canonical-branch branch)
       (throw (ex-info "Cannot remove the canonical workspace"
                       {:branch branch})))
     (await (io-result (d/delete-branch! conn branch)))
     branch)))

(defn- commit-index [db]
  (into {}
        (map (juxt :geschichte.commit/id identity))
        (query/commits db)))

(defn- parents-of [commits id]
  (mapv :geschichte.commit/id
        (:geschichte.commit/parents (get commits id))))

(defn- reachable-ids [commits tip]
  (set (keys (graph/ancestor-distances #(parents-of commits %) tip))))

(defn- commit-tx [commit]
  (let [parents (mapv (fn [parent]
                        [:geschichte.commit/id
                         (:geschichte.commit/id parent)])
                      (:geschichte.commit/parents commit))]
    (cond-> (select-keys commit
                         [:geschichte.commit/id
                          :geschichte.commit/snapshot
                          :geschichte.commit/message
                          :geschichte.commit/author
                          :geschichte.commit/committer
                          :geschichte.commit/committer-time
                          :geschichte.commit/time
                          :geschichte.commit/git-oid])
      (seq parents) (assoc :geschichte.commit/parents parents)
      (:geschichte.commit/first-parent commit)
      (assoc :geschichte.commit/first-parent
             [:geschichte.commit/id
              (get-in commit [:geschichte.commit/first-parent
                              :geschichte.commit/id])]))))

(defn- content-closure [db ids]
  (loop [pending (vec ids), seen #{}, result []]
    (if-let [id (peek pending)]
      (if (contains? seen id)
        (recur (pop pending) seen result)
        (let [entity (content/stored db id)
              base-id (get-in entity [:geschichte.content/base
                                      :geschichte.content/id])]
          (when-not entity
            (throw (ex-info "Published tree refers to unknown content"
                            {:content id})))
          (recur (cond-> (pop pending) base-id (conj base-id))
                 (conj seen id) (conj result entity))))
      result)))

(defn- missing-packs
  "The Git packs of `source` that `target` lacks, to be transacted. All of them,
  as an object may be stored as a delta of one in another pack, and oldest first,
  as `geschichte.git.store` reads them."
  [source target]
  (let [packs #(d/q '[:find ?id ?e :where [?e :geschichte.git.pack/id ?id]] %)
        known (into #{} (map first) (packs target))
        pattern (cond-> query/git-pack-pattern
                  (contains? (d/schema source) :geschichte.git.pack/content-bases)
                  (conj [:geschichte.git.pack/content-bases :limit nil]))]
    (into []
          (comp (clojure.core/remove (comp known first))
                (map (fn [[_ eid]] (d/pull source pattern eid))))
          (sort-by second (packs source)))))

(defn- blob-oids
  "The ids that Git has for contents of `db`, by content."
  [db]
  (when (contains? (d/schema db) :geschichte.content/blob-oid)
    (into {} (d/q '[:find ?id ?oid
                    :where [?content :geschichte.content/blob-oid ?oid]
                    [?content :geschichte.content/id ?id]] db))))

(defn- earlier-chunked
  "The chunked contents that Git reads for `commits` from the current database, as
  they are in no pack, and that `target` can't give it yet. A commit that Git does
  not know is projected from its snapshot later and needs none of this. With `packs?`
  also those that the packs have deltas against."
  [source target commits packs?]
  (platform-async
   (let [ready (or (blob-oids target) {})
         wanted (into {} (comp (clojure.core/remove (comp ready key)) (map (juxt val key))) (blob-oids source))
         bases (when (and packs? (seq wanted)
                          (contains? (d/schema source) :geschichte.git.pack/content-bases))
                 (filterv wanted (d/q '[:find [?oid ...] :where [_ :geschichte.git.pack/content-bases ?oid]] source)))
         found (mapv wanted bases)
         wanted (reduce dissoc wanted bases)
         commits (filter :geschichte.commit/git-oid commits)]
     #?(:clj
        (if (or (empty? wanted) (empty? commits))
          found
          (git-store/with-store
            (atom source)
            #(into found (map wanted) (reachable/named-blobs % (map :geschichte.commit/git-oid commits) (keys wanted)))))
        ;; Git objects can't be read here, and few such commits lack a snapshot.
        :cljs
        (loop [commits (seq commits) wanted (set (vals wanted)) found found]
          (if (or (empty? wanted) (nil? commits))
            found
            (let [{:geschichte.commit/keys [id snapshot]} (first commits)
                  _ (when-not snapshot
                      (throw (ex-info "Only the JVM can publish this commit from Git together with large files"
                                      {:commit id})))
                  {:keys [tree]} (await (repo/source-view (atom source) id))
                  here (into #{} (comp (keep (comp :content val)) (filter wanted)) tree)]
              (recur (next commits) (set/difference wanted here) (into found here)))))))))

(defn- transfer-data
  "What `target` lacks to have the commit `tip` of `source` with the files `tree`,
  which are in `content-source`."
  [source content-source target commits tip tree]
  (platform-async
   (let [reachable (reachable-ids commits tip)
         ;; Ancestors imported from Git have no snapshot until one is selected.
         target-catalog (query/commits target)
         target-commits (cond-> (set (map :geschichte.commit/id target-catalog))
                          (nil? (:geschichte.commit/snapshot (query/commit target tip)))
                          (disj tip))
         copied-commit-ids (->> reachable
                                (clojure.core/remove target-commits) set)
         copied-commits (->> copied-commit-ids (map commits)
                             (sort-by (comp str :geschichte.commit/id)) vec)
         target-content (set (d/q '[:find [?id ...]
                                    :where [_ :geschichte.content/id ?id]]
                                  target))
         tree-content (keep (comp :content val) tree)
         absent (fn [db ids]
                  (clojure.core/remove (comp target-content :geschichte.content/id) (content-closure db ids)))
         tip-content (vec (absent content-source tree-content))
         ;; An imported ancestor may have only an OID until its first checkout,
         ;; even when the tip needs no new file contents from Git.
         packs? (or (some :geschichte.content/git-oid tip-content)
                    (some :geschichte.commit/git-oid copied-commits))
         ;; Git needs the whole history of what it knows. The target may have had the
         ;; beginning of it since before Git did.
         named-commits (when (some :geschichte.commit/git-oid copied-commits)
                         (let [complete (into #{} (comp (filter :geschichte.commit/git-oid) (map :geschichte.commit/id))
                                              target-catalog)]
                           (into [] (comp (clojure.core/remove complete) (map commits)) reachable)))
         earlier (await (earlier-chunked source target named-commits packs?))
         tip-ids (into #{} (map :geschichte.content/id) tip-content)
         copied-content (into tip-content
                              (clojure.core/remove (comp tip-ids :geschichte.content/id))
                              (absent source earlier))
         ;; Which a snapshot may have from before Git had an id for them.
         named (into [] (comp (filter #(or (target-content %) (tip-ids %)))
                              (map #(content/stored source %)))
                     earlier)]
     {:reachable reachable
      :copied-commits copied-commits
      :copied-content copied-content
      :tx-data
      (vec
       (concat
        ;; An older target may lack attributes the copied commits carry.
        (when (some #(or (:geschichte.commit/committer %)
                         (:geschichte.commit/committer-time %)
                         (:geschichte.commit/first-parent %))
                    copied-commits)
          (schema/missing-commit-identity (d/schema target)))
        (when (or packs? (some :geschichte.content/blob-oid (concat copied-content named)))
          (schema/missing-git-content (d/schema target)))
        (when packs?
          (missing-packs source target))
        ;; Establish identities before any base/parent lookup refs resolve.
        (map (fn [entity]
               {:geschichte.content/id (:geschichte.content/id entity)})
             copied-content)
        (map (fn [commit]
               {:geschichte.commit/id (:geschichte.commit/id commit)})
             copied-commits)
        (map #(if (= :chunks (:geschichte.content/kind %))
                [:db.fn/call content/ensure-tx %]
                (content/entity-tx %))
             copied-content)
        (map (fn [entity] [:db.fn/call content/ensure-tx entity]) named)
        (map commit-tx copied-commits)))})))

(defn- merge-data [conn parents tx-data]
  (io-result #?(:clj (d/merge-db conn parents tx-data)
                :cljs (d/merge-db! conn parents tx-data))))

(defn- retract-entities [db attr]
  (mapv (fn [[eid]] [:db/retractEntity eid])
        (d/q '[:find ?e :in $ ?attr :where [?e ?attr]] db attr)))

(defn- retract-paths [db attr paths]
  (mapv (fn [[eid]] [:db/retractEntity eid])
        (d/q '[:find ?e
               :in $ ?attr [?path ...]
               :where [?e ?attr ?path]]
             db attr (vec paths))))

(defn- materialize-tx [tree]
  (mapcat
   (fn [[path {:keys [content size mode]}]]
     [{:geschichte.work/path path
       :geschichte.work/content [:geschichte.content/id content]
       :geschichte.work/size size
       :geschichte.work/mode mode}
      {:geschichte.stage/path path
       :geschichte.stage/state :present
       :geschichte.stage/content [:geschichte.content/id content]
       :geschichte.stage/size size
       :geschichte.stage/mode mode}])
   tree))

(defn- untracked-in [status tree]
  (set/intersection (set (:untracked status)) (set (keys tree))))

(defn- checkout-tx
  "Replace the index and the tracked files of `db` with `tree`."
  [db tree]
  (let [tracked-paths (set/union (set (keys (query/stage db))) (set (keys tree)))]
    (repo/validate-worktree! db (merge (apply dissoc (query/worktree db) tracked-paths) tree))
    (concat (retract-paths db :geschichte.work/path tracked-paths)
            (retract-entities db :geschichte.stage/path)
            (materialize-tx tree))))

(defn headless?
  "Whether the canonical branch `db` is marked as having no checkout, with
  Git's `core.bare`. Workspaces inherit the setting but always have one."
  [db]
  (and (= canonical-branch (get-in db [:config :branch] canonical-branch))
       (= "true" (get (query/configuration db) "core.bare"))))

(defn- publication-checkout
  "What publishing `tree` to the checked-out `ref` of `db` changes in its index
  and worktree. Refuses to lose uncommitted work."
  [db ref tree]
  (platform-async
   (let [status (await (repo/status (atom db)))
         overwritten (untracked-in status tree)
         refuse! (fn [reason message data]
                   (throw (ex-info (str "Cannot publish to " ref ", which is checked out: " message)
                                   (assoc data :type ::checkout-in-the-way :reason reason :ref ref))))]
     (when (:geschichte.repo/merge-parent (query/repository db))
       (refuse! :pending-merge "a merge is pending" {}))
     (when (or (seq (:staged status)) (seq (:unstaged status)))
       (refuse! :uncommitted-changes "it has uncommitted changes" {:status status}))
     (when (seq overwritten)
       (refuse! :untracked-files "it would overwrite untracked files" {:paths overwritten}))
     (vec (checkout-tx db tree)))))

(defn- create-publication-ref-tx [db ref tip]
  (when (d/q '[:find ?e . :in $ ?name :where [?e :geschichte.ref/name ?name]] db ref)
    (throw (ex-info "Publication ref was created while preparing publication"
                    {:type ::publication-ref-exists :ref ref})))
  [{:geschichte.ref/name ref :geschichte.ref/target [:geschichte.commit/id tip]}])

(defn- update-publication-ref-tx [db ref eid old tip]
  (when-not (= eid (d/q '[:find ?e . :in $ ?name :where [?e :geschichte.ref/name ?name]] db ref))
    (throw (ex-info "Publication ref identity changed while preparing publication"
                    {:type ::stale-publication-ref :ref ref})))
  [[:db.fn/cas eid :geschichte.ref/target
    (when old [:geschichte.commit/id old]) [:geschichte.commit/id tip]]])

(defn- guarded-publication-tx [db checkpoint max-tx tx-data]
  ;; O(1): never enumerate a raced, potentially larger target in the writer.
  ;; `max-tx` is that of `checkpoint`. In a transaction function the commit id
  ;; can be one of an earlier transaction: the writer goes on with results that
  ;; are not committed yet.
  (when-not (= max-tx (:max-tx db))
    (throw (ex-info "Canonical checkpoint changed while preparing publication"
                    {:type ::stale-publication :expected-checkpoint checkpoint
                     :checkpoint (d/commit-id db)})))
  tx-data)

(defn- unchanged-head-tx [db head]
  ;; Publishing to a ref does not touch files only as long as it stays so.
  (when-not (= head (query/current-ref db))
    (throw (ex-info "Canonical HEAD changed while preparing publication"
                    {:type ::stale-publication :expected-head head
                     :head (query/current-ref db)})))
  [])

(defn publication-profile
  "Positive compatibility marker: consumers must not send create-only options
  to an older runtime that could ignore them. This grants no publication rights."
  []
  {:id ::guarded-publication :version 1 :create-only? true :expected-checkpoint? true})

(defn publish!
  "Publish one logical workspace ref into a canonical Geschichte connection.

  The update is a fast-forward by default. `:db.fn/cas` checks the canonical
  ref again inside the serialized Datahike merge transaction, and newly created
  refs validate absence there, so concurrent publishers cannot silently
  overwrite each other. `:force? true` permits a
  deliberate non-fast-forward update. `:create-only? true` requires a missing
  ref and validates that absence again in the serialized transaction; it also
  allows creation without `:create?`. Existing refs, including unborn refs or
  the same tip, refuse. It cannot be combined with `:force?`.

  Optional `:expected-checkpoint` must name the canonical Datahike commit. It
  is checked before metadata projection and again in the serialized writer,
  allowing callers to preflight finite bounds on the exact target snapshot.
  The caller must separately own/exclude concurrent writes to the workspace.

  When the canonical connection itself has the ref checked out, its index and
  tracked files move along in the same transaction; otherwise its next commit
  would undo the published one. Uncommitted changes, a pending merge or an
  untracked file in the way refuse with `::checkout-in-the-way`, also with
  `:force?`, and any concurrent transaction with `::stale-publication`. A
  canonical branch nobody edits should set `core.bare` to \"true\"; then only the
  ref moves. See `headless?`.

  `:tx-data` is transacted along with the publication, so that other changes
  happen together with it or not at all.

  Only reachable immutable commit metadata and the selected ref are copied to
  the canonical current DB. The workspace's worktree, index, config, and other
  refs are excluded. Its current Datahike commit becomes merge ancestry, which
  keeps every published Geschichte snapshot and store-ref blob reachable after
  the physical workspace branch is removed."
  ([canonical workspace] (publish! canonical workspace {}))
  ([canonical workspace {:keys [ref commit force? create? create-only? expected-checkpoint tx-data]
                         :or {force? false create? false create-only? false} :as options}]
   (platform-async
    (let [_ (when (and (contains? options :expected-checkpoint) (not (uuid? expected-checkpoint)))
              (throw (ex-info "Expected publication checkpoint must be a UUID"
                              {:type ::invalid-publication-options})))
          _ (when (and force? create-only?)
              (throw (ex-info "Create-only publication cannot force an existing ref"
                              {:type ::invalid-publication-options})))
          canonical-db @canonical
          _ (when (and expected-checkpoint (not= expected-checkpoint (d/commit-id canonical-db)))
              (throw (ex-info "Canonical checkpoint changed since the caller inspected it"
                              {:type ::stale-publication
                               :expected-checkpoint expected-checkpoint
                               :checkpoint (d/commit-id canonical-db)})))
          source-db @workspace
          source (atom source-db)
          ref (normalize-ref (or ref (repo/current-ref source)))
          canonical-ref (get (query/refs canonical-db) ref ::missing)
          _ (when (and create-only? (not= ::missing canonical-ref))
              (throw (ex-info "Create-only publication requires an absent ref"
                              {:type ::publication-ref-exists :ref ref})))
          _ (when (and (= ::missing canonical-ref) (not (or create? create-only?)))
              (throw (ex-info "Canonical ref does not exist"
                              {:ref ref})))
          canonical-ref (when-not (= ::missing canonical-ref) canonical-ref)
          commits (commit-index source-db)
          tip (or commit (get (repo/refs source) ref))
          tip (if (map? tip) (:geschichte.commit/id tip) tip)
          _ (when-not (contains? commits tip)
              (throw (ex-info "Workspace ref has no publishable commit"
                              {:ref ref :commit tip})))
          reachable (reachable-ids commits tip)
          _ (when (and canonical-ref (not force?)
                       (not (contains? reachable canonical-ref)))
              (throw (ex-info "Publication is not a fast-forward"
                              {:ref ref :expected canonical-ref :new tip})))
          view (await (repo/source-view (atom source-db) tip))
          tree (:tree view)
          _ (path-tree/assert-valid! tree)
          head (query/current-ref canonical-db)
          checked-out? (and (= ref head) (not= canonical-ref tip) (not (headless? canonical-db)))
          checkout (when checked-out? (await (publication-checkout canonical-db ref tree)))
          transfer (await (transfer-data source-db (:db view) canonical-db commits tip tree))
          ref-entity (d/q '[:find ?ref .
                            :in $ ?name
                            :where [?ref :geschichte.ref/name ?name]]
                          canonical-db ref)
          ref-update (cond
                       force?
                       {:geschichte.ref/name ref
                        :geschichte.ref/target
                        [:geschichte.commit/id tip]}

                       (nil? ref-entity)
                       [:db.fn/call create-publication-ref-tx ref tip]

                       :else
                       [:db.fn/call update-publication-ref-tx ref ref-entity canonical-ref tip])
          workspace-head (d/commit-id source-db)
          tx-data (into (conj (into (:tx-data transfer) checkout) ref-update) tx-data)
          guard (or expected-checkpoint (when checked-out? (d/commit-id canonical-db)))
          tx-data (if guard
                    [[:db.fn/call guarded-publication-tx guard (:max-tx canonical-db) tx-data]]
                    (into [[:db.fn/call unchanged-head-tx head]] tx-data))]
      (await (merge-data canonical #{workspace-head} tx-data))
      (cond-> {:ref ref
               :old canonical-ref
               :new tip
               :copied-commits (count (:copied-commits transfer))
               :copied-content (count (:copied-content transfer))
               :workspace-commit workspace-head
               :forced? force?}
        checked-out? (assoc :checkout-updated? true)
        create-only? (assoc :created? true)
        expected-checkpoint (assoc :expected-checkpoint expected-checkpoint))))))

(defn- advance-basis [db]
  {:store (select-keys (get-in db [:config :store]) [:backend :id])
   :branch (get-in db [:config :branch])
   :repository (query/repository db)
   :checkpoint (d/commit-id db)
   :max-tx (:max-tx db)
   :ref (query/current-ref db)
   :refs (query/refs db)
   :index (query/stage db)
   :worktree (query/worktree db)})

(defn- guarded-advance-tx [db basis tx-data]
  ;; Refuse a raced snapshot before enumerating its index/worktree. As in
  ;; `guarded-publication-tx`, the commit id of `db` says nothing.
  (when-not (= (:max-tx basis) (:max-tx db))
    (throw (ex-info "Workspace changed while preparing advance"
                    {:type ::stale-advance :ref (:ref basis)
                     :expected-checkpoint (:checkpoint basis)
                     :actual-checkpoint (d/commit-id db)})))
  (when-not (= (dissoc basis :checkpoint) (dissoc (advance-basis db) :checkpoint))
    (throw (ex-info "Workspace changed while preparing advance"
                    {:type ::stale-advance :ref (:ref basis)})))
  tx-data)

(defn advance-profile
  "Positive marker for finite preflight callers: a raced destination refuses
   before full basis projection in the serialized writer as well as on entry."
  []
  {:id ::guarded-advance :version 1 :checkpoint-before-projection? true})

(defn advance!
  "Fast-forward a clean workspace ref to the corresponding canonical ref.

  This is the manual observation step for a frozen Yggdrasil overlay. Immutable
  commit/content facts and the committed tree are imported atomically; private
  workspace config and unrelated refs remain untouched. Only the checked-out
  ref can advance, and pending merges are refused. Preparation uses immutable
  source/target snapshots; any intervening target transaction refuses the
  publication without overwriting concurrent edits. Optional :expected-checkpoint
  binds the caller's previously inspected target checkpoint to that same captured
  target snapshot. A stale token refuses before preparation; it never refreshes
  itself implicitly."
  ([canonical workspace] (advance! canonical workspace {}))
  ([canonical workspace {:keys [ref expected-checkpoint] :as opts}]
   (platform-async
    (let [_ (when (or (seq (set/difference (set (keys opts)) #{:ref :expected-checkpoint}))
                      (and (contains? opts :expected-checkpoint)
                           (not (uuid? expected-checkpoint))))
              (throw (ex-info "Invalid workspace advance options"
                              {:type ::invalid-advance-options})))
          source-db @canonical
          target-db @workspace
          _ (when (and expected-checkpoint
                       (not= expected-checkpoint (d/commit-id target-db)))
              (throw (ex-info "Workspace changed since the caller inspected it"
                              {:type ::stale-advance
                               :expected-checkpoint expected-checkpoint
                               :actual-checkpoint (d/commit-id target-db)})))
          source (atom source-db)
          target (atom target-db)
          basis (advance-basis target-db)
          ref (normalize-ref (or ref (:ref basis)))
          _ (when-not (= ref (:ref basis))
              (throw (ex-info "Workspace advance requires the checked-out ref"
                              {:type ::noncurrent-ref :ref ref :current (:ref basis)})))
          _ (when (:geschichte.repo/merge-parent (:repository basis))
              (throw (ex-info "Cannot advance a workspace with a pending merge"
                              {:type ::pending-merge :ref ref})))
          status (await (repo/status target))
          _ (when (or (seq (:staged status)) (seq (:unstaged status)))
              (throw (ex-info "Cannot advance a dirty workspace"
                              {:status status :ref ref})))
          source-commits (commit-index source-db)
          tip (get (repo/refs source) ref)
          old (get (repo/refs target) ref ::missing)
          _ (when (or (= ::missing old) (nil? tip))
              (throw (ex-info "Ref is unavailable for workspace advance"
                              {:ref ref :workspace old :canonical tip})))
          reachable (reachable-ids source-commits tip)
          _ (when (and old (not (contains? reachable old)))
              (throw (ex-info "Workspace advance is not a fast-forward"
                              {:ref ref :old old :new tip})))
          view (await (repo/source-view source tip))
          tree (:tree view)
          conflicting-untracked (untracked-in status tree)
          _ (when (seq conflicting-untracked)
              (throw (ex-info "Workspace advance would overwrite untracked files"
                              {:ref ref :paths conflicting-untracked})))
          transfer (await (transfer-data source-db (:db view) target-db source-commits tip tree))
          ref-eid (d/q '[:find ?ref .
                         :in $ ?name
                         :where [?ref :geschichte.ref/name ?name]]
                       target-db ref)
          ref-update [:db.fn/cas ref-eid :geschichte.ref/target
                      (when old [:geschichte.commit/id old])
                      [:geschichte.commit/id tip]]
          tx-data (vec
                   (concat (:tx-data transfer)
                           (checkout-tx target-db tree)
                           [ref-update]))
          canonical-head (d/commit-id source-db)]
      (await (merge-data workspace #{canonical-head}
                         [[:db.fn/call guarded-advance-tx basis tx-data]]))
      {:ref ref :old old :new tip
       :copied-commits (count (:copied-commits transfer))
       :copied-content (count (:copied-content transfer))
       :canonical-commit canonical-head}))))
