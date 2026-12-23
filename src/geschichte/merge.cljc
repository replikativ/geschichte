(ns geschichte.merge
  "Commit ancestry and three-tree merge planning over a Geschichte repository.

  Ancestry queries run natively over the `:geschichte.commit/parents` ref edge
  with datahike's graph algorithms — a single-source BFS that touches only the
  reachable subgraph. Entity ids are the traversal space; stable commit ids are
  mapped back at the query boundary. The cross-peer-stable merge-base tie-break
  stays in `geschichte.merge.core` (commit ids, not local entity ids).

  `plan` and `prepare!` load snapshots and read files: they return their value on
  the JVM and a partial-cps computation in ClojureScript."
  (:require [datahike.api :as d]
            [datahike.experimental.graph :as graph]
            [datahike.experimental.graph-spec :as graph-spec]
            [geschichte.merge.core :as core]
            [geschichte.budget :as budget]
            [geschichte.content :as content]
            [geschichte.merge.policy :as policy]
            [geschichte.text-budget :as text-budget]
            [geschichte.repo :as repo]
            [geschichte.async :as execution]
            [is.simm.partial-cps.async :refer [await]])
  #?(:cljs (:require-macros [geschichte.macros :refer [platform-async]]))
  #?(:clj (:require [geschichte.macros :refer [platform-async]])))

(def ^:private max-long
  #?(:clj Long/MAX_VALUE :cljs js/Number.MAX_SAFE_INTEGER))

(def ^:private commit-graph
  (graph-spec/attr-graph :geschichte.commit/parents))

(defn budget-profile
  "Positive runtime compatibility marker for bounded native planning."
  [] (policy/profile))

(defn recommended-budget-policy
  "Finite merge limits; combine with import limits BEFORE creating one shared
  operation. Omitted timeout defaults to 30 seconds."
  ([] (policy/recommended-policy))
  ([timeout-ms] (policy/recommended-policy timeout-ms)))

(defn- budget-graph [operation]
  (reify graph-spec/GraphSpec
    (out-neighbors [_ db node]
      (budget/charge! operation :commit-visits 1)
      (map (fn [neighbor] (budget/charge! operation :graph-edges 1) neighbor)
           (graph-spec/out-neighbors commit-graph db node)))
    (in-neighbors [_ db node] (graph-spec/in-neighbors commit-graph db node))
    (all-edges [_ db] (graph-spec/all-edges commit-graph db))
    (all-nodes [_ db] (graph-spec/all-nodes commit-graph db))
    (edge-weight [_ db source target] (graph-spec/edge-weight commit-graph db source target))
    (directed? [_] (graph-spec/directed? commit-graph))))

(defn- distances-at [db root operation]
  (budget/check! operation)
  (let [root-eid (d/q '[:find ?e . :in $ ?id :where [?e :geschichte.commit/id ?id]] db root)
        _ (budget/check! operation)]
    (if-not root-eid
      {}
      (let [by-eid (graph/bfs-distances (budget-graph operation) db root-eid)]
        (into {} (map (fn [[eid distance]]
                        (budget/check! operation)
                        [(:geschichte.commit/id (d/pull db [:geschichte.commit/id] eid)) distance])) by-eid)))))

(defn- tree-at-bounded [snapshot operation]
  (budget/check! operation)
  (reduce (fn [out datom]
            (budget/charge! operation :tree-entries 1)
            (let [path (:v datom)
                  size (text-budget/utf8-size operation path)]
              (budget/bound! operation :path-bytes size)
              (budget/charge! operation :tree-path-bytes size)
              (let [entry (d/pull snapshot [:geschichte.stage/state :geschichte.stage/size
                                            :geschichte.stage/mode
                                            {:geschichte.stage/content [:geschichte.content/id]}] (:e datom))]
                (if (= :present (:geschichte.stage/state entry))
                  (do (let [id (get-in entry [:geschichte.stage/content :geschichte.content/id])
                            size (:geschichte.stage/size entry)
                            mode (:geschichte.stage/mode entry)
                            content (when (uuid? id) (d/pull snapshot [:geschichte.content/size] [:geschichte.content/id id]))]
                        (when-not (and (integer? size) (<= 0 size max-long)
                                       (integer? mode) (<= 0 mode max-long)
                                       (uuid? id) (= size (:geschichte.content/size content)))
                          (throw (ex-info "Invalid logical tree entry metadata" {:type ::invalid-tree-entry :path path}))))
                      (budget/bound! operation :object-bytes (:geschichte.stage/size entry))
                      (budget/charge! operation :tree-bytes (:geschichte.stage/size entry))
                      (assoc out path {:content (get-in entry [:geschichte.stage/content :geschichte.content/id])
                                       :size (:geschichte.stage/size entry) :mode (:geschichte.stage/mode entry)}))
                  out))))
          (sorted-map) (d/datoms snapshot :avet :geschichte.stage/path)))

(defn- commit-view [db id]
  (platform-async
   (let [commit (d/pull db [:geschichte.commit/snapshot] [:geschichte.commit/id id])
         checkpoint (:geschichte.commit/snapshot commit)
         snapshot (when checkpoint
                    (await (execution/io-result (d/commit-as-db db checkpoint) execution/default-opts)))]
     (when-not snapshot (throw (ex-info "Missing commit snapshot" {:commit id})))
     snapshot)))

(defn- view-tree [db view id operation]
  (platform-async
   (if operation
     (tree-at-bounded view operation)
     (await (repo/tree-at (atom db) id)))))

(defn- merged-contents
  "Merge the content of the files changed on both sides, before planning:
   `{path entry}` of those that could be merged."
  [conn trees views operation]
  (platform-async
   (let [resolve-content (repo/content-merger conn {:merge-budget operation :read-dbs views})
         merged (volatile! {})]
     (doseq [[path base ours theirs] (apply core/contested-files trees)]
       (let [entry (await (resolve-content path base ours theirs))]
         (when entry (vswap! merged assoc path entry))))
     @merged)))

(defn- restore-result-content!
  "A clean plan must be materializable. Historical representations need not be
   in today's catalog: reconstruct missing selected bytes from their exact
   commit view, using the existing guarded content writer. Only immutable
   content is added; no HEAD, worktree or index changes during planning."
  [conn result views trees operation]
  (platform-async
   (when (:clean? result)
     (await
      (repo/ensure-tree-content!
       conn (:tree result)
       (fn [path entry]
         (some (fn [[view tree]] (when (= (:content entry) (:content (get tree path))) view))
               (map vector views trees)))
       {:merge-budget operation})))
   result))

(defn ancestor-distances
  "Return {commit-id shortest-parent-distance}, including the root at distance 0.
  Single-source BFS over the parent ref edge; entity ids mapped to commit ids."
  [conn root]
  (let [db @conn
        root-eid (d/q '[:find ?e . :in $ ?id
                        :where [?e :geschichte.commit/id ?id]]
                      db root)]
    (if (nil? root-eid)
      {}
      (let [by-eid (graph/bfs-distances commit-graph db root-eid)
            id-of (into {} (d/q '[:find ?e ?id
                                  :in $ [?e ...]
                                  :where [?e :geschichte.commit/id ?id]]
                                db (keys by-eid)))]
        (into {} (map (fn [[e dist]] [(id-of e) dist])) by-eid)))))

(defn- superseded?
  "Whether a child of the common ancestor `id` is one as well."
  [db operation id common?]
  (boolean (some (fn [{:keys [e]}]
                   (when operation (budget/charge! operation :graph-edges 1))
                   (common? (:geschichte.commit/id (d/entity db e))))
                 (d/datoms db :avet :geschichte.commit/parents
                           (:db/id (d/entity db [:geschichte.commit/id id]))))))

(defn merge-base
  "Choose a common ancestor that is no ancestor of another one. Criss-cross ties are broken deterministically
  by commit id, so the choice is stable across peers; a later recursive merge-base
  strategy can synthesize virtual ancestors at this seam."
  [conn ours theirs]
  (core/merge-base-from-distances (partial superseded? @conn nil)
                                  (ancestor-distances conn ours)
                                  (ancestor-distances conn theirs)))

(defn plan
  "Plan a three-tree merge without staging or advancing repository refs.
  Default content resolution may store merged or restored immutable content in
  this caller-owned private connection, even if a later path conflicts/refuses.
  :merge-budget opts into the complete finite profile and one captured source
  snapshot; typed resource refusals are errors, never ordinary conflicts.

  Tree values are stable logical content/mode metadata, so physical full-vs-delta
  choices cannot create conflicts. Clean results restore any selected historical
  content missing from the current private catalog before returning. Returns a
  resolved `:tree` plus structural conflicts containing base/ours/theirs values
  (or `::absent` for deletion)."
  ([conn ours theirs] (plan conn ours theirs nil))
  ([conn ours theirs {:keys [merge-content? merge-budget] :or {merge-content? true}}]
   (platform-async
    (when (some? merge-budget) (policy/require! merge-budget))
    (let [db @conn
          base (if merge-budget
                 (core/merge-base-from-distances (partial superseded? db merge-budget)
                                                 (distances-at db ours merge-budget)
                                                 (distances-at db theirs merge-budget))
                 (merge-base conn ours theirs))]
      (budget/check! merge-budget)
      (when-not base
        (throw (ex-info "Commits have no common ancestor"
                        {:ours ours :theirs theirs})))
      (let [;; A budget admits one source snapshot, so its caller loads the
            ;; files of imported commits beforehand.
            db (if merge-budget
                 db
                 (do #?(:clj (run! #(repo/load-commit! conn %) (distinct [base ours theirs])))
                     @conn))
            base-view (await (commit-view db base))
            ours-view (await (commit-view db ours))
            theirs-view (await (commit-view db theirs))
            views [base-view ours-view theirs-view]
            base-tree (await (view-tree db base-view base merge-budget))
            ours-tree (await (view-tree db ours-view ours merge-budget))
            theirs-tree (await (view-tree db theirs-view theirs merge-budget))
            trees [base-tree ours-tree theirs-tree]
            ;; Content merging on by default: a path both sides edited in different
            ;; places is not a conflict anyone wants reported, and leaving it off by
            ;; default would mean every existing caller keeps arbitrating merges that
            ;; resolve themselves. `:merge-content? false` restores the structural-only
            ;; plan for callers that want to see raw tree divergence.
            merged (when merge-content?
                     (await (merged-contents conn trees views merge-budget)))
            result (core/plan-trees base ours theirs base-tree ours-tree theirs-tree
                                    {:merge-budget merge-budget
                                     :resolve-content (fn [path _ _ _] (get merged path))})]
        (await (restore-result-content! conn result views trees merge-budget)))))))

(defn prepare!
  "Plan and stage a merge. Conflicting plans are returned unchanged and do not
  mutate the repository, unless `:keep-conflicts?` asks to leave their paths open
  in the worktree; this and the other options are those of
  `geschichte.repo/prepare-merge!`. Call `geschichte.repo/commit!` after
  preparation."
  ([conn ours theirs] (prepare! conn ours theirs nil))
  ([conn ours theirs {:keys [keep-conflicts?] :as opts}]
   (platform-async
    (let [result (await (plan conn ours theirs))]
      (if (or (:clean? result) keep-conflicts?)
        (await (repo/prepare-merge! conn result opts))
        result)))))
