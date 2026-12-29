(ns geschichte.query
  "Portable Datalog views over a Geschichte database value. Existing arities
  return direct values. Pass {:sync? false} for a partial-cps computation
  that can suspend on cold CLJS index pages."
  (:refer-clojure :exclude [await])
  (:require [datahike.api :as d]
            [datahike.store :as store]
            [geschichte.schema :as schema]
            [is.simm.partial-cps.async :refer [await]])
  #?(:cljs (:require-macros [is.simm.partial-cps.async :refer [async]])
     :clj (:require [is.simm.partial-cps.async :refer [async]])))

(defn ^:no-doc view
  "One execution boundary for repository, content and public views."
  ([query args opts] (view query args opts identity))
  ([query args opts project]
   (if (false? (:sync? opts))
     (async (project #?(:cljs (await (d/q {:query query :args args :sync? false}))
                        :clj (d/q {:query query :args args}))))
     (project (d/q {:query query :args args})))))

(defn snapshot-config
  "Branch-independent stored configuration. Live connections also carry
  process-local writer, cache and backend settings that commits omit."
  [db]
  (dissoc (store/config->stored (:config db)) :branch))

(defn- repository-view [db opts project]
  (view '[:find (pull ?repo [*]) .
          :where [?repo :geschichte.repo/id]]
        [db] opts project))

(defn repository
  ([db] (repository db nil))
  ([db opts] (repository-view db opts identity)))

(defn initialized?
  ([db] (initialized? db nil))
  ([db opts] (repository-view db opts boolean)))

(defn configuration
  "Return repository-local configuration as a sorted string map."
  ([db] (configuration db nil))
  ([db opts]
   (view '[:find ?key ?value
           :where
           [?entry :geschichte.config/key ?key]
           [?entry :geschichte.config/value ?value]]
         [db] opts
         (fn [rows] (into (sorted-map) rows)))))

(defn current-ref
  ([db] (current-ref db nil))
  ([db opts] (repository-view db opts :geschichte.repo/head)))

(defn refs
  "Return `{logical-ref commit-id-or-nil}`."
  ([db] (refs db nil))
  ([db opts]
   (view '[:find (pull ?ref [:geschichte.ref/name
                             {:geschichte.ref/target
                              [:geschichte.commit/id]}])
           :where [?ref :geschichte.ref/name]]
         [db] opts
         (fn [rows] (into (sorted-map)
                          (map (fn [[ref]]
                                 [(:geschichte.ref/name ref)
                                  (get-in ref [:geschichte.ref/target :geschichte.commit/id])]))
                          rows)))))

(defn ^:no-doc with-commit-identity
  "Extend a commit pull pattern with the later-added identity attributes `db`
  has. Pulling an attribute the schema lacks would throw."
  [db pattern]
  (let [installed (schema/installed db)]
    (cond-> pattern
      (contains? installed :geschichte.commit/committer)
      (conj :geschichte.commit/committer)
      (contains? installed :geschichte.commit/committer-time)
      (conj :geschichte.commit/committer-time)
      (contains? installed :geschichte.commit/first-parent)
      (conj {:geschichte.commit/first-parent [:geschichte.commit/id]}))))

(defn ^:no-doc ordered-parents
  "Put a pulled commit's recorded first parent first. Parents without one keep
  their order."
  [commit]
  (if-let [id (get-in commit [:geschichte.commit/first-parent
                              :geschichte.commit/id])]
    (update commit :geschichte.commit/parents
            #(vec (sort-by (fn [parent] (not= id (:geschichte.commit/id parent)))
                           %)))
    commit))

(defn- commit-pattern [db]
  (with-commit-identity db
    [:geschichte.commit/id
     :geschichte.commit/snapshot
     :geschichte.commit/message
     :geschichte.commit/author
     :geschichte.commit/time
     :geschichte.commit/git-oid
     {:geschichte.commit/parents [:geschichte.commit/id]}]))

(defn- commit-pull [db]
  (list 'pull '?commit (commit-pattern db)))

(defn commit
  "One commit's metadata. A merge lists its first parent first when recorded."
  ([db id] (commit db id nil))
  ([db id opts]
   (if (false? (:sync? opts))
     (view [:find (commit-pull db) '.
            :in '$ '?id
            :where '[?commit :geschichte.commit/id ?id]]
           [db id] opts ordered-parents)
     ;; Asked for often. One index lookup is far cheaper than planning a query.
     (when-let [eid (when id (:e (first (d/datoms db :avet :geschichte.commit/id id))))]
       (ordered-parents (d/pull db (commit-pattern db) eid))))))

(defn commits
  "All logical commit metadata currently catalogued in this workspace."
  ([db] (commits db nil))
  ([db opts]
   (view [:find [(commit-pull db) '...]
          :where '[?commit :geschichte.commit/id]]
         [db] opts #(mapv ordered-parents %))))

(defn worktree
  "Current worktree metadata without loading content payloads."
  ([db] (worktree db nil))
  ([db opts]
   (view '[:find ?path ?content-id ?size ?mode
           :where
           [?entry :geschichte.work/path ?path]
           [?entry :geschichte.work/content ?content]
           [?content :geschichte.content/id ?content-id]
           [?entry :geschichte.work/size ?size]
           [?entry :geschichte.work/mode ?mode]]
         [db] opts
         (fn [rows] (into (sorted-map)
                          (map (fn [[path content size mode]]
                                 [path {:content content :size size :mode mode}]))
                          rows)))))

(defn stage
  "Current staging-index metadata, retaining explicit deletion states."
  ([db] (stage db nil))
  ([db opts]
   ;; Joins, since a `pull` per entry takes many times as long. Deleted entries
   ;; have no content, size or mode, so only the first query finds them.
   (let [states (view '[:find ?path ?state
                        :where
                        [?entry :geschichte.stage/path ?path]
                        [?entry :geschichte.stage/state ?state]]
                      [db] opts)
         contents (view '[:find ?path ?content-id ?size ?mode
                          :where
                          [?entry :geschichte.stage/path ?path]
                          [?entry :geschichte.stage/content ?content]
                          [?content :geschichte.content/id ?content-id]
                          [?entry :geschichte.stage/size ?size]
                          [?entry :geschichte.stage/mode ?mode]]
                        [db] opts)
         combine (fn [states contents]
                   (let [contents (into {} (map (juxt first identity)) contents)]
                     (into (sorted-map)
                           (map (fn [[path state]]
                                  (let [[_ content size mode] (get contents path)]
                                    [path {:state state :content content :size size :mode mode}])))
                           states)))]
     (if (false? (:sync? opts))
       (async (combine (await states) (await contents)))
       (combine states contents)))))

(defn unmerged
  "The paths a pending merge could not settle, `{path {:base :ours :theirs}}`
  with an entry for each side that has the file. Empty without such a merge."
  ([db] (unmerged db nil))
  ([db opts]
   (if (contains? (schema/installed db) :geschichte.unmerged/path)
     (let [side [:geschichte.stage/size :geschichte.stage/mode
                 {:geschichte.stage/content [:geschichte.content/id]}]]
       (view [:find (list 'pull '?entry [:geschichte.unmerged/path
                                         {:geschichte.unmerged/base side}
                                         {:geschichte.unmerged/ours side}
                                         {:geschichte.unmerged/theirs side}])
              :where '[?entry :geschichte.unmerged/path]]
             [db] opts
             (fn [rows]
               (into (sorted-map)
                     (map (fn [[row]]
                            [(:geschichte.unmerged/path row)
                             (into {}
                                   (keep (fn [[key attribute]]
                                           (when-let [entry (get row attribute)]
                                             [key {:content (get-in entry [:geschichte.stage/content
                                                                           :geschichte.content/id])
                                                   :size (:geschichte.stage/size entry)
                                                   :mode (:geschichte.stage/mode entry)}])))
                                   {:base :geschichte.unmerged/base
                                    :ours :geschichte.unmerged/ours
                                    :theirs :geschichte.unmerged/theirs})]))
                     rows))))
     (if (false? (:sync? opts))
       (async (sorted-map))
       (sorted-map)))))

(defn ^:no-doc with-git-content
  "The pull `pattern` for content, extended by what Git calls it and where in Git
  it is stored if `db` knows that."
  [db pattern]
  (let [installed (schema/installed db)]
    (cond-> pattern
      (contains? installed :geschichte.content/git-oid)
      (conj :geschichte.content/git-oid {:geschichte.content/git-pack [:geschichte.git.pack/id]})
      (contains? installed :geschichte.content/blob-oid)
      (conj :geschichte.content/blob-oid))))

(defn content
  ([db id] (content db id nil))
  ([db id opts]
   (view '[:find (pull ?content [:geschichte.content/id
                                 :geschichte.content/kind
                                 :geschichte.content/payload
                                 :geschichte.content/depth
                                 :geschichte.content/size
                                 {:geschichte.content/base
                                  [:geschichte.content/id]}]) .
           :in $ ?id
           :where [?content :geschichte.content/id ?id]]
         [db id] opts)))

(defn git-refs
  ([db] (git-refs db nil))
  ([db opts]
   (view '[:find [(pull ?entity
                        [:geschichte.git.ref/name
                         :geschichte.git.ref/oid
                         :geschichte.git.ref/source
                         :geschichte.git.ref/peeled
                         :geschichte.git.ref/symref-target]) ...]
           :where [?entity :geschichte.git.ref/name]]
         [db] opts
         (fn [rows] (into (sorted-map)
                          (map (fn [entity]
                                 [(:geschichte.git.ref/name entity)
                                  (cond-> {:oid (:geschichte.git.ref/oid entity)
                                           :source (:geschichte.git.ref/source entity)}
                                    (:geschichte.git.ref/peeled entity)
                                    (assoc :peeled (:geschichte.git.ref/peeled entity))
                                    (:geschichte.git.ref/symref-target entity)
                                    (assoc :symref-target
                                           (:geschichte.git.ref/symref-target entity)))]))
                          rows)))))

(def git-pack-pattern
  "What describes a stored Git pack."
  [:geschichte.git.pack/id
   :geschichte.git.pack/size
   :geschichte.git.pack/checksum
   :geschichte.git.pack/object-format
   {:geschichte.git.pack/index-shards
    [:geschichte.git.index/prefix
     :geschichte.git.index/count
     :geschichte.git.index/payload]}
   {[:geschichte.git.pack/chunks :limit nil]
    [:geschichte.chunk/index
     :geschichte.chunk/offset
     :geschichte.chunk/size
     :geschichte.chunk/payload]}])

(defn git-packs
  "Exact Git pack manifests. Index and chunk payloads remain store-refs; a
  query clause may resolve them with `konserve.core/bget` when payload-aware
  interpretation is useful, without placing their bytes in Datahike indices."
  ([db] (git-packs db nil))
  ([db opts]
   (view '[:find [(pull ?pack pattern) ...]
           :in $ pattern
           :where [?pack :geschichte.git.pack/id]]
         [db git-pack-pattern] opts)))
