(ns geschichte.repo
  "Portable Datahike-backed repository API.

  Pure current-db views return directly. Operations which transact, load a
  historical Datahike checkpoint, or access payloads return partial-cps
  computations. JVM callers retain direct synchronous values."
  (:refer-clojure :exclude [await read remove reset!])
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.async :as execution]
            [geschichte.bytes :as bytes]
            [geschichte.budget :as budget]
            [geschichte.content :as content]
            [geschichte.merge.text :as text]
            [geschichte.query :as query]
            [geschichte.schema :as schema]
            [geschichte.tree :as path-tree]
            [is.simm.partial-cps.async :refer [await]]
            #?@(:clj [[clojure.java.io :as io]
                      [datahike.connector :refer [connection?]]]))
  #?(:cljs (:require-macros [geschichte.macros :refer [platform-async]]))
  #?(:clj (:require [geschichte.macros :refer [platform-async]])))

(def default-branch "refs/heads/main")
(def default-mode 33188)

(defn- normalize-path [path]
  (let [path (-> (str path)
                 (str/replace #"\\" "/")
                 (str/replace #"^/+" ""))
        parts (clojure.core/remove #(or (str/blank? %) (= "." %))
                                   (str/split path #"/+"))]
    (when (or (str/blank? path) (some #{".."} parts))
      (throw (ex-info "Invalid repository path" {:path path})))
    (path-tree/assert-path! (str/join "/" parts))))

(defn- transact-data [conn tx-data]
  (execution/io-result #?(:clj (d/transact conn tx-data)
                          :cljs (d/transact! conn tx-data))
                       execution/default-opts))

(defn initialized? [conn]
  (query/initialized? @conn))

(defn configuration [conn]
  (query/configuration @conn))

(defn set-config!
  "Persist one repository-local string configuration value."
  [conn key value]
  (platform-async
   (await (transact-data conn [{:geschichte.config/key (str key)
                                :geschichte.config/value (str value)}]))
   value))

(defn unset-config!
  "Remove one repository-local configuration value."
  [conn key]
  (platform-async
   (when-let [eid (d/q '[:find ?entry .
                         :in $ ?key
                         :where [?entry :geschichte.config/key ?key]]
                       @conn (str key))]
     (await (transact-data conn [[:db/retractEntity eid]])))
   true))

(defn init!
  "Install Geschichte's schema and initialize an unborn branch."
  ([conn] (init! conn {}))
  ([conn {:keys [name branch]
          :or {name "repository" branch default-branch}}]
   (platform-async
    (let [installed (set (d/q '[:find [?ident ...]
                                :where [_ :db/ident ?ident]] @conn))
          missing (filterv #(not (contains? installed (:db/ident %)))
                           schema/schema)]
      (when (seq missing)
        (await (transact-data conn missing))))
    (if-let [repo (query/repository @conn)]
      (:geschichte.repo/id repo)
      (let [id (random-uuid)]
        (await
         (transact-data conn [{:geschichte.repo/id id
                               :geschichte.repo/name name
                               :geschichte.repo/head branch}
                              {:geschichte.ref/name branch}]))
        id)))))

(defn current-ref [conn]
  (query/current-ref @conn))

(defn- ref-entity
  ([db ref-name] (ref-entity db ref-name nil))
  ([db ref-name opts]
   (query/view '[:find (pull ?ref [:db/id :geschichte.ref/name
                                   {:geschichte.ref/target
                                    [:db/id :geschichte.commit/id
                                     :geschichte.commit/snapshot
                                     {:geschichte.commit/parents [:geschichte.commit/id]}]}]) .
                 :in $ ?name
                 :where [?ref :geschichte.ref/name ?name]]
               [db ref-name] opts)))

(defn head-commit [conn]
  (some-> (ref-entity @conn (current-ref conn)) :geschichte.ref/target))

(defn commit-by-id [conn id]
  (query/commit @conn id))

(defn- work-row
  ([db path] (work-row db path nil))
  ([db path opts]
   (query/view '[:find (pull ?entry [:db/id :geschichte.work/path
                                     :geschichte.work/size :geschichte.work/mode
                                     {:geschichte.work/content
                                      [:geschichte.content/id]}]) .
                 :in $ ?path
                 :where [?entry :geschichte.work/path ?path]]
               [db path] opts)))

(defn- explicit-directories [db]
  (when (contains? (d/schema db) :geschichte.work-dir/path)
    (d/q '[:find [?path ...] :where [_ :geschichte.work-dir/path ?path]] db)))

(defn validate-worktree!
  "Validate a proposed complete worktree against explicit directory metadata.
   Read-only validation; ordinary bulk mutations require exclusive ownership."
  [db tree]
  (path-tree/assert-valid! tree (explicit-directories db)))

(defn- descendant [db attr path]
  (when-let [attribute (get (d/schema db) attr)]
    ;; Unlike Datalog, index-range expects the stored attribute representation.
    ;; Public schema metadata supplies its numeric ID in attribute-ref mode.
    (let [attrid (if (get-in db [:config :attribute-refs?]) (:db/id attribute) attr)
          prefix (str path "/")]
      (some (fn [datom] (when (str/starts-with? (:v datom) prefix) (:v datom)))
            (d/index-range db {:attrid attrid :start prefix :end (str path "0")})))))

(defn- validate-write-path! [db path]
  (path-tree/assert-path! path)
  (when-let [ancestor (some #(when (work-row db %) %) (path-tree/parent-paths path))]
    (throw (ex-info "A parent path is a repository file"
                    {:type ::path-tree/path-conflict :path ancestor :descendant path})))
  (when-let [child (descendant db :geschichte.work/path path)]
    (throw (ex-info "Cannot replace a repository directory with a file"
                    {:type ::path-tree/path-conflict :path path :descendant child})))
  (when-let [directory (or (when (and (contains? (d/schema db) :geschichte.work-dir/path)
                                      (d/q '[:find ?e . :in $ ?path
                                             :where [?e :geschichte.work-dir/path ?path]] db path)) path)
                           (descendant db :geschichte.work-dir/path path))]
    (throw (ex-info "A repository file conflicts with an explicit directory"
                    {:type ::path-tree/path-conflict :path path :directory directory}))))

(defn- write-work-tx [db path id size mode]
  (validate-write-path! db path)
  [{:geschichte.work/path path
    :geschichte.work/content [:geschichte.content/id id]
    :geschichte.work/size size
    :geschichte.work/mode mode}])

(defn- stage-row
  ([db path] (stage-row db path nil))
  ([db path opts]
   (query/view '[:find (pull ?entry [:db/id :geschichte.stage/path
                                     :geschichte.stage/state :geschichte.stage/size
                                     :geschichte.stage/mode
                                     {:geschichte.stage/content
                                      [:geschichte.content/id]}]) .
                 :in $ ?path
                 :where [?entry :geschichte.stage/path ?path]] [db path] opts)))

(defn- present-entries [entries]
  (into (sorted-map)
        (keep (fn [[path {:keys [state] :as entry}]]
                (when (= :present state)
                  [path (dissoc entry :state)])))
        entries))

(defn- stage-map [db]
  (present-entries (query/stage db)))

(defn- snapshot-db [conn commit]
  (platform-async
   (when-let [cid (:geschichte.commit/snapshot commit)]
     (or (await (execution/io-result
                 (d/commit-as-db conn cid)
                 execution/default-opts))
         (throw (ex-info
                 "Geschichte commit names a missing Datahike checkpoint"
                 {:commit (:geschichte.commit/id commit)
                  :snapshot cid}))))))

(defn- head-map [conn]
  (platform-async
   (if-let [commit (head-commit conn)]
     (stage-map (await (snapshot-db conn commit)))
     {})))

#?(:clj
   (defn- load-imported
     "The files of a commit imported from Git are prepared when they are first
     needed. This writes, so it takes a connection; nil for a mere database."
     [conn {:geschichte.commit/keys [id snapshot]}]
     (when (and id (nil? snapshot) (connection? conn)
                (:geschichte.commit/git-oid (query/commit @conn id)))
       ;; The Git side builds upon this namespace.
       ((requiring-resolve 'geschichte.git.checkout/load-files!) conn id))))

#?(:clj
   (defn load-commit!
     "The commit `id`. If it was imported from Git and its files have not been
     loaded yet, they are now; see `geschichte.git.checkout/load-files!`."
     [conn id]
     (let [commit (query/commit @conn id)]
       (or (load-imported conn commit) commit))))

(defn- resolve-source [conn source]
  (platform-async
   (let [db @conn
         commit (cond
                  (or (nil? source) (= source :head)) (let [ref (await (query/current-ref db execution/default-opts))]
                                                        (:geschichte.ref/target (await (ref-entity db ref execution/default-opts))))
                  (map? source) source
                  (uuid? source) (await (query/commit db source execution/default-opts)))
         #?@(:clj [loaded (load-imported conn commit)
                   commit (or loaded commit)
                   db (if loaded @conn db)])
         snapshot (when commit (await (snapshot-db (atom db) commit)))]
     (cond
       (#{:empty :index :worktree} source) {:db db}
       snapshot {:db snapshot :commit commit}
       (and (nil? commit) (or (nil? source) (= source :head))) {:db db}
       :else (throw (ex-info "Unknown Geschichte commit" {:commit source}))))))

(defn source-view
  "Resolve a tree and its authoritative immutable content DB once.

   Views are short-lived readers, not retention roots. Keep the source store
   alive for their lifetime. Tree entries remain pure logical metadata."
  [conn source]
  (platform-async
   (let [{:keys [db commit] :as view} (await (resolve-source conn source))]
     (assoc view :tree (cond
                         (= source :empty) {}
                         (= source :worktree) (await (query/worktree db execution/default-opts))
                         (or (= source :index) commit)
                         (present-entries (await (query/stage db execution/default-opts)))
                         :else {})))))

(defn index-tree
  "Return the current staging index as a sorted path-to-entry map. Explicit
   deletion markers are omitted, so the result has ordinary tree semantics."
  [conn]
  (stage-map @conn))

(defn tree
  "Return a pure tree selected by :head, :index, :worktree, :empty, or commit."
  ([conn] (tree conn :head))
  ([conn source]
   (platform-async (:tree (await (source-view conn source))))))

(defn read-entry
  "Read a current entry, or supply its explicit source for historical entries.
   The source uses the same vocabulary as `tree`; no provenance is persisted."
  ([conn entry]
   (platform-async
    (when-let [id (:content entry)]
      (await (content/read-by-id (atom @conn) id)))))
  ([conn entry source]
   (platform-async
    (when-let [id (:content entry)]
      (let [view (await (resolve-source conn source))]
        (await (content/read-by-id (atom (:db view)) id)))))))

(defn ensure-tree-content!
  "Prepare missing selected content through the guarded content writer.

   `source-db` returns the immutable DB for a path/entry. Only immutable content
   is added; later refusal may retain preparation but never installs public
   HEAD/work/index state. Caller owns and serializes destination mutations."
  ([conn tree source-db] (ensure-tree-content! conn tree source-db nil))
  ([conn tree source-db {:keys [merge-budget]}]
   (platform-async
    (doseq [[path {:keys [content size] :as entry}] tree]
      (budget/check! merge-budget)
      (when-not (d/q '[:find ?e . :in $ ?id :where [?e :geschichte.content/id ?id]] @conn content)
        (let [source (or (source-db path entry)
                         (throw (ex-info "Selected entry has no content source" {:path path :content content})))
              value (await (content/read-by-id (atom source) content
                                               {:sync? (:sync? execution/default-opts)
                                                :merge-budget merge-budget :read-db source}))]
          (when-not (= size (bytes/length value))
            (throw (ex-info "Historical content size mismatch" {:path path})))
          (budget/charge! merge-budget :merge-output-bytes size)
          (budget/check! merge-budget)
          (when-not (= content (await (content/transact-content! conn value nil (constantly []))))
            (throw (ex-info "Historical content identity mismatch" {:path path})))
          (budget/check! merge-budget))))
    tree)))

(defn- change-kind [before after]
  (cond
    (and (nil? before) after) :added
    (and before (nil? after)) :deleted
    (not= before after) :modified))

(defn changes
  "Compare two repository trees without loading their content payloads.

   Returns sorted `{:path :kind :before :after}` records. Sources use the same
   vocabulary as `tree`, making this suitable for status, diff UIs, and CLI
   compatibility layers on both the JVM and ClojureScript."
  ([conn] (changes conn :index :worktree))
  ([conn from to]
   (platform-async
    (let [before-tree (await (tree conn from))
          after-tree (await (tree conn to))
          paths (sort (set/union (set (keys before-tree))
                                 (set (keys after-tree))))]
      (->> paths
           (keep (fn [path]
                   (let [before (get before-tree path)
                         after (get after-tree path)]
                     (when-let [kind (change-kind before after)]
                       {:path path :kind kind
                        :before before :after after}))))
           vec)))))

(defn status-entries
  "Return one structured three-tree status record per changed path.

   `:index` describes HEAD-to-index change and `:worktree` describes
   index-to-worktree change. An unindexed worktree path is `:untracked`."
  [conn]
  (platform-async
   (let [head (await (tree conn :head))
         index (index-tree conn)
         work (query/worktree @conn)
         paths (sort (set/union (set (keys head))
                                (set (keys index))
                                (set (keys work))))]
     (->> paths
          (keep (fn [path]
                  (let [head-entry (get head path)
                        index-entry (get index path)
                        work-entry (get work path)
                        index-kind (change-kind head-entry index-entry)
                        work-kind (if index-entry
                                    (change-kind index-entry work-entry)
                                    (when work-entry :untracked))]
                    (when (or index-kind work-kind)
                      (cond-> {:path path}
                        index-kind (assoc :index index-kind)
                        work-kind (assoc :worktree work-kind))))))
          vec))))

(defn tree-at
  "Return path metadata for a logical commit, or current HEAD when omitted."
  ([conn] (tree conn :head))
  ([conn commit] (tree conn commit)))

(defn- read-path [conn source path]
  (platform-async
   (let [{:keys [db commit]} (await (resolve-source conn source))
         path (normalize-path path)
         id (cond
              (= :worktree source)
              (get-in (await (work-row db path execution/default-opts))
                      [:geschichte.work/content :geschichte.content/id])

              (or commit (= source :index))
              (let [row (await (stage-row db path execution/default-opts))]
                (when (= :present (:geschichte.stage/state row))
                  (get-in row [:geschichte.stage/content :geschichte.content/id]))))]
     (when id (await (content/read-by-id (atom db) id))))))

(defn read-at [conn commit path]
  (read-path conn commit path))

(defn write!
  "Write bytes into the working tree through the delta representation layer."
  ([conn path value] (write! conn path value {}))
  ([conn path value {:keys [mode] :or {mode default-mode} :as opts}]
   (platform-async
    (let [path (normalize-path path)
          _ (validate-write-path! @conn path)
          size (bytes/length value)
          base-id (get-in (work-row @conn path)
                          [:geschichte.work/content :geschichte.content/id])
          content-id
          (await
           (content/transact-content!
            conn value base-id
            (fn [id]
              [[:db.fn/call write-work-tx path id (long size) (long mode)]])
            opts))]
      {:path path :content content-id :size size :mode mode}))))

#?(:clj
   (defn write-file!
     "Ingest a physical file into the working tree with bounded heap use."
     ([conn path file] (write-file! conn path file {}))
     ([conn path file {:keys [mode] :or {mode default-mode} :as opts}]
      (let [path (normalize-path path)
            _ (validate-write-path! @conn path)
            file (io/file file)
            size (.length ^java.io.File file)
            base-id (get-in (work-row @conn path)
                            [:geschichte.work/content :geschichte.content/id])
            content-id
            (content/transact-file!
             conn file base-id
             (fn [id]
               [[:db.fn/call write-work-tx path id (long size) (long mode)]])
             opts)]
        {:path path :content content-id :size size :mode mode}))))

(defn read
  "Read working-tree bytes, or nil when absent."
  [conn path]
  (read-path conn :worktree path))

#?(:clj
   (defn copy-to!
     "Copy a working-tree file to an OutputStream without assembling chunked
     content in memory. Returns nil when the path is absent."
     [conn path out]
     (when-let [id (some-> (work-row @conn (normalize-path path))
                           :geschichte.work/content
                           :geschichte.content/id)]
       (content/copy-by-id! conn id out))))

(defn files [conn]
  (->> (keys (query/worktree @conn)) sort vec))

(defn worktree [conn]
  (query/worktree @conn))

(defn remove! [conn path]
  (platform-async
   (when-let [eid (:db/id (work-row @conn (normalize-path path)))]
     (await (transact-data conn [[:db/retractEntity eid]]))
     true)))

(defn- stage-tx [db path]
  (if-let [work (work-row db path)]
    [{:geschichte.stage/path path
      :geschichte.stage/state :present
      :geschichte.stage/content
      [:geschichte.content/id
       (get-in work [:geschichte.work/content :geschichte.content/id])]
      :geschichte.stage/size (:geschichte.work/size work)
      :geschichte.stage/mode (:geschichte.work/mode work)}]
    (if-let [stage (stage-row db path)]
      (let [eid (:db/id stage)
            content-id (get-in stage [:geschichte.stage/content :geschichte.content/id])
            size (:geschichte.stage/size stage)
            mode (:geschichte.stage/mode stage)]
        ;; Deletion markers remain in the index after commit. Re-staging
        ;; them must not emit a lookup ref for content that is already gone
        ;; (or nil-valued scalar retractions).
        (cond-> [[:db/add eid :geschichte.stage/state :deleted]]
          content-id (conj [:db/retract eid :geschichte.stage/content
                            [:geschichte.content/id content-id]])
          (some? size) (conj [:db/retract eid :geschichte.stage/size size])
          (some? mode) (conj [:db/retract eid :geschichte.stage/mode mode])))
      [])))

(defn stage! [conn paths]
  (platform-async
   (let [paths (mapv normalize-path paths)
         tx-data (vec (mapcat #(stage-tx @conn %) paths))]
     (when (seq tx-data)
       (await (transact-data conn tx-data)))
     paths)))

(defn stage-all! [conn]
  (platform-async
   (let [paths (sort (set/union
                      (set (keys (query/stage @conn)))
                      (set (keys (await (head-map conn))))
                      (set (keys (query/worktree @conn)))))]
     (await (stage! conn paths)))))

(defn- changed-paths [a b]
  (->> (set/union (set (keys a)) (set (keys b)))
       (filter #(not= (get a %) (get b %)))
       sort vec))

(defn status
  "Return Git-shaped three-tree status data."
  [conn]
  (platform-async
   (let [head (await (head-map conn))
         index (stage-map @conn)
         work (query/worktree @conn)
         tracked (set (keys index))]
     {:branch (current-ref conn)
      :head (some-> (head-commit conn) :geschichte.commit/id)
      :staged (changed-paths head index)
      :unstaged (->> (changed-paths index work)
                     (filter tracked) vec)
      :untracked (->> (set/difference (set (keys work)) tracked)
                      sort vec)
      :clean? (and (= head index) (= index work))})))

(defn refs [conn]
  (query/refs @conn))

(defn- merge-parent [conn]
  (d/q '[:find (pull ?commit [:db/id :geschichte.commit/id]) .
         :where
         [?repo :geschichte.repo/id]
         [?repo :geschichte.repo/merge-parent ?commit]] @conn))

(defn commit!
  "Publish the current staging index as a logical Geschichte commit.

  With `:amend? true`, replace the current ref tip while retaining the
  amended commit's parents. Pending merges cannot be amended. The old commit
  remains addressable by ID, matching Git's immutable-object model and making
  reflog support possible later.

  `:committer` names who records the commit and defaults to `:author`. Give both
  as `Name <email>` to keep the address when exporting to Git."
  [conn {:keys [message author committer time amend?]
         :or {author "unknown"}}]
  (platform-async
   (when (str/blank? message)
     (throw (ex-info "Commit message must not be blank" {})))
   (let [head (head-commit conn)
         ;; The ref view omits parent order, which an amended merge must keep.
         head (if (and head amend?)
                (commit-by-id conn (:geschichte.commit/id head))
                head)
         second-parent (merge-parent conn)
         _ (when (and amend? second-parent)
             (throw (ex-info "Cannot amend while a merge is pending"
                             {:type ::amend-during-merge})))
         head-tree (await (head-map conn))
         index (stage-map @conn)]
     (path-tree/assert-valid! index)
     (when (and (= head-tree index) (nil? second-parent) (not amend?))
       (throw (ex-info "Nothing staged to commit"
                       {:status (await (status conn))})))
     (let [id (random-uuid)
           snapshot (d/commit-id @conn)
           ref-name (current-ref conn)
           parents (if amend?
                     (mapv (fn [parent]
                             [:geschichte.commit/id
                              (:geschichte.commit/id parent)])
                           (:geschichte.commit/parents head))
                     (cond-> []
                       head (conj [:geschichte.commit/id
                                   (:geschichte.commit/id head)])
                       second-parent
                       (conj [:geschichte.commit/id
                              (:geschichte.commit/id second-parent)])))
           ;; An amended merge without a recorded order stays without one.
           first-parent (if amend?
                          (some->> (get-in head [:geschichte.commit/first-parent
                                                 :geschichte.commit/id])
                                   (vector :geschichte.commit/id))
                          (when second-parent (first parents)))
           commit (cond-> {:geschichte.commit/id id
                           :geschichte.commit/snapshot snapshot
                           :geschichte.commit/message message
                           :geschichte.commit/author author
                           :geschichte.commit/committer (or committer author)
                           :geschichte.commit/time
                           (or time #?(:clj (java.util.Date.)
                                       :cljs (js/Date.)))}
                    (seq parents)
                    (assoc :geschichte.commit/parents parents)
                    first-parent
                    (assoc :geschichte.commit/first-parent first-parent))
           tx-data
           (cond-> (into (schema/missing-commit-identity (d/schema @conn))
                         [commit
                          {:geschichte.ref/name ref-name
                           :geschichte.ref/target [:geschichte.commit/id id]}])
             second-parent
             (conj [:db/retract
                    (:db/id (query/repository @conn))
                    :geschichte.repo/merge-parent
                    (:db/id second-parent)]))]
       (await (transact-data conn tx-data))
       (assoc commit :geschichte.ref/name ref-name)))))

(defn- publication-workspace [db]
  {:store (select-keys (get-in db [:config :store]) [:backend :id])
   :branch (get-in db [:config :branch])})

(defn prepare-commit
  "Prepare an ordinary commit (or explicit no-op) from ONE immutable DB.

   Finish staging and any application metadata/schema changes before calling.
   Publish using `prepared-commit-tx` inside the actual serialized transaction;
   callers may append their own receipt in that same transaction. Any intervening
   transaction invalidates this short-lived plan, even an unrelated one. It is
   not a durable queue item or a history-retention pin. Amend and pending merges
   are deliberately unsupported. Preparation does not mutate the repository."
  [conn {:keys [message author committer time amend?] :or {author "unknown"}}]
  (platform-async
   (when (or amend? (str/blank? message))
     (throw (ex-info "Prepared commits require a message and do not support amend"
                     {:type ::invalid-preparation})))
   (let [db @conn
         repository (query/repository db)
         ref-name (query/current-ref db)
         head (:geschichte.ref/target (ref-entity db ref-name))
         snapshot (d/commit-id db)]
     (when-not (and repository ref-name snapshot)
       (throw (ex-info "Repository is not initialized" {:type ::invalid-preparation})))
     (when (:geschichte.repo/merge-parent repository)
       (throw (ex-info "Prepared commits do not support pending merges"
                       {:type ::invalid-preparation})))
     (let [index (stage-map db)
           _ (path-tree/assert-valid! index)
           head-tree (if head (stage-map (await (snapshot-db db head))) {})
           noop? (= index head-tree)
           commit (when-not noop?
                    (cond-> {:geschichte.commit/id (random-uuid)
                             :geschichte.commit/snapshot snapshot
                             :geschichte.commit/message message
                             :geschichte.commit/author author
                             :geschichte.commit/committer (or committer author)
                             :geschichte.commit/time
                             (or time #?(:clj (java.util.Date.) :cljs (js/Date.)))}
                      head (assoc :geschichte.commit/parents
                                  [[:geschichte.commit/id (:geschichte.commit/id head)]])))]
       {:version 1 :repository (:geschichte.repo/id repository)
        :workspace (publication-workspace db)
        :checkpoint snapshot :max-tx (:max-tx db)
        :ref ref-name :head (:geschichte.commit/id head)
        :index index :worktree (query/worktree db)
        :noop? noop? :commit commit}))))

(defn prepared-commit-tx
  "Validate a trusted host-prepared plan against the transaction's input DB,
   returning only commit/ref tx data (empty for a validated no-op), preceded by
   any commit attributes an older repository still lacks. Invoke this
   INSIDE a Datahike transaction function, never as a preflight followed by a
   separate transact. Application receipt deduplication must happen BEFORE
   validation, so a completed publication can be recovered after later edits."
  [db {:keys [version repository workspace checkpoint max-tx ref head index worktree noop? commit] :as plan}]
  (when-not (and (= 1 version)
                 (= repository (:geschichte.repo/id (query/repository db)))
                 (= workspace (publication-workspace db))
                 (= checkpoint (d/commit-id db))
                 (= max-tx (:max-tx db))
                 (= ref (query/current-ref db))
                 (= head (get-in (ref-entity db ref) [:geschichte.ref/target :geschichte.commit/id]))
                 (= index (stage-map db))
                 (= worktree (query/worktree db))
                 (nil? (:geschichte.repo/merge-parent (query/repository db)))
                 (if noop? (nil? commit)
                     (and (uuid? (:geschichte.commit/id commit))
                          (= checkpoint (:geschichte.commit/snapshot commit))
                          (= (when head [[:geschichte.commit/id head]])
                             (:geschichte.commit/parents commit)))))
    (throw (ex-info "Prepared publication basis is stale or invalid"
                    {:type ::stale-preparation :repository repository :ref ref
                     :checkpoint checkpoint})))
  (path-tree/assert-valid! index)
  (if (:noop? plan)
    []
    (into (schema/missing-commit-identity (d/schema db))
          [commit {:geschichte.ref/name ref
                   :geschichte.ref/target [:geschichte.commit/id (:geschichte.commit/id commit)]}])))

(defn create-ref!
  "Create a logical ref at `commit` (or current HEAD when omitted)."
  ([conn name] (create-ref! conn name nil))
  ([conn name commit]
   (platform-async
    (let [name (if (str/starts-with? name "refs/")
                 name
                 (str "refs/heads/" name))]
      (when (ref-entity @conn name)
        (throw (ex-info "Ref already exists" {:ref name})))
      (let [head (or commit (head-commit conn))]
        (await
         (transact-data
          conn
          [(cond-> {:geschichte.ref/name name}
             head (assoc :geschichte.ref/target
                         [:geschichte.commit/id
                          (:geschichte.commit/id head)]))]))
        name)))))

(defn branch!
  "Create a logical Geschichte branch at HEAD without switching to it."
  [conn name]
  (create-ref! conn name))

(defn rename-ref!
  "Rename a logical ref without changing its target. With `:force?`, replace an
  existing destination ref. The checked-out ref name follows the rename."
  ([conn old-name new-name] (rename-ref! conn old-name new-name {}))
  ([conn old-name new-name {:keys [force?]}]
   (platform-async
    (let [normalize #(if (str/starts-with? % "refs/") % (str "refs/heads/" %))
          old-name (normalize old-name)
          new-name (normalize new-name)
          old-ref (or (ref-entity @conn old-name)
                      (throw (ex-info "Unknown ref" {:ref old-name})))
          existing (ref-entity @conn new-name)]
      (when (and existing (not force?))
        (throw (ex-info "Ref already exists" {:ref new-name})))
      (let [target-id (get-in old-ref [:geschichte.ref/target
                                       :geschichte.commit/id])
            current? (= old-name (current-ref conn))
            repo-id (:geschichte.repo/id (query/repository @conn))
            tx-data (cond-> [[:db/retractEntity (:db/id old-ref)]
                             (cond-> {:geschichte.ref/name new-name}
                               target-id
                               (assoc :geschichte.ref/target
                                      [:geschichte.commit/id target-id]))]
                      existing (into [[:db/retractEntity (:db/id existing)]])
                      current? (conj {:geschichte.repo/id repo-id
                                      :geschichte.repo/head new-name}))]
        (await (transact-data conn tx-data))
        new-name)))))

(defn set-ref!
  "Move an existing logical ref to `commit` without changing a worktree."
  [conn name commit]
  (platform-async
   (let [name (if (str/starts-with? name "refs/") name (str "refs/heads/" name))
         ref (or (ref-entity @conn name)
                 (throw (ex-info "Unknown ref" {:ref name})))
         commit (if (map? commit) commit (commit-by-id conn commit))]
     (when (= name (current-ref conn))
       (throw (ex-info "Cannot force-update the checked out branch" {:ref name})))
     (when-not (:geschichte.commit/id commit)
       (throw (ex-info "Unknown commit" {:commit commit})))
     (await (transact-data conn [{:db/id (:db/id ref)
                                  :geschichte.ref/target
                                  [:geschichte.commit/id
                                   (:geschichte.commit/id commit)]}]))
     name)))

(defn- retract-entities-tx [db attr]
  (mapv (fn [[eid]] [:db/retractEntity eid])
        (d/q '[:find ?e :in $ ?attr :where [?e ?attr]] db attr)))

(defn- retract-paths-tx [db attr paths]
  (mapv (fn [[eid]] [:db/retractEntity eid])
        (d/q '[:find ?e
               :in $ ?attr [?path ...]
               :where [?e ?attr ?path]]
             db attr (vec paths))))

(defn- materialize-tx [tree]
  (path-tree/assert-valid! tree)
  (vec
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
    tree)))

(defn- work-entry-tx [path {:keys [content size mode]}]
  {:geschichte.work/path path
   :geschichte.work/content [:geschichte.content/id content]
   :geschichte.work/size size
   :geschichte.work/mode mode})

(defn- stage-entry-tx [path {:keys [content size mode]}]
  {:geschichte.stage/path path
   :geschichte.stage/state :present
   :geschichte.stage/content [:geschichte.content/id content]
   :geschichte.stage/size size
   :geschichte.stage/mode mode})

(defn restore-paths!
  "Restore exact repository paths from the index, HEAD, or a logical commit.

   Options:
   - `:source` is `:index`, `:head`, a commit map, or commit UUID.
   - `:staged?` replaces index entries.
   - `:worktree?` replaces working-tree entries.

   Missing source entries remove the corresponding destination entry. Other
   paths, including untracked files, are preserved."
  ([conn paths] (restore-paths! conn paths {}))
  ([conn paths {:keys [source staged? worktree?]
                :or {staged? false worktree? true}}]
   (platform-async
    (when-not (or staged? worktree?)
      (throw (ex-info "Restore needs --staged or --worktree" {})))
    (let [paths (mapv normalize-path paths)
          source (or source (if staged? :head :index))
          view (await (source-view conn source))
          tree (:tree view)
          db @conn
          replace-selected (fn [target]
                             (merge (apply dissoc target paths) (select-keys tree paths)))
          _ (when worktree? (validate-worktree! db (replace-selected (query/worktree db))))
          _ (when staged? (path-tree/assert-valid! (replace-selected (stage-map db))))
          tx-data
          (vec
           (mapcat
            (fn [path]
              (let [entry (get tree path)]
                (concat
                 (when worktree?
                   (concat (retract-paths-tx @conn :geschichte.work/path [path])
                           (when entry [(work-entry-tx path entry)])))
                 (when staged?
                   (concat (retract-paths-tx @conn :geschichte.stage/path [path])
                           (when entry [(stage-entry-tx path entry)]))))))
            paths))]
      (await (ensure-tree-content! conn (select-keys tree paths) (fn [_ _] (:db view))))
      (when (seq tx-data) (await (transact-data conn tx-data)))
      paths))))

(defn reset!
  "Move the current logical ref to `commit` with Git-shaped reset modes.

   `:soft` moves only the ref, `:mixed` also replaces the complete index, and
   `:hard` additionally replaces tracked worktree paths. Hard reset preserves
   untracked paths that do not collide with the target tree. Mixed and hard
   reset cancel a pending merge; soft reset refuses while one is pending."
  ([conn commit] (reset! conn commit {}))
  ([conn commit {:keys [mode] :or {mode :mixed}}]
   (platform-async
    (when-not (#{:soft :mixed :hard} mode)
      (throw (ex-info "Unknown reset mode" {:mode mode})))
    (let [commit (cond
                   (map? commit) commit
                   (uuid? commit) (commit-by-id conn commit)
                   :else nil)
          _ (when-not (:geschichte.commit/id commit)
              (throw (ex-info "Unknown reset commit" {:commit commit})))
          second-parent (merge-parent conn)
          _ (when (and second-parent (= :soft mode))
              (throw (ex-info "Cannot do a soft reset while a merge is pending"
                              {:type ::pending-merge-soft-reset})))
          view (await (source-view conn commit))
          tree (:tree view)
          current-ref-name (current-ref conn)
          current-tracked (set (keys (query/stage @conn)))
          target-paths (set (keys tree))
          tracked-paths (set/union current-tracked target-paths)
          _ (path-tree/assert-valid! tree)
          _ (when (= :hard mode)
              (validate-worktree! @conn
                                  (merge (apply dissoc (query/worktree @conn) tracked-paths) tree)))
          ref-tx {:geschichte.ref/name current-ref-name
                  :geschichte.ref/target
                  [:geschichte.commit/id (:geschichte.commit/id commit)]}
          index-tx (when (#{:mixed :hard} mode)
                     (concat
                      (retract-entities-tx @conn :geschichte.stage/path)
                      (map (fn [[path entry]] (stage-entry-tx path entry)) tree)))
          work-tx (when (= :hard mode)
                    (concat
                     (retract-paths-tx @conn :geschichte.work/path tracked-paths)
                     (map (fn [[path entry]] (work-entry-tx path entry)) tree)))
          cancel-merge (when second-parent
                         [[:db/retract (:db/id (query/repository @conn))
                           :geschichte.repo/merge-parent (:db/id second-parent)]])
          tx-data (vec (concat [ref-tx] index-tx work-tx cancel-merge))]
      (when (#{:mixed :hard} mode)
        (await (ensure-tree-content! conn tree (fn [_ _] (:db view)))))
      (await (transact-data conn tx-data))
      (:geschichte.commit/id commit)))))

(defn- write-files!
  "Write `[path entry]` pairs to the worktree in bounded batches."
  [conn files]
  (platform-async
   #?(:clj
      (doseq [batch (partition-all 256 files)]
        (content/transact-content-batch!
         conn
         (mapv (fn [[path {:keys [bytes mode]}]]
                 (let [path (normalize-path path)
                       mode (or mode default-mode)]
                   {:value bytes
                    :base-id nil
                    :tx-fn
                    (fn [id]
                      [[:db.fn/call write-work-tx path id (long (bytes/length bytes)) (long mode)]])}))
               batch)))
      :cljs
      (doseq [[path {:keys [bytes mode]}] files]
        (await (write! conn path bytes {:mode (or mode default-mode)}))))))

(defn materialize-bytes!
  "Replace worktree and index from a sequence of `[path entry]` pairs.

  JVM imports publish bounded batches so a large checkout does not retain every
  file payload and transaction map at once. Maps remain accepted."
  ([conn file-map] (materialize-bytes! conn file-map nil))
  ([conn file-map {:keys [force?]}]
   (platform-async
    (when (map? file-map)
      (validate-worktree! @conn (into {} (map (fn [[path entry]] [(normalize-path path) entry])) file-map)))
    (let [current-status (await (status conn))]
      (when (and (not force?) (not (:clean? current-status)))
        (throw (ex-info "Materialization would overwrite local changes"
                        {:status current-status}))))
    (await
     (transact-data
      conn
      (into (retract-entities-tx @conn :geschichte.work/path)
            (retract-entities-tx @conn :geschichte.stage/path))))
    (await (write-files! conn file-map))
    (await (stage-all! conn))
    (d/commit-id @conn))))

(defn update-files!
  "Remove the paths `removed`, write `files`, a sequence of `[path entry]`
  pairs, and stage both. Returns the resulting checkpoint. Unlike
  `materialize-bytes!`, this takes time only for what changes."
  [conn removed files]
  (platform-async
   (let [paths (volatile! (vec removed))]
     (when (seq removed)
       (await (transact-data conn (retract-paths-tx @conn :geschichte.work/path removed))))
     (await (write-files! conn (map (fn [entry] (vswap! paths conj (first entry)) entry) files)))
     (doseq [batch (partition-all 256 @paths)]
       (await (stage! conn batch)))
     (d/commit-id @conn))))

(defn prepare-merge!
  "Install a clean merge plan and remember its second logical parent."
  [conn {:keys [ours theirs tree conflicts clean?] :as plan}]
  (platform-async
   (validate-worktree! @conn tree)
   (when-not clean?
     (throw (ex-info "Cannot apply a merge plan with unresolved conflicts"
                     {:conflicts conflicts})))
   (when-not (= ours (some-> (head-commit conn) :geschichte.commit/id))
     (throw (ex-info "Merge plan is stale: HEAD has moved"
                     {:planned ours
                      :head (some-> (head-commit conn)
                                    :geschichte.commit/id)})))
   (let [current-status (await (status conn))]
     (when-not (:clean? current-status)
       (throw (ex-info "Merge requires a clean worktree and index"
                       {:status current-status}))))
   (let [repo-id (:geschichte.repo/id (query/repository @conn))
         tx-data
         (into (into (retract-entities-tx @conn :geschichte.work/path)
                     (retract-entities-tx @conn :geschichte.stage/path))
               (concat (materialize-tx tree)
                       [{:geschichte.repo/id repo-id
                         :geschichte.repo/merge-parent
                         [:geschichte.commit/id theirs]}]))]
     (await (transact-data conn tx-data))
     (assoc plan :prepared? true))))

(defn checkout!
  "Switch logical branches and materialize the selected committed tree.
   A successful checkout cancels any pending merge in the same transaction;
   refused checkouts preserve it. Existing dirty-state checks still apply."
  ([conn name] (checkout! conn name {}))
  ([conn name {:keys [force?]}]
   (platform-async
    (let [name (if (str/starts-with? name "refs/")
                 name
                 (str "refs/heads/" name))
          ref (or (ref-entity @conn name)
                  (throw (ex-info "Unknown ref" {:ref name})))
          current-status (await (status conn))
          second-parent (merge-parent conn)
          commit (:geschichte.ref/target ref)
          view (await (source-view conn (or commit :empty)))
          tree (:tree view)
          conflicting-untracked
          (set/intersection (set (:untracked current-status))
                            (set (keys tree)))]
      (when (and (not force?)
                 (or (seq (:staged current-status))
                     (seq (:unstaged current-status))
                     (seq conflicting-untracked)))
        (throw (ex-info "Checkout would overwrite local changes"
                        {:status current-status
                         :conflicting-untracked conflicting-untracked})))
      (let [tracked-paths (set/union (set (keys (query/stage @conn)))
                                     (set (keys tree)))
            _ (validate-worktree! @conn
                                  (merge (apply dissoc (query/worktree @conn) tracked-paths) tree))
            tx-data
            (into (into (retract-paths-tx @conn :geschichte.work/path
                                          tracked-paths)
                        (retract-entities-tx @conn :geschichte.stage/path))
                  (concat
                   (materialize-tx tree)
                   [{:geschichte.repo/id
                     (:geschichte.repo/id (query/repository @conn))
                     :geschichte.repo/head name}]
                   (when second-parent
                     [[:db/retract (:db/id (query/repository @conn))
                       :geschichte.repo/merge-parent (:db/id second-parent)]])))]
        (await (ensure-tree-content! conn tree (fn [_ _] (:db view))))
        (await (transact-data conn tx-data))
        name)))))

(defn delete-branch!
  "Delete a logical branch. Without `:force?`, its target must be the current
   HEAD (the conservative subset of Git's fully-merged check)."
  ([conn name] (delete-branch! conn name {}))
  ([conn name {:keys [force?]}]
   (platform-async
    (let [name (if (str/starts-with? name "refs/")
                 name
                 (str "refs/heads/" name))
          ref (or (ref-entity @conn name)
                  (throw (ex-info "Unknown ref" {:ref name})))
          current (current-ref conn)
          target-id (get-in ref [:geschichte.ref/target
                                 :geschichte.commit/id])
          head-id (some-> (head-commit conn) :geschichte.commit/id)]
      (when (= name current)
        (throw (ex-info "Cannot delete the checked out branch" {:ref name})))
      (when (and (not force?) target-id (not= target-id head-id))
        (throw (ex-info "Branch is not fully merged" {:ref name})))
      (await (transact-data conn [[:db/retractEntity (:db/id ref)]]))
      name))))

(defn log
  "Return commits reachable from `:start` (or current HEAD), newest first."
  ([conn] (log conn {}))
  ([conn {:keys [limit start starts exclude] :or {limit 100 exclude #{}}}]
   (let [starts (or (seq starts)
                    (when-let [start (or start (head-commit conn))] [start]))
         pattern (query/with-commit-identity
                   @conn
                   [:geschichte.commit/id :geschichte.commit/snapshot
                    :geschichte.commit/message :geschichte.commit/author
                    :geschichte.commit/time
                    {:geschichte.commit/parents
                     [:geschichte.commit/id
                      :geschichte.commit/snapshot]}])]
     (loop [queue (vec starts)
            seen #{}
            result []]
       (if (or (empty? queue) (>= (count result) limit))
         result
         (let [commit (first queue)
               id (:geschichte.commit/id commit)]
           (if (or (seen id) (contains? exclude id))
             (recur (subvec queue 1) seen result)
             (let [full (query/ordered-parents
                         (d/pull @conn pattern [:geschichte.commit/id id]))
                   parents (vec (:geschichte.commit/parents full))]
               (recur (into (subvec queue 1) parents)
                      (conj seen id)
                      (conj result full))))))))))

(defn fork-workspace!
  "Create a Datahike workspace branch, distinct from a logical ref."
  [conn branch-keyword]
  (platform-async
   (await
    (execution/io-result
     (d/branch! conn (d/commit-id @conn) branch-keyword)
     execution/default-opts))
   branch-keyword))

;; ---------------------------------------------------------------------------
;; Content-level merge — the resolver `merge.core/plan-trees` takes
;; ---------------------------------------------------------------------------

(defn content-merger
  "A `:resolve-content` fn for `merge.core/plan-trees`, bound to `conn`.

  `plan-trees` decides a path from its tree entries and cannot do better on its
  own: it holds content IDs, and merging content means reading it. This supplies
  that half — read the three blobs, merge them line by line, store the result,
  and hand back a tree entry pointing at it. Returns nil when the merge does not
  settle, and the path conflicts exactly as before.

  Declines rather than guesses in three cases, each of which would otherwise
  produce a plausible-looking wrong answer: a side whose bytes are not valid
  UTF-8 or contain a NUL (binary — line merging is meaningless), a side over
  `max-bytes` (a merge is not the place to load an arbitrarily large blob), and
  any entry whose `:mode` differs across the sides (a file that became a symlink
  is not a text change).

  Optional :read-dbs supplies [base ours theirs] immutable content views; :read-db
  supplies one shared view. Readers use these views even without a budget.

  JVM-shaped: it reads and writes synchronously, which is why it lives here
  rather than in the portable planner."
  ([conn] (content-merger conn nil))
  ([conn {:keys [max-bytes merge-budget read-db read-dbs] :or {max-bytes (* 1 1024 1024)}}]
   (when (and (some? read-dbs) (not (and (vector? read-dbs) (= 3 (count read-dbs)) (every? some? read-dbs))))
     (throw (ex-info "Content merge requires three immutable source views" {})))
   (fn [_path base ours theirs]
     (let [entries [base ours theirs]]
       (when (and (apply = (map :mode entries))
                  (every? #(<= (or (:size %) 0) max-bytes) entries))
         (let [texts (mapv (fn [{:keys [content]} source]
                             (try
                               (let [reader (if source (atom source) conn)
                                     bs (content/read-by-id reader content (when merge-budget {:merge-budget merge-budget :read-db source}))
                                     s (when bs (bytes/decode-utf8-strict bs))]
                                 (when (and s (not (str/includes? s "\u0000")))
                                   s))
                               (catch #?(:clj Exception :cljs :default) error
                                 (if (budget/failure? error) (throw error) nil))))
                           entries (or read-dbs (repeat read-db)))]
           (when (every? some? texts)
             (let [[b o t] texts
                   {:keys [clean? text]} (text/merge-text b o t {:merge-budget merge-budget})]
               (when clean?
                 (let [value (bytes/utf8 text)
                       ;; store the merged bytes and take their id; no metadata
                       ;; to transact, the tree entry below IS the reference
                       _ (budget/check! merge-budget)
                       id (content/transact-content! conn value nil (constantly []))
                       _ (budget/check! merge-budget)]
                   {:content id
                    ;; LONG, explicitly. `:geschichte.work/size` is
                    ;; `:db.type/long` and datahike checks the class, so an
                    ;; Integer here transacts fine into a plan and then throws
                    ;; the moment that plan is APPLIED — which is why the
                    ;; planning tests did not catch it and the adapter's
                    ;; merge test did.
                    :size (long (bytes/length value))
                    :mode (:mode ours)}))))))))))
