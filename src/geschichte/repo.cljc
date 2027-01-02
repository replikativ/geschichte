(ns geschichte.repo
  "Portable Datahike-backed repository API.

  Pure current-db views return directly. Operations which transact, load a
  historical Datahike checkpoint, or access payloads return partial-cps
  computations. JVM callers retain direct synchronous values."
  (:refer-clojure :exclude [await read remove reset!])
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [datahike.api :as d]
            [datahike.blob :as blob]
            [geschichte.async :as execution]
            [geschichte.bytes :as bytes]
            [geschichte.budget :as budget]
            [geschichte.content :as content]
            [geschichte.merge.text :as text]
            [geschichte.query :as query]
            [geschichte.lfs :as lfs]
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
  (when (contains? (schema/installed db) :geschichte.work-dir/path)
    (d/q '[:find [?path ...] :where [_ :geschichte.work-dir/path ?path]] db)))

(defn validate-worktree!
  "Validate a proposed complete worktree against explicit directory metadata.
   Read-only validation; ordinary bulk mutations require exclusive ownership."
  [db tree]
  (path-tree/assert-valid! tree (explicit-directories db)))

(defn- descendant [db attr path]
  (when (contains? (schema/installed db) attr)
    ;; Unlike Datalog, index-range expects the stored attribute representation.
    ;; Public schema metadata supplies its numeric ID in attribute-ref mode.
    (let [attrid (if (get-in db [:config :attribute-refs?]) (get-in (d/schema db) [attr :db/id]) attr)
          prefix (str path "/")]
      (some (fn [datom] (when (str/starts-with? (:v datom) prefix) (:v datom)))
            (d/index-range db {:attrid attrid :start prefix :end (str path "0")})))))

(defn worktree-entry
  "The worktree file at the normalized `path` as `{:content :size :mode}`, as
  `worktree` gives it, or nil. Looks up this one path."
  [db path]
  (when-let [{:geschichte.work/keys [content size mode]} (work-row db path)]
    {:content (:geschichte.content/id content) :size size :mode mode}))

(defn directory?
  "Whether the normalized `path` is a recorded directory or one that a deeper
  file or directory implies. Looks up this one path."
  [db path]
  (boolean
   (or (descendant db :geschichte.work/path path)
       (when (contains? (schema/installed db) :geschichte.work-dir/path)
         (or (d/q '[:find ?e . :in $ ?path
                    :where [?e :geschichte.work-dir/path ?path]] db path)
             (descendant db :geschichte.work-dir/path path))))))

(defn- validate-write-path! [db path]
  (path-tree/assert-path! path)
  (when-let [ancestor (some #(when (work-row db %) %) (path-tree/parent-paths path))]
    (throw (ex-info "A parent path is a repository file"
                    {:type ::path-tree/path-conflict :path ancestor :descendant path})))
  (when-let [child (descendant db :geschichte.work/path path)]
    (throw (ex-info "Cannot replace a repository directory with a file"
                    {:type ::path-tree/path-conflict :path path :descendant child})))
  (when-let [directory (or (when (and (contains? (schema/installed db) :geschichte.work-dir/path)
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
    (let [;; One value for the whole tree: with a store on disk, reading `conn`
          ;; costs far more than finding a file in its index.
          before @conn
          stored? (fn [db id] (seq (d/datoms db :avet :geschichte.content/id id)))]
      (doseq [[path {:keys [content size] :as entry}] tree]
        (budget/check! merge-budget)
        ;; An earlier path may have brought the same content.
        (when-not (or (stored? before content) (stored? @conn content))
          (let [source (or (source-db path entry)
                           (throw (ex-info "Selected entry has no content source" {:path path :content content})))
                stored (when (content/same-store? source @conn) (content/stored-chunks source content merge-budget))
                _ (when (and stored (not= size (:geschichte.content/size stored)))
                    (throw (ex-info "Historical content size mismatch" {:path path})))]
            (if stored
            ;; Its chunks are in the store already.
              (do (budget/charge! merge-budget :merge-output-bytes size)
                  (await (transact-data conn (into (if (:geschichte.content/blob-oid stored)
                                                     (schema/missing-git-content (schema/installed @conn))
                                                     [])
                                                   [[:db.fn/call content/ensure-tx stored]]))))
              (let [value (await (content/read-by-id (atom source) content
                                                     {:sync? (:sync? execution/default-opts)
                                                      :merge-budget merge-budget :read-db source}))]
                (when-not (= size (bytes/length value))
                  (throw (ex-info "Historical content size mismatch" {:path path})))
                (budget/charge! merge-budget :merge-output-bytes size)
                (budget/check! merge-budget)
                (when-not (= content (await (content/transact-content! conn value nil (constantly []))))
                  (throw (ex-info "Historical content identity mismatch" {:path path})))))
            (budget/check! merge-budget)))))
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

(defn- conflict-kind [{:keys [base ours theirs]}]
  (cond
    (and ours theirs) (if base :both-modified :both-added)
    ours (if base :deleted-by-them :added-by-us)
    theirs (if base :deleted-by-us :added-by-them)
    :else :both-deleted))

(defn unmerged
  "The paths the pending merge could not settle, `{path {:kind :base :ours
   :theirs}}`. The three sides are tree entries, for `read-entry`; a side
   without the file is absent. `:kind` is `:both-modified`, `:both-added`,
   `:deleted-by-us`, `:deleted-by-them`, `:added-by-us` or `:added-by-them`.
   Staging a path settles it."
  [conn]
  (into (sorted-map)
        (map (fn [[path sides]] [path (assoc sides :kind (conflict-kind sides))]))
        (query/unmerged @conn)))

(defn- resolved-tx
  "Forget the conflicts of `paths`, whose index entries are being decided."
  [db paths]
  (when-let [open (seq (keys (query/unmerged db)))]
    (let [paths (set paths)]
      (mapv (fn [path] [:db/retractEntity [:geschichte.unmerged/path path]])
            (filter paths open)))))

(defn status-entries
  "Return one structured three-tree status record per changed path.

   `:index` describes HEAD-to-index change and `:worktree` describes
   index-to-worktree change. An unindexed worktree path is `:untracked`. A path
   that a merge left open has only `:unmerged`, its kind as in `unmerged`."
  [conn]
  (platform-async
   (let [head (await (tree conn :head))
         index (index-tree conn)
         work (query/worktree @conn)
         open (unmerged conn)
         paths (sort (set/union (set (keys head))
                                (set (keys index))
                                (set (keys work))
                                (set (keys open))))]
     (->> paths
          (keep (fn [path]
                  (let [conflict (:kind (get open path))
                        head-entry (get head path)
                        index-entry (get index path)
                        work-entry (get work path)
                        index-kind (change-kind head-entry index-entry)
                        work-kind (if index-entry
                                    (change-kind index-entry work-entry)
                                    (when work-entry :untracked))]
                    (cond
                      conflict {:path path :unmerged conflict}
                      (or index-kind work-kind)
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

(defn- delete-stage-tx [db path]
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
    []))

(defn- stage-tx [db path]
  (if-let [work (work-row db path)]
    [{:geschichte.stage/path path
      :geschichte.stage/state :present
      :geschichte.stage/content
      [:geschichte.content/id
       (get-in work [:geschichte.work/content :geschichte.content/id])]
      :geschichte.stage/size (:geschichte.work/size work)
      :geschichte.stage/mode (:geschichte.work/mode work)}]
    (delete-stage-tx db path)))

(defn stage!
  "Take the worktree's version of `paths`, or their absence, into the index.
   This also settles paths that a merge left open."
  [conn paths]
  (platform-async
   (let [paths (mapv normalize-path paths)
         tx-data (vec (mapcat #(stage-tx @conn %) paths))]
     (when-let [tx-data (seq (into tx-data (resolved-tx @conn paths)))]
       (await (transact-data conn (vec tx-data))))
     paths)))

(defn stage-all! [conn]
  (platform-async
   (let [paths (sort (set/union
                      (set (keys (query/stage @conn)))
                      (set (keys (await (head-map conn))))
                      (set (keys (query/unmerged @conn)))
                      (set (keys (query/worktree @conn)))))]
     (await (stage! conn paths)))))

(defn- changed-paths [a b]
  (->> (set/union (set (keys a)) (set (keys b)))
       (filter #(not= (get a %) (get b %)))
       sort vec))

(defn status
  "Return Git-shaped three-tree status data. If a merge left paths open,
   they are in `:unmerged` and also count as `:unstaged`."
  [conn]
  (platform-async
   (let [head (await (head-map conn))
         index (stage-map @conn)
         work (query/worktree @conn)
         open (set (keys (query/unmerged @conn)))
         tracked (set (keys index))]
     (cond->
      {:branch (current-ref conn)
       :head (some-> (head-commit conn) :geschichte.commit/id)
       :staged (changed-paths head index)
       :unstaged (->> (changed-paths index work)
                      (filter tracked) (into open) sort vec)
       :untracked (->> (set/difference (set (keys work)) tracked open)
                       sort vec)
       :clean? (and (= head index) (= index work) (empty? open))}
       (seq open) (assoc :unmerged (vec (sort open)))))))

(defn refs [conn]
  (query/refs @conn))

(defn- merge-parent [conn]
  (d/q '[:find (pull ?commit [:db/id :geschichte.commit/id]) .
         :where
         [?repo :geschichte.repo/id]
         [?repo :geschichte.repo/merge-parent ?commit]] @conn))

(defn pending-merge
  "The merge that the next commit will conclude, or nil: the merged `:parent`
   commit ID, the `:message` it will get unless told otherwise, and the
   `:unmerged` paths that must be settled first."
  [conn]
  (when-let [parent (merge-parent conn)]
    {:parent (:geschichte.commit/id parent)
     :message (:geschichte.repo/merge-message (query/repository @conn))
     :unmerged (unmerged conn)}))

(defn- end-merge-tx
  "Forget the pending merge of `db`, if any."
  [db]
  (let [{:geschichte.repo/keys [merge-parent merge-message] :as repository} (query/repository db)
        eid (:db/id repository)]
    (vec (concat
          (when merge-parent
            [[:db/retract eid :geschichte.repo/merge-parent (:db/id merge-parent)]])
          (when merge-message
            [[:db/retract eid :geschichte.repo/merge-message merge-message]])
          (map (fn [path] [:db/retractEntity [:geschichte.unmerged/path path]])
               (keys (query/unmerged db)))))))

(defn commit!
  "Publish the current staging index as a logical Geschichte commit.

  With a pending merge, this concludes it: the merged commit becomes the second
  parent, and the message defaults to the one the merge was prepared with.
  Paths the merge left open must be settled first, see `unmerged`.

  With `:amend? true`, replace the current ref tip while retaining the
  amended commit's parents. Pending merges cannot be amended. The old commit
  remains addressable by ID, matching Git's immutable-object model and making
  reflog support possible later.

  `:committer` names who records the commit and defaults to `:author`. Give both
  as `Name <email>` to keep the address when exporting to Git."
  [conn {:keys [message author committer time amend?]
         :or {author "unknown"}}]
  (platform-async
   (let [message (if (some? message) message (:message (pending-merge conn)))
         _ (when (str/blank? message)
             (throw (ex-info "Commit message must not be blank" {})))
         _ (when-let [open (seq (keys (query/unmerged @conn)))]
             (throw (ex-info "Committing is not possible because you have unmerged files"
                             {:type ::unmerged-files :paths (vec open)})))
         head (head-commit conn)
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
           (-> (schema/missing-commit-identity (schema/installed @conn))
               (into [commit
                      {:geschichte.ref/name ref-name
                       :geschichte.ref/target [:geschichte.commit/id id]}])
               (into (end-merge-tx @conn)))]
       (await (transact-data conn tx-data))
       (assoc commit :geschichte.ref/name ref-name)))))

(defn- publication-workspace [db]
  {:store (select-keys (get-in db [:config :store]) [:backend :id])
   :branch (get-in db [:config :branch])})

(defn- check-preparation! [db message amend?]
  (when (or amend? (str/blank? message))
    (throw (ex-info "Prepared commits require a message and do not support amend"
                    {:type ::invalid-preparation})))
  (let [repository (query/repository db)]
    (when-not (and repository (query/current-ref db) (d/commit-id db))
      (throw (ex-info "Repository is not initialized" {:type ::invalid-preparation})))
    (when (:geschichte.repo/merge-parent repository)
      (throw (ex-info "Prepared commits do not support pending merges"
                      {:type ::invalid-preparation})))))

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
   (let [db @conn
         _ (check-preparation! db message amend?)
         repository (query/repository db)
         ref-name (query/current-ref db)
         head (:geschichte.ref/target (ref-entity db ref-name))
         snapshot (d/commit-id db)]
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
                 ;; Not the checkpoint: right after another transaction this can
                 ;; get its result as it was before it had a commit id.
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
    (into (schema/missing-commit-identity (schema/installed db))
          [commit {:geschichte.ref/name ref
                   :geschichte.ref/target [:geschichte.commit/id (:geschichte.commit/id commit)]}])))

(defn- unchanged-tx
  "Refuse unless the head, index and working tree of `db` are still those of
   `before`. Transactions of something else do no harm."
  [db before]
  (when-not (or (= (:max-tx before) (:max-tx db))
                (every? (fn [part] (= (part before) (part db)))
                        [query/repository #(ref-entity % (query/current-ref %)) query/stage query/worktree]))
    (throw (ex-info "The repository changed while files were prepared" {:type ::stale-preparation})))
  [])

(defn- transact-with-contents!
  "Transact `tx-data`, which refers to the content of `values`."
  [conn values tx-data]
  #?(:clj (if (seq values)
            (content/transact-content-batch!
             conn (map-indexed (fn [i {:keys [value base-id]}]
                                 {:value value :base-id base-id
                                  :tx-fn (constantly (if (zero? i) tx-data []))})
                               values))
            (transact-data conn tx-data))
     :cljs (platform-async
            (doseq [{:keys [value base-id]} values]
              (await (content/transact-content! conn value base-id (constantly []))))
            (await (transact-data conn tx-data)))))

(defn- stage-plan! [db values tx-data opts deferred? conn]
  (platform-async
   (let [live @conn]
     (when (and deferred?
                (not (and (= (publication-workspace db) (publication-workspace live))
                          (= (d/commit-id db) (d/commit-id live))
                          (= (:max-tx db) (:max-tx live)))))
       (throw (ex-info "The workspace changed before staging" {:type ::stale-preparation})))
     (when (seq tx-data)
       (await (transact-with-contents! conn values (into [[:db.fn/call unchanged-tx db]] tx-data))))
     (await (prepare-commit conn (dissoc opts :basis :discard-changes?))))))

(defn- file-plan
  [conn files {:keys [basis message amend? discard-changes?] :as opts} deferred?]
  (platform-async
   (let [db @conn
         conn (atom db)
         _ (check-preparation! db message amend?)
         head-id (:geschichte.commit/id (head-commit conn))
         _ (when (and (contains? opts :basis) (not= basis head-id))
             (throw (ex-info "The branch has another head than the files are meant for"
                             {:type ::stale-basis :basis basis :head head-id})))
         named (mapv (fn [[path value]] [(normalize-path path)
                                         (if (and deferred? value)
                                           #?(:clj (aclone ^bytes value)
                                              :cljs (js/Uint8Array. value))
                                           value)]) files)
         files (into (sorted-map) named)
         _ (when-not (= (count named) (count files))
             (throw (ex-info "Two names of the same file" {:paths (mapv first named)})))
         head (await (head-map conn))
         index (stage-map db)
         work (query/worktree db)
         _ (when-not discard-changes?
             (when-let [staged (seq (clojure.core/remove #(contains? files %) (changed-paths head index)))]
               (throw (ex-info "The index has changes to other files"
                               {:type ::staged-changes :paths (vec staged)}))))
         entries (into {} (for [[path value] files]
                            [path (when value
                                    {:content (blob/blob-id value) :size (long (bytes/length value))
                                     :mode (long (:mode (or (get index path) (get head path)) default-mode))})]))
         replace-files (fn [tree]
                         (reduce-kv (fn [tree path entry]
                                      (if entry (assoc tree path entry) (dissoc tree path)))
                                    tree entries))
         new-index (path-tree/assert-valid! (replace-files (if discard-changes? head index)))
         new-work (validate-worktree! db (replace-files (if discard-changes? head work)))
         staged (changed-paths index new-index)
         written (changed-paths work new-work)
         tx-data (concat
                  (mapcat #(if-let [entry (get new-index %)]
                             [(stage-entry-tx % entry)]
                             (delete-stage-tx db %))
                          staged)
                  (map #(if-let [entry (get new-work %)]
                          (work-entry-tx % entry)
                          [:db/retractEntity [:geschichte.work/path %]])
                       written))]
     (let [values (vec (for [path (distinct (concat staged written))
                             :let [value (get files path)] :when value]
                         {:value value :base-id (:content (get head path))}))]
       {:index new-index :head head-id
        :stage! (partial stage-plan! db values (vec tx-data) opts deferred?)}))))

(defn plan-files
  "Read-only part of prepare-files. Returns the prospective :index, the old
   :head and a short-lived :stage! function. No payload, branch or transaction
   is written. Bytes are copied. Discard the plan to abandon it.

   Call (stage! conn) under the workspace owner's write guard, on the same
   checkpoint and workspace. It returns the same plan as prepare-files.
   Keep the guard through publication with prepared-commit-tx. A plan grants
   no authority and retains no GC root."
  [conn files opts]
  (file-plan conn files opts true))

(defn prepare-files
  "Write and stage `files`, a map from paths to their new bytes, nil to delete
   one, and prepare a commit of just these changes on the current branch. On the
   JVM this takes a single transaction, and none if nothing changes. Returns the
   plan for `prepared-commit-tx`, as `prepare-commit` does, of which this takes
   the options, and

     :basis             the id of the commit that `files` are meant for, nil for
                        an unborn branch. Another head is refused with
                        `::stale-basis`.
     :discard-changes?  for a repository whose working tree and index serve only
                        such commits: other changes in them, which an interrupted
                        one has left, are undone. Without it, changes to other
                        files stay in the working tree, and those in the index
                        are refused with `::staged-changes`.

   A file keeps its mode. The bytes replace local changes to the same file."
  [conn files opts]
  (platform-async
   (let [{:keys [stage!]} (await (file-plan conn files opts false))]
     (await (stage! conn)))))

(defn commit-files!
  "Commit `files`, a map from paths to their new bytes, nil to delete one. Takes
   the options of `prepare-files`. Returns the commit, or nil if nothing changes.
   To publish other data in the same transaction, use `prepare-files`."
  [conn files opts]
  (platform-async
   (let [{:keys [commit ref] :as plan} (await (prepare-files conn files opts))]
     (when commit
       (await (transact-data conn [[:db.fn/call prepared-commit-tx plan]]))
       (assoc commit :geschichte.ref/name ref)))))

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

(defn restore-paths!
  "Restore exact repository paths from the index, HEAD, or a logical commit.

   Options:
   - `:source` is `:index`, `:head`, a commit map, or commit UUID.
   - `:staged?` replaces index entries.
   - `:worktree?` replaces working-tree entries.

   Missing source entries remove the corresponding destination entry. Other
   paths, including untracked files, are preserved. Replacing the index entry of
   a path that a merge left open settles it; until then the index has no version
   of it to restore."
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
          _ (when (and worktree? (not staged?) (= :index source))
              (when-let [open (some (set paths) (keys (query/unmerged db)))]
                (throw (ex-info (str "path '" open "' is unmerged")
                                {:type ::unmerged-files :paths [open] :exit 1}))))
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
            paths))
          tx-data (cond-> tx-data staged? (into (resolved-tx db paths)))]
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
          cancel-merge (end-merge-tx @conn)
          tx-data (vec (concat [ref-tx] index-tx work-tx cancel-merge))]
      (when (#{:mixed :hard} mode)
        (await (ensure-tree-content! conn tree (fn [_ _] (:db view)))))
      (await (transact-data conn tx-data))
      (:geschichte.commit/id commit)))))

(defn- replace-tree-tx
  "Turn the entries `before` into `after`, touching only what differs."
  [db attribute entry-tx before after]
  (let [paths (filter #(not= (get before %) (get after %))
                      (set/union (set (keys before)) (set (keys after))))]
    (into (retract-paths-tx db attribute paths)
          (keep (fn [path] (when-let [entry (get after path)] (entry-tx path entry))))
          paths)))

;; ---------------------------------------------------------------------------
;; Local changes next to a merge or checkout

(defn- refuse-overwrite!
  "Throw what Git says if `action`, \"merge\" or \"checkout\", would overwrite
   these paths."
  [action {:keys [local untracked directories] :as paths}]
  (when (some seq (vals paths))
    (let [before-you (if (= "checkout" action) "switch branches." "merge.")
          listed (fn [before paths after]
                   (when (seq paths)
                     (str before (apply str (map #(str "\n\t" %) paths)) after)))]
      (throw (ex-info
              (str/join
               "\n"
               (keep identity
                     [(listed (str "Your local changes to the following files would be overwritten by " action ":")
                              local (str "\nPlease commit your changes or stash them before you " before-you))
                      (listed (str "The following untracked working tree files would be overwritten by " action ":")
                              untracked (str "\nPlease move or remove them before you " before-you))
                      (listed "Updating the following directories would lose untracked files in them:"
                              directories nil)]))
              (into {:type ::local-changes}
                    (map (fn [[kind paths]] [kind (vec paths)])) paths))))))

(defn- carry-local-changes
  "The `:index` and `:work` files after going from the tree `head` to `target`.
   As in Git, only the paths that differ between the two are written, and local
   changes to all others stay. A path that is written must have no local
   changes, except that the index may have the target's version already and
   that the file may be missing from the worktree."
  [action head target index work]
  (let [touched (changed-paths head target)
        written (clojure.core/remove #(and (contains? target %) (= (get index %) (get target %))) touched)
        local? (fn [path]
                 (let [staged (get index path)
                       file (get work path)]
                   (or (and (not= staged (get head path))
                            (or staged (contains? target path)))
                       (and staged file (not= staged file)))))
        {local true unchanged false} (group-by (comp boolean local?) written)
        untracked (filter #(and (contains? work %) (not (contains? index %))) unchanged)
        replace-paths (fn [files paths]
                        (merge (apply dissoc files paths) (select-keys target paths)))
        index-after (replace-paths index touched)
        work-after (replace-paths work written)
        written? (set written)
        ;; What the target has is consistent, so one of the two is a local file.
        in-the-way (distinct (mapcat (comp path-tree/prefix-conflicts keys)
                                     [index-after work-after]))
        {directories true files false} (group-by (comp boolean written? first) in-the-way)
        files (group-by #(contains? index %) (map first files))]
    (refuse-overwrite! action
                       {:local (sort (distinct (concat local (get files true))))
                        :untracked (sort (distinct (concat untracked (get files false))))
                        :directories (sort (distinct (map first directories)))})
    {:index index-after :work work-after}))

#?(:clj
   (defn- work-item [[path {:keys [mode] ::keys [read-content] :as entry}]]
     (let [{:keys [bytes git] ::keys [stored]} (if read-content (read-content) entry)
           path (normalize-path path)
           size (long (if stored (:geschichte.content/size stored) (bytes/length bytes)))
           mode (long (or mode default-mode))]
       {:value bytes
        :id (:geschichte.content/id stored)
        :base-id nil
        :git git
        :tx-fn (fn [id] [[:db.fn/call write-work-tx path id size mode]])})))

(defn- write-files!
  "Write `[path entry]` pairs to the worktree in bounded batches. A Git checkout
  supplies ::read-content to load :bytes and :git only as each item is consumed, or
  as ::stored the id and size of content that `conn` has already."
  [conn files]
  (platform-async
   #?(:clj
      (doseq [batch (partition-all 256 files)]
        ;; Reduce inside the transaction builder. Neither a realized sequence
        ;; nor the transaction functions should retain the decoded blobs.
        (content/transact-content-batch! conn (eduction (map work-item) batch)))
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

(defn checkout!
  "Switch to the branch `name` and update the index and the worktree as Git
   does: local changes, staged or not, and untracked files stay. If the switch
   would overwrite one of them, this throws `::local-changes` with the paths in
   `:local`, `:untracked` and `:directories` and changes nothing.

   While a merge is pending it is refused, as `git switch` does. `:force?`
   discards the merge and all changes to tracked files."
  ([conn name] (checkout! conn name {}))
  ([conn name {:keys [force?]}]
   (platform-async
    (let [name (if (str/starts-with? name "refs/")
                 name
                 (str "refs/heads/" name))
          ref (or (ref-entity @conn name)
                  (throw (ex-info "Unknown ref" {:ref name})))
          open (keys (query/unmerged @conn))
          _ (when (and (not force?) (seq open))
              (throw (ex-info "you need to resolve your current index first"
                              {:type ::unmerged-files :paths (vec (sort open))})))
          _ (when (and (not force?) (merge-parent conn))
              (throw (ex-info "cannot switch branch while merging" {:type ::pending-merge})))
          view (await (source-view conn (or (:geschichte.ref/target ref) :empty)))
          tree (:tree view)
          head (when-not force? (await (head-map conn)))
          db @conn
          index (stage-map db)
          work (query/worktree db)
          after (if force?
                  {:index tree
                   :work (merge (apply dissoc work (concat (keys (query/stage db)) (keys tree))) tree)}
                  (carry-local-changes "checkout" head tree index work))]
      (validate-worktree! db (:work after))
      (await (ensure-tree-content! conn tree (fn [_ _] (:db view))))
      (await
       (transact-data
        conn
        (-> [{:geschichte.repo/id (:geschichte.repo/id (query/repository db))
              :geschichte.repo/head name}]
            (into (replace-tree-tx db :geschichte.stage/path stage-entry-tx index (:index after)))
            (into (replace-tree-tx db :geschichte.work/path work-entry-tx work (:work after)))
            (into (end-merge-tx db)))))
      name))))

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

(def ^:private commit-pattern
  [:geschichte.commit/id :geschichte.commit/snapshot
   :geschichte.commit/message :geschichte.commit/author
   :geschichte.commit/time :geschichte.commit/git-oid
   {:geschichte.commit/parents
    [:geschichte.commit/id :geschichte.commit/snapshot]}])

(defn ^:no-doc commit-reader
  "A function from a commit id to the commit, which reads one database value for
  all commits. Of imported commits only the newest are recorded at first; the
  rest are recorded when a walk gets to them."
  [conn]
  (let [state (volatile! nil)
        use! (fn [db]
               (vreset! state [db (query/with-commit-identity db commit-pattern)]))
        read-commit (fn [id]
                      (let [[db pattern] @state]
                        (query/ordered-parents
                         (d/pull db pattern [:geschichte.commit/id id]))))]
    (use! @conn)
    (fn [id]
      (let [{:geschichte.commit/keys [git-oid message] :as commit} (read-commit id)]
        #?(:clj (if (and git-oid (nil? message) (connection? conn)
                         ((requiring-resolve 'geschichte.git.checkout/record-older!) conn git-oid))
                  (do (use! @conn) (read-commit id))
                  commit)
           :cljs commit)))))

(defn commit-date
  "When a commit was made. An imported commit may have been written earlier, at
  its `:geschichte.commit/time`."
  [commit]
  (or (:geschichte.commit/committer-time commit) (:geschichte.commit/time commit)))

(defn walk
  "The commits that can be reached from `:starts`, as a lazy sequence in the
  order of `git log`: always the newest of those whose child was listed before.

  `:exclude` holds the ids of commits to leave out; it must have all ancestors of
  those it has. `:follow` is a function from a commit to those of its
  `:geschichte.commit/parents` to go on with; all of them by default."
  [conn {:keys [starts exclude follow] :or {exclude #{} follow :geschichte.commit/parents}}]
  (let [read-commit (commit-reader conn)
        add (fn [state commits]
              (reduce (fn [{:keys [seen] :as state} {:geschichte.commit/keys [id]}]
                        (if (or (seen id) (contains? exclude id))
                          state
                          (let [commit (read-commit id)]
                            (-> state
                                (update :seen conj id)
                                ;; Of the same time, the one found first.
                                (update :queue assoc [(- (if-let [date (commit-date commit)]
                                                           (inst-ms date)
                                                           0))
                                                      (count seen)]
                                        commit)))))
                      state commits))
        step (fn step [{:keys [queue] :as state}]
               (when-let [[place commit] (first queue)]
                 (cons commit
                       (lazy-seq
                        (step (add (update state :queue dissoc place) (follow commit)))))))]
    (lazy-seq (step (add {:seen #{} :queue (sorted-map)} starts)))))

(defn log
  "Return commits reachable from `:start` (or current HEAD), or from all of
  `:starts`, in the order of `walk`. At most `:limit`, which is 100 unless given."
  ([conn] (log conn {}))
  ([conn {:keys [limit start starts exclude] :or {limit 100 exclude #{}}}]
   (let [starts (or (seq starts)
                    (when-let [start (or start (head-commit conn))] [start]))]
     (vec (take limit (walk conn {:starts starts :exclude exclude}))))))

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

(def ^:private max-merge-bytes (* 1 1024 1024))

(defn- file-type [mode] (bit-and mode 61440))
(def ^:private regular-file 32768)

(defn- merged-mode
  "The mode of a file changed on both sides, or nil if they disagree."
  [base ours theirs]
  (when (= (file-type ours) (file-type theirs))
    (cond
      (or (= ours theirs) (= theirs base)) ours
      (= ours base) theirs)))

(defn- utf8-text
  "The text in `value`, or nil if it is not UTF-8, contains a NUL, or is a pointer of
  Git LFS, which stands for a file that has no lines."
  [value]
  (let [text (try (bytes/decode-utf8-strict value)
                  (catch #?(:clj Exception :cljs :default) _ nil))]
    (when-not (or (nil? text) (str/includes? text "\u0000") (lfs/parse-pointer text))
      text)))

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
  sides that are different kinds of file (one that became a symlink is not a text
  change) or were both given another mode. If only one side changed the mode, or
  only one the content, that change is taken.

  Optional :read-dbs supplies [base ours theirs] immutable content views; :read-db
  supplies one shared view. Readers use these views even without a budget.

  In ClojureScript the fn returns a partial-cps computation, which `plan-trees`
  cannot wait for; see there."
  ([conn] (content-merger conn nil))
  ([conn {:keys [max-bytes merge-budget read-db read-dbs] :or {max-bytes max-merge-bytes}}]
   (when (and (some? read-dbs) (not (and (vector? read-dbs) (= 3 (count read-dbs)) (every? some? read-dbs))))
     (throw (ex-info "Content merge requires three immutable source views" {})))
   (fn [_path base ours theirs]
     (platform-async
      (let [entries [base ours theirs]
            mode (apply merged-mode (map :mode entries))]
        (cond
          (nil? mode) nil
          (= (:content base) (:content ours)) (assoc theirs :mode mode)
          (contains? #{(:content base) (:content ours)} (:content theirs)) (assoc ours :mode mode)

          (every? #(and (= regular-file (file-type (:mode %)))
                        (<= (or (:size %) 0) max-bytes)) entries)
          (let [texts (volatile! [])]
            (doseq [[{:keys [content]} source] (map vector entries (or read-dbs (repeat read-db)))]
              (let [value (try
                            (await (content/read-by-id (if source (atom source) conn) content
                                                       (when merge-budget {:merge-budget merge-budget :read-db source})))
                            (catch #?(:clj Exception :cljs :default) error
                              (if (budget/failure? error) (throw error) nil)))]
                (vswap! texts conj (when value (utf8-text value)))))
            (when (every? some? @texts)
              (let [[b o t] @texts
                    {:keys [clean? text]} (text/merge-text b o t {:merge-budget merge-budget})]
                (when clean?
                  (let [value (bytes/utf8 text)
                        ;; store the merged bytes and take their id; no metadata
                        ;; to transact, the tree entry below IS the reference
                        _ (budget/check! merge-budget)
                        id (await (content/transact-content! conn value nil (constantly [])))
                        _ (budget/check! merge-budget)]
                    {:content id
                     ;; LONG, explicitly. `:geschichte.work/size` is
                     ;; `:db.type/long` and datahike checks the class, so an
                     ;; Integer here transacts fine into a plan and then throws
                     ;; the moment that plan is APPLIED — which is why the
                     ;; planning tests did not catch it and the adapter's
                     ;; merge test did.
                     :size (long (bytes/length value))
                     :mode mode})))))))))))

(defn- merge-text
  "The content of `entry` as text, or nil if it is binary or too large."
  [conn {:keys [content size mode]}]
  (platform-async
   (when (and (= regular-file (file-type mode)) (<= size max-merge-bytes))
     (utf8-text (await (content/read-by-id conn content))))))

(defn- marked-entry
  "The file with conflict markers for a path both sides have, as
   `{:entry … :conflicts n}`, or nil if its content cannot be marked."
  [conn {:keys [base ours theirs]} labels]
  (platform-async
   (let [base-text (if base (await (merge-text conn base)) "")
         ours-text (await (merge-text conn ours))
         theirs-text (await (merge-text conn theirs))]
     (when (and base-text ours-text theirs-text)
       (let [{:keys [text conflicts]} (text/conflict-text base-text ours-text theirs-text labels)
             value (bytes/utf8 text)
             id (await (content/transact-content! conn value nil (constantly [])))]
         {:conflicts conflicts
          :entry {:content id
                  :size (long (bytes/length value))
                  :mode (:mode ours)}})))))

(defn- settle-conflict
  "What to put into the worktree for a path the plan could not merge:
   `{:entry :sides :conflict}`, or only `:entry` if it is settled after all."
  [conn {:keys [kind] :as conflict} labels]
  (platform-async
   (let [{:keys [base ours theirs] :as sides}
         (into {} (filter #(map? (val %))) (select-keys conflict [:base :ours :theirs]))]
     (cond
       ;; Each side alone is fine here, only their paths exclude each other.
       (= :file-directory kind) {:entry (if (= ours base) theirs ours)}

       (not (and ours theirs))
       {:entry (or ours theirs) :sides sides :conflict :modify-delete}

       (not= (file-type (:mode ours)) (file-type (:mode theirs)))
       {:entry ours :sides sides :conflict :distinct-types}

       :else
       (let [marked (await (marked-entry conn sides labels))
             mode (merged-mode (:mode base) (:mode ours) (:mode theirs))]
         (if (and base mode (= 0 (:conflicts marked)))
           {:entry (assoc (:entry marked) :mode mode)}
           (cond-> {:entry (assoc (or (:entry marked) ours) :mode (or mode (:mode ours)))
                    :sides sides
                    :conflict (if base :content :add-add)}
             (nil? marked) (assoc :unmarked (if (some #(> (:size %) max-merge-bytes) (vals sides))
                                              :large :binary)))))))))

(defn- free-path [taken? path label]
  (let [path (str path "~" (str/replace label "/" "_"))]
    (first (clojure.core/remove taken? (cons path (map #(str path "_" %) (range)))))))

(defn- move-aside
  "A file cannot stay where the other side has a directory. As in Git it moves
   to `path~label` and is left open."
  [files trees labels]
  (let [taken? (into (set (keys files)) (mapcat keys) (vals trees))]
    (reduce (fn [files path]
              (let [{:keys [entry sides] :as file} (get files path)
                    side (if (get-in trees [:ours path]) :ours :theirs)]
                (-> files
                    (dissoc path)
                    (assoc (free-path taken? path (get labels side))
                           (assoc file
                                  :sides (or sides {side entry})
                                  :moved {:from path :side side})))))
            files
            (distinct (map first (path-tree/prefix-conflicts (keys files)))))))

(defn fast-forward!
  "Move the current ref to `commit`, a descendant of HEAD, and update the index
   and the worktree as `git merge --ff-only` does: local changes, staged or not,
   and untracked files stay. If the update would overwrite one of them, this
   throws `::local-changes` with the paths in `:local`, `:untracked` and
   `:directories` and changes nothing.

   The caller has to know that `commit` descends from HEAD, for example because
   the `:kind` of a merge plan is `:fast-forward`."
  [conn commit]
  (platform-async
   (let [commit (if (map? commit) commit (commit-by-id conn commit))
         _ (when-not (:geschichte.commit/id commit)
             (throw (ex-info "Unknown commit" {:commit commit})))
         _ (when (merge-parent conn)
             (throw (ex-info "Another merge is pending" {:type ::pending-merge})))
         view (await (source-view conn commit))
         head (await (head-map conn))
         db @conn
         index (stage-map db)
         work (query/worktree db)
         after (carry-local-changes "merge" head (:tree view) index work)]
     (validate-worktree! db (:work after))
     (await (ensure-tree-content! conn (:tree view) (fn [_ _] (:db view))))
     (await
      (transact-data
       conn
       (-> [{:geschichte.ref/name (current-ref conn)
             :geschichte.ref/target [:geschichte.commit/id (:geschichte.commit/id commit)]}]
           (into (replace-tree-tx db :geschichte.stage/path stage-entry-tx index (:index after)))
           (into (replace-tree-tx db :geschichte.work/path work-entry-tx work (:work after))))))
     (:geschichte.commit/id commit))))

(defn- unmerged-tx [path sides]
  (into {:geschichte.unmerged/path path}
        (map (fn [[side {:keys [content size mode]}]]
               [(keyword "geschichte.unmerged" (name side))
                {:geschichte.stage/content [:geschichte.content/id content]
                 :geschichte.stage/size size
                 :geschichte.stage/mode mode}]))
        sides))

(defn prepare-merge!
  "Install a merge plan in the worktree and index and remember its second
   logical parent. `commit!` concludes the merge, `abort-merge!` undoes it.

   As in Git, nothing may be staged, and files the merge writes must have no
   local changes and not be untracked. Otherwise this throws `::local-changes`
   with the paths in `:local`, `:untracked` and `:directories` and prepares
   nothing. Unstaged changes to other files and other untracked files stay.

   Options:
   - `:message` is the commit message `commit!` will use by default.
   - `:keep-conflicts?` also accepts a plan with conflicts, which is otherwise
     refused. As in Git, what could be merged is staged. A text changed
     differently on both sides gets conflict markers; of other files the
     worktree keeps our version, or the one that still exists. These paths are
     left open: edit them and `stage!` them, see `unmerged`.
   - `:labels` name the sides in conflict markers; `:ours` is \"HEAD\" and
     `:theirs` the commit ID by default.

   Returns the plan with `:prepared?` and, if paths were left open, `:open`, a
   vector with a map for each of them:
   - `:path`, and `:sides` with its `:base`, `:ours` and `:theirs` entries;
   - `:conflict`, one of `:content`, `:add-add`, `:modify-delete`,
     `:distinct-types`, or absent if only the path was in the way;
   - `:unmarked` with `:binary` or `:large` if it could not get markers;
   - `:moved {:from path :side side}` if it had to make way for a directory."
  ([conn plan] (prepare-merge! conn plan nil))
  ([conn {:keys [base ours theirs tree conflicts clean?] :as plan}
    {:keys [message keep-conflicts? labels]}]
   (platform-async
    (when-not (or clean? keep-conflicts?)
      (throw (ex-info "Cannot apply a merge plan with unresolved conflicts"
                      {:conflicts conflicts})))
    (when clean? (validate-worktree! @conn tree))
    (when-not (= ours (some-> (head-commit conn) :geschichte.commit/id))
      (throw (ex-info "Merge plan is stale: HEAD has moved"
                      {:planned ours
                       :head (some-> (head-commit conn)
                                     :geschichte.commit/id)})))
    (when (merge-parent conn)
      (throw (ex-info "Another merge is pending" {:type ::pending-merge})))
    (refuse-overwrite! "merge" {:local (changed-paths (await (head-map conn)) (stage-map @conn))})
    (let [labels (merge {:ours "HEAD" :theirs (str theirs)} labels)
          files (volatile! (into {} (map (fn [[path entry]] [path {:entry entry}])) tree))]
      (when-not clean?
        (let [base-view (await (source-view conn base))
              ours-view (await (source-view conn ours))
              theirs-view (await (source-view conn theirs))
              views {:base base-view :ours ours-view :theirs theirs-view}]
          ;; Only the plan of a clean merge comes with its content.
          (await (ensure-tree-content!
                  conn tree
                  (fn [path {:keys [content]}]
                    (some (fn [view] (when (= content (get-in view [:tree path :content])) (:db view)))
                          (vals views)))))
          (doseq [side [:base :ours :theirs]]
            (await (ensure-tree-content!
                    conn
                    (into {} (keep (fn [[path conflict]]
                                     (when (map? (get conflict side)) [path (get conflict side)])))
                          conflicts)
                    (fn [_ _] (get-in views [side :db])))))
          (doseq [[path conflict] conflicts]
            (let [settled (await (settle-conflict conn conflict labels))]
              (vswap! files assoc path settled)))
          (vswap! files move-aside (update-vals views :tree) labels)))
      (let [db @conn
            files @files
            staged (stage-map db)
            {:keys [work]} (carry-local-changes
                            "merge" staged
                            (into {} (map (fn [[path file]] [path (:entry file)])) files)
                            staged (query/worktree db))
            open (into (sorted-map) (filter #(:sides (val %))) files)
            ;; Until it is settled, the index has our version of an open path.
            index (into {} (keep (fn [[path {:keys [entry sides moved]}]]
                                   (cond (nil? sides) [path entry]
                                         (and (:ours sides) (not moved)) [path (:ours sides)])))
                        files)
            _ (validate-worktree! db work)
            _ (path-tree/assert-valid! index)
            tx-data
            (-> (schema/missing-pending-merge (schema/installed db))
                (into (replace-tree-tx db :geschichte.work/path work-entry-tx (query/worktree db) work))
                (into (replace-tree-tx db :geschichte.stage/path stage-entry-tx staged index))
                (into (map (fn [[path {:keys [sides]}]] (unmerged-tx path sides))) open)
                (conj (cond-> {:geschichte.repo/id (:geschichte.repo/id (query/repository db))
                               :geschichte.repo/merge-parent [:geschichte.commit/id theirs]}
                        message (assoc :geschichte.repo/merge-message message))))]
        (await (transact-data conn tx-data))
        (cond-> (assoc plan :prepared? true)
          (seq open) (assoc :open (mapv (fn [[path file]] (assoc (dissoc file :entry) :path path))
                                        open))))))))

(defn checkout-side!
  "Put the version of `side`, `:base`, `:ours` or `:theirs`, of open paths into
   the worktree. They stay open until they are staged, see `unmerged`."
  [conn paths side]
  (platform-async
   (let [paths (mapv normalize-path paths)
         db @conn
         open (query/unmerged db)
         work (query/worktree db)
         entries (into {} (map (fn [path]
                                 [path (or (get-in open [path side])
                                           (throw (ex-info "Path has no such version"
                                                           {:path path :side side})))]))
                       paths)
         tx-data (replace-tree-tx db :geschichte.work/path work-entry-tx work (merge work entries))]
     (validate-worktree! db (merge work entries))
     (when (seq tx-data) (await (transact-data conn tx-data)))
     paths)))

(defn abort-merge!
  "Undo the pending merge and go back to HEAD, as `git merge --abort`. Files the
   merge did not touch keep changes made since; a staged file that was edited
   again is refused, because its content is nowhere else."
  [conn]
  (platform-async
   (when-not (merge-parent conn)
     (throw (ex-info "There is no merge to abort" {:type ::no-pending-merge})))
   (let [view (await (source-view conn :head))
         db @conn
         head (:tree view)
         index (stage-map db)
         work (query/worktree db)
         open (set (keys (query/unmerged db)))
         staged (changed-paths head index)
         _ (when-let [edited (seq (filter #(and (not (open %)) (not= (get index %) (get work %)))
                                          staged))]
             (throw (ex-info (str "Entry '" (first edited) "' not uptodate. Cannot merge.")
                             {:type ::edited-since-merge :paths (vec edited)})))
         restore (fn [entries]
                   (let [paths (into open staged)]
                     (merge (apply dissoc entries paths) (select-keys head paths))))
         work-after (restore work)]
     (validate-worktree! db work-after)
     (await (ensure-tree-content! conn (select-keys head (into open staged)) (fn [_ _] (:db view))))
     (await
      (transact-data
       conn
       (-> (replace-tree-tx db :geschichte.work/path work-entry-tx work work-after)
           (into (replace-tree-tx db :geschichte.stage/path stage-entry-tx index (restore index)))
           (into (end-merge-tx db)))))
     (:geschichte.commit/id (head-commit conn)))))
