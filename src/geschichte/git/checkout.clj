(ns geschichte.git.checkout
  "Lazy materialization of imported Git commits into Geschichte snapshots."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.git.budget :as budget]
            [geschichte.git.object :as object]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema]
            [geschichte.workspace :as workspace])
  (:import [java.util Arrays Date UUID]))

(defn- stored-metadata [object-store oid expected-type opts]
  (let [metadata (or (store/read-object object-store oid opts)
                     (throw (ex-info "Missing imported Git object" {:oid oid})))
        type (:geschichte.git.object/type metadata)]
    (when-not (= expected-type type)
      (throw (ex-info "Unexpected imported Git object type"
                      {:oid oid :expected expected-type :actual type})))
    metadata))

(defn- stored-object [object-store oid expected-type opts]
  (:payload (stored-metadata object-store oid expected-type opts)))

(defn- mode-long [mode]
  (Long/parseLong mode 8))

(defn- validate-entry-name! [prefix {:keys [name name-bytes oid]}]
  (let [data {:type ::unsupported-entry-name :prefix prefix :name name :oid oid}]
    (when (contains? #{"." ".." ".git" ".geschichte"} (str/lower-case name))
      (throw (ex-info "Git tree contains a reserved administrative path"
                      (assoc data :reason :administrative))))
    (when (or (str/blank? name) (str/includes? name "/")
              (str/includes? name "\\") (str/includes? name "\u0000"))
      (throw (ex-info "Git tree entry name cannot be represented faithfully"
                      (assoc data :reason :unsupported-component))))
    (when-not (Arrays/equals ^bytes name-bytes ^bytes (object/utf8 name))
      (throw (ex-info "Git tree entry name is not lossless UTF-8"
                      (assoc data :reason :non-utf8))))))

(declare tree-files)

(defn- entry-files [object-store prefix {:keys [mode name oid] :as entry} object-format opts depth]
  (budget/charge! (:import-budget opts) :tree-entries 1)
  (let [_ (validate-entry-name! prefix entry)
        path (if (str/blank? prefix) name (str prefix "/" name))]
    (case mode
      ("40000" "040000") (tree-files object-store path oid object-format opts (inc depth))
      "160000" (throw (ex-info "Gitlinks require submodule policy" {:path path :oid oid}))
      (do
        (budget/charge! (:import-budget opts) :checkout-files 1)
        ;; Sequence traversal and batching can realize many entries ahead of
        ;; the writer. Keep just a reader per path, never a memoized payload.
        [[path {:mode (mode-long mode)
                ::repo/read-content
                (fn []
                  ;; What the repository has in chunks already is not read again.
                  (let [{:geschichte.git.object/keys [content size]} (some-> (::destination opts) deref (store/content-object oid))]
                    (if content
                      (do (budget/bound! (:import-budget opts) :object-bytes size)
                          (budget/charge! (:import-budget opts) :checkout-bytes size)
                          {::repo/stored #:geschichte.content{:id content :size size}})
                      (let [{bytes :payload pack :geschichte.git.object/pack}
                            (stored-metadata object-store oid :blob opts)]
                        (budget/charge! (:import-budget opts) :checkout-bytes (alength ^bytes bytes))
                        (cond-> {:bytes bytes}
                          (not (:copy-contents? opts))
                          (assoc :git {:oid oid :pack (:geschichte.git.pack/id pack)}))))))}]]))))

(defn- tree-files
  ([object-store tree-oid object-format opts]
   (tree-files object-store "" tree-oid object-format opts 0))
  ([object-store prefix tree-oid object-format opts depth]
   (budget/bound! (:import-budget opts) :tree-depth depth)
   (mapcat
    #(entry-files object-store prefix % object-format opts depth)
    (object/parse-tree object-format
                       (stored-object object-store tree-oid :tree opts)))))

(defn- changed-files
  "What turns the tree `old` into the tree `new`: `{:removed path}` for files
  and `{:added entry :prefix directory}` for tree entries, whose contents are
  not read yet."
  [object-store prefix old new object-format opts]
  (letfn [(entries [oid]
            (into {} (map (juxt :name identity))
                  (object/parse-tree object-format (stored-object object-store oid :tree opts))))
          (path-of [name] (if (str/blank? prefix) name (str prefix "/" name)))
          (directory? [entry] (contains? #{"40000" "040000"} (:mode entry)))
          (removed [entry path]
            (if (directory? entry)
              (mapcat #(removed % (str path "/" (:name %))) (vals (entries (:oid entry))))
              [{:removed path}]))]
    (let [before (entries old)
          after (entries new)]
      (mapcat
       (fn [name]
         (let [old (get before name) new (get after name)]
           (cond
             (= (select-keys old [:mode :oid]) (select-keys new [:mode :oid])) nil
             (and (directory? old) (directory? new))
             (do (validate-entry-name! prefix new)
                 (changed-files object-store (path-of name) (:oid old) (:oid new) object-format opts))
             :else
             (concat (when (and old (or (nil? new) (directory? old) (directory? new)))
                       (removed old (path-of name)))
                     (when new [{:added new :prefix prefix}])))))
       (sort (into (set (keys before)) (keys after)))))))

(defn- update-from-head!
  "Bring the files of `conn` from its current commit to the tree `tree-oid`,
  or return nil when that commit has no Git form to compare with."
  [conn object-store tree-oid object-format opts]
  (let [{:geschichte.commit/keys [id git-oid snapshot]}
        (some->> (repo/head-commit conn) :geschichte.commit/id (repo/commit-by-id conn))]
    (when (and git-oid snapshot (store/object object-store git-oid))
      (let [status (repo/status conn)]
        (when (or (seq (:staged status)) (seq (:unstaged status)))
          (repo/reset! conn id {:mode :hard})))
      (let [old (:tree (object/parse-commit (stored-object object-store git-oid :commit opts)))
            changes (changed-files object-store "" old tree-oid object-format opts)]
        (repo/update-files! conn (into [] (keep :removed) changes)
                            ;; Contents are read while they are written.
                            (->> changes
                                 (filter :added)
                                 (mapcat (fn [{:keys [added prefix]}]
                                           (entry-files object-store prefix added
                                                        object-format opts 0)))))))))

(defn- logical-ids [conn oids]
  ;; Resolve only the admitted graph against one captured catalog. Authored
  ;; UUIDs take precedence over deterministic import identities.
  (let [db @conn]
    (into {}
          (map (fn [oid]
                 [oid (or (d/q '[:find ?id . :in $ ?oid
                                 :where [?e :geschichte.commit/git-oid ?oid]
                                 [?e :geschichte.commit/id ?id]] db oid)
                          (UUID/nameUUIDFromBytes
                           (.getBytes (str "geschichte:git:sha1:" oid) "UTF-8")))]))
          oids)))

(defn- identity-and-time [person]
  (if-let [[_ identity seconds]
           (and person (re-matches #"(?s)(.*) ([0-9]+) [+-][0-9]{4}" person))]
    {:identity identity :time (Date. (* 1000 (Long/parseLong seconds)))}
    {:identity (or person "unknown") :time (Date. 0)}))

(defn- known-commit
  "Id of the commit already recorded for `oid`, unless only its existence is."
  [db oid]
  (when-let [eid (:e (first (d/datoms db :avet :geschichte.commit/git-oid oid)))]
    (when (seq (d/datoms db :eavt eid :geschichte.commit/message))
      (:v (first (d/datoms db :eavt eid :geschichte.commit/id))))))

(defn- commit-graph
  "Commits below `roots` that are not recorded yet, and the roots themselves."
  [db object-store roots limit opts]
  (loop [pending (into clojure.lang.PersistentQueue/EMPTY roots) seen #{} commits {} frontier #{}]
    (budget/check! (:import-budget opts))
    (if-let [oid (peek pending)]
      (do
        (budget/charge! (:import-budget opts) :commit-visits 1)
        (cond
          (or (seen oid) (and (not (contains? roots oid)) (known-commit db oid)))
          (recur (pop pending) (conj seen oid) commits frontier)

          (>= (count commits) limit)
          (recur (pop pending) (conj seen oid) commits (conj frontier oid))

          :else
          (let [parsed (object/parse-commit
                        (stored-object object-store oid :commit opts))]
            (recur (into (pop pending) (:parents parsed))
                   (conj seen oid)
                   (assoc commits oid parsed)
                   frontier))))
      {:commits commits :frontier frontier})))

(defn- history
  "What to transact to record the commits `oids` and those below them, without
  their files, as `:tx`; and the logical `:ids` of `oids`."
  [conn object-store oids limit opts]
  (let [oids (set oids)
        {:keys [commits frontier]} (commit-graph @conn object-store oids (max limit (count oids)) opts)
        id-by-oid (logical-ids conn (into (into (set (keys commits)) frontier)
                                          (mapcat :parents) (vals commits)))
        ;; What is recorded about a commit made here is more exact.
        new-commits (into {} (remove (fn [[oid _]] (and (oids oid) (known-commit @conn oid)))) commits)]
    {:ids (select-keys id-by-oid oids)
     :commits commits
     :frontier frontier
     :tx
     (into
      (mapv (fn [commit-oid]
              {:geschichte.commit/id (get id-by-oid commit-oid)
               :geschichte.commit/git-oid commit-oid})
            frontier)
      (map
       (fn [[commit-oid {:keys [author committer message parents]}]]
         (let [{:keys [identity time]} (identity-and-time author)
               {committer :identity committed :time} (when committer (identity-and-time committer))]
           (cond-> {:geschichte.commit/id (get id-by-oid commit-oid)
                    :geschichte.commit/git-oid commit-oid
                    ;; Git conventionally stores one framing newline at the
                    ;; end of a commit message. The exact payload remains in
                    ;; the Git object store; logical history keeps the message
                    ;; value used by Geschichte's own commits and formatters.
                    :geschichte.commit/message (str/replace message #"\n$" "")
                    :geschichte.commit/author identity
                    :geschichte.commit/time time}
             (and committer (not= committer identity))
             (assoc :geschichte.commit/committer committer)
             (and committed (not= committed time))
             (assoc :geschichte.commit/committer-time committed)
             (seq parents)
             (assoc :geschichte.commit/parents
                    (mapv (fn [parent]
                            {:geschichte.commit/id (get id-by-oid parent)})
                          parents))
             (next parents)
             (assoc :geschichte.commit/first-parent
                    {:geschichte.commit/id (get id-by-oid (first parents))})))))
      new-commits)}))

(def ^:private default-history-limit 2048)

(defn materialize!
  "Materialize one imported Git commit and switch a Geschichte logical ref to it.
  Ancestors become lightweight commit metadata; their files are loaded when
  they are first read, see `load-files!`.

  Files stay in the Git pack they came in, except for large ones. ClojureScript
  can't read packs: use `:copy-contents? true` for files it will read.

  With `:from-head? true`, for private workspaces, only the files that differ
  from the current commit are written. Uncommitted changes to tracked files are
  discarded and untracked files kept."
  ([conn oid] (materialize! conn oid nil))
  ([conn oid {:keys [ref force? from-head? object-format object-store
                     history-materialization-limit]
              :or {ref "refs/heads/imported" object-format :sha1
                   history-materialization-limit default-history-limit}
              :as opts}]
   (store/with-store
     (or object-store conn)
     (fn [object-store]
       (let [opts (assoc opts ::destination conn)
             {:keys [ids commits frontier tx]}
             (history conn object-store [oid] history-materialization-limit opts)
             id (ids oid)
             selected (commits oid)
             file-count (volatile! 0)
             files (map (fn [entry] (vswap! file-count inc) entry)
                        (tree-files object-store (:tree selected) object-format opts))
             snapshot (or (when from-head?
                            (update-from-head! conn object-store (:tree selected) object-format opts))
                          (repo/materialize-bytes! conn files {:force? force?}))
             repo-id (d/q '[:find ?id . :where [_ :geschichte.repo/id ?id]] @conn)]
         ;; Nested unique-identity maps upsert parent entities inside this same
         ;; transaction. Unlike lookup refs, they do not require an intermediate DB
         ;; state where identities exist but the graph/ref publication is incomplete.
         (budget/check! (:import-budget opts))
         (d/transact conn
                     (into (into (schema/missing-commit-identity (schema/installed @conn)) tx)
                           [{:geschichte.commit/id id
                             :geschichte.commit/snapshot snapshot}
                            {:geschichte.ref/name ref
                             :geschichte.ref/target {:geschichte.commit/id id}}
                            {:geschichte.repo/id repo-id
                             :geschichte.repo/head ref}]))
         {:commit id :git-oid oid :ref ref :files @file-count
          :imported-commits (count commits)
          :history-truncated? (boolean (seq frontier))
          :history-frontier-count (count frontier)})))))

(defn with-workspace!
  "Call `f` with a connection to a temporary workspace forked from `conn`."
  [conn f]
  (let [name (str "temporary-" (random-uuid))]
    (workspace/fork! conn name)
    (try
      (let [child (d/connect (assoc (:config @conn) :branch (workspace/branch-key name)))]
        (try (f child) (finally (d/release child))))
      (finally (workspace/remove! conn name)))))

(defn record-history!
  "Make the stored Git commit `oid` and its ancestors known as Geschichte
  commits, without their files and without a ref. Returns the commit's id."
  ([conn oid] (record-history! conn oid nil))
  ([conn oid {:keys [object-store history-materialization-limit]
              :or {history-materialization-limit default-history-limit} :as opts}]
   (or (known-commit @conn oid)
       (store/with-store
         (or object-store conn)
         (fn [object-store]
           (let [{:keys [ids tx]} (history conn object-store [oid] history-materialization-limit opts)]
             (d/transact conn (into (schema/missing-commit-identity (schema/installed @conn)) tx))
             (ids oid)))))))

(defn record-older!
  "Record the commit `oid`, of which only the existence is known, and those below
  it. Returns its id, or nil if the Git commit is not stored here."
  [conn oid]
  (store/with-store
    conn
    (fn [object-store]
      (when (store/object object-store oid)
        (record-history! conn oid {:object-store object-store})))))

(defn history-tx
  "What `record-history!` would transact for the stored Git commits `oids`, as
  `:tx`, and their Geschichte commit `:ids` by OID."
  [conn object-store oids]
  (let [{:keys [ids tx]} (history conn object-store oids default-history-limit nil)]
    {:ids ids :tx (into (schema/missing-commit-identity (schema/installed @conn)) tx)}))

(defn load-files!
  "Make the files of the imported commit `id` available, if they are not yet.
  Its snapshot is prepared in a temporary workspace; refs, index and worktree
  of `conn` stay as they are. Returns the commit.

  Readers of a commit do this by themselves when they are given a connection.
  Call it to pass options such as an `:import-budget` or an open
  `:object-store`."
  ([conn id] (load-files! conn id nil))
  ([conn id opts]
   (let [{:geschichte.commit/keys [snapshot git-oid] :as commit} (repo/commit-by-id conn id)]
     (cond
       snapshot commit
       (nil? git-oid) (throw (ex-info "Unknown Geschichte commit" {:commit id}))
       :else
       (do
         (with-workspace!
           conn
           (fn [child]
             (materialize! child git-oid
                           (assoc opts :ref "refs/geschichte/files"
                                  :force? true :from-head? true))
             ;; As in `workspace/publish!`, ancestry keeps the snapshot.
             (d/merge-db conn #{(d/commit-id @child)}
                         [{:geschichte.commit/id id
                           :geschichte.commit/snapshot
                           (:geschichte.commit/snapshot (repo/commit-by-id child id))}])))
         (repo/commit-by-id conn id))))))
