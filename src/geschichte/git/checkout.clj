(ns geschichte.git.checkout
  "Lazy materialization of imported Git commits into Geschichte snapshots."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.git.budget :as budget]
            [geschichte.git.object :as object]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema])
  (:import [java.util Arrays Date UUID]))

(defn- stored-object [object-store oid expected-type opts]
  (let [metadata (or (store/read-object object-store oid opts)
                     (throw (ex-info "Missing imported Git object" {:oid oid})))
        type (:geschichte.git.object/type metadata)]
    (when-not (= expected-type type)
      (throw (ex-info "Unexpected imported Git object type"
                      {:oid oid :expected expected-type :actual type})))
    (:payload metadata)))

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
      (let [_ (budget/charge! (:import-budget opts) :checkout-files 1)
            bytes (stored-object object-store oid :blob opts)]
        (budget/charge! (:import-budget opts) :checkout-bytes (alength ^bytes bytes))
        [[path {:bytes bytes :mode (mode-long mode)}]]))))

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
  "Commits below `root-oid` that are not recorded yet, and the root itself."
  [db object-store root-oid limit opts]
  (loop [pending [root-oid] seen #{} commits {} frontier #{}]
    (budget/check! (:import-budget opts))
    (if-let [oid (peek pending)]
      (do
        (budget/charge! (:import-budget opts) :commit-visits 1)
        (cond
          (or (seen oid) (and (not= root-oid oid) (known-commit db oid)))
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

(defn materialize!
  "Materialize one imported Git commit and switch a Geschichte logical ref to it.
  Ancestors become lightweight commit metadata and remain unmaterialized until
  selected.

  With `:from-head? true`, for private workspaces, only the files that differ
  from the current commit are written. Uncommitted changes to tracked files are
  discarded and untracked files kept."
  ([conn oid] (materialize! conn oid nil))
  ([conn oid {:keys [ref force? from-head? object-format object-store
                     history-materialization-limit]
              :or {ref "refs/heads/imported" object-format :sha1
                   history-materialization-limit 2048}
              :as opts}]
   (store/with-store
     (or object-store conn)
     (fn [object-store]
       (let [{:keys [commits frontier]}
             (commit-graph @conn object-store oid history-materialization-limit opts)
             id-by-oid (logical-ids conn (into (into (set (keys commits)) frontier)
                                               (mapcat :parents) (vals commits)))
             selected (get commits oid)
             file-count (volatile! 0)
             files (map (fn [entry] (vswap! file-count inc) entry)
                        (tree-files object-store (:tree selected) object-format opts))
             snapshot (or (when from-head?
                            (update-from-head! conn object-store (:tree selected) object-format opts))
                          (repo/materialize-bytes! conn files {:force? force?}))
             recorded (known-commit @conn oid)
             commit-tx
             (into
              (mapv (fn [commit-oid]
                      {:geschichte.commit/id (get id-by-oid commit-oid)
                       :geschichte.commit/git-oid commit-oid})
                    frontier)
              (map
               (fn [[commit-oid {:keys [author message parents]}]]
                 (let [{:keys [identity time]} (identity-and-time author)]
                   (cond-> {:geschichte.commit/id (get id-by-oid commit-oid)
                            :geschichte.commit/git-oid commit-oid
                       ;; Git conventionally stores one framing newline at the
                       ;; end of a commit message. The exact payload remains in
                       ;; the Git object store; logical history keeps the message
                       ;; value used by Geschichte's own commits and formatters.
                            :geschichte.commit/message (str/replace message #"\n$" "")
                            :geschichte.commit/author identity
                            :geschichte.commit/time time}
                     (seq parents)
                     (assoc :geschichte.commit/parents
                            (mapv (fn [parent]
                                    {:geschichte.commit/id (get id-by-oid parent)})
                                  parents))
                     (next parents)
                     (assoc :geschichte.commit/first-parent
                            {:geschichte.commit/id (get id-by-oid (first parents))})
                     (= commit-oid oid)
                     (assoc :geschichte.commit/snapshot snapshot))))
               (dissoc commits (when recorded oid))))
             ;; What is recorded about a commit made here is more exact.
             commit-tx (cond-> commit-tx
                         recorded (conj {:geschichte.commit/id recorded
                                         :geschichte.commit/snapshot snapshot}))
             id (get id-by-oid oid)
             repo-id (d/q '[:find ?id . :where [_ :geschichte.repo/id ?id]] @conn)]
     ;; Nested unique-identity maps upsert parent entities inside this same
     ;; transaction. Unlike lookup refs, they do not require an intermediate DB
     ;; state where identities exist but the graph/ref publication is incomplete.
         (budget/check! (:import-budget opts))
         (d/transact conn
                     (into (into (schema/missing-commit-identity (d/schema @conn))
                                 commit-tx)
                           [{:geschichte.ref/name ref
                             :geschichte.ref/target {:geschichte.commit/id id}}
                            {:geschichte.repo/id repo-id
                             :geschichte.repo/head ref}]))
         {:commit id :git-oid oid :ref ref :files @file-count
          :imported-commits (count commits)
          :history-truncated? (boolean (seq frontier))
          :history-frontier-count (count frontier)})))))
