(ns geschichte.git.project
  "Pure projection of Geschichte snapshots into canonical Git object graphs."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.content :as content]
            [geschichte.git.identity :as identity]
            [geschichte.git.object :as object]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema]
            [geschichte.tree :as path-tree]))

(defn- git-mode [mode]
  (Integer/toOctalString (int mode)))

(defn- tree-trie [tree]
  ;; Validate before reducing: assoc-in on overlapping file/directory paths
  ;; would otherwise hide one side and silently omit it from the exported tree.
  (path-tree/assert-valid! tree)
  (reduce-kv (fn [trie path metadata]
               (assoc-in trie (str/split path #"/") metadata))
             {} tree))

(defn- add-object! [objects type payload]
  (let [oid (object/object-id type payload)]
    (swap! objects assoc oid {:type type :payload payload})
    oid))

(defn- project-trie! [objects node]
  (let [entries
        (mapv (fn [[name child]]
                (if (:content child)
                  {:mode (git-mode (:mode child))
                   :name name
                   :oid (add-object! objects :blob (:bytes child))}
                  {:mode "40000" :name name
                   :oid (project-trie! objects child)}))
              node)]
    (add-object! objects :tree (object/tree-payload entries))))

(defn- git-person [identity date]
  (str identity " " (quot (.getTime ^java.util.Date date) 1000) " +0000"))

(defn- commit-payload
  "Git commit for a native `commit`. `oid-of` maps a parent's id to its OID."
  [commit tree-oid oid-of identity-fn]
  (let [{:geschichte.commit/keys [author committer time message parents first-parent]} commit
        identity-fn (or identity-fn
                        (if committer identity/person identity/legacy-person))
        parents (mapv (comp oid-of :geschichte.commit/id) parents)]
    (object/commit-payload
     {:tree tree-oid
      :parents (if first-parent
                 (identity/parent-order parents (oid-of (:geschichte.commit/id first-parent)))
                 parents)
      :author (git-person (identity-fn author) time)
      :committer (git-person (identity-fn (or committer author)) time)
      :message message})))

(defn- stored-object [object-store oid]
  (store/object object-store oid))

(defn- include-exact-object!
  "Copy an imported Git object and everything it references into `objects`.
  This keeps an exact imported ancestry usable when pushing to a remote that
  does not already have it."
  [object-store objects oid]
  (when-not (contains? @objects oid)
    (let [object-format (case (count oid)
                          40 :sha1
                          64 :sha256
                          (throw (ex-info "Unsupported exact Git object ID"
                                          {:oid oid})))
          metadata (or (store/read-object object-store oid)
                       (throw (ex-info "Missing exact Git object"
                                       {:oid oid})))
          type (:geschichte.git.object/type metadata)
          payload (:payload metadata)]
      (when-not (= oid (object/object-id object-format type payload))
        (throw (ex-info "Stored Git object does not match its OID"
                        {:oid oid :type type})))
      ;; Mark before descent so malformed cyclic input cannot recurse forever.
      (swap! objects assoc oid {:type type :payload payload})
      (case type
        :commit
        (let [{:keys [tree parents]} (object/parse-commit payload)]
          (include-exact-object! object-store objects tree)
          (doseq [parent parents]
            (include-exact-object! object-store objects parent)))

        :tree
        (doseq [{:keys [oid]} (object/parse-tree object-format payload)]
          (include-exact-object! object-store objects oid))

        :tag
        (when-let [[_ target] (re-find #"(?m)^object ([0-9a-f]+)$"
                                       (String. ^bytes payload "UTF-8"))]
          (include-exact-object! object-store objects target))

        :blob nil
        (throw (ex-info "Unsupported exact Git object type"
                        {:oid oid :type type}))))))

(defn project
  "Project a Geschichte commit and its ancestors to a complete Git object map.

  Returns {:oid root-commit-oid, :objects {oid {:type :payload}},
  :commits {geschichte-uuid git-oid}}. `:identity-fn` maps Geschichte's author
  and committer strings to Git `Name <email>` identities."
  ([conn commit-id] (project conn commit-id nil))
  ([conn commit-id {:keys [identity-fn object-store]}]
   (store/with-store
     (or object-store conn)
     (fn [object-store]
       (let [objects (atom {})
             commits (atom {})]
         (letfn [(project-commit! [id]
                   (if-let [oid (get @commits id)]
                     oid
                     (let [commit (or (repo/commit-by-id conn id)
                                      (throw (ex-info "Unknown Geschichte commit"
                                                      {:commit id})))
                           exact-oid (:geschichte.commit/git-oid commit)]
                       (if (and exact-oid (stored-object object-store exact-oid))
                         (do
                       ;; Retain logical mappings for the imported ancestry as
                       ;; well as its exact serialized Git graph.
                           (doseq [parent (:geschichte.commit/parents commit)]
                             (project-commit! (:geschichte.commit/id parent)))
                           (include-exact-object! object-store objects exact-oid)
                           (swap! commits assoc id exact-oid)
                           exact-oid)
                         (let [_ (run! #(project-commit! (:geschichte.commit/id %))
                                       (:geschichte.commit/parents commit))
                               tree (repo/tree-at conn id)
                               trie (tree-trie
                                     (reduce-kv
                                      (fn [result path metadata]
                                        (assoc result path
                                               (assoc metadata :bytes
                                                      (repo/read-at conn id path))))
                                      {} tree))
                               tree-oid (project-trie! objects trie)
                               payload (commit-payload commit tree-oid @commits identity-fn)
                               oid (add-object! objects :commit payload)]
                           (swap! commits assoc id oid)
                           oid)))))]
           (let [oid (project-commit! commit-id)]
             {:oid oid :objects @objects :commits @commits})))))))

(def ^:private batch-bytes
  "Object bytes gathered before they are stored as one pack."
  (* 16 1024 1024))

(def ^:private chunk-bytes
  "About what the description of a chunk of a large file takes in a batch."
  1024)

(defn- pending-commits
  "Commits without a stored Git counterpart, ancestors first."
  [conn stored-oid commit-id]
  (loop [stack [[commit-id false]] seen #{} result []]
    (if-let [[id expanded?] (peek stack)]
      (cond
        expanded? (recur (pop stack) seen (conj result id))
        (or (contains? seen id) (stored-oid id)) (recur (pop stack) seen result)
        :else
        (let [{:geschichte.commit/keys [parents]}
              (or (repo/commit-by-id conn id)
                  (throw (ex-info "Unknown Geschichte commit" {:commit id})))]
          (recur (into (conj (pop stack) [id true])
                       (map (fn [parent] [(:geschichte.commit/id parent) false]))
                       parents)
                 (conj seen id) result)))
      result)))

(defn- git-files
  "`[path blob-oid]` of every file in the stored Git tree `oid`."
  [object-store oid prefix]
  (mapcat (fn [{:keys [mode name oid]}]
            (case mode
              "40000" (git-files object-store oid (str prefix name "/"))
              "160000" nil
              [[(str prefix name) oid]]))
          (object/parse-tree (store/read-payload object-store oid))))

(defn persist-missing!
  "Store the Git objects of `commit-id` and its ancestors that are not stored
  yet, and record each commit's OID. Returns the `:oid` of `commit-id` and how
  many `:commits` were projected. Large files are not stored again: what Git calls
  them is recorded, and their chunks are read when a client wants them.

  A commit projected once keeps its OID and is never projected again. At most
  about 16 MiB of new objects, or one larger file, are held at a time."
  [conn object-store commit-id]
  (let [oids (volatile! {})       ; commit id -> OID, projected by this call
        nothing {:objects {} :bytes 0 :commits {} :tx-data []}
        batch (volatile! nothing)
        blob-oids (volatile! {})  ; content id -> blob OID
        stored-oid (fn [id]
                     (or (@oids id)
                         (when-let [oid (:geschichte.commit/git-oid (repo/commit-by-id conn id))]
                           ;; Another handle may have stored it since this one
                           ;; last read the pack catalog.
                           (when (store/object object-store oid) oid))))
        flush! (fn []
                 (when (some (comp seq @batch) [:objects :commits :tx-data])
                   (store/persist-graph! object-store (dissoc @batch :bytes))
                   (vreset! batch nothing)))
        add! (fn [type ^bytes payload]
               (let [oid (object/object-id type payload)]
                 (when-not (or (contains? (:objects @batch) oid)
                               (store/stored? object-store oid))
                   (vswap! batch (fn [batch]
                                   (-> batch
                                       (assoc-in [:objects oid] {:type type :payload payload})
                                       (update :bytes + (alength payload)))))
                   (when (> (:bytes @batch) batch-bytes) (flush!)))
                 oid))
        name-chunks!
        ;; The commit may be older than its file's name in Git, and the current
        ;; database may lack the file.
        (fn [db {:geschichte.content/keys [id] :as entity}]
          (let [oid (or (:geschichte.content/blob-oid (content/stored @conn id))
                        (content/blob-oid (atom db) id))]
            (when-not (store/stored? object-store oid)
              (vswap! batch
                      (fn [{:keys [tx-data] :as batch}]
                        (-> batch
                            (assoc :tx-data
                                   (conj (if (seq tx-data) tx-data (schema/missing-git-content (schema/installed @conn)))
                                         [:db.fn/call content/ensure-tx
                                          (assoc entity :geschichte.content/blob-oid oid)]))
                            (update :bytes + (* chunk-bytes (count (:geschichte.content/chunks entity)))))))
              (when (> (:bytes @batch) batch-bytes) (flush!)))
            oid))
        blob! (fn [db id]
                (or (@blob-oids id)
                    (let [entity (content/stored db id)
                          oid (if (= :chunks (:geschichte.content/kind entity))
                                (name-chunks! db entity)
                                (add! :blob (content/read-by-id (atom db) id)))]
                      (vswap! blob-oids assoc id oid)
                      oid)))
        learn-blobs!
        ;; A stored parent names the blobs of all files it shares with a new
        ;; commit, which saves reading and hashing them.
        (fn [id]
          (let [{:keys [tree]} (repo/source-view conn id)
                root (:tree (object/parse-commit
                             (store/read-payload object-store (stored-oid id))))]
            (doseq [[path oid] (git-files object-store root "")
                    :let [content (get-in tree [path :content])]
                    :when content]
              (vswap! blob-oids assoc content oid))))
        tree! (fn tree! [db node]
                (add! :tree
                      (object/tree-payload
                       (mapv (fn [[name {:keys [content mode] :as child}]]
                               (if content
                                 {:mode (git-mode mode) :name name :oid (blob! db content)}
                                 {:mode "40000" :name name :oid (tree! db child)}))
                             node))))
        pending (pending-commits conn stored-oid commit-id)]
    (run! learn-blobs!
          (into #{}
                (comp (mapcat (comp :geschichte.commit/parents #(repo/commit-by-id conn %)))
                      (map :geschichte.commit/id)
                      (remove (set pending)))
                pending))
    (doseq [id pending]
      (let [commit (repo/commit-by-id conn id)
            recorded (:geschichte.commit/git-oid commit)
            {:keys [db tree]} (repo/source-view conn id)
            tree-oid (tree! db (tree-trie tree))
            payload (commit-payload commit tree-oid stored-oid nil)
            ;; The bounded push sorts the parents of merges that record no
            ;; first parent, and may have published this commit that way.
            sorted #(commit-payload (update commit :geschichte.commit/parents
                                            (partial sort-by (comp stored-oid :geschichte.commit/id)))
                                    tree-oid stored-oid nil)
            published? #(or (nil? recorded) (= recorded (object/object-id :commit %)))
            payload (or (when (published? payload) payload)
                        (let [payload (sorted)] (when (published? payload) payload))
                        (throw (ex-info "Commit was published in a different Git form"
                                        {:type ::projection-mismatch
                                         :commit id :recorded recorded})))]
        (let [oid (add! :commit payload)]
          (vswap! oids assoc id oid)
          (vswap! batch assoc-in [:commits id] oid))))
    (flush!)
    {:oid (stored-oid commit-id) :commits (count pending)}))
