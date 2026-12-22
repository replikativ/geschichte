(ns geschichte.git.ls-refs
  "Server side of protocol v2's `ls-refs`, after Git's `ls-refs.c`.

  Served are the repository's own branches and tags, not what it knows of its
  remotes. Native commits get their Git form when a ref to them is first
  listed, which writes to the database."
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [geschichte.git.project :as project]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo]))

(def ^:private too-many-prefixes
  "From this many on, Git's server lists all refs instead of filtering."
  65536)

(defn- git-oid! [{:keys [conn] :as object-store} commit-id]
  ;; Concurrent requests would each convert the same new commits.
  (let [oid (locking object-store
              (:oid (project/persist-missing! conn object-store commit-id)))]
    (when-not (= 40 (count oid))
      (throw (ex-info "Only SHA-1 repositories can be served" {:oid oid})))
    oid))

(defn- served-name? [name]
  (or (str/starts-with? name "refs/heads/") (str/starts-with? name "refs/tags/")))

(defn names
  "The names of all served refs in `db`."
  [db]
  (into #{}
        (comp (mapcat #(d/datoms db :aevt %)) (map :v) (filter served-name?))
        [:geschichte.ref/name :geschichte.git.ref/name]))

(defn- imported-tags
  "`{name {:oid :type}}` of the tags fetched from other repositories or pushed
  here whose name satisfies `match?`. Like Git's server, this leaves out tags
  whose object is not stored."
  [{:keys [conn] :as object-store} match?]
  (let [db @conn
        tags (into {}
                   (keep (fn [{:keys [e v]}]
                           (when (and (str/starts-with? v "refs/tags/") (match? v))
                             (let [oid (:v (first (d/datoms db :eavt e :geschichte.git.ref/oid)))]
                               (when (= 40 (count oid)) [v oid])))))
                   (d/datoms db :aevt :geschichte.git.ref/name))
        stored (store/locate object-store (into #{} (vals tags)))]
    (into {}
          (keep (fn [[name oid]]
                  (when-let [{:geschichte.git.object/keys [type]} (stored oid)]
                    [name {:oid oid :type type}])))
          tags)))

(defn annotated-tags
  "The served annotated tags: the OIDs of the `:tags` leading to object `:oid`."
  [{:keys [conn] :as object-store}]
  (let [own (repo/refs conn)]
    (into []
          (comp (remove (fn [[name _]] (get own name)))
                (filter (fn [[_ {:keys [type]}]] (= :tag type)))
                (keep (fn [[_ {:keys [oid]}]] (reachable/peel-stored object-store oid))))
          (imported-tags object-store (constantly true)))))

(defn served-refs
  "`{name {:oid :type}}` of the served refs whose name satisfies `match?`."
  [{:keys [conn] :as object-store} match?]
  (into (into (sorted-map) (imported-tags object-store match?))
        (keep (fn [[name commit-id]]
                (when (and commit-id (served-name? name) (match? name))
                  [name {:oid (git-oid! object-store commit-id) :type :commit}])))
        (repo/refs conn)))

(defn expand
  "The OIDs of the served refs that the short name `name` may mean."
  [object-store name]
  (let [names [name (str "refs/" name) (str "refs/tags/" name) (str "refs/heads/" name)]]
    (mapv :oid (vals (served-refs object-store (set names))))))

(defn- parse-arguments [arguments]
  (let [{:keys [prefixes] :as parsed}
        (reduce (fn [result line]
                  (cond
                    (#{"peel" "symrefs" "unborn"} line) (assoc result (keyword line) true)
                    (str/starts-with? line "ref-prefix ")
                    (update result :prefixes conj (subs line (count "ref-prefix ")))
                    :else (protocol/refuse! (str "unexpected line: '" line "'"))))
                {:prefixes []} arguments)]
    (assoc parsed :match?
           (if (or (empty? prefixes) (>= (count prefixes) too-many-prefixes))
             (constantly true)
             (fn [name] (some #(str/starts-with? name %) prefixes))))))

(defn command
  "Answer an `ls-refs` request with its `arguments`."
  [{:keys [conn] :as object-store} arguments]
  (let [{:keys [peel symrefs unborn match?]} (parse-arguments arguments)
        target (repo/current-ref conn)
        head-oid (some->> (get (repo/refs conn) target) (git-oid! object-store))
        line (fn [oid name symref-target peeled]
               (str oid " " name
                    (when (and symrefs symref-target) (str " symref-target:" symref-target))
                    (when (and peel peeled) (str " peeled:" peeled))
                    "\n"))]
    {:frames
     (concat
      (when (and target (match? "HEAD") (or head-oid (and unborn symrefs)))
        [(line (or head-oid "unborn") "HEAD" target nil)])
      (for [[name {:keys [oid type]}] (served-refs object-store match?)]
        (line oid name nil
              (when (and peel (= :tag type))
                (:oid (reachable/peel-stored object-store oid)))))
      [:flush])}))
