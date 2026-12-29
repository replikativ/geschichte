(ns geschichte.git.reachable
  "Which stored Git objects a receiver lacks, and whether history is complete.

  Only commits, tags and trees are read; tree entries already name the blobs.
  Commits are visited newest first from both sides, until every remaining
  commit is known to the receiver, so a small update of a long
  history stays small. A wrong commit date can only make the answer larger."
  (:require [geschichte.git.object :as object]
            [geschichte.git.store :as store])
  (:import [java.util ArrayDeque ArrayList HashMap HashSet PriorityQueue]))

(def ^:private hex-digits "0123456789abcdef")

(defn- oid-at ^String [^bytes payload ^long start]
  (let [out (char-array 40)]
    (dotimes [index 20]
      (let [value (aget payload (+ start index))]
        (aset out (* 2 index) (.charAt ^String hex-digits (bit-and 0xf (bit-shift-right value 4))))
        (aset out (inc (* 2 index)) (.charAt ^String hex-digits (bit-and 0xf value)))))
    (String. out)))

(defn- each-entry!
  "Call `(f oid tree?)` for each tree entry, without decoding its name. Gitlinks
  name commits of another repository and are skipped."
  [^bytes payload f]
  (let [limit (alength payload)]
    (loop [position 0]
      (when (< position limit)
        (let [name-start (long (loop [index position]
                                 (if (= 32 (aget payload index)) (inc index) (recur (inc index)))))
              oid-start (long (loop [index name-start]
                                (if (zero? (aget payload index)) (inc index) (recur (inc index)))))]
          (when-not (and (= 7 (- name-start position))
                         (= 54 (aget payload (inc position)))) ; "160000"
            ;; Only directories have a mode starting with 4.
            (f (oid-at payload oid-start) (= 52 (aget payload position))))
          (recur (+ oid-start 20)))))))

(defn- read-stored [object-store oid]
  (let [{:geschichte.git.object/keys [type] :keys [payload]}
        (store/read-object object-store oid)]
    (when type {:type type :payload payload})))

(defn- read-named
  "As `read-stored`, but a blob, which may be huge, without its `:payload`."
  [object-store oid]
  (when-let [{:geschichte.git.object/keys [type]} (store/object object-store oid)]
    (if (= :blob type) {:type type} (read-stored object-store oid))))

(defn- incomplete! [oid expected found]
  (throw (ex-info "Git history is incomplete"
                  {:type ::missing-object :oid oid :expected expected :found found})))

(defn- require-stored
  ([object-store oid] (require-stored object-store oid nil))
  ([object-store oid expected]
   (let [{:keys [type] :as found} (read-stored object-store oid)]
     (when (or (nil? type) (and expected (not= expected type)))
       (incomplete! oid expected type))
     found)))

(defn- commit-time [committer]
  (or (some->> committer (re-find #"> (-?\d+) [+-]\d+$") second parse-long) 0))

(defn- parse-commit [oid payload]
  (let [{:keys [tree parents committer]} (object/parse-commit payload)]
    {:oid oid :tree tree :parents parents :time (commit-time committer)}))

(defn- peel
  "Follow annotated tags. Returns the tags passed and the final object."
  [read oid]
  (loop [oid oid tags []]
    (when-let [{:keys [type payload]} (read oid)]
      (if (= :tag type)
        (recur (:object (object/parse-tag payload)) (conj tags oid))
        {:tags tags :oid oid :type type :payload payload}))))

(defn peel-stored
  "The annotated `:tags` passed from `oid`, and the `:oid` and `:type` of the
  object they name. Nil when any of these is not stored."
  [object-store oid]
  (dissoc (peel (partial read-named object-store) oid) :payload))

(defn commit
  "The stored commit `oid`: its `:oid`, `:tree`, `:parents` and `:time`."
  [object-store oid]
  (parse-commit oid (:payload (require-stored object-store oid :commit))))

(defn commit-oids
  "The commits among `oids`, following annotated tags."
  [object-store oids]
  (into [] (comp (map #(peel-stored object-store %)) (filter #(= :commit (:type %)))
                 (map :oid) (distinct))
        oids))

(defn- newest-first []
  (PriorityQueue. 64 ^java.util.Comparator
                  (fn [left right] (compare [(:time right) (:oid right)]
                                            [(:time left) (:oid left)]))))

(defn ancestor?
  "Whether commit `ancestor` is `descendant` or reachable from it."
  [object-store ancestor descendant]
  (let [queue ^PriorityQueue (newest-first)
        seen (HashSet.)
        visit! (fn [oid]
                 (when (.add seen oid)
                   (.add queue (parse-commit oid (:payload (require-stored object-store oid :commit))))))]
    (visit! descendant)
    (loop []
      (if (.contains seen ancestor)
        true
        (if-let [{:keys [parents]} (.poll queue)]
          (do (run! visit! parents) (recur))
          false)))))

(defn merge-base
  "The best common ancestor of two commits, which `git merge-base` prints, or nil."
  [object-store left right]
  (let [queue ^PriorityQueue (newest-first)
        ;; Whose ancestor it is, 1 and 2, and 4 for ancestors of a common one.
        flags (HashMap.)
        visit! (fn [oid ^long flag]
                 (let [before (long (.getOrDefault flags oid 0))
                       after (bit-or before flag)]
                   (when-not (= before after)
                     (.put flags oid after)
                     (.add queue (parse-commit oid (:payload (require-stored object-store oid :commit)))))))]
    (visit! left 1)
    (visit! right 2)
    (loop [found []]
      (if (some (fn [{:keys [oid]}] (zero? (bit-and 4 (long (.get flags oid))))) queue)
        (let [{:keys [oid parents]} (.poll queue)
              flag (long (.get flags oid))
              common? (= 3 (bit-and 3 flag))]
          (run! #(visit! % (if common? 7 flag)) parents)
          (recur (cond-> found (and common? (zero? (bit-and 4 flag))) (conj oid))))
        (first (remove #(bit-test (long (.get flags %)) 2) found))))))

(defn common-haves
  "What the `haves` of a receiver say about it, as Git's server reads them.
  `:common` are those stored here, without the parents of earlier ones;
  `:held` adds the parents of all; `:oldest` is the earliest commit time."
  [object-store haves]
  (reduce (fn [{:keys [held oldest] :as result} oid]
            (let [{:keys [type payload]} (read-stored object-store oid)
                  {:keys [parents time]} (when (= :commit type) (parse-commit oid payload))]
              (cond-> result
                (and type (not (held oid))) (update :common conj oid)
                type (update :held conj oid)
                parents (update :held into parents)
                time (assoc :oldest (min (or oldest time) time)))))
          {:common [] :held #{} :oldest nil}
          haves))

(defn all-reach?
  "Whether each commit among `wants` is one of the commits `held`, or has one
  among its ancestors. Ancestors before the time `oldest` are not visited."
  [object-store wants held oldest]
  (let [reaches (HashMap.) ; oid -> whether it leads to a held commit
        parents-of (HashMap.)
        load! (fn [oid]
                (let [{:keys [type payload]} (read-stored object-store oid)
                      {:keys [parents time]} (when (= :commit type) (parse-commit oid payload))]
                  (.put parents-of oid parents)
                  (and time (or (nil? oldest) (>= time oldest)))))
        visit! (fn [oid] ; depth first; a commit is decided after its parents
                 (loop [stack (list oid)]
                   (when-let [oid (first stack)]
                     (if (held oid)
                       (do (.put reaches oid true) (recur (rest stack)))
                       (let [parents (.get parents-of oid)]
                         (if (some #(or (held %) (.get reaches %)) parents)
                           (do (.put reaches oid true) (recur (rest stack)))
                           (if-let [parent (first (remove #(.containsKey reaches %) parents))]
                             (if (load! parent)
                               (recur (cons parent stack))
                               (do (.put reaches parent false) (recur stack)))
                             (do (.put reaches oid false) (recur (rest stack)))))))))
                 (.get reaches oid))]
    (every? (fn [want]
              (let [{:keys [oid type]} (peel-stored object-store want)]
                (or (not= :commit type) ; ancestry says nothing about these
                    (.get reaches oid)
                    (and (not (.containsKey reaches oid))
                         (do (load! oid) (visit! oid))))))
            wants)))

(defn new-commits
  "Commits reachable from `wants` but not from `haves`, and the known commits
  they directly build on. Commits in the set `shallow` count as having no
  parents."
  [object-store wants haves shallow]
  (let [commits (HashMap.) ; oid -> parsed commit, or nil when a have is not stored
        known (HashSet.)
        open (HashSet.)    ; queued commits not (yet) known to the receiver
        queued (HashSet.)
        queue ^PriorityQueue (newest-first)
        found (ArrayList.)
        add! (fn [oid known?]
               (when-not (.containsKey commits oid)
                 (.put commits oid
                       (when-let [{:keys [payload]}
                                  (if known?
                                    (read-stored object-store oid)
                                    (require-stored object-store oid :commit))]
                         (cond-> (parse-commit oid payload)
                           (shallow oid) (assoc :parents [])))))
               ;; Visit again when a commit turns out to be known after all, so
               ;; that its ancestors learn it too.
               (let [first? (.add queued oid)
                     newly-known? (and known? (.add known oid))]
                 (when newly-known? (.remove open oid))
                 (when-let [commit (and (or first? newly-known?) (.get commits oid))]
                   (when-not (.contains known oid) (.add open oid))
                   (.add queue commit))))]
    (run! #(add! % true) haves)
    (run! #(add! % false) wants)
    ;; Known commits as recent as the oldest one found may still lead to it.
    (loop [oldest Long/MAX_VALUE]
      (when (or (not (.isEmpty open))
                (some-> (.peek queue) :time (>= oldest)))
        (let [{:keys [oid parents time]} (.poll queue)
              known? (.contains known oid)]
          (.remove open oid)
          (when-not known? (.add found oid))
          (run! #(add! % known?) parents)
          (recur (if known? oldest (min oldest (long time)))))))
    (let [new (into [] (comp (remove #(.contains known %)) (distinct) (map #(.get commits %))) found)]
      {:commits new
       :boundary (into [] (comp (mapcat :parents) (filter #(.contains known %)) (distinct)
                                (keep #(.get commits %)))
                       new)})))

(defn- mark-tree!
  "Add everything below the tree `root` that `seen` lacks to it, and to `found`.
  `check-blob!` is called with each added blob."
  [object-store root ^HashSet seen ^ArrayList found check-blob!]
  (let [pending (ArrayDeque.)
        visit! (fn [oid tree?]
                 (when (.add seen oid)
                   (when found (.add found oid))
                   (cond tree? (.push pending oid)
                         check-blob! (check-blob! oid))))]
    (visit! root true)
    (while (not (.isEmpty pending))
      (each-entry! (:payload (require-stored object-store (.pop pending) :tree)) visit!))))

(defn- mark-tree-above!
  "As `mark-tree!`, but only what is less than `limit` levels below `root`,
  which has level 0. `depths` has the least level at which a tree was visited."
  [object-store root ^HashSet seen ^ArrayList found ^HashMap depths limit]
  (letfn [(visit! [oid tree? depth]
            (when (< depth limit)
              (when (.add seen oid) (.add found oid))
              (when (and tree? (< (inc depth) limit) (< depth (.getOrDefault depths oid limit)))
                (.put depths oid depth)
                (each-entry! (:payload (require-stored object-store oid :tree))
                             #(visit! %1 %2 (inc depth))))))]
    (visit! root true 0)))

(defn- list-missing [object-store wants haves shallow {:keys [check-blob! tree-depth]}]
  (let [named (set wants)
        depths (HashMap.)
        mark! (fn [tree seen found]
                (if tree-depth
                  (mark-tree-above! object-store tree seen found depths tree-depth)
                  (mark-tree! object-store tree seen found check-blob!)))
        wants (into [] (comp (distinct) (map #(or (peel (partial read-named object-store) %) (incomplete! % nil nil)))) wants)
        haves (into [] (comp (distinct) (keep #(peel (partial read-named object-store) %))) haves)
        of-type (fn [type objects] (into [] (comp (filter #(= type (:type %))) (map :oid)) objects))
        {:keys [commits boundary]}
        (new-commits object-store (of-type :commit wants) (of-type :commit haves) shallow)
        known (HashSet.)
        found (ArrayList.)]
    ;; A cut history may not lead back to the haves, but their files are held.
    (doseq [{:keys [oid tree]} (when (seq shallow)
                                 (map #(commit object-store %) (of-type :commit haves)))]
      (.add known oid)
      (mark-tree! object-store tree known nil nil))
    (doseq [{:keys [oid tree]} boundary]
      (.add known oid)
      (mark-tree! object-store tree known nil nil))
    (doseq [{:keys [tags oid]} haves]
      (.add known oid)
      (.addAll known tags))
    (let [seen (HashSet. known)
          send! #(when (.add seen %) (.add found %))]
      (run! send! (mapcat :tags wants))
      (doseq [{:keys [oid tree]} commits]
        (send! oid)
        (mark! tree seen found))
      (doseq [{:keys [oid type]} wants]
        (case type
          :tree (do (when tree-depth (send! oid)) (mark! oid seen found))
          :blob (send! oid)
          nil))
      {:oids found :known? #(.contains known %)
       ;; What was asked for by name is sent whatever a filter says.
       :named named})))

(defn named-blobs
  "Those of the set `wanted` of blobs that the files of `commits` name. Each tree is
  read once, and none after all are found. Commits that are not stored are skipped."
  [object-store commits wanted]
  (let [seen (HashSet.) pending (ArrayDeque.)]
    (loop [commits (filter #(= 40 (count %)) commits) wanted (set wanted) found #{}]
      (cond
        (empty? wanted) found
        (not (.isEmpty pending))
        (let [here (volatile! [])]
          (some-> (:payload (read-stored object-store (.pop pending)))
                  (each-entry! (fn [oid tree?]
                                 (cond (not tree?) (when (wanted oid) (vswap! here conj oid))
                                       (.add seen oid) (.push pending oid)))))
          (recur commits (reduce disj wanted @here) (into found @here)))
        (seq commits)
        (let [oid (first commits)
              tree (some->> (:payload (read-stored object-store oid)) (parse-commit oid) :tree)]
          (when (and tree (.add seen tree)) (.push pending tree))
          (recur (rest commits) wanted found))
        :else found))))

(defn missing
  "What a receiver holding the complete history of `haves` lacks of `wants`.

  Returns `:oids` to send and `:known?`, a predicate for objects the receiver
  surely has. `haves` that are not stored here are ignored. Objects the
  receiver holds only in older commits may be listed again. The history of
  `wants` must be complete; missing blobs go unnoticed.

  The parents of commits in the set `shallow` are neither sent nor assumed to
  be held. With a `:tree-depth`, trees and blobs that many levels below a
  commit's own tree are left out. `:named` is the set of `wants`."
  ([object-store wants haves] (missing object-store wants haves #{}))
  ([object-store wants haves shallow] (missing object-store wants haves shallow nil))
  ([object-store wants haves shallow {:keys [tree-depth]}]
   (list-missing object-store wants haves shallow {:tree-depth tree-depth})))

(defn require-connected!
  "Throw `::missing-object` unless everything reachable from `tips` is stored.
  This is known for `connected`, whose history is not checked again."
  [object-store tips connected]
  (list-missing object-store tips connected #{}
                {:check-blob! #(let [type (store/stored-type object-store %)]
                                 (when-not (= :blob type) (incomplete! % :blob type)))})
  nil)

(defn connected? [object-store tips connected]
  (try
    (require-connected! object-store tips connected)
    true
    (catch clojure.lang.ExceptionInfo error
      (if (= ::missing-object (:type (ex-data error))) false (throw error)))))

(def ^:private landmark-commits 4096)

(defn landmarks
  "Commits that tell a server which history is held here: all `tips`, then
  ever sparser ancestors, in case the server does not know the tips. Looks at
  most at the 4,096 newest commits."
  [object-store tips]
  (let [queue ^PriorityQueue (newest-first)
        seen (HashSet.)
        visit! (fn [oid]
                 (when (.add seen oid)
                   (.add queue (parse-commit oid (:payload (require-stored object-store oid :commit))))))
        tips (into [] (comp (keep #(peel (partial read-named object-store) %))
                            (filter #(= :commit (:type %))) (map :oid) (distinct))
                   tips)]
    (run! visit! tips)
    (loop [index 1 next-index 2 result tips]
      (let [{:keys [oid parents]} (when (<= index landmark-commits) (.poll queue))]
        (if oid
          (do (run! visit! parents)
              (if (< index next-index)
                (recur (inc index) next-index result)
                (recur (inc index) (max (inc index) (quot (* index 5) 4)) (conj result oid))))
          (into [] (distinct) result))))))
