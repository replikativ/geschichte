(ns geschichte.git.reachable
  "Which stored Git objects a receiver lacks.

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

(defn- require-stored [object-store oid]
  (or (read-stored object-store oid)
      (throw (ex-info "Git history is incomplete" {:type ::missing-object :oid oid}))))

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
                   (.add queue (parse-commit oid (:payload (require-stored object-store oid))))))]
    (visit! descendant)
    (loop []
      (if (.contains seen ancestor)
        true
        (if-let [{:keys [parents]} (.poll queue)]
          (do (run! visit! parents) (recur))
          false)))))

(defn- new-commits
  "Commits reachable from `wants` but not from `haves`, and the known commits
  they directly build on."
  [object-store wants haves]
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
                                  ((if known? read-stored require-stored) object-store oid)]
                         (parse-commit oid payload))))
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
  "Add everything below the tree `root` that `seen` lacks to it, and to `found`."
  [object-store root ^HashSet seen ^ArrayList found]
  (let [pending (ArrayDeque.)
        visit! (fn [oid tree?]
                 (when (.add seen oid)
                   (when found (.add found oid))
                   (when tree? (.push pending oid))))]
    (visit! root true)
    (while (not (.isEmpty pending))
      (each-entry! (:payload (require-stored object-store (.pop pending))) visit!))))

(defn missing
  "What a receiver holding the complete history of `haves` lacks of `wants`.

  Returns `:oids` to send and `:known?`, a predicate for objects the receiver
  surely has. `haves` that are not stored here are ignored. Objects the
  receiver holds only in older commits may be listed again."
  [object-store wants haves]
  (let [wants (mapv #(or (peel (partial require-stored object-store) %)) (distinct wants))
        haves (into [] (keep #(peel (partial read-stored object-store) %)) (distinct haves))
        of-type (fn [type objects] (into [] (comp (filter #(= type (:type %))) (map :oid)) objects))
        {:keys [commits boundary]}
        (new-commits object-store (of-type :commit wants) (of-type :commit haves))
        known (HashSet.)
        found (ArrayList.)]
    (doseq [{:keys [oid tree]} boundary]
      (.add known oid)
      (mark-tree! object-store tree known nil))
    (doseq [{:keys [tags oid]} haves]
      (.add known oid)
      (.addAll known tags))
    (let [seen (HashSet. known)
          send! #(when (.add seen %) (.add found %))]
      (run! send! (mapcat :tags wants))
      (doseq [{:keys [oid tree]} commits]
        (send! oid)
        (mark-tree! object-store tree seen found))
      (doseq [{:keys [oid type]} wants]
        (case type
          :tree (mark-tree! object-store oid seen found)
          :blob (send! oid)
          nil))
      {:oids found :known? #(.contains known %)})))
