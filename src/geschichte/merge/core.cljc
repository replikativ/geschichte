(ns geschichte.merge.core
  "Pure, platform-neutral commit-graph and three-tree merge semantics."
  (:require [clojure.set :as set]
            [geschichte.tree :as tree]
            [geschichte.budget :as budget]))

(def ^:private absent ::absent)

(defn ancestor-distances
  "Return `{commit-id shortest-parent-distance}`, including root at distance 0.
  `parents-of` receives an ID and returns its direct parent IDs."
  [parents-of root]
  (loop [queue (conj #?(:clj clojure.lang.PersistentQueue/EMPTY
                        :cljs cljs.core/PersistentQueue.EMPTY)
                     [root 0])
         distances {}]
    (if (empty? queue)
      distances
      (let [[id distance] (peek queue)
            queue (pop queue)]
        (if (<= (get distances id #?(:clj Long/MAX_VALUE
                                     :cljs js/Number.MAX_SAFE_INTEGER))
                distance)
          (recur queue distances)
          (recur (into queue (map (fn [parent] [parent (inc distance)]))
                       (parents-of id))
                 (assoc distances id distance)))))))

(defn merge-base-from-distances
  "Choose a deterministic merge base from two `{id distance}` maps. As in Git, it
  is no ancestor of another common ancestor: a short way through a merged branch
  may lead to an older one, and merging from there would undo what one side has
  reverted since. `superseded?` receives a common ancestor and the predicate for
  all of them, and tells whether one of its children is among them.

  Of several bases, the choice minimizes the combined distance `ours + theirs`; ties are broken by `(str id)`,
  so the choice is stable across peers whenever ids are stable (as commit ids
  are). Returns nil when the two share no common ancestor. This is the tie-break
  *policy*; the distance maps may come from a pure `ancestor-distances` walk or
  from the database (e.g. datahike's `bfs-distances`)."
  [superseded? ours-distance theirs-distance]
  (let [common (set/intersection (set (keys ours-distance))
                                 (set (keys theirs-distance)))]
    (->> common
         (sort-by (fn [id] [(+ (ours-distance id) (theirs-distance id)) (str id)]))
         (remove #(superseded? % common))
         first)))

(defn merge-base
  "Choose a deterministic merge base from a parent function."
  [parents-of ours theirs]
  (let [ours-distance (ancestor-distances parents-of ours)
        theirs-distance (ancestor-distances parents-of theirs)
        parents (into #{} (comp (filter #(contains? theirs-distance %)) (mapcat parents-of))
                      (keys ours-distance))]
    (merge-base-from-distances (fn [id _] (contains? parents id))
                               ours-distance theirs-distance)))

(defn- resolve-path
  "Resolve one path from its three tree entries.

  The first three cases are decidable from the entries alone. The fourth — both
  sides changed it — is where git does one more thing: it merges the two blobs
  line by line and only conflicts if THAT fails. `resolve-content` is that step,
  supplied by a caller that can read content (see `geschichte.repo/content-merger`);
  it takes the three entries and returns a replacement entry, or nil when it
  cannot merge them.

  Without it the fourth case is a conflict, which is what this did before and
  what it still does when no resolver is given. That is correct and coarse: two
  people editing different parts of one file collide on every merge."
  [path base ours theirs resolve-content]
  (cond
    (= ours theirs) {:path path :value ours}
    (= ours base) {:path path :value theirs}
    (= theirs base) {:path path :value ours}
    :else
    (if-let [merged (when (and resolve-content
                               ;; a side that does not EXIST has no content to
                               ;; merge — add/add and add/delete are structural
                               ;; disagreements, not textual ones
                               (not-any? #(= absent %) [base ours theirs]))
                      (resolve-content path base ours theirs))]
      {:path path :value merged :merged? true}
      {:path path :conflict {:base base :ours ours :theirs theirs}})))

(defn contested-files
  "The files that only merging their content can settle: `[path base ours theirs]`
  for each path all three trees have and both sides changed differently."
  [base-tree ours-tree theirs-tree]
  (for [[path base] (sort-by key base-tree)
        :let [ours (get ours-tree path)
              theirs (get theirs-tree path)]
        :when (and ours theirs (not= ours theirs) (not= ours base) (not= theirs base))]
    [path base ours theirs]))

(defn plan-trees
  "Plan a merge from already-resolved commit IDs and immutable path maps.

  `opts` may carry `:resolve-content`, a fn `(path base ours theirs)` over tree
  ENTRIES returning a merged entry or nil — the content-level merge git performs
  before declaring a path conflicted. Omit it and every path both sides touched
  conflicts, which is the historical behaviour.

  This namespace stays pure: the resolver is passed in because merging content
  means READING it, and reading needs a connection. `geschichte.repo/content-merger`
  builds one. Where reading is asynchronous, merge the `contested-files` first and
  let the resolver look up the results, as `geschichte.merge/plan` does."
  ([base-id ours-id theirs-id base-tree ours-tree theirs-tree]
   (plan-trees base-id ours-id theirs-id base-tree ours-tree theirs-tree nil))
  ([base-id ours-id theirs-id base-tree ours-tree theirs-tree
    {:keys [resolve-content merge-budget]}]
   (doseq [input [base-tree ours-tree theirs-tree]] (tree/assert-valid! input [] merge-budget))
   (let [comparator (fn [a b]
                      (budget/charge! merge-budget :text-work (max (count a) (count b)))
                      (compare a b))
         paths (sort comparator (set/union (set (keys base-tree))
                                           (set (keys ours-tree))
                                           (set (keys theirs-tree))))
         resolutions
         (mapv (fn [path]
                 (budget/charge! merge-budget :text-work 1)
                 (resolve-path path
                               (get base-tree path absent)
                               (get ours-tree path absent)
                               (get theirs-tree path absent)
                               resolve-content))
               paths)
         conflicts (into (if merge-budget (sorted-map-by comparator) (sorted-map))
                         (keep (fn [{:keys [path conflict]}]
                                 (when conflict [path conflict])))
                         resolutions)
         tree (into (if merge-budget (sorted-map-by comparator) (sorted-map))
                    (keep (fn [{:keys [path value conflict]}]
                            (when (and (nil? conflict) (not= value absent))
                              (budget/bound! merge-budget :object-bytes (:size value))
                              (budget/charge! merge-budget :result-tree-bytes (:size value))
                              [path value])))
                    resolutions)
         structural (tree/prefix-conflicts (keys tree) merge-budget)
         structural-index (reduce (fn [result [ancestor descendant]]
                                    (-> result
                                        (update ancestor (fnil into (sorted-set)) [ancestor descendant])
                                        (update descendant (fnil into (sorted-set)) [ancestor descendant])))
                                  {} structural)
         structural-paths (set (keys structural-index))
         conflicts (reduce (fn [result path]
                             (assoc result path
                                    {:kind :file-directory
                                     :paths (vec (get structural-index path))
                                     :base (get base-tree path absent)
                                     :ours (get ours-tree path absent)
                                     :theirs (get theirs-tree path absent)}))
                           conflicts structural-paths)
         tree (apply dissoc tree structural-paths)
         merged-paths (into [] (keep (fn [{:keys [path merged?]}]
                                       (when (and merged? (not (contains? structural-paths path))) path)))
                            resolutions)
         _ (when merge-budget
             (let [n (+ (count tree) (count conflicts) (count merged-paths))
                   height (* 2 (inc #?(:clj (long (Math/ceil (/ (Math/log (inc n)) (Math/log 2))))
                                       :cljs (js/Math.ceil (/ (js/Math.log (inc n)) (js/Math.log 2))))))
                   chars (reduce + (map count (concat (keys tree) (keys conflicts) merged-paths)))]
               (budget/charge! merge-budget :text-work (* height chars))))]
     (let [result {:kind (cond (= ours-id theirs-id) :up-to-date
                               (= base-id ours-id) :fast-forward
                               :else :merge)
                   :base base-id :ours ours-id :theirs theirs-id
                   :tree (if merge-budget (into (sorted-map) tree) tree)
                   :conflicts (if merge-budget (into (sorted-map) conflicts) conflicts) :clean? (empty? conflicts)
     ;; the paths a content merge settled — a caller writing a merge commit
     ;; message, or a reviewer, wants to know which files were reconciled
     ;; rather than taken wholesale from one side
                   :merged (into (sorted-set) merged-paths)}]
       (budget/check! merge-budget)
       result))))
