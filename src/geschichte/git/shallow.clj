(ns geschichte.git.shallow
  "Where to cut the history a shallow client asks for, after Git's `shallow.c`.

  A cut is `{:inside oids :shallow oids}`: the commits the client gets together
  with their parents, and those it gets without."
  (:require [geschichte.git.reachable :as reachable]))

(defn- levels
  "The commits at depth 1, 2, … from `wants`, each at its smallest depth."
  [object-store wants]
  (letfn [(step [oids seen]
            (lazy-seq
             (when-let [level (seq (into [] (comp (remove seen) (distinct)) oids))]
               (cons level
                     (step (mapcat #(:parents (reachable/commit object-store %)) level)
                           (into seen level))))))]
    (step (reachable/commit-oids object-store wants) #{})))

(defn cut-at-depth
  "Keep `depth` commits along each line of history."
  [object-store wants depth]
  (let [levels (levels object-store wants)]
    {:inside (into #{} cat (take (dec depth) levels))
     :shallow (vec (first (drop (dec depth) levels)))}))

(defn current-depth
  "The smallest depth of a commit in the set `shallows`, or nil."
  [object-store wants shallows]
  (first (keep-indexed (fn [index level] (when (some shallows level) (inc index)))
                       (levels object-store wants))))

(defn cut-by
  "Keep the commits made at or after `since`, in epoch seconds, and not
  reachable from `excluded`. Either may be nil. Returns nil if none are left."
  [object-store wants since excluded]
  (let [new? (if (seq excluded)
               (into #{} (map :oid)
                     (:commits (reachable/new-commits
                                object-store
                                (reachable/commit-oids object-store wants)
                                (reachable/commit-oids object-store excluded)
                                #{})))
               (constantly true))
        kept? #(and (new? (:oid %)) (or (nil? since) (>= (:time %) since)))]
    (loop [pending (reachable/commit-oids object-store wants) seen #{} kept {}]
      (if-let [oid (first pending)]
        (if (seen oid)
          (recur (rest pending) seen kept)
          (let [{:keys [parents] :as commit} (reachable/commit object-store oid)]
            (if (kept? commit)
              (recur (into (rest pending) parents) (conj seen oid) (assoc kept oid parents))
              (recur (rest pending) (conj seen oid) kept))))
        (when (seq kept)
          (let [inside? (fn [[_ parents]] (every? #(contains? kept %) parents))]
            {:inside (into #{} (comp (filter inside?) (map key)) kept)
             :shallow (into [] (comp (remove inside?) (map key)) kept)}))))))
