(ns geschichte.git.transfer
  "Git objects from one object store to another, in this process."
  (:require [datahike.api :as d]
            [geschichte.content :as content]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.store :as store]
            [geschichte.schema :as schema])
  (:import [java.io OutputStream]))

(defn- share-chunked!
  "Make the large files `located` in `source` known to `destination`, a branch of the
  same Datahike store: it has their chunks already."
  [destination source located]
  (let [db @(:conn source) conn (:conn destination)]
    (d/transact conn
                (into (schema/missing-git-content (schema/installed @conn))
                      (map (fn [{:geschichte.git.object/keys [content]}]
                             [:db.fn/call content/ensure-tx (content/chunked-tx (content/stored db content))]))
                      (vals located)))
    ;; It may remember that it lacked them.
    (reset! (:manifest destination) nil)))

(defn copy!
  "Copy the objects `oids` of the object store `source` to `destination`, where no ref
  changes: `receive-pack-server/update-refs!` then checks that nothing is missing.

  `:known` is a predicate for OIDs that `destination` has, as `reachable/missing`
  returns it. `:max-pack-objects` and `:delta-cache-bytes` are those of
  `store/import-pack-producer!`.

  Between branches of one Datahike store, such as a workspace and the branch it was
  forked from, large files made here are not written again, only named. Returns how
  many of these were `:shared` and how many objects were `:copied`."
  ([destination source oids] (copy! destination source oids nil))
  ([destination source oids {:keys [known] :or {known (constantly false)} :as opts}]
   (store/with-store
     destination
     (fn [destination]
       (let [oids (into [] (distinct) oids)
             shared (if (content/same-store? @(:conn source) @(:conn destination))
                      (into {} (filter (comp :geschichte.git.object/content val)) (store/locate source oids))
                      {})
             others (into [] (remove shared) oids)]
     ;; First, as commits, trees and deltas refer to them.
         (when (seq shared) (share-chunked! destination source shared))
         (when (seq others)
           (store/import-pack-producer!
            destination
            (fn [write!]
              (pack-write/write! source others
                                 (proxy [OutputStream] []
                                   (write
                                     ([value]
                                      (if (bytes? value)
                                        (write! value 0 (alength ^bytes value))
                                        (write! (byte-array [(unchecked-byte value)]) 0 1)))
                                     ([value offset length] (write! value offset length))))
                                 {:known #(or (contains? shared %) (known %))})
              nil)
            (select-keys opts [:max-pack-objects :delta-cache-bytes])))
         {:shared (count shared) :copied (count others)})))))
