(ns geschichte.lfs.store
  "The files that Git LFS pointers stand for, in a Datahike database of their own,
  one for a repository with all its branches. It keeps no history, so that a file
  can be erased for good while the commits that point to it stay as they are.

  One process uses a store at a time, through one handle from `open!`."
  (:require [datahike.api :as d]
            [geschichte.content :as content]
            [geschichte.git.object :as object]
            [geschichte.lfs :as lfs]
            [geschichte.schema :as schema]
            [hasch.core :as hasch]
            [konserve.core :as k])
  (:import [java.io InputStream]
           [java.security DigestInputStream MessageDigest]
           [java.util Date]
           [java.util.concurrent.locks Lock ReentrantReadWriteLock]))

(def ^:private attributes
  [{:db/ident :geschichte.lfs/oid :db/valueType :db.type/string :db/cardinality :db.cardinality/one :db/unique :db.unique/identity}
   {:db/ident :geschichte.lfs/size :db/valueType :db.type/long :db/cardinality :db.cardinality/one}
   {:db/ident :geschichte.lfs/content :db/valueType :db.type/ref :db/cardinality :db.cardinality/one}
   {:db/ident :geschichte.lfs/added :db/valueType :db.type/instant :db/cardinality :db.cardinality/one}
   ;; What stays of an erased file.
   {:db/ident :geschichte.lfs/erased :db/valueType :db.type/instant :db/cardinality :db.cardinality/one}
   {:db/ident :geschichte.lfs/erased-by :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   {:db/ident :geschichte.lfs/reason :db/valueType :db.type/string :db/cardinality :db.cardinality/one}
   ;; Its chunks until they are gone from the store. No store-refs: these would keep them.
   {:db/ident :geschichte.lfs/erasing :db/valueType :db.type/uuid :db/cardinality :db.cardinality/many}])

(defn beside
  "A configuration for the large files of the repository with the Datahike `config`,
  in a store next to its own. For the file backend; others need a store that the host
  chooses, with an `:id` of its own. It must be on disk or remote, as Datahike does
  not free what is in a store in memory."
  [{{:keys [backend path id] :as store} :store}]
  (when-not (= :file backend) (throw (ex-info "Choose a store for the large files" {:backend backend})))
  {:store {:backend :file :path (str path "-lfs") :id (hasch/uuid [id :geschichte/lfs])}})

(defn- entity [db oid]
  (when-let [eid (:e (first (d/datoms db :avet :geschichte.lfs/oid oid)))]
    (d/pull db [:db/id :geschichte.lfs/size :geschichte.lfs/added :geschichte.lfs/erased :geschichte.lfs/erased-by
                :geschichte.lfs/reason {:geschichte.lfs/content [:db/id :geschichte.content/id]}] eid)))

(defn info
  "What the store knows of the file `oid`: its `:size`, and when it was `:added`, or
  `:erased`, `:erased-by` whom and for which `:reason`. Nil if it never had it."
  [{:keys [conn]} oid]
  (when-let [{:geschichte.lfs/keys [size added erased erased-by reason]} (entity @conn oid)]
    (if erased
      (cond-> {:oid oid :size size :erased erased} erased-by (assoc :erased-by erased-by) reason (assoc :reason reason))
      {:oid oid :size size :added added})))

(defn files
  "The `info` of all files, also of the erased ones."
  [{:keys [conn] :as store}]
  (mapv #(info store (:v %)) (d/datoms @conn :avet :geschichte.lfs/oid)))

(defn- refuse-erased! [db oid]
  (when (:geschichte.lfs/erased (entity db oid))
    (throw (ex-info "This file was erased" {:type ::erased :oid oid}))))

(defmacro ^:private with-lock [lock & body]
  `(let [^Lock lock# ~lock]
     (.lock lock#)
     (try ~@body (finally (.unlock lock#)))))

(defn- put-tx [db oid content size]
  (refuse-erased! db oid)
  (when-not (entity db oid)
    [{:geschichte.lfs/oid oid :geschichte.lfs/size (long size) :geschichte.lfs/added (Date.)
      :geschichte.lfs/content [:geschichte.content/id content]}]))

(defn put!
  "Store the `size` bytes of `in`, a chunk at a time. Returns the `:oid` and `:size`
  for `geschichte.lfs/pointer`. With an `:oid`, the bytes must be that file, and are
  not read if the store has it. A file that was erased is not taken again."
  ([store in size] (put! store in size nil))
  ([{:keys [conn ^ReentrantReadWriteLock lock]} ^InputStream in size {:keys [oid] :as opts}]
   (with-lock (.readLock lock)
     (when oid (refuse-erased! @conn oid))
     (or (when-let [{known :geschichte.lfs/size} (when oid (entity @conn oid))]
           (when-not (= known size) (throw (ex-info "This file has another size" {:type ::mismatch :oid oid :size known})))
           {:oid oid :size known})
         (let [digest (MessageDigest/getInstance "SHA-256")
               found (volatile! nil)]
           (content/transact-stream!
            conn (DigestInputStream. in digest) size
            (fn [content]
              (vreset! found (object/bytes->hex (.digest digest)))
              (when-not (= @found (or oid @found))
                (throw (ex-info "These bytes are not that file" {:type ::mismatch :oid oid :actual @found})))
              [[:db.fn/call put-tx @found content size]])
            (dissoc opts :oid))
           {:oid @found :size size})))))

(defn open-stream
  "The bytes of the file `oid`, or `length` of them from `offset` on, which are read
  a chunk at a time. Nil if it is not there. Reading fails once the file is erased."
  (^InputStream [store oid]
   (when-let [{:keys [size erased]} (info store oid)]
     (when-not erased (open-stream store oid 0 size))))
  (^InputStream [{:keys [conn]} oid offset length]
   (when-let [id (get-in (entity @conn oid) [:geschichte.lfs/content :geschichte.content/id])]
     (content/range-stream conn id offset length))))

(defn- payloads [db content]
  (d/q '[:find [?payload ...] :in $ ?content :where [?content :geschichte.content/chunks ?chunk] [?chunk :geschichte.chunk/payload ?payload]]
       db content))

(defn- finish-erasing!
  "Remove what no file has any more from the store, and look whether it is gone."
  [{:keys [conn]}]
  (when-let [pending (seq (d/datoms @conn :aevt :geschichte.lfs/erasing))]
    ;; No other process writes here, and no `put!` of this one is under way.
    (let [result (d/gc-storage conn (Date.) {:min-age-ms 0})]
      (when (instance? clojure.lang.IDeref result)
        (let [found (deref result)] (when (instance? Throwable found) (throw found)))))
    (let [db @conn
          used? #(seq (d/q '[:find ?chunk :in $ ?payload :where [?chunk :geschichte.chunk/payload ?payload]] db %))
          left (filterv #(and (k/exists? (:store db) (:v %) {:sync? true}) (not (used? (:v %)))) pending)]
      (when (seq left)
        (throw (ex-info "Parts of erased files are still in the store" {:type ::not-erased :parts (count left)})))
      (d/transact conn (mapv (fn [{:keys [e a v]}] [:db/retract e :geschichte.lfs/erasing v]) pending)))))

(defn erase!
  "Remove the bytes of the file `oid` from the store for good, and check that they are
  gone, but for parts that other files have, too. The pointers to it stay, and so does
  the note that it was erased, `:by` whom and for which `:reason`. Backups and clones
  are not reached. Waits for uploads. Returns its `info`, nil if it was never there.

  If this is interrupted, `open!` finishes it."
  ([store oid] (erase! store oid nil))
  ([{:keys [conn ^ReentrantReadWriteLock lock] :as store} oid {:keys [by reason]}]
   (with-lock (.writeLock lock)
     (let [db @conn {:keys [db/id] :geschichte.lfs/keys [content erased]} (entity db oid)]
       (when (and id (not erased))
         (d/transact conn (cond-> [{:db/id id :geschichte.lfs/erased (Date.)
                                    :geschichte.lfs/erasing (vec (payloads db (:db/id content)))}
                                   [:db/retractEntity (:db/id content)]]
                            by (conj [:db/add id :geschichte.lfs/erased-by by])
                            reason (conj [:db/add id :geschichte.lfs/reason reason]))))
       (finish-erasing! store)
       (info store oid)))))

(defn open!
  "Open the store of the Datahike `config`, see `beside`, and make it if there is none.
  Close it with `close!`."
  [config]
  (let [config (assoc config :schema-flexibility :write :keep-history? false :commit-graph? false)]
    (when-not (d/database-exists? config) (d/create-database config))
    (let [conn (d/connect config)
          store {:conn conn :lock (ReentrantReadWriteLock.)}]
      (try
        (when (some #(% (:config @conn)) [:keep-history? :commit-graph?])
          (throw (ex-info "A store of large files must keep no history" {})))
        (when-let [missing (seq (remove (comp (d/schema @conn) :db/ident) (concat schema/schema attributes)))]
          (d/transact conn (vec missing)))
        (finish-erasing! store)
        store
        (catch Throwable error (d/release conn) (throw error))))))

(defn close! [{:keys [conn]}] (d/release conn))
