(ns geschichte.git.store
  "Persistence boundary for exact Git objects in a Geschichte database."
  (:require [datahike.api :as d]
            [datahike.gc-guard :as guard]
            [geschichte.git.budget :as budget]
            [geschichte.git.cache :as cache]
            [geschichte.git.object :as object]
            [geschichte.git.pack :as pack]
            [geschichte.git.pack-index :as pack-index]
            [geschichte.git.pack-read :as pack-read]
            [geschichte.git.pack-source :as pack-source]
            [geschichte.schema :as schema]
            [geschichte.store.blob :as payload])
  (:import [java.io Closeable InputStream]
           [java.lang.ref SoftReference]
           [java.util.concurrent Callable CancellationException
            ExecutionException Executors Future]))

;; `store-id` is captured once: a connection keeps its store for life, while
;; dereferencing it may re-read the branch head from storage. `sources` holds the
;; positional pack sources this handle has opened, by pack id.
;;
;; A store may have the function `:elsewhere`, of an OID, which returns the object
;; as `read-object` does, or nil: its objects are then those, and the database only
;; has what is recorded about them. `:release` is called when it is closed. See
;; `geschichte.git.local-objects`.
(defrecord ObjectStore [conn store-id cache manifest sources owner? closed?]
  Closeable
  (close [this]
    (when (compare-and-set! closed? false true)
      (reset! manifest nil)
      (reset! sources {})
      (when-let [release (:release this)] (release))
      (when owner? (cache/close! cache)))))

;; Hosts get one with every push and may log it: its caches are large.
(defmethod print-method ObjectStore [{:keys [store-id]} ^java.io.Writer writer]
  (.write writer (str "#<ObjectStore " store-id ">")))

(defn- elapsed-ms [started]
  (/ (double (- (System/nanoTime) started)) 1000000.0))

(defn- phase-start [phase-fn phase data]
  (let [started (System/nanoTime)]
    (when phase-fn
      (phase-fn (merge {:event :start :phase phase} data)))
    started))

(defn- phase-complete [phase-fn phase started data]
  (let [duration-ms (elapsed-ms started)]
    (when phase-fn
      (phase-fn (merge {:event :complete :phase phase
                        :duration-ms duration-ms}
                       data)))
    duration-ms))

(defn open
  "Open an exact-object store over `conn`. By default it owns an independent,
  bounded cache service. Supply `:cache` to deliberately share a tenant cache;
  the caller then owns that service's lifecycle."
  ([conn] (open conn nil))
  ([conn {:keys [limits] cache-service :cache}]
   (let [owner? (nil? cache-service)]
     (->ObjectStore conn (:id (:store (:config @conn)))
                    (or cache-service (cache/create limits))
                    (atom nil) (atom {}) owner? (atom false)))))

(defn close!
  "Release references held by an object store and close its owned cache."
  [store]
  (.close ^Closeable store)
  nil)

(defn cache-stats [store]
  (cache/stats (:cache store)))

(defn- object-store? [value]
  (instance? ObjectStore value))

(defn- ensure-open! [store]
  (when @(:closed? store)
    (throw (ex-info "Git object store is closed" {}))))

(defn with-store
  "Call `f` with an ObjectStore. Existing stores are borrowed; bare Datahike
  connections receive an operation-local store that is always closed."
  [value f]
  (if (object-store? value)
    (do (ensure-open! value) (f value))
    ;; Connection acceptance keeps the ordinary Clojure API convenient while
    ;; making its cache operation-local rather than process-global. Long-lived
    ;; callers use `open` and own the returned handle explicitly.
    (let [store (open value)]
      (try (f store) (finally (close! store))))))

(def ^:private pack-selector
  [:db/id
   :geschichte.git.pack/id
   :geschichte.git.pack/size
   :geschichte.git.pack/checksum
   {:geschichte.git.pack/index-shards
    [:geschichte.git.index/prefix
     :geschichte.git.index/count
     :geschichte.git.index/payload]}
   {[:geschichte.git.pack/chunks :limit nil]
    [:geschichte.chunk/index
     :geschichte.chunk/offset
     :geschichte.chunk/size
     :geschichte.chunk/payload]}
   :geschichte.git.pack/object-format])

(defn metadata-budget-policy
  "Finite pack lookup admission limits. Merge into the caller's shared import
  policy; omitted counters in legacy partial policies remain unbounded."
  ([] (metadata-budget-policy 30000))
  ([timeout-ms]
   {:timeout-ms timeout-ms
    :limits {:pack-visits 4096 :pack-metadata-parts 1000000
             :index-bytes (* 16 1024 1024) :index-read-bytes (* 128 1024 1024)}}))

(defn- captured-packs
  "Admit pack and child metadata before pulling it. A bounded lookup scans
  lazily against one captured catalog and never builds a full manifest.

  Oldest packs come first, so a read uses an object's first copy. The delta
  bases of that copy were stored no later than itself; packs received later
  therefore cannot make a stored object unreadable, or its deltas cyclic."
  [db operation]
  (letfn [(step [rows]
            (lazy-seq
             (when-let [rows (seq rows)]
               (budget/charge! operation :pack-visits 1)
               (let [eid (:e (first rows))]
                 (doseq [attribute [:geschichte.git.pack/chunks :geschichte.git.pack/index-shards]
                         _ (d/datoms db :eavt eid attribute)]
                   (budget/charge! operation :pack-metadata-parts 1))
                 (cons (d/pull db pack-selector eid) (step (rest rows)))))))]
    (step (d/datoms db :aevt :geschichte.git.pack/id))))

(defn- refresh-manifest!
  "The `:packs`, and which blobs are `:chunked` content, of one database."
  [{:keys [conn manifest unpublished]}]
  (let [db @conn
        basis [(d/commit-id db) (:max-tx db)]
        known @manifest]
    (if (= basis (:basis known))
      known
      (reset! manifest {:basis basis
                        :packs (into (vec (captured-packs db nil)) unpublished)
                        :chunked (if (contains? (schema/installed db) :geschichte.content/blob-oid)
                                   (into #{} (map :v) (d/datoms db :aevt :geschichte.content/blob-oid))
                                   #{})}))))

(defn- known-manifest [{:keys [manifest] :as store}]
  (or @manifest (refresh-manifest! store)))

(defn- opened-source
  "This handle's positional source for `pack`. Pack ids are content-derived, so
  a source opened once stays valid for the handle's lifetime."
  [{:keys [conn store-id cache sources]} pack]
  (let [pack-id (:geschichte.git.pack/id pack)]
    (or (get @sources pack-id)
        (let [source (pack-source/stored-source conn store-id pack cache)]
          (get (swap! sources #(if (contains? % pack-id) % (assoc % pack-id source)))
               pack-id)))))

(defn- cached-pack [{:keys [store-id cache] :as store} pack]
  (let [key [store-id (:geschichte.git.pack/id pack)]]
    (assoc (cache/pack!
            cache key
            #(hash-map :objects (pack-read/resolution-cache
                                 (cache/resolution-limit cache))))
           ;; Cached entries never retain a Datahike connection. The positional
           ;; source belongs only to this operation/handle.
           :source (opened-source store pack))))

(defn- oid-prefix [oid]
  (Integer/parseInt (subs oid 0 1) 16))

(defn- index-shard [store pack prefix operation]
  (when-let [shard (some #(when (= prefix (:geschichte.git.index/prefix %)) %)
                         (:geschichte.git.pack/index-shards pack))]
    (let [{:keys [conn store-id cache]} store
          payload-id (:geschichte.git.index/payload shard)
          _ (budget/check! operation)
          loaded? (volatile! false)
          bytes (cache/chunk!
                 cache [store-id :index payload-id]
                 #(do (vreset! loaded? true)
                      (payload/get-bytes conn payload-id
                                         {:merge-budget operation :byte-limit-metric :index-bytes
                                          :read-metric :index-read-bytes})))]
      ;; Charge actual bytes even on a warm cache hit; cache capacity is not
      ;; an operation limit. The bounded payload reader also checks each read.
      (when-not @loaded? (budget/charge! operation :index-read-bytes (alength ^bytes bytes)))
      (budget/check! operation)
      (budget/bound! operation :index-bytes (alength ^bytes bytes))
      (budget/check! operation)
      (pack-index/open bytes))))

(defn- object-in-packs [store packs oid operation]
  (some (fn [pack]
          (when-let [index (index-shard store pack (oid-prefix oid) operation)]
            (when-let [{:keys [type offset]} (pack-index/lookup index oid)]
              {:geschichte.git.object/oid oid
               :geschichte.git.object/type type
               :geschichte.git.object/offset offset
               :geschichte.git.object/pack pack})))
        packs))

(defn ^:no-doc content-object
  "The blob `oid` if it is a large file made here, by its `:content`. That is what
  has its chunks, see `:geschichte.content/blob-oid`."
  [db oid]
  (when (contains? (schema/installed db) :geschichte.content/blob-oid)
    (when-let [eid (:e (first (d/datoms db :avet :geschichte.content/blob-oid oid)))]
      (let [{:geschichte.content/keys [id size]} (d/pull db [:geschichte.content/id :geschichte.content/size] eid)]
        {:geschichte.git.object/oid oid
         :geschichte.git.object/type :blob
         :geschichte.git.object/size size
         :geschichte.git.object/content id}))))

(defn- content-chunks [db id operation]
  (let [eid (:e (first (d/datoms db :avet :geschichte.content/id id)))]
    (doseq [_ (when operation (d/datoms db :eavt eid :geschichte.content/chunks))]
      (budget/charge! operation :pack-metadata-parts 1))
    (->> (d/pull db [{[:geschichte.content/chunks :limit nil] [:geschichte.chunk/index :geschichte.chunk/payload]}] eid)
         :geschichte.content/chunks
         (sort-by :geschichte.chunk/index))))

(defn- find-object
  "Where `oid` is, by a manifest. Chunks come first: they need no delta base, so a
  pack that also has the blob, as a delta of something that was a delta of it, makes
  no cycle."
  [store {:keys [packs chunked]} oid]
  (or (when (contains? chunked oid) (content-object @(:conn store) oid))
      (object-in-packs store packs oid nil)))

(defn consume-chunks!
  "Pass the bytes of an object that `locate` found as `:content` to `consume!`, one
  chunk at a time. Throws at the end if they are not the object."
  [{:keys [conn]} {:geschichte.git.object/keys [oid size content]} consume! operation]
  (let [db @conn
        digest (object/digest :sha1 :blob size)]
    (doseq [{:geschichte.chunk/keys [payload]} (content-chunks db content operation)]
      (budget/check! operation)
      (let [^bytes value (or (payload/get-bytes conn payload
                                                (cond-> {:read-db db} operation (assoc :merge-budget operation)))
                             (throw (ex-info "A chunk of a Git object is missing" {:oid oid :chunk payload})))]
        (.update digest value)
        (consume! value)))
    (when-not (= oid (object/bytes->hex (.digest digest)))
      (throw (ex-info "The chunks of a Git object are not the object" {:oid oid})))))

(defn- assemble [store {:geschichte.git.object/keys [oid size] :as found} operation]
  (budget/bound! operation :object-bytes size)
  (when (> (long size) (- Integer/MAX_VALUE 8))
    (throw (ex-info "The Git object is too large to read as a whole"
                    {:type ::object-too-large :oid oid :size size})))
  (let [out (byte-array (int size)) position (int-array 1)]
    (consume-chunks! store found
                     (fn [^bytes value]
                       (System/arraycopy value 0 out (aget position 0) (alength value))
                       (aset position 0 (+ (aget position 0) (alength value))))
                     operation)
    (assoc found :payload out :delta-depth 0)))

(defn object
  "Return Git object metadata by OID. The lookup table is loaded through the
  pack's store-ref and cached outside Datahike's indices."
  [store-or-conn oid]
  (with-store
    store-or-conn
    (fn [{:keys [elsewhere] :as store}]
      (or (when elsewhere (dissoc (elsewhere oid) :payload))
          (find-object store (known-manifest store) oid)
         ;; A peer may have published another pack since this handle populated
         ;; its manifest. A miss is the inexpensive invalidation boundary.
          (find-object store (refresh-manifest! store) oid)))))

(defn locate
  "Metadata of the stored objects among `oids`, by OID, from one reading of the
  pack catalog. Large files made here have
  `:geschichte.git.object/content`, for `consume-chunks!`."
  [store oids]
  (ensure-open! store)
  (let [manifest (refresh-manifest! store)]
    (into {} (keep #(when-let [found (find-object store manifest %)] [% found])) oids)))

(defn stored-type
  "Type of `oid` in this handle's view of the pack catalog, or nil."
  [store oid]
  (ensure-open! store)
  (:geschichte.git.object/type (or (when-let [elsewhere (:elsewhere store)] (elsewhere oid))
                                   (find-object store (known-manifest store) oid))))

(defn stored?
  "Whether this handle's view of the pack catalog contains `oid`."
  [store oid]
  (some? (stored-type store oid)))

(defn pack-layout
  "Where every entry of the stored `pack` lies, for copying entries without
  decoding them: `:source`, `:object-format`, the entries' `:limit`, and
  `pack-index/entry-layout`. Reads the whole index of the pack."
  [store {:geschichte.git.pack/keys [index-shards object-format size] :as pack}]
  (assoc (pack-index/entry-layout
          (mapv #(index-shard store pack (:geschichte.git.index/prefix %) nil)
                index-shards))
         :source (opened-source store pack)
         :object-format object-format
         :limit (- (long size) (case object-format :sha1 20 :sha256 32))))

(defn stored-size
  "Size of an object found by `locate`, read from its header."
  [store {:geschichte.git.object/keys [offset pack] known :geschichte.git.object/size}]
  (or known
      (let [{:geschichte.git.pack/keys [object-format size]} pack]
        (pack-read/object-size (opened-source store pack) offset
                               (- (long size) (case object-format :sha1 20 :sha256 32))
                               object-format))))

(declare read-object*)

(defn- read-object*
  ([store oid] (read-object* store oid nil))
  ([store oid opts]
   (budget/check! (:import-budget opts))
   (when-let [metadata (if-let [operation (:import-budget opts)]
                         ;; One exact immutable catalog, one admitted scan,
                         ;; including misses; no eager full manifest or retry.
                         (let [db @(:conn store)]
                           (or (content-object db oid)
                               (object-in-packs store (captured-packs db operation) oid operation)))
                         (or (find-object store (known-manifest store) oid)
                             (find-object store (refresh-manifest! store) oid)))]
     (when (and (:geschichte.git.object/pack metadata) (contains? (:import-seen opts #{}) oid))
       (throw (ex-info "Cyclic external Git delta base" {:oid oid})))
     (if (:geschichte.git.object/content metadata)
       (assemble store metadata (:import-budget opts))
       (let [pack (:geschichte.git.object/pack metadata)
             {pack-source :source resolution :objects} (cached-pack store pack)
             resolved
             (try
               (pack-read/resolve-at
                pack-source (:geschichte.git.object/offset metadata)
                {:object-format (:geschichte.git.pack/object-format pack)
                 :import-budget (:import-budget opts)
                 :import-depth (:import-depth opts 0)
                 :cache (when-not (:import-budget opts) resolution)
                 :resolve-ref-context
                 (fn [base-oid depth]
                   (when-let [base (read-object* store base-oid
                                                 (assoc opts :import-depth depth
                                                        :import-seen (conj (:import-seen opts #{}) oid)))]
                     {:type (:geschichte.git.object/type base)
                      :delta-depth (:delta-depth base 0)
                      :payload (:payload base)}))
                 :resolve-ref
                 (fn [base-oid]
                   (when-let [base (read-object* store base-oid)]
                     {:type (:geschichte.git.object/type base)
                      :payload (:payload base)}))})
               (catch clojure.lang.ExceptionInfo error
                 (throw
                  (ex-info
                   (ex-message error)
                   (merge (ex-data error)
                          {:oid oid
                           :indexed-offset (:geschichte.git.object/offset metadata)
                           :pack-id (:geschichte.git.pack/id pack)})
                   error))))]
         (when-not (= (:geschichte.git.object/type metadata) (:type resolved))
           (throw (ex-info "Packed Git object type mismatch"
                           {:oid oid
                            :expected (:geschichte.git.object/type metadata)
                            :actual (:type resolved)})))
         (budget/bound! (:import-budget opts) :object-bytes (alength ^bytes (:payload resolved)))
         (assoc metadata :payload (:payload resolved) :delta-depth (:delta-depth resolved 0)))))))

(defn read-object
  "Return exact Git object metadata with its lazily resolved payload."
  ([store-or-conn oid] (read-object store-or-conn oid nil))
  ([store-or-conn oid opts]
   (with-store store-or-conn
     (fn [{:keys [elsewhere] :as store}]
       (if elsewhere (elsewhere oid) (read-object* store oid opts))))))

(defn read-payload
  ([store-or-conn oid] (read-payload store-or-conn oid nil))
  ([store-or-conn oid opts] (:payload (read-object store-or-conn oid opts))))

(defn read-payload-within
  "The payload of `oid` if it has at most `max-bytes`, else `:too-large`, which only
  reads its header if the object is in this repository. Nil if there is none."
  [{:keys [elsewhere] :as store} oid max-bytes]
  (let [{:keys [payload]} (when elsewhere (elsewhere oid))
        found (when-not payload (object store oid))
        size (cond payload (alength ^bytes payload)
                   found (stored-size store found))]
    (cond (nil? size) nil
          (< (long max-bytes) (long size)) :too-large
          :else (or payload (:payload (read-object* store oid))))))

(defonce ^{:private true
           :doc "The cache of `read-packed`. Its keys name the store and immutable
  values in it; the JVM may drop it when it needs the memory."}
  shared-cache
  (atom (SoftReference. nil)))

(defn- packed-cache []
  (or (.get ^SoftReference @shared-cache)
      (locking shared-cache
        (or (.get ^SoftReference @shared-cache)
            (let [service (cache/create)]
              (reset! shared-cache (SoftReference. service))
              service)))))

(defn read-packed
  "The payload of the object `oid` in the published pack `pack-id`, or nil. For
  reading single objects at any time: other packs are only looked at when the
  object is a delta of something in one of them, and what was read is cached for
  the process."
  [conn pack-id oid opts]
  (with-open [^Closeable store (open conn {:cache (packed-cache)})]
    (when-let [pack (cache/pack! (:cache store) [(:store-id store) :description pack-id]
                                 #(d/pull @conn pack-selector [:geschichte.git.pack/id pack-id]))]
      (reset! (:manifest store) {:packs [pack] :chunked #{}})
      (read-payload store oid opts))))

(declare persist-pack! tracking-name)

(defn- commit-mapping-tx
  "Record which Git commit each Geschichte commit became. Commits that differ
  only below Git's one-second resolution share an OID; the first keeps it."
  [db commits]
  (into []
        (keep (fn [[commit-id oid]]
                (let [holder (:e (first (d/datoms db :avet :geschichte.commit/git-oid oid)))]
                  (when (or (nil? holder)
                            (= holder (:db/id (d/entity db [:geschichte.commit/id commit-id]))))
                    {:geschichte.commit/id commit-id
                     :geschichte.commit/git-oid oid}))))
        commits))

(defn- persist-graph*!
  [store {:keys [objects commits tx-data] :as graph}]
  (let [conn (:conn store)
        ;; First what the objects refer to: a stored commit counts as complete, also
        ;; if this is interrupted.
        _ (when (seq tx-data) (d/transact conn tx-data))
        present (locate store (keys objects))
        missing (into (sorted-map)
                      (remove (fn [[oid _]] (contains? present oid)))
                      objects)
        persisted
        (if (seq missing)
          (let [bytes (pack/encode missing)
                indexed (pack-read/scan (pack-source/byte-array-source bytes))]
            (persist-pack! store bytes indexed :sha1))
          0)
        mapping-tx (commit-mapping-tx @conn commits)]
    (when (seq mapping-tx) (d/transact conn mapping-tx))
    (assoc graph :persisted persisted)))

(defn persist-graph!
  "Persist a graph returned by `geschichte.git.project/project` and record each
  Geschichte commit's corresponding Git OID, after its `:tx-data` if it has any.
  Existing OIDs deduplicate."
  [store-or-conn graph]
  (with-store store-or-conn #(persist-graph*! % graph)))

(defn project!
  "Project a Geschichte commit and persist the resulting Git graph."
  ([conn commit-id] (project! conn commit-id nil))
  ([conn commit-id opts]
   ;; Resolve lazily to keep the exact-object storage boundary independent of
   ;; the higher-level Geschichte-to-Git projector. The projector itself reads
   ;; through this namespace, including pack-backed objects.
   (let [project (requiring-resolve 'geschichte.git.project/project)]
     (with-store
       (or (:object-store opts) conn)
       (fn [object-store]
         (persist-graph!
          object-store
          (project conn commit-id
                   (assoc (or opts {}) :object-store object-store))))))))

(defn- stored-base
  ([store oid] (stored-base store oid nil))
  ([store oid opts]
   (when-let [metadata (read-object* store oid opts)]
     {:type (:geschichte.git.object/type metadata)
      :delta-depth (:delta-depth metadata 0)
      :payload (:payload metadata)})))

(defn- ref-tx-data [remote refs connected?]
  (mapv (fn [{:keys [oid ref attributes]}]
          (cond-> {:geschichte.git.ref/name (tracking-name remote ref)
                   :geschichte.git.ref/source ref}
            oid (assoc :geschichte.git.ref/oid oid)
            (and oid connected?) (assoc :geschichte.git.ref/connected oid)
            (:peeled attributes)
            (assoc :geschichte.git.ref/peeled (:peeled attributes))
            (:symref-target attributes)
            (assoc :geschichte.git.ref/symref-target
                   (tracking-name remote (:symref-target attributes)))))
        refs))

(defn- same-pack? [store checksum object-format]
  (some #(and (= checksum (:geschichte.git.pack/checksum %))
              (= object-format (:geschichte.git.pack/object-format %)))
        (:packs (known-manifest store))))

(defn- scanned-index-shards [indexed object-format]
  (or (:index-shards indexed)
      (->> (:objects indexed)
           (group-by #(oid-prefix (:oid %)))
           (sort-by key)
           (map (fn [[prefix objects]]
                  {:prefix prefix :count (count objects)
                   :bytes (pack-index/encode objects object-format)})))))

(defn- settled-future [^Future future]
  (loop [interrupted? false]
    (let [[status value]
          (try
            [:value (.get future)]
            (catch InterruptedException error [:interrupted error])
            (catch ExecutionException error [:error (.getCause error)])
            (catch CancellationException error [:error error]))]
      (if (= :interrupted status)
        (recur true)
        (cond-> {:interrupted? interrupted?}
          (= :value status) (assoc :value value)
          (= :error status) (assoc :error value))))))

(defn- publish-index-shards! [conn shards opts]
  (let [parallelism (max 1 (long (or (:index-parallelism opts) 4)))
        executor (Executors/newFixedThreadPool (int parallelism))]
    (try
      (let [futures
            (mapv
             (fn [{:keys [prefix count bytes encode]}]
               (.submit executor
                        ^Callable
                        (fn []
                          (let [bytes (or bytes (encode))]
                            {:geschichte.git.index/prefix (long prefix)
                             :geschichte.git.index/count (long count)
                             :geschichte.git.index/payload
                             (payload/put! conn bytes opts)}))))
             shards)
            settled (mapv settled-future futures)
            interrupted? (some :interrupted? settled)
            error (some :error settled)]
        (when interrupted? (.interrupt (Thread/currentThread)))
        (cond
          error (throw error)
          interrupted? (throw (InterruptedException.
                               "Interrupted while publishing Git index shards"))
          :else (mapv :value settled)))
      (finally (.shutdown executor)))))

(defn- publish-pack-source!
  [store {:keys [chunks size]} indexed object-format
   {:keys [remote refs verify-refs verify] :as opts}]
  (let [conn (:conn store)
        ;; A fetch that brings nothing new still answers with an empty pack.
        duplicate? (or (zero? (:count indexed))
                       (same-pack? store (:checksum indexed) object-format))
        index-tx
        (when-not duplicate?
          (publish-index-shards! conn
                                 (scanned-index-shards indexed object-format)
                                 opts))
        pack-id (when-not duplicate?
                  (payload/content-id
                   (.getBytes (str (name object-format) ":" (:checksum indexed))
                              "UTF-8")))
        chunk-tx
        (mapv (fn [{:keys [index offset size payload]}]
                {:geschichte.chunk/index (long index)
                 :geschichte.chunk/offset (long offset)
                 :geschichte.chunk/size (long size)
                 :geschichte.chunk/payload payload})
              chunks)
        pack-tx (when-not duplicate?
                  [{:geschichte.git.pack/id pack-id
                    :geschichte.git.pack/size (long size)
                    :geschichte.git.pack/checksum (:checksum indexed)
                    :geschichte.git.pack/index-shards index-tx
                    :geschichte.git.pack/chunks chunk-tx
                    :geschichte.git.pack/object-format object-format}])
        refs? (and remote (seq refs))
        with-pack (assoc store :manifest (atom nil) :unpublished pack-tx)
        _ (when verify (verify with-pack))
        _ (when (and refs? verify-refs) (verify-refs with-pack (keep :oid refs)))
        refs-tx (when refs? (ref-tx-data remote refs (some? verify-refs)))
        tx-data (-> (if (and refs? verify-refs)
                      (schema/missing-ref-connection (schema/installed @conn))
                      [])
                    (into pack-tx) (into refs-tx))]
    (budget/check! (:import-budget opts))
    (when (seq tx-data) (d/transact conn tx-data))
    (when-not duplicate? (reset! (:manifest store) nil))
    (if duplicate? 0 (:count indexed))))

(defn import-pack-producer!
  "Import a pack supplied incrementally by `producer`.

  `producer` receives a `(write! bytes offset length)` callback and may return
  transport metadata. Pack chunks and the compact index remain protected by
  Datahike's unreferenced-write guard until one transaction publishes the pack
  and optional `:remote`/`:refs` together.

  `:verify` receives an object store that already sees the new pack. When it
  throws, the pack is not published. `:verify-refs` also receives the OIDs of
  the refs. When it throws, neither pack nor refs are published;
  otherwise the refs are recorded as connected."
  ([store-or-conn producer] (import-pack-producer! store-or-conn producer nil))
  ([store-or-conn producer opts]
   (with-store
     store-or-conn
     (fn [store]
       (budget/check! (:import-budget opts))
       (let [opts (or opts {})
             conn (:conn store)
             object-format (:object-format opts :sha1)
             sid (:store-id store)
             phase-fn (:phase-fn opts)]
         (guard/with-unreferenced-writes sid
           (let [receive-start (phase-start phase-fn :receive-pack {})
                 {:keys [write! finish!]} (pack-source/streaming-sink conn opts)
                 producer-result (producer write!)
                 descriptor (finish!)
                 receive-ms (phase-complete phase-fn :receive-pack receive-start
                                            {:pack-bytes (:size descriptor)
                                             :chunks (count (:chunks descriptor))})
                 source (pack-source/descriptor-source
                         conn (:chunks descriptor) (:size descriptor)
                         (:cache store))
                 scan-start (phase-start phase-fn :scan-pack
                                         {:pack-bytes (:size descriptor)})
                 indexed (pack-read/scan
                          source
                          (assoc opts
                                 :resolve-ref #(stored-base store % opts)
                                 :resolve-ref-context (fn [oid depth]
                                                        (stored-base store oid (assoc opts :import-depth depth)))))
                 scan-ms (phase-complete phase-fn :scan-pack scan-start
                                         {:pack-bytes (:size descriptor)
                                          :objects (:count indexed)})
                 publish-start (phase-start phase-fn :publish-pack
                                            {:objects (:count indexed)})
                 persisted (publish-pack-source! store descriptor indexed
                                                 object-format opts)
                 publish-ms (phase-complete phase-fn :publish-pack publish-start
                                            {:objects (:count indexed)
                                             :persisted persisted})]
             (cond-> (assoc (dissoc indexed :index-shards)
                            :persisted persisted
                            :timings-ms
                            (merge (:timings-ms indexed)
                                   {:receive-pack receive-ms
                                    :scan-pack scan-ms
                                    :publish-pack publish-ms}))
               (map? producer-result) (merge producer-result)))))))))

(defn- persist-pack! [store bytes indexed object-format]
  (let [conn (:conn store)
        sid (:store-id store)]
    (guard/with-unreferenced-writes sid
      (let [{:keys [write! finish!]} (pack-source/streaming-sink conn nil)
            _ (write! bytes)
            descriptor (finish!)]
        (publish-pack-source! store descriptor indexed object-format nil)))))

(defn import-pack!
  "Decode a Git pack and persist every resolved object. Thin-pack bases are read
  from existing Geschichte Git-object storage when callers do not supply them."
  ([store-or-conn bytes] (import-pack! store-or-conn bytes nil))
  ([store-or-conn bytes opts]
   (import-pack-producer!
    store-or-conn
    (fn [write!] (write! bytes))
    opts)))

(defn import-pack-stream!
  "Import a raw pack from `input` without materializing it. The caller owns and
  closes the InputStream."
  ([store-or-conn input] (import-pack-stream! store-or-conn input nil))
  ([store-or-conn ^InputStream input opts]
   (import-pack-producer!
    store-or-conn
    (fn [write!]
      (let [buffer (byte-array (* 64 1024))]
        (loop []
          (let [n (.read input buffer)]
            (cond
              (neg? n) nil
              (zero? n) (recur)
              :else (do (write! buffer 0 n) (recur)))))))
    opts)))

(defn tracking-name
  "Map a source ref into its local remote-tracking namespace."
  [remote source]
  (cond
    (= source "HEAD") (str "refs/remotes/" remote "/HEAD")
    (.startsWith ^String source "refs/heads/")
    (str "refs/remotes/" remote "/" (subs source (count "refs/heads/")))
    :else source))

(defn record-refs!
  "Record parsed ls-refs results as Git refs without materializing commits. With
  `:connected? true` the caller has checked that everything reachable from them
  is stored."
  ([conn remote refs] (record-refs! conn remote refs nil))
  ([conn remote refs {:keys [connected?]}]
   (let [tx (ref-tx-data remote refs connected?)]
     (when (seq tx)
       (d/transact conn (into (if connected?
                                (schema/missing-ref-connection (schema/installed @conn))
                                [])
                              tx)))
     (count tx))))

(defn ref-connections
  "OIDs of all recorded Git refs: `:connected` ones, from which everything
  reachable is stored, and `:unchecked` ones, by ref name."
  [conn]
  (let [db @conn
        values (fn [attribute]
                 (when (contains? (schema/installed db) attribute)
                   (into {} (map (juxt :e :v)) (d/datoms db :aevt attribute))))
        names (values :geschichte.git.ref/name)
        connected (values :geschichte.git.ref/connected)]
    (reduce (fn [result [entity oid]]
              (if (= oid (get connected entity))
                (update result :connected conj oid)
                (assoc-in result [:unchecked (names entity)] oid)))
            {:connected #{} :unchecked {}}
            (values :geschichte.git.ref/oid))))

(defn mark-connected!
  "Record that everything reachable from the refs in `{name oid}` is stored."
  [conn refs]
  (when (seq refs)
    (d/transact conn (into (schema/missing-ref-connection (schema/installed @conn))
                           (map (fn [[name oid]]
                                  {:geschichte.git.ref/name name
                                   :geschichte.git.ref/connected oid}))
                           refs))))

(defn refs
  "Return local Git ref metadata keyed by tracking-ref name."
  [conn]
  (into (sorted-map)
        (map (fn [[ref]] [(:geschichte.git.ref/name ref) ref]))
        (d/q '[:find (pull ?e [:geschichte.git.ref/name
                               :geschichte.git.ref/source
                               :geschichte.git.ref/oid
                               :geschichte.git.ref/peeled
                               :geschichte.git.ref/symref-target])
               :where [?e :geschichte.git.ref/name]] @conn)))
