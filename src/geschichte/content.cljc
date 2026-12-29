(ns geschichte.content
  "Content-addressed logical files with representation-independent storage."
  (:refer-clojure :exclude [await])
  (:require [clojure.string :as str]
            [datahike.api :as d]
            [datahike.blob :as blob]
            [datahike.gc-guard :as guard]
            [datahike.store :as store]
            [geschichte.async :as execution]
            [geschichte.query :as query]
            [geschichte.bytes :as bytes]
            [geschichte.budget :as budget]
            [geschichte.merge.delta :as merge-delta]
            [geschichte.chunk :as chunk]
            [geschichte.diff :as diff]
            [geschichte.schema :as schema]
            [geschichte.store.blob :as payload]
            [is.simm.partial-cps.async :refer [await]]
            #?(:clj [clojure.edn :as edn]
               :cljs [cljs.reader :as edn])
            #?@(:clj [[geschichte.git.object :as git-object]
                      [geschichte.git.store :as git-store]
                      [hasch.platform :as hasch-platform]]))
  #?(:cljs (:require-macros [geschichte.macros :refer [async+sync]]
                            [is.simm.partial-cps.async :refer [async]]))
  #?(:clj (:require [geschichte.macros :refer [async+sync]]
                    [is.simm.partial-cps.async :refer [async]]
                    [clojure.java.io :as io]))
  #?(:clj (:import [java.io ByteArrayInputStream File FileInputStream FilterInputStream InputStream OutputStream
                    SequenceInputStream]
                   [java.nio ByteBuffer]
                   [java.nio.charset CharacterCodingException CodingErrorAction
                    StandardCharsets]
                   [java.security DigestInputStream MessageDigest]
                   [java.util Arrays Enumeration])))

(def default-options
  {:max-delta-depth 8
   :delta-ratio 0.8
   :chunk-threshold (* 4 1024 1024)
   :chunk-min-size (:chunk-min-size chunk/default-options)
   :chunk-size (:chunk-size chunk/default-options)
   :chunk-max-size (:chunk-max-size chunk/default-options)})

(def stop-consumption
  "Consumer return value that stops `consume-by-id!` after the current chunk."
  ::stop-consumption)

(def ^:private content-pattern
  [:db/id :geschichte.content/id
   :geschichte.content/kind :geschichte.content/payload
   :geschichte.content/depth :geschichte.content/size
   :geschichte.content/chunking-algorithm
   :geschichte.content/chunking-version
   :geschichte.content/chunk-min-size
   :geschichte.content/chunk-size
   :geschichte.content/chunk-max-size
   {[:geschichte.content/chunks :limit nil]
    [:geschichte.chunk/index :geschichte.chunk/offset
     :geschichte.chunk/payload
     :geschichte.chunk/size]}
   {:geschichte.content/base [:geschichte.content/id]}])

(defn- content-entity
  ([db id] (content-entity db id nil))
  ([db id opts]
   (query/view '[:find (pull ?e pattern) .
                 :in $ ?id pattern
                 :where [?e :geschichte.content/id ?id]]
               [db id (query/with-git-content db content-pattern)] opts)))

(defn- bounded-content-entity [db id operation]
  (when-let [entity (d/pull db (query/with-git-content
                                 db [:db/id :geschichte.content/id
                                     :geschichte.content/kind :geschichte.content/payload
                                     :geschichte.content/depth :geschichte.content/size
                                     {:geschichte.content/base [:geschichte.content/id]}])
                            [:geschichte.content/id id])]
    (let [chunks
          (reduce (fn [out datom]
                    (budget/charge! operation :content-parts 1)
                    (conj out (d/pull db [:geschichte.chunk/index :geschichte.chunk/offset
                                          :geschichte.chunk/payload :geschichte.chunk/size]
                                      (:v datom))))
                  [] (d/datoms db :eavt (:db/id entity) :geschichte.content/chunks))]
      (assoc entity :geschichte.content/chunks chunks))))

(defn- ordered-chunks [entity]
  (sort-by :geschichte.chunk/index (:geschichte.content/chunks entity)))

(defn- checked-payload [conn id opts]
  (async+sync (:sync? opts)
              (async
               (let [value (await (payload/get-bytes conn id opts))
                     actual (blob/blob-id value)]
                 (when-not (= id actual)
                   (throw (ex-info "Chunk hash mismatch"
                                   {:chunk id :actual actual})))
                 value))))

(defn- strict-utf8 [value]
  #?(:clj
     (try
       (let [decoder (doto (.newDecoder StandardCharsets/UTF_8)
                       (.onMalformedInput CodingErrorAction/REPORT)
                       (.onUnmappableCharacter CodingErrorAction/REPORT))
             text (str (.decode decoder (ByteBuffer/wrap value)))]
         (when-not (str/includes? text "\u0000") text))
       (catch CharacterCodingException _ nil))
     :cljs
     (try
       (let [text (.decode (js/TextDecoder. "utf-8" #js {:fatal true}) value)]
         (when-not (str/includes? text "\u0000") text))
       (catch :default _ nil))))

(defn- line-delta [base target]
  (let [result (diff/diff-text base target)]
    {:final-newline? (:b-final-newline? result)
     :edits
     (mapv (fn [{:keys [op b-start b-count] :as edit}]
             (cond-> (select-keys edit [:op :a-start :a-count :b-start :b-count])
               (= :insert op)
               (assoc :lines (subvec (:b-lines result)
                                     b-start (+ b-start b-count)))))
           (:edits result))}))

(defn- apply-line-delta [base {:keys [edits final-newline?]}]
  (let [base-lines (:lines (diff/text-lines base))
        target-lines
        (persistent!
         (reduce (fn [out {:keys [op a-start a-count lines]}]
                   (case op
                     :equal (reduce conj! out
                                    (subvec base-lines a-start (+ a-start a-count)))
                     :delete out
                     :insert (reduce conj! out lines)))
                 (transient []) edits))]
    (str (str/join "\n" target-lines)
         (when final-newline? "\n"))))

(defn- git-blob
  "The bytes of content that is a blob in a Git pack."
  [conn {:geschichte.content/keys [id git-oid git-pack]} opts]
  #?(:clj (or (git-store/read-packed (or (some-> (:read-db opts) atom) conn)
                                     (:geschichte.git.pack/id git-pack) git-oid
                                     {:import-budget (:merge-budget opts)})
              (throw (ex-info "Missing Git object of content" {:content id :oid git-oid})))
     :cljs (throw (ex-info "This content is in a Git pack, which only the JVM can read; check it out there with :copy-contents? true"
                           {:type ::git-pack :content id :oid git-oid :pack git-pack}))))

(declare read-by-id)

(defn- decode [conn entity opts]
  (async+sync (:sync? opts)
              (async
               (let [stored
                     (when-let [payload-id (:geschichte.content/payload entity)]
                       (await (payload/get-bytes conn payload-id opts)))]
                 (case (:geschichte.content/kind entity)
                   :git (let [value (git-blob conn entity opts)]
                          (budget/charge! (:merge-budget opts) :content-decoded-bytes (bytes/length value))
                          value)
                   :full (do (budget/charge! (:merge-budget opts) :content-decoded-bytes (bytes/length stored)) stored)
                   :chunks
                   (loop [remaining (seq (ordered-chunks entity))
                          values [] size 0]
                     (if-let [chunk (first remaining)]
                       (let [value (await (checked-payload conn (:geschichte.chunk/payload chunk) opts))
                             n (bytes/length value)]
                         (budget/bound! (:merge-budget opts) :object-bytes (+ size n))
                         (budget/charge! (:merge-budget opts) :content-decoded-bytes n)
                         (recur (next remaining) (conj values value) (+ size n)))
                       (do (budget/check! (:merge-budget opts))
                           (apply bytes/concat-bytes values))))
                   :line-delta
                   (let [base-id
                         (get-in entity
                                 [:geschichte.content/base
                                  :geschichte.content/id])
                         base (strict-utf8
                               (await (read-by-id conn base-id opts)))
                         text (if (:merge-budget opts) (bytes/decode-utf8-strict stored) (bytes/decode-utf8 stored))]
                     (if-let [operation (:merge-budget opts)]
                       (bytes/utf8 (merge-delta/decode operation base text))
                       (bytes/utf8 (apply-line-delta base (edn/read-string text)))))
                   (throw (ex-info "Unknown content representation"
                                   {:content (:geschichte.content/id entity)
                                    :kind (:geschichte.content/kind entity)})))))))

(defn read-by-id
  "Reconstruct and validate logical content bytes.

  The two-argument JVM API remains synchronous. ClojureScript returns a
  partial-cps computation; pass execution options explicitly when composing."
  ([conn id] (read-by-id conn id nil))
  ([conn id provided-opts]
   (let [opts (execution/opts provided-opts)
         conn (atom @conn)
         operation (:merge-budget opts)
         opts (if operation (assoc opts :read-db (or (:read-db opts) @conn)) opts)]
     (when id
       (when operation
         (budget/charge! operation :content-visits 1)
         (budget/bound! operation :content-depth (inc (or (:content-depth opts) 0)))
         (when (contains? (:content-seen opts) id)
           (throw (ex-info "Cyclic content representation" {:type ::content-cycle :content id}))))
       (async+sync (:sync? opts)
                   (async
                    (let [opts (if operation
                                 (-> opts (update :content-depth (fnil inc 0))
                                     (update :content-seen (fnil conj #{}) id)) opts)
                          entity (or (if operation
                                       (bounded-content-entity (:read-db opts) id operation)
                                       (await (content-entity @conn id opts)))
                                     (throw (ex-info "Unknown content"
                                                     {:content id})))
                          _ (budget/bound! operation :object-bytes (:geschichte.content/size entity))
                          value (await (decode conn entity opts))
                          actual (blob/blob-id value)
                          _ (budget/check! operation)]
                      (when-not (= id actual)
                        (throw (ex-info "Content hash mismatch"
                                        {:content id :actual actual})))
                      value)))))))

(defn info
  "Return representation metadata without loading the physical payload."
  ([conn id] (info conn id {:sync? true}))
  ([conn id opts]
   (async+sync (not (false? (:sync? opts)))
               (async (dissoc (await (content-entity @conn id opts)) :db/id)))))

(defn consume-by-id!
  "Pass logical content to `consume!` one bounded byte buffer at a time.

  Chunked values invoke the consumer in manifest order; full values and deltas
  invoke it once. Returning `stop-consumption` prevents loading later chunks.
  In CLJS the default consumer is synchronous. Set
  `:async-consumer? true` when the consumer returns a partial-cps computation
  (for example while waiting for Node stream drain or a browser WritableStream
  promise). Returns a partial-cps computation on CLJS and a direct value on JVM."
  ([conn id consume!] (consume-by-id! conn id consume! nil))
  ([conn id consume! provided-opts]
   (let [opts (execution/opts provided-opts)]
     (async+sync (:sync? opts)
                 (async
                  (let [conn (atom @conn)
                        entity (or (await (content-entity @conn id opts))
                                   (throw (ex-info "Unknown content"
                                                   {:content id})))]
                    (if (= :chunks (:geschichte.content/kind entity))
                      (loop [remaining (seq (ordered-chunks entity))]
                        (when-let [chunk (first remaining)]
                          (let [value
                                (await
                                 (checked-payload
                                  conn (:geschichte.chunk/payload chunk) opts))]
                            (let [result (if (:async-consumer? opts)
                                           (await (consume! value))
                                           (consume! value))]
                              (when-not (= stop-consumption result)
                                (recur (next remaining)))))))
                      (let [value (await (read-by-id conn id opts))]
                        (if (:async-consumer? opts)
                          (await (consume! value))
                          (consume! value))))
                    true))))))

#?(:clj
   (defn blob-oid
     "The id as a Git blob of the content `id`, which is stored in chunks. Reads one of
     them at a time. Throws if together they are not that content: Git would take
     whatever they are."
     [conn id]
     (let [conn (atom @conn)
           {:geschichte.content/keys [size blob-oid] :as entity} (info conn id)]
       (or blob-oid
           (let [^MessageDigest digest (git-object/digest :sha1 :blob size)
                 counted (volatile! 0)
                 values (.iterator ^Iterable
                         (eduction (map (fn [{:geschichte.chunk/keys [payload]}]
                                          (let [value ^bytes (checked-payload conn payload execution/default-opts)]
                                            (vswap! counted + (alength value))
                                            (ByteArrayInputStream. value))))
                                   (ordered-chunks entity)))
                 in (DigestInputStream. (SequenceInputStream. (reify Enumeration
                                                                (hasMoreElements [_] (.hasNext values))
                                                                (nextElement [_] (.next values))))
                                        digest)
                 actual (blob/blob-id in)]
             (when-not (= id actual)
               (throw (ex-info "Reconstructed content hash mismatch" {:expected id :actual actual})))
             (when-not (= size @counted)
               (throw (ex-info "Reconstructed content size mismatch" {:content id :expected size :actual @counted})))
             (git-object/bytes->hex (.digest digest)))))))

(defn- range-integer? [value]
  #?(:clj (and (integer? value) (<= 0 value Long/MAX_VALUE))
     :cljs (and (number? value) (js/Number.isSafeInteger value) (<= 0 value))))

(defn- range-chunks
  "Validate the complete logical manifest before reading any payload."
  [entity logical-size]
  (let [chunks (or (:geschichte.content/chunks entity) [])
        invalid! #(throw (ex-info "Invalid content chunk manifest"
                                  {:content (:geschichte.content/id entity)}))]
    (when-not (and (coll? chunks)
                   (every? #(and (range-integer? (:geschichte.chunk/index %))
                                 (range-integer? (:geschichte.chunk/offset %))
                                 (range-integer? (:geschichte.chunk/size %))
                                 (pos? (:geschichte.chunk/size %))
                                 (uuid? (:geschichte.chunk/payload %))) chunks))
      (invalid!))
    (let [ordered (vec (sort-by :geschichte.chunk/index chunks))]
      (loop [remaining (seq ordered) index 0 offset 0]
        (if-let [chunk (first remaining)]
          (let [size (:geschichte.chunk/size chunk)]
            (when-not (and (= index (:geschichte.chunk/index chunk))
                           (= offset (:geschichte.chunk/offset chunk))
                           (<= size (- logical-size offset)))
              (invalid!))
            (recur (next remaining) (inc index) (+ offset size)))
          (when-not (= offset logical-size) (invalid!))))
      ordered)))

(defn- checked-range
  "The chunks in order of an `entity` that is stored in chunks, once it is sure that the
  range is in the content and its metadata make sense."
  [{:geschichte.content/keys [id size kind] :as entity} offset length]
  (when-not (and (range-integer? offset) (range-integer? length) (range-integer? size)
                 (<= offset size) (<= length (- size offset)))
    (throw (ex-info "Logical content range is outside the file"
                    {:content id :offset offset :length length :size size})))
  (when-not (#{:chunks :full :line-delta :git} kind)
    (throw (ex-info "Unknown content representation" {:content id :kind kind})))
  (when (= :chunks kind) (range-chunks entity size)))

(defn consume-range-by-id!
  "Pass exactly `length` logical bytes starting at `offset` to `consume!`.

   Chunked content fetches only overlapping payloads, validating the entire
   manifest and each selected chunk's hash/size. It does not recompute the
   complete logical content hash; the DB manifest is the trusted index.
   Other content reconstructs and verifies the whole value before slicing,
   which can be large for historical or custom-threshold representations.

   Uses one immutable DB snapshot. Empty ranges validate metadata but fetch no
   payload and do not invoke the consumer. Return `stop-consumption` to stop
   after the current slice; `:async-consumer?` has the same partial-CPS contract
   as `consume-by-id!`. Callers retain authority, lifetime and GC protection."
  ([conn id offset length consume!]
   (consume-range-by-id! conn id offset length consume! nil))
  ([conn id offset length consume! provided-opts]
   (when-not (and (uuid? id) (range-integer? offset) (range-integer? length) (ifn? consume!))
     (throw (ex-info "Invalid logical content range" {:content id :offset offset :length length})))
   (let [opts (execution/opts provided-opts)]
     (async+sync (:sync? opts)
                 (async
                  (let [snapshot (atom @conn)
                        entity (or (await (content-entity @snapshot id opts))
                                   (throw (ex-info "Unknown content" {:content id})))
                        size (:geschichte.content/size entity)
                        kind (:geschichte.content/kind entity)
                        chunks (checked-range entity offset length)
                        end (+ offset length)]
                    (when (pos? length)
                      (if (= :chunks kind)
                        (loop [remaining (seq (filter #(and (< (:geschichte.chunk/offset %) end)
                                                            (> (+ (:geschichte.chunk/offset %)
                                                                  (:geschichte.chunk/size %)) offset)) chunks))]
                          (when-let [chunk (first remaining)]
                            (let [value (await (checked-payload snapshot (:geschichte.chunk/payload chunk) opts))
                                  start (:geschichte.chunk/offset chunk)
                                  chunk-size (:geschichte.chunk/size chunk)
                                  _ (when-not (= chunk-size (bytes/length value))
                                      (throw (ex-info "Content chunk size mismatch" {:content id :index (:geschichte.chunk/index chunk)})))
                                  slice (bytes/slice value (max 0 (- offset start)) (min chunk-size (- end start)))
                                  result (if (:async-consumer? opts)
                                           (await (consume! slice))
                                           (consume! slice))]
                              (when-not (= stop-consumption result)
                                (recur (next remaining))))))
                        (let [value (await (read-by-id snapshot id opts))
                              _ (when-not (= size (bytes/length value))
                                  (throw (ex-info "Logical content size mismatch" {:content id})))
                              slice (bytes/slice value offset end)]
                          (if (:async-consumer? opts)
                            (await (consume! slice))
                            (consume! slice)))))
                    true))))))

#?(:clj
   (defn range-stream
     "The `length` logical bytes from `offset` on as an InputStream, which reads one
     chunk at a time. Checks what `consume-range-by-id!` checks."
     ^InputStream [conn id offset length]
     (let [conn (atom @conn)
           {:geschichte.content/keys [kind] :as entity}
           (or (content-entity @conn id) (throw (ex-info "Unknown content" {:content id})))
           chunks (checked-range entity offset length)
           end (+ (long offset) (long length))
           ;; Functions that read one part each.
           remaining (volatile!
                      (cond
                        (zero? (long length)) nil
                        (= :chunks kind)
                        (for [{:geschichte.chunk/keys [index payload] start :geschichte.chunk/offset known :geschichte.chunk/size}
                              chunks
                              :when (and (< (long start) end) (> (+ (long start) (long known)) (long offset)))]
                          (fn []
                            (let [value ^bytes (checked-payload conn payload execution/default-opts)
                                  from (max 0 (- (long offset) (long start)))]
                              (when-not (= known (alength value))
                                (throw (ex-info "Content chunk size mismatch" {:content id :index index})))
                              (ByteArrayInputStream. value from (- (min (long known) (- end (long start))) from)))))
                        :else [(fn []
                                 (let [value ^bytes (read-by-id conn id)]
                                   (when-not (= (:geschichte.content/size entity) (alength value))
                                     (throw (ex-info "Logical content size mismatch" {:content id})))
                                   (ByteArrayInputStream. value (int offset) (int length))))]))
           current (volatile! (ByteArrayInputStream. (byte-array 0)))
           advance! (fn [] (when-let [[part] (seq @remaining)]
                             (vswap! remaining rest)
                             (vreset! current (part))))]
       (proxy [InputStream] []
         (read
           ([] (loop []
                 (let [value (.read ^InputStream @current)]
                   (if (and (neg? value) (advance!)) (recur) value))))
           ([buffer] (.read ^InputStream this buffer 0 (alength ^bytes buffer)))
           ([buffer start wanted]
            (if (zero? (int wanted))
              0
              (loop []
                (let [found (.read ^InputStream @current ^bytes buffer (int start) (int wanted))]
                  (if (and (neg? found) (advance!)) (recur) found))))))
         (close [] (vreset! remaining nil) (vreset! current (ByteArrayInputStream. (byte-array 0))))))))

(defn- choose-representation [conn value base-id provided-opts]
  (let [opts (merge default-options (execution/opts provided-opts))]
    (async+sync (:sync? opts)
                (async
                 (let [{:keys [max-delta-depth delta-ratio]} opts
                       base-entity (when base-id (content-entity @conn base-id))
                       base-depth (:geschichte.content/depth base-entity 0)
                       base-text
                       (when (and base-entity (< base-depth max-delta-depth))
                         (strict-utf8
                          (await (read-by-id conn base-id opts))))
                       target-text (strict-utf8 value)
                       delta (when (and base-text target-text)
                               (line-delta base-text target-text))
                       delta-bytes (when delta (bytes/utf8 (pr-str delta)))]
                   (if (and delta-bytes
                            (< (bytes/length delta-bytes)
                               (* delta-ratio (max 1 (bytes/length value)))))
                     {:kind :line-delta :bytes delta-bytes :base base-id
                      :depth (inc base-depth)}
                     {:kind :full :bytes value :depth 0}))))))

(defn- raw-transact [conn tx-data opts]
  #?(:clj (if (:sync? opts)
            (d/transact conn tx-data)
            (d/transact! conn tx-data))
     :cljs (if (:sync? opts)
             (throw (ex-info "Synchronous Datahike transactions are unavailable in CLJS"
                             {}))
             (d/transact! conn tx-data))))

(defn- transact-data [conn tx-data opts]
  (async+sync (:sync? opts)
              (async
               (await
                (execution/io-result (raw-transact conn tx-data opts) opts)))))

(defn- store-id [conn]
  (:id (:store (:config @conn))))

(defn- chunk-metadata [compiled chunks]
  {:geschichte.content/kind :chunks
   :geschichte.content/chunks chunks
   :geschichte.content/chunking-algorithm (:chunking-algorithm compiled)
   :geschichte.content/chunking-version (long (:chunking-version compiled))
   :geschichte.content/chunk-min-size (long (:chunk-min-size compiled))
   :geschichte.content/chunk-size (long (:chunk-size compiled))
   :geschichte.content/chunk-max-size (long (:chunk-max-size compiled))})

(defn ^:no-doc stored
  "What `db` has about the content `id`, for `entity-tx`, or nil."
  [db id]
  (when-let [eid (:e (first (d/datoms db :avet :geschichte.content/id id)))]
    (d/pull db (query/with-git-content db content-pattern) eid)))

(defn ^:no-doc stored-chunks
  "`stored` if the content is kept in chunks, else nil. The budget `operation`, which
  may be nil, counts them before they are read."
  [db id operation]
  (let [eid (:e (first (d/datoms db :avet :geschichte.content/id id)))]
    (when (and eid (= :chunks (:v (first (d/datoms db :eavt eid :geschichte.content/kind)))))
      (budget/charge! operation :content-visits 1)
      (doseq [_ (when operation (d/datoms db :eavt eid :geschichte.content/chunks))]
        (budget/charge! operation :content-parts 1))
      (stored db id))))

(defn ^:no-doc entity-tx
  "The content `entity` of one database as it is transacted in another, which has
  the entities it refers to."
  [entity]
  (let [base-id (get-in entity [:geschichte.content/base :geschichte.content/id])
        pack-id (get-in entity [:geschichte.content/git-pack :geschichte.git.pack/id])
        chunks (mapv #(dissoc % :db/id) (:geschichte.content/chunks entity))]
    (cond-> (dissoc entity :db/id :geschichte.content/base :geschichte.content/git-pack
                    :geschichte.content/chunks)
      pack-id (assoc :geschichte.content/git-pack [:geschichte.git.pack/id pack-id])
      base-id (assoc :geschichte.content/base [:geschichte.content/id base-id])
      (seq chunks) (assoc :geschichte.content/chunks chunks))))

(defn ^:no-doc same-store?
  "Whether two databases are branches or versions of one store, so that one can refer
  to the payloads of the other."
  [db other]
  (let [identity-of #(some-> (get-in % [:config :store]) store/store-identity)]
    (boolean (some->> (identity-of db) (= (identity-of other))))))

(defn ^:no-doc chunked-tx
  "Of the content `entity`, only what its chunks are and what Git calls them."
  [entity]
  (assoc (dissoc entity :geschichte.content/payload :geschichte.content/base
                 :geschichte.content/git-oid :geschichte.content/git-pack)
         :geschichte.content/kind :chunks :geschichte.content/depth 0))

(defn ^:no-doc ensure-tx
  "Transaction function: make `db` have the chunked content `entity` and what Git
  calls it. It must decide in the writer, as chunks written twice would double the
  file. Content that `db` has in another representation keeps that, beside the
  chunks that Git clients are sent."
  [db {:geschichte.content/keys [id blob-oid] :as entity}]
  (let [{:geschichte.content/keys [kind chunks] :as known} (stored db id)]
    (cond
      (nil? kind) [(entity-tx entity)]
      (not (or (= :chunks kind) (seq chunks)))
      [(dissoc (entity-tx entity) :geschichte.content/kind :geschichte.content/payload
               :geschichte.content/base :geschichte.content/depth)]
      (and blob-oid (nil? (:geschichte.content/blob-oid known)))
      [{:geschichte.content/id id :geschichte.content/blob-oid blob-oid}]
      :else [])))

(defn- publication-tx
  "The new contents `entities`, then `tx-data`. Others may be saving the same."
  [db entities tx-data]
  (into (if (some #(or (:geschichte.content/git-oid %) (:geschichte.content/blob-oid %)) entities)
          (schema/missing-git-content (schema/installed db))
          [])
        cat [(map #(if (= :chunks (:geschichte.content/kind %)) [:db.fn/call ensure-tx %] %) entities)
             tx-data]))

(defn- store-byte-chunks! [conn value compiled opts]
  (async+sync (:sync? opts)
              (async
               (loop [index 0
                      remaining (seq (chunk/ranges value compiled))
                      chunks []]
                 (if-let [[start end] (first remaining)]
                   (let [value (bytes/slice value start end)
                         payload-id (await (payload/put! conn value opts))]
                     (recur (inc index) (next remaining)
                            (conj chunks
                                  {:geschichte.chunk/index (long index)
                                   :geschichte.chunk/offset (long start)
                                   :geschichte.chunk/payload payload-id
                                   :geschichte.chunk/size
                                   (long (- end start))})))
                   chunks)))))

(defn transact-content!
  "Ensure logical bytes exist, then transact metadata referencing their entity.

  `tx-fn` receives the logical content UUID. Payload publication and the
  Datahike transaction share the store-ref GC guard. Returns the UUID directly
  on the JVM and a partial-cps computation in ClojureScript."
  ([conn value base-id tx-fn]
   (transact-content! conn value base-id tx-fn nil))
  ([conn value base-id tx-fn provided-opts]
   (let [opts (execution/opts provided-opts)
         id (blob/blob-id value)]
     (if (content-entity @conn id)
       (async+sync (:sync? opts)
                   (async
                    (await (transact-data conn (vec (tx-fn id)) opts))
                    id))
       (let [sid (store-id conn)
             token (guard/writing! sid)]
         (execution/with-finalizer
           (fn []
             (async+sync (:sync? opts)
                         (async
                          (let [logical-size (bytes/length value)
                                {:keys [chunk-threshold] :as chunk-opts}
                                (merge default-options opts)
                                chunked? (>= logical-size chunk-threshold)
                                compiled (when chunked?
                                           (chunk/options chunk-opts))
                                chunks (when chunked?
                                         (await (store-byte-chunks!
                                                 conn value compiled opts)))
                                representation
                                (when-not chunked?
                                  (await (choose-representation
                                          conn value base-id opts)))
                                {kind :kind stored-value :bytes
                                 base :base depth :depth} representation
                                payload-id (when stored-value
                                             (await (payload/put!
                                                     conn stored-value opts)))
                                entity (if chunked?
                                         (merge
                                          {:geschichte.content/id id
                                           :geschichte.content/depth 0
                                           :geschichte.content/size (long logical-size)}
                                          (chunk-metadata compiled chunks))
                                         (cond->
                                          {:geschichte.content/id id
                                           :geschichte.content/kind kind
                                           :geschichte.content/payload payload-id
                                           :geschichte.content/depth (long depth)
                                           :geschichte.content/size (long logical-size)}
                                           base
                                           (assoc :geschichte.content/base
                                                  [:geschichte.content/id base])))]
                            (await
                             (transact-data
                              conn (publication-tx @conn [entity] (tx-fn id)) opts))
                            id))))
           #(guard/done! sid token)
           opts))))))

#?(:clj
   (defn- git-representation
     "How to refer to a value that is the Git object `oid` of `pack`, or nil if
     the pack isn't published in `db`."
     [db {:keys [oid pack]}]
     (when (and oid pack (:db/id (d/entity db [:geschichte.git.pack/id pack])))
       {:geschichte.content/kind :git
        :geschichte.content/git-oid oid
        :geschichte.content/git-pack [:geschichte.git.pack/id pack]
        :geschichte.content/depth 0})))

#?(:clj
   (defn transact-content-batch!
     "Ensure multiple logical byte values exist and publish all metadata in one
     Datahike transaction. Each item is `{:value bytes :base-id uuid :tx-fn f}`;
     `tx-fn` receives its content UUID. Blob writes remain protected by one
     store-ref GC guard until the combined transaction commits.

     An item whose value is a blob in a stored Git pack says so with
     `:git {:oid oid :pack pack-id}`. It is then not stored again, unless it is
     large enough for chunks, which can be read by range. An item with an `:id` in
     place of a value is content that `conn` has.

     This JVM bulk boundary is intended for imports and checkouts. The portable
     single-content API remains the reference path for asynchronous CLJS hosts."
     ([conn items] (transact-content-batch! conn items nil))
     ([conn items provided-opts]
      (let [opts (execution/opts provided-opts)]
        (when-not (:sync? opts)
          (throw (ex-info "Asynchronous JVM batch ingestion is not implemented"
                          {})))
        (let [sid (store-id conn)
              token (guard/writing! sid)]
          (try
            (let [{:keys [entities publications ids]}
                  (reduce
                   (fn [{:keys [prepared] :as result}
                        {:keys [value base-id tx-fn git] :as item}]
                     (let [id (if (nil? value) (:id item) (blob/blob-id value))
                           known? (or (contains? prepared id)
                                      (content-entity @conn id))
                           _ (when (and (nil? value) (not known?))
                               (throw (ex-info "Unknown content" {:content id})))
                           [entity prepared]
                           (if known?
                             [nil prepared]
                             (let [logical-size (bytes/length value)
                                   {:keys [chunk-threshold] :as chunk-opts}
                                   (merge default-options opts)
                                   chunked? (>= logical-size chunk-threshold)
                                   compiled (when chunked?
                                              (chunk/options chunk-opts))
                                   chunks (when chunked?
                                            (store-byte-chunks!
                                             conn value compiled opts))
                                   git-content (when-not chunked?
                                                 (git-representation @conn git))
                                   representation
                                   (when-not (or chunked? git-content)
                                     (choose-representation
                                      conn value base-id opts))
                                   {kind :kind stored-value :bytes
                                    base :base depth :depth} representation
                                   payload-id (when stored-value
                                                (payload/put!
                                                 conn stored-value opts))
                                   entity
                                   (cond
                                     chunked?
                                     (merge
                                      {:geschichte.content/id id
                                       :geschichte.content/depth 0
                                       :geschichte.content/size
                                       (long logical-size)}
                                      (chunk-metadata compiled chunks))
                                     git-content
                                     (assoc git-content
                                            :geschichte.content/id id
                                            :geschichte.content/size (long logical-size))
                                     :else
                                     (cond->
                                      {:geschichte.content/id id
                                       :geschichte.content/kind kind
                                       :geschichte.content/payload payload-id
                                       :geschichte.content/depth (long depth)
                                       :geschichte.content/size
                                       (long logical-size)}
                                       base
                                       (assoc :geschichte.content/base
                                              [:geschichte.content/id base])))]
                               [entity (assoc prepared id true)]))]
                       (cond-> (-> result
                                   (assoc :prepared prepared)
                                   (update :publications into (tx-fn id))
                                   (update :ids conj id))
                         entity (update :entities conj entity))))
                   {:prepared {} :entities [] :publications [] :ids []}
                   items)
                  tx-data (publication-tx @conn entities publications)]
              (when (seq tx-data) (d/transact conn tx-data))
              ids)
            (finally (guard/done! sid token))))))))

#?(:clj
   (defn- chunking-input-stream
     "Wrap `source`, publishing exactly the bytes returned by each read as chunks.
     Returns `[stream flush!]`; `flush!` publishes the final partial chunk."
     [conn source compiled opts]
     (let [max-size (:chunk-max-size compiled)
           state (volatile! {:buffer (byte-array (int max-size))
                             :used 0
                             :index 0
                             :offset 0
                             :detector chunk/initial-state
                             :chunks []})
           publish! (fn [buffer size]
                      (let [{:keys [index offset chunks]} @state
                            value (Arrays/copyOf ^bytes buffer (int size))
                            payload-id (payload/put! conn value opts)]
                        (vswap! state assoc
                                :buffer (byte-array (int max-size))
                                :used 0
                                :index (inc index)
                                :offset (+ offset size)
                                :chunks
                                (conj chunks
                                      {:geschichte.chunk/index (long index)
                                       :geschichte.chunk/offset (long offset)
                                       :geschichte.chunk/payload payload-id
                                       :geschichte.chunk/size (long size)}))))
           capture! (fn [^bytes input offset length]
                      (let [{next-detector :state cuts :cuts}
                            (chunk/scan (:detector @state) input offset length compiled)
                            end (+ offset length)]
                        (loop [cursor offset remaining (seq cuts)]
                          (let [segment-end (or (first remaining) end)
                                n (- segment-end cursor)
                                {:keys [buffer used]} @state]
                            (when (pos? n)
                              (System/arraycopy input (int cursor) buffer (int used) (int n))
                              (vswap! state update :used + n))
                            (if remaining
                              (do
                                (publish! (:buffer @state) (:used @state))
                                (recur segment-end (next remaining)))
                              (vswap! state assoc :detector next-detector))))))
           stream (proxy [FilterInputStream hasch.benc.PHashCoercion] [source]
                    (_coerce [md-create-fn _write-handlers]
                      (hasch-platform/input-stream->binary-coercion
                       this md-create-fn))
                    (read
                      ([]
                       (let [value (.read ^java.io.InputStream source)]
                         (when-not (neg? value)
                           (capture! (byte-array [(unchecked-byte value)]) 0 1))
                         value))
                      ([buffer]
                       (let [n (.read ^java.io.InputStream source buffer)]
                         (when (pos? n) (capture! buffer 0 n))
                         n))
                      ([buffer offset length]
                       (let [n (.read ^java.io.InputStream source buffer offset length)]
                         (when (pos? n) (capture! buffer offset n))
                         n))))
           flush! (fn []
                    (when (pos? (:used @state))
                      (publish! (:buffer @state) (:used @state)))
                    (:chunks @state))]
       [stream flush!])))

#?(:clj
   (defn- checked-input-stream
     "Borrowed exact-size source; overlong reads consume at most expected+1 bytes."
     [^InputStream source expected]
     (let [counted (volatile! 0)
           accept! (fn [n]
                     (when (pos? n)
                       (when (> n (- expected @counted))
                         (throw (ex-info "Stream exceeds its declared size" {:type ::stream-size-mismatch})))
                       (vswap! counted + n)))
           read-buffer! (fn [^bytes buffer offset length]
                          (java.util.Objects/checkFromIndexSize (int offset) (int length) (alength buffer))
                          (if (zero? length) 0
                              (let [remaining (- expected @counted)
                                    limit (if (<= length remaining) length (inc remaining))
                                    n (.read source buffer (int offset) (int limit))]
                                (accept! n)
                                n)))
           stream (proxy [FilterInputStream] [source]
                    (read
                      ([] (let [value (.read source)] (when-not (neg? value) (accept! 1)) value))
                      ([buffer] (read-buffer! buffer 0 (alength ^bytes buffer)))
                      ([buffer offset length] (read-buffer! buffer offset length)))
                    (skip [_] (throw (java.io.IOException. "Checked stream does not support skip")))
                    (markSupported [] false)
                    (mark [_] nil)
                    (reset [] (throw (java.io.IOException. "Checked stream does not support reset")))
                    (close [] nil))]
       [stream counted])))

#?(:clj
   (defn transact-stream!
     "Ingest a borrowed finite binary InputStream with exact expected size.

     Always content-defined-chunked; existing byte/file selection is unchanged.
     Hash and byte count are verified before `tx-fn` or metadata publication,
     including known-content reuse. Optional `:expected-content` constrains the
     logical UUID. The caller owns/closes the source and retains storage/GC
     lifetime. Failure may leave unreferenced payloads for normal GC."
     ([conn source expected-size tx-fn]
      (transact-stream! conn source expected-size tx-fn nil))
     ([conn source expected-size tx-fn provided-opts]
      (let [opts (merge default-options (execution/opts provided-opts))
            expected-content (:expected-content opts)]
        (when-not (and (instance? InputStream source) (fn? tx-fn)
                       (integer? expected-size) (<= 0 expected-size Long/MAX_VALUE)
                       (or (not (contains? opts :expected-content)) (uuid? expected-content)))
          (throw (ex-info "Invalid checked stream arguments" {:type ::invalid-stream})))
        (when-not (:sync? opts)
          (throw (ex-info "Asynchronous JVM stream ingestion is not implemented" {:type ::invalid-stream})))
        (let [compiled (chunk/options opts)
              sid (store-id conn) token (guard/writing! sid)]
          (try
            (let [[bounded counted] (checked-input-stream source expected-size)
                  [in flush!] (chunking-input-stream conn bounded compiled opts)
                  id (blob/blob-id in)]
              ;; Require EOF even if a future hash implementation stops early.
              (when-not (neg? (.read ^InputStream bounded))
                (throw (ex-info "Hash did not consume the complete stream" {:type ::stream-size-mismatch})))
              (when-not (= expected-size @counted)
                (throw (ex-info "Stream is shorter than its declared size" {:type ::stream-size-mismatch})))
              (when (and expected-content (not= expected-content id))
                (throw (ex-info "Stream content identity changed" {:type ::stream-content-mismatch})))
              (let [chunks (flush!) existing (content-entity @conn id)]
                (when (and existing (not= expected-size (:geschichte.content/size existing)))
                  (throw (ex-info "Stored content size disagrees with checked stream" {:type ::stream-size-mismatch})))
                (if existing
                  (transact-data conn (vec (tx-fn id)) opts)
                  (transact-data conn
                                 (publication-tx
                                  @conn
                                  [(merge {:geschichte.content/id id
                                           :geschichte.content/depth 0
                                           :geschichte.content/size (long @counted)}
                                          (chunk-metadata compiled chunks))]
                                  (tx-fn id)) opts))
                id))
            (finally (guard/done! sid token))))))))

#?(:clj
   (defn transact-file!
     "Ingest a file with bounded heap use and transact metadata through `tx-fn`.

     Files below `:chunk-threshold` use the normal text/full representation
     selector. Larger files are hashed and content-defined-chunked in one pass.
     The caller's file is never modified."
     ([conn file base-id tx-fn]
      (transact-file! conn file base-id tx-fn nil))
     ([conn file base-id tx-fn provided-opts]
      (let [opts (merge default-options (execution/opts provided-opts))
            ^File file (io/file file)
            logical-size (.length file)]
        (when-not (:sync? opts)
          (throw (ex-info "Asynchronous JVM file ingestion is not implemented"
                          {:file file})))
        (if (< logical-size (:chunk-threshold opts))
          (with-open [in (FileInputStream. file)]
            (transact-content! conn (.readAllBytes in) base-id tx-fn opts))
          (let [sid (store-id conn)
                token (guard/writing! sid)]
            (try
              (let [[id compiled chunks]
                    (with-open [source (FileInputStream. file)]
                      (let [compiled (chunk/options opts)
                            [in flush!] (chunking-input-stream
                                         conn source compiled opts)
                            id (blob/blob-id in)]
                        [id compiled (flush!)]))
                    size (transduce (map :geschichte.chunk/size) + chunks)]
                (when-not (= logical-size size)
                  (throw (ex-info "The file changed while it was read"
                                  {:type ::file-changed :file file :expected logical-size :actual size})))
                (if (content-entity @conn id)
                  (do (transact-data conn (vec (tx-fn id)) opts) id)
                  (let [entity (merge
                                {:geschichte.content/id id
                                 :geschichte.content/depth 0
                                 :geschichte.content/size (long logical-size)}
                                (chunk-metadata compiled chunks))]
                    (transact-data conn (publication-tx @conn [entity] (tx-fn id)) opts)
                    id)))
              (finally
                (guard/done! sid token)))))))))

#?(:clj
   (defn copy-by-id!
     "Copy logical content to `out`, retaining only one bounded chunk in heap."
     [conn id ^OutputStream out]
     (consume-by-id! conn id
                     (fn [value]
                       (.write out ^bytes value 0 (alength ^bytes value))))
     out))
