(ns geschichte.git.pack-write
  "Write packs from stored objects, copying their compressed bytes.

  Imported packs are kept exactly, so most requested objects already exist as
  zlib streams, often as small deltas. An entry is copied whenever its delta
  base also goes into the new pack; only the others are inflated and
  compressed again. Bases are written before the deltas that need them, which
  also rules out delta cycles between objects taken from different packs."
  (:require [geschichte.git.object :as object]
            [geschichte.git.pack :as pack]
            [geschichte.git.pack-index :as pack-index]
            [geschichte.git.pack-read :as pack-read]
            [geschichte.git.pack-source :as source]
            [geschichte.git.store :as store])
  (:import [java.io BufferedOutputStream FilterOutputStream OutputStream]
           [java.security DigestOutputStream MessageDigest]
           [java.util Arrays HashMap]
           [java.util.zip Deflater DeflaterOutputStream]))

(defn- ofs-distance
  "Git's offset encoding of the distance from a delta back to its base."
  ^bytes [^long distance]
  (loop [remaining (unsigned-bit-shift-right distance 7)
         out (list (bit-and distance 0x7f))]
    (if (zero? remaining)
      (byte-array (map unchecked-byte out))
      (let [remaining (dec remaining)]
        (recur (unsigned-bit-shift-right remaining 7)
               (cons (bit-or 0x80 (bit-and remaining 0x7f)) out))))))

(defn- oid-at [{:keys [^longs offsets ^bytes oids oid-size]} offset]
  (let [index (Arrays/binarySearch offsets (long offset))
        oid-size (int oid-size)]
    (when-not (neg? index)
      (object/bytes->hex (Arrays/copyOfRange oids (* index oid-size)
                                             (* (inc index) oid-size))))))

(defn- end-of [{:keys [^longs offsets limit]} offset]
  (let [next (inc (Arrays/binarySearch offsets (long offset)))]
    (if (< next (alength offsets)) (aget offsets next) (long limit))))

(defn- copy-range! [pack-source ^OutputStream out ^long start ^long end]
  (loop [position start]
    (when (< position end)
      (let [{:keys [bytes offset length]}
            (source/read-window pack-source position (- end position))]
        (.write out ^bytes bytes (int offset) (int length))
        (recur (+ position (long length)))))))

(defn- locate
  "Items to pack: stored ones with `:pack` and `:offset`, large files with
  `:chunked`, others with `:object`."
  [object-store oids objects]
  (let [stored (store/locate object-store oids)]
    (mapv (fn [oid]
            (if-let [{:geschichte.git.object/keys [pack offset content] :as found} (stored oid)]
              (if content
                {:oid oid :chunked found}
                (do (when-not (= :sha1 (:geschichte.git.pack/object-format pack))
                      (throw (ex-info "Only SHA-1 objects can be packed" {:oid oid})))
                    {:oid oid :pack pack :offset offset}))
              {:oid oid
               :object (or (get objects oid)
                           (throw (ex-info "Object to pack is not stored"
                                           {:oid oid})))}))
          oids)))

(defn- shrinks?
  "Whether compressing the beginning of `chunk` is worth the time. Videos, pictures
  and archives are compressed already."
  [^bytes chunk]
  (let [size (min 65536 (alength chunk))
        out (byte-array size)
        deflater (doto (Deflater. Deflater/BEST_SPEED) (.setInput chunk 0 size) (.finish))]
    (try (< (.deflate deflater out) (* 0.95 size)) (finally (.end deflater)))))

(defn- write-chunked!
  "Write the entry of a large file, with one of its chunks in memory at a time. If
  they can't be read or are not the object, this throws and the pack stays without
  its end, so that no receiver accepts it."
  [object-store ^OutputStream out {:geschichte.git.object/keys [size] :as found}]
  (.write out ^bytes (pack/entry-header :blob size))
  ;; This is done for every clone. The default level is three times as slow and makes
  ;; text only about a sixth smaller.
  (let [deflater (Deflater. Deflater/BEST_SPEED)
        compressed (DeflaterOutputStream. out deflater 65536)]
    (try
      (store/consume-chunks! object-store found
                             (fn [^bytes chunk]
                               (.setLevel deflater (if (shrinks? chunk)
                                                     Deflater/BEST_SPEED
                                                     Deflater/NO_COMPRESSION))
                               (.write compressed chunk 0 (alength chunk)))
                             nil)
      (.finish compressed)
      (finally (.end deflater)))))

(defn write!
  "Write a pack of the objects `oids` to `out`, which stays open. Every object
  is found before the first byte is written.

  `:objects` supplies `{oid {:type :payload}}` for objects that may not be
  stored. `:known` is a predicate for OIDs the receiver already has; deltas against
  them are kept, producing a thin pack. `:ofs-delta? false` names bases by OID
  for receivers without the `ofs-delta` capability. Returns how many entries were
  `:copied` and `:encoded`, and the `:bytes` written."
  ([object-store oids out] (write! object-store oids out nil))
  ([object-store oids ^OutputStream out {:keys [known objects ofs-delta?]
                                         :or {known (constantly false) ofs-delta? true}}]
   (let [located (locate object-store (into [] (distinct) oids) objects)
         wanted (HashMap.)
         layouts (into {}
                       (map (fn [[pack-id [{:keys [pack]}]]]
                              [pack-id (store/pack-layout object-store pack)]))
                       (dissoc (group-by (comp :geschichte.git.pack/id :pack) located) nil))
         layout #(layouts (:geschichte.git.pack/id (:pack %)))
         _ (run! #(.put wanted (:oid %) %) located)
         ;; oid -> position in the new pack; -1 while its base is being written
         written (HashMap.)
         digest (MessageDigest/getInstance "SHA-1")
         buffered (BufferedOutputStream. out 65536)
         position (long-array 1)
         counted (proxy [FilterOutputStream] [buffered]
                   (write
                     ([value]
                      (if (bytes? value)
                        (do (aset position 0 (+ (aget position 0) (alength ^bytes value)))
                            (.write buffered ^bytes value 0 (alength ^bytes value)))
                        (do (aset position 0 (inc (aget position 0)))
                            (.write buffered (int value)))))
                     ([value offset length]
                      (aset position 0 (+ (aget position 0) (long length)))
                      (.write buffered ^bytes value (int offset) (int length)))))
         stream (DigestOutputStream. counted digest)
         copied (volatile! 0)
         encoded (volatile! 0)
         entry (fn [{:keys [offset] :as item}]
                 (let [{:keys [source limit object-format] :as table} (layout item)
                       {:keys [base] :as prefix}
                       (pack-read/entry-prefix source offset limit object-format)]
                   (assoc prefix :table table :oid (:oid item)
                          :base-oid (when base
                                      (or (:oid base) (oid-at table (:offset base)))))))
         encode! (fn [type ^bytes payload]
                   (vswap! encoded inc)
                   (.write stream (pack/entry-header type (alength payload)))
                   (.write stream ^bytes (pack/deflate payload)))
         emit! (fn [{:keys [oid table storage-type size data-offset offset base-oid]}]
                 (let [start (aget position 0)
                       base-position (when base-oid (.get written base-oid))
                       copy! #(do (vswap! copied inc)
                                  (copy-range! (:source table) stream data-offset
                                               (end-of table offset)))]
                   (.put written oid start)
                   (cond
                     (nil? base-oid)
                     (do (.write stream (pack/entry-header storage-type size)) (copy!))

                     (and ofs-delta? base-position (not (neg? (long base-position))))
                     (do (.write stream (pack/entry-header :ofs-delta size))
                         (.write stream ^bytes (ofs-distance (- start (long base-position))))
                         (copy!))

                     (if base-position (not (neg? (long base-position))) (known base-oid))
                     (do (.write stream (pack/entry-header :ref-delta size))
                         (.write stream (object/hex->bytes base-oid))
                         (copy!))

                     :else
                     (let [{:geschichte.git.object/keys [type] :keys [payload]}
                           (store/read-object object-store oid)]
                       (encode! type payload)))))]
     (.write stream (pack/header (count located)))
     (doseq [item (sort-by (juxt (comp :geschichte.git.pack/id :pack) :offset) located)]
       (loop [pending (list item)]
         (when-let [item (first pending)]
           (cond
             (some-> (.get written (:oid item)) long neg? not)
             (recur (rest pending))

             (:object item)
             (let [{:keys [type payload]} (:object item)]
               (.put written (:oid item) (aget position 0))
               (encode! type payload)
               (recur (rest pending)))

             (:chunked item)
             (do (.put written (:oid item) (aget position 0))
                 (vswap! encoded inc)
                 (write-chunked! object-store stream (:chunked item))
                 (recur (rest pending)))

             :else
             (let [{:keys [base-oid] :as found} (entry item)
                   base (when base-oid (.get wanted base-oid))]
               (if (and base (nil? (.get written base-oid)))
                 (do (.put written (:oid item) -1)
                     (recur (cons base pending)))
                 (do (emit! found)
                     (recur (rest pending)))))))))
     (.on stream false)
     (.write stream (.digest digest))
     (.flush buffered)
     {:objects (count located) :copied @copied :encoded @encoded
      :bytes (aget position 0)})))
