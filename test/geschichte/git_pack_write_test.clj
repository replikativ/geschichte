(ns geschichte.git-pack-write-test
  (:require [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.git.object :as object]
            [geschichte.git.pack :as pack]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo])
  (:import [java.io ByteArrayOutputStream]
           [java.security MessageDigest]
           [java.util Random]))

(defn- with-repository [f]
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
             :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn)
        (f conn)
        (finally (d/release conn) (d/delete-database cfg))))))

(defn- blob [^bytes payload]
  {:oid (object/object-id :blob payload) :type :blob :payload payload})

(defn- noise [size seed]
  (let [value (byte-array size)]
    (.nextBytes (Random. seed) value)
    value))

(defn- appended
  "`base` with `suffix`, and a delta producing it: copy all of base, insert."
  [{:keys [payload]} suffix]
  (let [size (alength ^bytes payload)
        varint (fn [value] (if (< value 128) [value]
                               [(bit-or 0x80 (bit-and value 0x7f))
                                (bit-shift-right value 7)]))
        suffix (object/utf8 suffix)]
    (assert (< size 16384))
    (assoc (blob (object/concat-bytes payload suffix))
           :delta (object/concat-bytes
                   (byte-array (map unchecked-byte
                                    (concat (varint size) (varint (+ size (alength suffix)))
                                            [0xb0 (bit-and size 0xff) (bit-shift-right size 8)
                                             (alength suffix)])))
                   suffix))))

(defn- ref-delta [base {:keys [delta]}]
  [(pack/entry-header :ref-delta (alength ^bytes delta))
   (object/hex->bytes (:oid base)) (pack/deflate delta)])

(defn- whole [{:keys [type payload]}]
  [(pack/entry-header type (alength ^bytes payload)) (pack/deflate payload)])

(defn- pack-of [& entries]
  (let [body (apply object/concat-bytes (pack/header (count entries)) (apply concat entries))]
    (object/concat-bytes body (.digest (MessageDigest/getInstance "SHA-1") body))))

(defn- write [conn oids opts]
  (store/with-store
    conn
    (fn [object-store]
      (let [out (ByteArrayOutputStream.)
            result (pack-write/write! object-store oids out opts)
            bytes (.toByteArray out)]
        (is (= (:bytes result) (alength bytes)))
        (assoc result :pack bytes)))))

(defn- contents
  "Objects in a pack, decoded by an empty repository."
  [bytes oids]
  (with-repository
    (fn [conn]
      (store/import-pack! conn bytes)
      (into {} (map (fn [oid] [oid (seq (store/read-payload conn oid))])) oids))))

(defn- expected [& objects]
  (into {} (map (juxt :oid (comp seq :payload))) objects))

(deftest stored-deltas-are-copied
  (let [a (blob (noise 9000 1)) b (appended a "b") c (appended b "c")]
    (with-repository
      (fn [conn]
        ;; Deltas precede their bases, as REF_DELTA entries may.
        (store/import-pack! conn (pack-of (ref-delta b c) (ref-delta a b) (whole a)))
        (testing "with their bases"
          (let [{:keys [pack] :as result} (write conn (map :oid [a b c]) nil)]
            (is (= {:objects 3 :copied 3 :encoded 0} (select-keys result [:objects :copied :encoded])))
            (is (< (alength ^bytes pack) 9200))
            (is (= (expected a b c) (contents pack (map :oid [a b c]))))))
        (testing "or stored whole when the base is not part of the pack"
          (let [{:keys [pack] :as result} (write conn (map :oid [a c c]) nil)]
            (is (= {:objects 2 :copied 1 :encoded 1} (select-keys result [:objects :copied :encoded])))
            (is (= (expected a c) (contents pack (map :oid [a c]))))))
        (testing "or kept thin when the receiver has the base"
          (let [{:keys [pack] :as result} (write conn [(:oid c)] {:known #{(:oid b)}})]
            (is (= {:objects 1 :copied 1 :encoded 0} (select-keys result [:objects :copied :encoded])))
            (with-repository
              (fn [receiver]
                (store/import-pack! receiver (pack/encode {(:oid b) b}))
                (store/import-pack! receiver pack)
                (is (= (seq (:payload c)) (seq (store/read-payload receiver (:oid c)))))))))))))

(deftest offset-deltas-reach-far-and-across-chunks
  ;; Distances of one to three encoded bytes, read through small stored chunks.
  (let [a (blob (noise 9000 2))
        near (appended a "near") far (appended a "far")
        fill (mapv #(blob (noise 10000 (+ 10 %))) (range 4))
        tiny (blob (object/utf8 "x")) next-to-tiny (appended tiny "y")
        all (into [a near tiny next-to-tiny far] fill)]
    (with-repository
      (fn [conn]
        (store/import-pack! conn (apply pack-of (concat [(whole a) (ref-delta a near) (whole tiny)
                                                         (ref-delta tiny next-to-tiny)]
                                                        (map whole fill)
                                                        [(ref-delta a far)]))
                            {:pack-chunk-size 1000})
        (let [{:keys [pack] :as result} (write conn (set (map :oid all)) nil)]
          (is (zero? (:encoded result)))
          (is (= (apply expected all) (contents pack (map :oid all)))))))))

(deftest objects-from-several-packs-and-outside-the-store
  (let [a (blob (noise 9000 3)) b (appended a "b") c (appended b "c")
        new (blob (object/utf8 "not stored"))]
    (with-repository
      (fn [conn]
        (store/import-pack! conn (pack-of (whole a)))
        (store/import-pack! conn (pack-of (ref-delta b c) (ref-delta a b)))
        (let [oids (map :oid [new c b a])
              {:keys [pack] :as result} (write conn oids {:objects {(:oid new) new}})]
          (is (= {:objects 4 :copied 3 :encoded 1} (select-keys result [:objects :copied :encoded])))
          (is (= (expected a b c new) (contents pack oids))))
        (testing "an unknown object fails before anything is written"
          (let [out (ByteArrayOutputStream.)]
            (store/with-store
              conn
              #(is (thrown-with-msg? clojure.lang.ExceptionInfo #"not stored"
                                     (pack-write/write! % [(:oid a) (:oid new)] out))))
            (is (zero? (.size out)))))
        (is (= 32 (alength ^bytes (:pack (write conn [] nil)))) "an empty pack is valid")))))
