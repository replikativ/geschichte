(ns geschichte.store.blob
  "Immutable payload operations in a Datahike database's Konserve store."
  (:refer-clojure :exclude [await])
  (:require [datahike.blob :as blob]
            [geschichte.async :as execution]
            [geschichte.bytes :as bytes]
            [geschichte.budget :as budget]
            [is.simm.partial-cps.async :refer [await]]
            [konserve.core :as k]
            [konserve.binary :as binary]
            [clojure.core.async :as core-async])
  #?(:cljs (:require-macros [geschichte.macros :refer [async+sync]]
                            [is.simm.partial-cps.async :refer [async]]))
  #?(:clj (:require [geschichte.macros :refer [async+sync]]
                    [is.simm.partial-cps.async :refer [async]]))
  #?(:clj (:import [java.io ByteArrayOutputStream InputStream]
                   [java.util.concurrent Callable CancellationException
                    ExecutionException ExecutorService Executors Future])))

(def default-write-parallelism 4)

(defn content-id
  "Return Datahike's content-addressed UUID for a byte buffer."
  [value]
  (blob/blob-id value))

(defn put!
  "Store bytes without yet publishing a datom reference.

  Returns the content ID directly on the JVM and a partial-cps computation in
  ClojureScript. The caller must keep Datahike's unreferenced-write guard open
  until the transaction publishing the returned ID has landed."
  ([conn value] (put! conn value nil))
  ([conn value provided-opts]
   (let [opts (execution/opts provided-opts)
         id (content-id value)]
     (async+sync (:sync? opts)
                 (async
                  (await (execution/io-result
                          (k/bassoc (:store @conn) id value opts)
                          opts))
                  id)))))

#?(:clj
   (defn- settled-future [^Future future]
     (loop [interrupted? false]
       (let [[status value]
             (try
               [:value (.get future)]
               (catch InterruptedException error [:interrupted error])
               (catch ExecutionException error [:error (.getCause error)])
               (catch CancellationException error [:error error]))]
         (if (= :interrupted status)
           ;; The enclosing GC guard must remain open until every backend write
           ;; has actually stopped. Restore interruption after joining them all.
           (recur true)
           (cond-> {:interrupted? interrupted?}
             (= :value status) (assoc :value value)
             (= :error status) (assoc :error value)))))))

#?(:clj
   (defn- put-many-sync! [conn values opts]
     (let [values (vec values)
           parallelism (min (count values)
                            (max 1 (long (or (:blob-write-parallelism opts)
                                             default-write-parallelism))))]
       (if (<= parallelism 1)
         (mapv #(put! conn % opts) values)
         (let [^ExecutorService executor
               (Executors/newFixedThreadPool (int parallelism))]
           (try
             (let [futures
                   (mapv (fn [value]
                           (.submit executor
                                    ^Callable
                                    (fn [] (put! conn value opts))))
                         values)]
               (let [settled (mapv settled-future futures)
                     interrupted? (some :interrupted? settled)
                     error (some :error settled)]
                 (when interrupted?
                   (.interrupt (Thread/currentThread)))
                 (cond
                   error (throw error)
                   interrupted? (throw (InterruptedException.
                                        "Interrupted while publishing blobs"))
                   :else (mapv :value settled))))
             (finally
               (.shutdown executor))))))))

(defn put-many!
  "Store immutable byte values, preserving input order.

  JVM writes use a bounded executor because independent Konserve keys can be
  written concurrently. CLJS retains its non-blocking partial-CPS contract and
  currently sequences the writes; callers receive the same ordered IDs. The GC
  guard remains the responsibility of the operation that later publishes all
  returned store-refs."
  ([conn values] (put-many! conn values nil))
  ([conn values provided-opts]
   (let [opts (execution/opts provided-opts)]
     #?(:clj (put-many-sync! conn values opts)
        :cljs
        (async+sync (:sync? opts)
                    (async
                     (loop [remaining (seq values) ids []]
                       (if-let [value (first remaining)]
                         (recur (next remaining)
                                (conj ids (await (put! conn value opts))))
                         ids))))))))

(defn- account-read! [{:keys [merge-budget byte-limit-metric read-metric]} size]
  (budget/bound! merge-budget (or byte-limit-metric :object-bytes) size)
  (budget/charge! merge-budget (or read-metric :content-read-bytes) size))

#?(:clj
   (defn- bounded-stream [^InputStream input {:keys [merge-budget byte-limit-metric read-metric] :as opts}]
     (let [scratch (byte-array 8192)
           output (ByteArrayOutputStream.)]
       (loop [size 0]
         (budget/check! merge-budget)
         (let [n (.read input scratch)]
           (budget/check! merge-budget)
           (if (neg? n)
             (.toByteArray output)
             (do (budget/bound! merge-budget (or byte-limit-metric :object-bytes) (+ size n))
                 (budget/charge! merge-budget (or read-metric :content-read-bytes) n)
                 (.write output scratch 0 n)
                 (recur (+ size n)))))))))

(defn- bounded-binary [{:keys [input-stream blob] :as value} opts]
  (let [handle (or input-stream blob value)]
    (cond
      (bytes/byte-buffer? handle)
      (do (account-read! opts (bytes/length handle)) handle)

      input-stream
      #?(:clj (bounded-stream input-stream opts)
         :cljs (budget/unsupported! (:merge-budget opts) :node-borrowed-stream))

      :else (throw (ex-info "Unsupported Konserve binary value"
                            {:value-type (type value)})))))

(defn- reader-for [{:keys [merge-budget sync?] :as opts}]
  (cond
    ;; Konserve has usually loaded the value already; draining it through a
    ;; growing buffer would copy it several times over.
    #?@(:clj [(and sync? (nil? merge-budget))
              (let [to-bytes (binary/to-bytes opts)]
                (fn [{:keys [input-stream] :as value}]
                  (if (instance? InputStream input-stream)
                    (.readAllBytes ^InputStream input-stream)
                    (to-bytes value))))])
    (nil? merge-budget) (binary/to-bytes opts)
    sync? #(bounded-binary % opts)
    :else (fn [value]
            (let [out (core-async/promise-chan)]
              (core-async/put! out (try (bounded-binary value opts)
                                        (catch #?(:clj Throwable :cljs :default) e e)))
              out))))

(defn get-bytes
  "Read a binary payload by content ID.

  Returns bytes (or nil) directly on the JVM and a partial-cps computation in
  ClojureScript. Node file stores are consumed while Konserve holds its lock."
  ([conn id] (get-bytes conn id nil))
  ([conn id provided-opts]
   (let [opts (execution/opts provided-opts)]
     (when id
       (async+sync (:sync? opts)
                   (async
                    (await
                     (execution/io-result
                      (k/bget (:store (or (:read-db opts) @conn)) id
                              (reader-for opts)
                              (dissoc opts :merge-budget :read-db :content-seen :content-depth :byte-limit-metric :read-metric))
                      opts))))))))
