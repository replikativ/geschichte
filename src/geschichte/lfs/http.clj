(ns geschichte.lfs.http
  "The files of a `geschichte.lfs.store` for Git LFS clients, below `/info/lfs` of a
  repository: its batch API with the basic transfer. There are no locks, which clients
  do without. Files can be read in parts, as video players do.
  https://github.com/git-lfs/git-lfs/tree/main/docs/api"
  (:require [clojure.string :as str]
            [geschichte.lfs :as lfs]
            [geschichte.lfs.store :as store]
            [jsonista.core :as json])
  (:import [java.io ByteArrayInputStream InputStream OutputStream]
           [java.nio.charset StandardCharsets]))

(def ^:private max-request-bytes (* 1024 1024))
(def ^:private max-objects "In one request. Clients ask for 100." 1000)

(defn- answer
  ([status value] (answer status value nil))
  ([status value headers]
   {:status status
    :headers (merge {"Content-Type" "application/vnd.git-lfs+json" "Cache-Control" "no-store"
                     "X-Content-Type-Options" "nosniff"} headers)
    :body (ByteArrayInputStream. (.getBytes (json/write-value-as-string value) StandardCharsets/UTF_8))}))

(defn- refusal
  ([status message] (refusal status message nil))
  ([status message headers] (answer status {:message message} headers)))

(def ^:private erased "This file was erased")
(def ^:private missing "This file is not stored here")

(defn prepare
  "The request for `path`, what comes after `/info/lfs/`, with what it asks for if that
  is in its body, for `write?` and `handle`."
  [path {:keys [request-method ^InputStream body] :as request}]
  (if (and (= "objects/batch" path) (= :post request-method))
    (let [text (.readNBytes (or body (InputStream/nullInputStream)) (inc (int max-request-bytes)))]
      (assoc request ::asked (when (<= (alength text) (long max-request-bytes))
                               (try (json/read-value text json/keyword-keys-object-mapper)
                                    (catch Exception _ nil)))))
    request))

(defn write?
  "Whether a request is an upload, or asks for one."
  [{:keys [request-method ::asked]}]
  (or (= :put request-method) (and (map? asked) (= "upload" (:operation asked)))))

(defn- batch [{:keys [store url max-file-bytes]} {:keys [::asked]}]
  (let [{:keys [operation objects transfers]} (when (map? asked) asked)
        upload? (= "upload" operation)]
    (cond
      (not (and (#{"upload" "download"} operation) (sequential? objects) (<= (count objects) (long max-objects))
                (or (nil? transfers) (sequential? transfers))
                (every? #(and (map? %) (lfs/oid? (:oid %)) (int? (:size %)) (<= 0 (:size %))) objects)))
      (refusal 422 "Not a batch request")
      (and (seq transfers) (not-any? #{"basic"} transfers)) (refusal 422 "Only the basic transfer is supported")
      :else
      (answer 200
              {:transfer "basic"
               :objects
               (for [{:keys [oid size]} objects
                     :let [known (when-let [store (store false)] (store/info store oid))
                           fail (fn [code message] {:oid oid :size size :error {:code code :message message}})
                           action (fn [name] {:oid oid :size size :actions {name {:href (str url "/objects/" oid)}}})]]
                 (cond
                   (:erased known) (fail 410 erased)
                   (and known (not= size (:size known))) (fail 422 "This file has another size")
                   (and known upload?) {:oid oid :size size}
                   known (action :download)
                   (not upload?) (fail 404 missing)
                   (and max-file-bytes (< (long max-file-bytes) (long size))) (fail 413 "This file is too large")
                   :else (action :upload)))}))))

(defn- asked-range
  "`[first last]` of a file with `size` bytes that the header `Range` asks for, nil for
  all of it, or `:invalid`."
  [header size]
  (when-let [[_ from to] (some->> header (re-matches #"bytes=(\d{0,18})-(\d{0,18})"))]
    (let [size (long size) from (some-> (not-empty from) parse-long) to (some-> (not-empty to) parse-long)
          [from to] (if from [from (min (or to size) (dec size))] (when to [(max 0 (- size (long to))) (dec size)]))]
      (cond (nil? from) nil
            (<= (long from) (long to)) [from to]
            :else :invalid))))

(defn- download [{:keys [store]} {:keys [headers]} oid]
  (let [store (store false)
        {:keys [size erased]} (when store (store/info store oid))
        found (when (and size (not erased)) (asked-range (get headers "range") size))
        [from to] (if (vector? found) found [0 (dec (long (or size 0)))])
        length (inc (- (long to) (long from)))
        body (when (and size (not erased) (not= :invalid found)) (store/open-stream store oid from length))]
    (cond
      erased (refusal 410 geschichte.lfs.http/erased)
      (nil? size) (refusal 404 missing)
      (= :invalid found) (refusal 416 "The file has no such part" {"Content-Range" (str "bytes */" size)})
      ;; Since it was looked up.
      (nil? body) (refusal 410 geschichte.lfs.http/erased)
      :else
      {:status (if found 206 200)
       ;; Contents of others must not run in the browser as if they were ours.
       :headers (cond-> {"Content-Type" "application/octet-stream" "Content-Security-Policy" "sandbox"
                         "X-Content-Type-Options" "nosniff" "Accept-Ranges" "bytes" "Content-Length" (str length)
                         "Cache-Control" "private, no-cache" "ETag" (str "\"" oid "\"")}
                  found (assoc "Content-Range" (str "bytes " from "-" to "/" size)))
       :body body})))

(defn- drained
  "The `answer`, once what the client still sends is read. Web servers close the
  connection otherwise, and the client may see that instead of the answer."
  [answer ^InputStream body]
  (.transferTo body (OutputStream/nullOutputStream))
  answer)

(defn- upload! [{:keys [store max-file-bytes]} {:keys [headers ^InputStream body]} oid]
  (let [body (or body (InputStream/nullInputStream))
        size (some->> (get headers "content-length") (re-matches #"\d{1,18}") parse-long)]
    (cond
      (nil? size) (refusal 411 "The length of the file is missing")
      (and max-file-bytes (< (long max-file-bytes) (long size))) (refusal 413 "This file is too large")
      :else
      (if-let [store (store true)]
        (try
          (store/put! store body size {:oid oid})
          (drained (answer 200 {}) body)
          (catch clojure.lang.ExceptionInfo error
            (case (:type (ex-data error))
              :geschichte.lfs.store/erased (drained (refusal 410 erased) body)
              (:geschichte.lfs.store/mismatch :geschichte.content/stream-size-mismatch) (drained (refusal 422 (ex-message error)) body)
              (throw error))))
        (refusal 404 "This repository takes no large files")))))

(defn handle
  "Answer what `prepare` returned. The host has checked that the caller may read, and
  may write if `write?`.

    :store       a function that returns the open store or nil. Its argument is true
                 if one should be made
    :url         of `/info/lfs` as clients see it
    :max-file-bytes"
  [host path {:keys [request-method] :as request}]
  (let [[_ oid] (re-matches #"objects/([0-9a-f]{64})" path)]
    (cond
      (and (= "objects/batch" path) (= :post request-method)) (batch host request)
      (and oid (= :put request-method)) (upload! host request oid)
      (and oid (= :get request-method)) (download host request oid)
      (and oid (= :head request-method)) (update (download host request oid) :body #(do (some-> ^InputStream % .close) nil))
      :else (refusal 404 "Not found"))))
