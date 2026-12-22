(ns geschichte.git.http-backend
  "Serve a repository to Git clients over smart HTTP, after Git's
  `http-backend.c`. Read-only: `git clone` and `git fetch` work, pushes are
  refused. Clients must speak protocol v2, Git's default since 2.26.

  The handler takes and returns Ring maps, without depending on Ring. Access
  control, and choosing a repository by path, are up to the host."
  (:require [clojure.string :as str]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.serve :as serve])
  (:import [java.io ByteArrayInputStream IOException InputStream OutputStream]
           [java.net URLDecoder]
           [java.util Arrays]
           [java.util.concurrent ArrayBlockingQueue TimeUnit]
           [java.util.zip GZIPInputStream]))

(def ^:private max-request-bytes
  "Git's default limit, applied after decompression."
  (* 10 1024 1024))

(def ^:private no-cache
  {"Expires" "Fri, 01 Jan 1980 00:00:00 GMT"
   "Pragma" "no-cache"
   "Cache-Control" "no-cache, max-age=0, must-revalidate"})

(defn- response [status content-type body]
  {:status status :headers (assoc no-cache "Content-Type" content-type) :body body})

(defn- refuse [status message]
  (response status "text/plain; charset=utf-8" (str message "\n")))

(defn- produced-stream
  "An InputStream of what `(produce! out)` writes. It runs in a thread of its
  own from the first read on, at most a few packets ahead of the reader, and
  fails with an IOException once the reader has closed the stream. Other errors
  go to the thread's uncaught exception handler."
  ^InputStream [produce!]
  (let [queue (ArrayBlockingQueue. 4)
        closed? (atom false)
        current (atom nil) ; the ByteArrayInputStream being read, or :end
        put! (fn [value]
               (loop []
                 (when @closed? (throw (IOException. "The client closed the connection")))
                 (when-not (.offer queue value 1 TimeUnit/SECONDS) (recur))))
        out (proxy [OutputStream] []
              (write
                ([value]
                 (put! (if (bytes? value) (aclone ^bytes value) (byte-array [(unchecked-byte value)]))))
                ([value offset length]
                 (put! (Arrays/copyOfRange ^bytes value (int offset) (int (+ offset length)))))))
        run (fn []
              (try
                (produce! out)
                (catch Throwable error (when-not @closed? (throw error)))
                (finally (try (put! :end) (catch IOException _ nil)))))
        started (delay (doto (Thread. ^Runnable run "geschichte-upload-pack")
                         (.setDaemon true)
                         (.start)))
        read-some (fn [target offset length]
                    @started
                    (loop []
                      (let [source @current]
                        (cond
                          @closed? (throw (IOException. "Stream closed"))
                          (= :end source) -1
                          (zero? length) 0
                          :else
                          (let [taken (if source
                                        (.read ^ByteArrayInputStream source target offset length)
                                        -1)]
                            (if (pos? taken)
                              taken
                              (let [value (.take queue)]
                                (reset! current (if (bytes? value)
                                                  (ByteArrayInputStream. value)
                                                  value))
                                (recur))))))))]
    (proxy [InputStream] []
      (read
        ([] (let [one (byte-array 1)]
              (if (neg? (int (read-some one 0 1))) -1 (bit-and 0xff (aget one 0)))))
        ([target] (int (read-some target 0 (alength ^bytes target))))
        ([target offset length] (int (read-some target (int offset) (int length)))))
      (close []
        (reset! closed? true)
        (.clear queue)))))

(defn- protocol-v2? [{:keys [headers]}]
  (some #{"version=2"} (str/split (get headers "git-protocol" "") #":")))

(def ^:private needs-v2
  "ERR this server requires Git protocol version 2 (Git 2.18 or newer)")

(defn- service-parameter [{:keys [query-string]}]
  (some (fn [parameter]
          (let [[name value] (str/split parameter #"=" 2)]
            (when (= "service" name) (URLDecoder/decode (or value "") "UTF-8"))))
        (str/split (or query-string "") #"&")))

(defn- info-refs [request]
  (let [service (service-parameter request)]
    (if-not (= "git-upload-pack" service)
      (refuse 403 (if service
                    (str "Service not enabled: '" service "'")
                    "Only Git's smart HTTP protocol is supported"))
      (response 200 "application/x-git-upload-pack-advertisement"
                (ByteArrayInputStream.
                 (if (protocol-v2? request)
                   (serve/advertisement)
                   (pkt/encode ["# service=git-upload-pack\n" :flush needs-v2])))))))

(defn- request-bytes
  "The decompressed request body, or nil if it is too large."
  ^bytes [{:keys [headers ^InputStream body]}]
  (let [body (or body (InputStream/nullInputStream))
        input (if (#{"gzip" "x-gzip"} (get headers "content-encoding"))
                (GZIPInputStream. body)
                body)
        content (.readNBytes ^InputStream input (inc max-request-bytes))]
    (when (<= (alength content) max-request-bytes) content)))

(defn- parse-body
  "The request as `:parsed`, or the response to an unusable one as `:refused`."
  [request]
  (try
    (if-let [content (request-bytes request)]
      {:parsed (protocol/read-request! (ByteArrayInputStream. content))}
      {:refused (refuse 413 "The request is too large")})
    (catch IOException error {:refused (refuse 400 (ex-message error))})
    (catch clojure.lang.ExceptionInfo error {:refused (refuse 400 (ex-message error))})))

(defn- upload-pack [object-store {:keys [headers] :as request}]
  (let [accepted "application/x-git-upload-pack-request"
        content-type (get headers "content-type" "")
        result #(response 200 "application/x-git-upload-pack-result" %)]
    (cond
      (not= accepted content-type)
      (refuse 415 (str "Expected POST with Content-Type '" accepted
                       "', but received '" content-type "' instead."))

      (not (protocol-v2? request))
      (result (ByteArrayInputStream. (pkt/encode [needs-v2])))

      :else
      (let [{:keys [parsed refused]} (parse-body request)]
        (or refused
            (let [{:keys [frames write!]} (when parsed (serve/respond object-store parsed))
                  head (pkt/encode frames)]
              (result (if write!
                        (produced-stream (fn [^OutputStream out]
                                           (.write out head)
                                           (write! out)))
                        (ByteArrayInputStream. head)))))))))

(defn handler
  "A Ring handler serving the repository of `object-store`, which the caller
  opens with `geschichte.git.store/open` and closes after the last request. It
  answers paths ending in `/info/refs` and `/git-upload-pack`.

  Listing refs stores the Git form of new native commits, so the connection
  must be able to write. Responses with a pack stream from an InputStream that
  the web server has to close, also when the client goes away."
  [object-store]
  (fn [{:keys [uri request-method] :as request}]
    (let [method (if (= :head request-method) :get request-method)
          [_ service] (re-find #"/(info/refs|git-(?:upload-pack|receive-pack|upload-archive))$"
                               (or uri ""))
          allowed (if (= "info/refs" service) :get :post)]
      (cond
        (nil? service) (refuse 404 "Request not supported")
        (not= allowed method)
        (assoc-in (refuse 405 "Method Not Allowed") [:headers "Allow"]
                  (if (= :get allowed) "GET, HEAD" "POST"))
        (= "info/refs" service)
        (cond-> (info-refs request) (= :head request-method) (assoc :body nil))
        (= "git-upload-pack" service) (upload-pack object-store request)
        :else (refuse 403 (str "Service not enabled: '" service "'"))))))
