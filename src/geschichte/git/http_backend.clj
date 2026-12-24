(ns geschichte.git.http-backend
  "Serve a repository to Git clients over smart HTTP, after Git's
  `http-backend.c`. `git clone` and `git fetch` work, and `git push` where the
  host allows it, with all versions of Git's protocol.

  The handler takes and returns Ring maps, without depending on Ring. Access
  control, and choosing a repository by path, are up to the host."
  (:require [clojure.string :as str]
            [geschichte.git.object :as object]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.receive-pack-server :as receive-pack]
            [geschichte.git.serve :as serve]
            [geschichte.git.upload-pack :as upload-pack])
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

(defn- protocol-version
  "The newest version that the client offers."
  [{:keys [headers]}]
  (transduce (keep #(some-> (re-matches #"version=([012])" %) second parse-long)) max 0
             (str/split (get headers "git-protocol" "") #":")))

(defn- service-parameter [{:keys [query-string]}]
  (some (fn [parameter]
          (let [[name value] (str/split parameter #"=" 2)]
            (when (= "service" name) (URLDecoder/decode (str value) "UTF-8"))))
        (str/split (or query-string "") #"&")))

(defn- info-refs [object-store {:keys [authorize-push]} request]
  (let [service (service-parameter request)
        version (protocol-version request)
        advertise (fn [^bytes content]
                    (response 200 (str "application/x-" service "-advertisement")
                              (ByteArrayInputStream.
                               (if (= 2 version)
                                 content
                                 (object/concat-bytes
                                  (pkt/encode (cond-> [(str "# service=" service "\n") :flush]
                                                (= 1 version) (conj "version 1\n")))
                                  content)))))]
    (cond
      (= "git-upload-pack" service)
      (advertise (if (= 2 version)
                   (serve/advertisement)
                   (upload-pack/advertisement object-store)))

      ;; Pushes know no protocol v2, whatever the client asks for.
      (and authorize-push (= "git-receive-pack" service))
      (advertise (receive-pack/advertisement object-store))

      :else (refuse 403 (if service
                          (str "Service not enabled: '" service "'")
                          "Only Git's smart HTTP protocol is supported")))))

(defn- request-input
  "The decompressed request body."
  ^InputStream [{:keys [headers ^InputStream body]}]
  (let [body (or body (InputStream/nullInputStream))]
    (if (#{"gzip" "x-gzip"} (get headers "content-encoding"))
      (GZIPInputStream. body)
      body)))

(defn- request-bytes
  "The request body, or nil if it is too large."
  ^bytes [request]
  (let [content (.readNBytes (request-input request) (inc max-request-bytes))]
    (when (<= (alength content) max-request-bytes) content)))

(defn- parse-body
  "What `(read! input)` returns for the request body, as `:parsed`, or the
  response to an unusable one as `:refused`."
  [request read!]
  (try
    (if-let [content (request-bytes request)]
      {:parsed (read! (ByteArrayInputStream. content))}
      {:refused (refuse 413 "The request is too large")})
    (catch IOException error {:refused (refuse 400 (ex-message error))})
    (catch clojure.lang.ExceptionInfo error {:refused (refuse 400 (ex-message error))})))

(defn- service-rpc
  "Answer with the body that `(f)` returns, or with a response of its own."
  [service {:keys [headers]} f]
  (let [accepted (str "application/x-" service "-request")
        content-type (get headers "content-type" "")]
    (if (= accepted content-type)
      (let [result (f)]
        (if (map? result)
          result
          (response 200 (str "application/x-" service "-result") result)))
      (refuse 415 (str "Expected POST with Content-Type '" accepted
                       "', but received '" content-type "' instead.")))))

(def ^:private patience-ms
  "How long a client waits for the outcome of a push without a sign of life."
  5000)

(defn- received
  "The response body to a push. When a large one keeps us busy after it has been
  read, the response begins before the outcome is known."
  ^InputStream [object-store {:keys [authorize-push on-push] :as opts} request]
  (let [read? (promise)
        outcome (promise)
        receive! (bound-fn []
                   (deliver outcome
                            (try
                              {:report (receive-pack/receive!
                                        object-store (request-input request)
                                        #(authorize-push (assoc % :request request))
                                        (cond-> (assoc opts :on-received #(deliver read? true))
                                          on-push (assoc :on-push #(on-push (assoc % :request request)))))}
                              (catch Throwable error {:error error})))
                   (deliver read? true))
        result! (fn [{:keys [report error]}] (if error (throw error) report))]
    (doto (Thread. ^Runnable receive! "geschichte-receive-pack") (.setDaemon true) (.start))
    @read?
    (if-let [outcome (deref outcome patience-ms nil)]
      (ByteArrayInputStream. (result! outcome))
      (produced-stream
       (fn [^OutputStream out]
         (pkt/keep-alive out (fn [^OutputStream out]
                               (.write out ^bytes (result! @outcome)))))))))

(defn- receive-pack [object-store opts request]
  (try
    (received object-store opts request)
    (catch IOException error (refuse 400 (ex-message error)))
    (catch clojure.lang.ExceptionInfo error
      (if (= ::receive-pack/malformed-request (:type (ex-data error)))
        (refuse 400 (ex-message error))
        (throw error)))))

(defn- upload-pack [object-store request]
  (let [v2? (= 2 (protocol-version request))
        {:keys [parsed refused]} (parse-body request (if v2? protocol/read-request! upload-pack/read-request!))]
    (or refused
        (let [{:keys [frames write!]} (when parsed
                                        ((if v2? serve/respond upload-pack/respond) object-store parsed))
              head (pkt/encode frames)]
          (if write!
            (produced-stream (fn [^OutputStream out]
                               (.write out head)
                               (write! out)))
            (ByteArrayInputStream. head))))))

(defn handler
  "A Ring handler serving the repository of `object-store`, which the caller
  opens with `geschichte.git.store/open` and closes after the last request. It
  answers paths ending in `/info/refs`, `/git-upload-pack` and
  `/git-receive-pack`.

  Listing refs stores the Git form of new native commits, so the connection
  must be able to write. Responses with a pack stream from an InputStream that
  the web server has to close, also when the client goes away.

  Pushes are refused unless `:authorize-push` is given. It is called for every
  ref update, before anything is published, with a map of the Ring `:request`, the
  `:ref`, `:kind` (`:create`, `:update` or `:delete`), `:old` and `:new` OIDs,
  `:fast-forward?`, and an `:object-store` that has the pushed objects, too, until
  the function returns. Only the result `true` allows the update; a string is
  the reason given to the client. `:max-pack-bytes` limits a push. `:on-push`
  is called after a push with the `:request`, the `:updates` that were made and the
  `:push-options`, for example to build something. The client waits for it, and
  shows a string that it returns, or several."
  ([object-store] (handler object-store nil))
  ([object-store {:keys [authorize-push] :as opts}]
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
         (cond-> (info-refs object-store opts request) (= :head request-method) (assoc :body nil))
         (= "git-upload-pack" service)
         (service-rpc service request #(upload-pack object-store request))
         (and authorize-push (= "git-receive-pack" service))
         (service-rpc service request #(receive-pack object-store opts request))
         :else (refuse 403 (str "Service not enabled: '" service "'")))))))
