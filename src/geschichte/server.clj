(ns geschichte.server
  "Many repositories at one address, for Git and for queries.

  `handler` is a Ring handler without a dependency on Ring. The host says which
  repositories there are, who asks, and what they may do, so that a server for
  Datahike and an application like Simmis can use it with their own accounts.
  `geschichte.server.standalone` is a small host that serves a directory."
  (:require [clojure.string :as str]
            [geschichte.git.http-backend :as http-backend]
            [geschichte.repo :as repo]
            [geschichte.server.queries :as queries]
            [jsonista.core :as json])
  (:import [java.io ByteArrayInputStream]
           [java.net URLDecoder]
           [java.nio.charset StandardCharsets]
           [java.util Base64]))

(defn credentials
  "What the `authorization` of a request says: `{:scheme :basic :user :secret}`, as
  Git sends it, or `{:scheme :bearer :secret}`, also for `token`. Nil if there is
  none, or nothing one could read."
  [request]
  (when-let [[_ scheme value] (re-matches #"(?i)\s*(basic|bearer|token)\s+(\S+)\s*"
                                          (or (get-in request [:headers "authorization"]) ""))]
    (if (= "basic" (str/lower-case scheme))
      (try
        (let [[user secret] (str/split (String. (.decode (Base64/getDecoder) ^String value) StandardCharsets/UTF_8)
                                       #":" 2)]
          (when secret {:scheme :basic :user user :secret secret}))
        (catch IllegalArgumentException _ nil))
      {:scheme :bearer :secret value})))

(defn- response
  ([status message] (response status message nil))
  ([status message headers]
   {:status status :body (ByteArrayInputStream. (.getBytes (str message "\n") StandardCharsets/UTF_8))
    :headers (merge {"Content-Type" "text/plain; charset=utf-8" "Cache-Control" "no-store"
                     "X-Content-Type-Options" "nosniff"}
                    headers)}))

(defn- ask [realm]
  (response 401 "Authentication required"
            {"WWW-Authenticate" (str "Basic realm=\"" realm "\", charset=\"UTF-8\"")}))

(defn- route
  "The `:repository` and either Git's `:service` or the `:question` of a path like
  \"/ada/notes.git/info/refs\" or \"/ada/notes/-/uses\"."
  [prefix ^String uri]
  (when (str/starts-with? uri (str prefix "/"))
    (when-let [[_ name service question]
               (re-matches #"/((?:[\w.+~-]+/)*?[\w.+~-]+?)(?:\.git)?/(?:(info/refs|git-(?:upload-pack|receive-pack|upload-archive))|-/(\w+))"
                           (subs uri (count prefix)))]
      (when-not (some #(or (= "-" %) (str/starts-with? % ".")) (str/split name #"/"))
        {:repository name :service service :question question}))))

(defn- parameters [query-string]
  (into {}
        (keep (fn [parameter]
                (let [[name value] (map #(URLDecoder/decode ^String % "UTF-8") (str/split parameter #"=" 2))]
                  (when value [name value]))))
        (str/split (or query-string "") #"&")))

(defn- answer
  "Answer a question in JSON, or in EDN for those who accept it."
  [object-store indexer readers question {:keys [headers query-string request-method]}]
  (if-not (contains? #{:get :head} request-method)
    (response 405 "Method Not Allowed" {"Allow" "GET, HEAD"})
    (try
      (let [found (queries/answer object-store indexer readers question
                                  (try (parameters query-string)
                                       (catch IllegalArgumentException _ {})))]
        (cond
          ;; Contents of others must not run in the browser as if they were ours.
          (bytes? found) (assoc (response 200 "" {"Content-Type" "application/octet-stream"
                                                  "Content-Security-Policy" "sandbox"})
                                :body (ByteArrayInputStream. found))
          (str/includes? (get headers "accept" "") "application/edn")
          (response 200 (binding [*print-length* nil *print-level* nil *print-namespace-maps* false] (pr-str found))
                    {"Content-Type" "application/edn; charset=utf-8"})
          :else (response 200 (json/write-value-as-string found)
                          {"Content-Type" "application/json; charset=utf-8"})))
      (catch clojure.lang.ExceptionInfo error
        (let [{:keys [type status]} (ex-data error)]
          (if (= ::queries/refused type)
            (response status (ex-message error) (when (= 503 status) {"Retry-After" "10"}))
            (throw error)))))))

(defn handler
  "A Ring handler for repositories by their names, which may have slashes:
  \"/ada/notes.git\" is \"ada/notes\". At \"/ada/notes/-/\" it answers the questions
  of `geschichte.server.queries/answer`, in JSON or EDN.

    :open       a function of a name that returns an open `geschichte.git.store`,
                or nil. The host closes it, after the last request
    :create!    the same, for a repository that someone pushes to who may write
                to it, but which is not there. None is created if not given
    :principal  who asks: a function of the request. Nil is anyone
    :may?       whether they may: a function of `{:principal :repository :op}`,
                where `:op` is :read, for clones and questions, or :write. It is
                also asked about names without a repository
    :may-update?  asked for each ref of a push, also with the `:ref`, `:kind`,
                `:old`, `:new`, `:fast-forward?`, `:push-options` and an
                `:object-store` that has the pushed objects, too, while it is
                asked: true, or a reason why not. All are allowed to those who may
                write, if not given
    :on-push    called after a push with the `:principal`, `:repository`, `:updates`
                and `:push-options`. The client waits for it, and shows a string
                that it returns, or several
    :readers    for questions about the code: a function of a connection, a ref and
                an object store that returns the readers for `geschichte.code`
    :indexer    from `queries/indexer`, needed with `:readers`. The current branch
                is indexed after each push, others when someone asks about them
    :prefix     where the repositories are, like \"/git\"
    :realm      what a client shows when it asks for a password
    :max-pack-bytes  of a push

  Who may not read a repository is told that there is none, or asked for a
  password if they gave none."
  [{:keys [open create! principal may? may-update? on-push readers indexer prefix realm max-pack-bytes]
    :or {prefix "" realm "Geschichte" may-update? (constantly true)}}]
  (when (and readers (not indexer)) (throw (ex-info "Readers need an :indexer" {})))
  (fn [{:keys [uri query-string] :as request}]
    (if-let [{:keys [repository service question]} (route prefix (or uri ""))]
      (let [who (principal request)
            may? (fn [op] (true? (may? {:principal who :repository repository :op op})))
            write? (or (= "git-receive-pack" service)
                       (and (= "info/refs" service)
                            (= "git-receive-pack" (get (parameters query-string) "service"))))]
        (cond
          (not (may? :read)) (if who (response 404 "Repository not found") (ask realm))
          (and write? (not (may? :write)))
          (if who (response 403 "You may not write to this repository") (ask realm))
          :else
          (if-let [{:keys [conn] :as object-store} (or (open repository) (when (and write? create!) (create! repository)))]
            (cond
              question (answer object-store indexer readers question request)
              write?
              ((http-backend/handler
                object-store
                {:max-pack-bytes max-pack-bytes
                 :authorize-push #(may-update? (-> (dissoc % :request)
                                                   (assoc :principal who :repository repository :op :write)))
                 :on-push (fn [{:keys [updates] :as push}]
                            (let [current (repo/current-ref conn)]
                              (when (and readers (some #(and (= current (:ref %)) (:new %)) updates))
                                (queries/index! indexer object-store readers current)))
                            (when on-push
                              (on-push (-> (dissoc push :request) (assoc :principal who :repository repository)))))})
               request)
              :else ((http-backend/handler object-store) request))
            (response 404 "Repository not found"))))
      (response 404 "Not found"))))
