(ns geschichte.server.standalone
  "Serves a directory of repositories on the HTTP server of the JDK, for one's own
  use or a small team. Accounts are in a file. For many databases, permissions and
  replication, use a Datahike server.

  Speaks plain HTTP: tokens can be read on the way unless it listens only to this
  machine, as by default, or stands behind a proxy with TLS."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.tools.cli :as cli]
            [datahike.api :as d]
            [geschichte.git.cache :as cache]
            [geschichte.git.store :as store]
            [geschichte.lfs.store :as lfs]
            [geschichte.projection :as projection]
            [geschichte.repo :as repo]
            [geschichte.server :as server]
            [geschichte.server.queries :as queries]
            [geschichte.workspace :as workspace])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io File IOException InputStream]
           [java.net InetSocketAddress]
           [java.security MessageDigest SecureRandom]
           [java.util Base64 HexFormat]
           [java.util.concurrent ExecutorService Executors TimeUnit]))

;; ---------------------------------------------------------------------------
;; HTTP

(defn- exchange! [handler ^HttpExchange exchange]
  (with-open [exchange exchange]
    (let [uri (.getRequestURI exchange)
          {:keys [status headers body]}
          (try
            (handler {:request-method (keyword (str/lower-case (.getRequestMethod exchange)))
                      :uri (.getPath uri)
                      :query-string (.getRawQuery uri)
                      :headers (into {} (map (fn [[name values]] [(str/lower-case name) (str/join "," values)]))
                                     (.getRequestHeaders exchange))
                      :body (.getRequestBody exchange)})
            (catch Throwable error
              (let [thread (Thread/currentThread)]
                (.uncaughtException (.getUncaughtExceptionHandler thread) thread error))
              {:status 500}))]
      (doseq [[name value] headers] (.set (.getResponseHeaders exchange) name value))
      (with-open [^InputStream body (or body (InputStream/nullInputStream))]
        (if (or (= 500 status) (= "HEAD" (.getRequestMethod exchange)))
          (.sendResponseHeaders exchange status -1)
          (do (.sendResponseHeaders exchange status
                                    (let [length (some-> (get headers "Content-Length") parse-long)]
                                      ;; Zero stands for a length that is not known.
                                      (cond (nil? length) 0 (zero? length) -1 :else length)))
              (try (.transferTo body (.getResponseBody exchange))
                   (catch IOException _ nil)))))))) ; the client is gone

(defn start-http!
  "Run a Ring handler. Returns what `stop-http!` takes, with the `:port`."
  [handler {:keys [host port] :or {host "127.0.0.1" port 0}}]
  (let [threads (Executors/newCachedThreadPool)
        http (HttpServer/create (InetSocketAddress. ^String host (int port)) 0)]
    (.setExecutor http threads)
    (.createContext http "/" (reify HttpHandler (handle [_ exchange] (exchange! handler exchange))))
    (.start http)
    {:http http :threads threads :port (.getPort (.getAddress http))}))

(defn stop-http! [{:keys [^HttpServer http ^ExecutorService threads]}]
  (.stop http 1)
  (.shutdown threads)
  (when-not (.awaitTermination threads 10 TimeUnit/SECONDS) (.shutdownNow threads)))

;; ---------------------------------------------------------------------------
;; Repositories

(defn- repositories
  "The repositories in a directory: `ada/notes` is that of `directory/ada/notes`,
  as `ges init` would make it. Each is opened when it is first asked for."
  [directory]
  {:directory directory :opened (atom {}) :large (atom {}) :cache (cache/create)})

(defn- root ^File [{:keys [directory]} name] (io/file directory name))

(defn- open-repository!
  "The object store of a repository, or nil if there is none. With `create?`, one
  without a checkout is made then."
  [{:keys [opened cache] :as repositories} create? name]
  (or (get @opened name)
      (locking opened
        (or (get @opened name)
            (let [root (root repositories name)
                  marker (projection/marker-file root)
                  new? (and create? (not (.exists marker)))]
              (when new?
                (projection/write-marker! root (projection/default-config))
                (d/create-database (:config (projection/read-marker marker))))
              (when (.exists marker)
                (let [conn (d/connect (:config (projection/read-marker marker)))]
                  (when new?
                    (repo/init! conn)
                    (repo/set-config! conn "core.bare" "true"))
                  (get (swap! opened assoc name (store/open conn {:cache cache})) name))))))))

(defn- open-large!
  "The store of a repository's large files, or nil if it has none and none is to be
  made."
  [{:keys [opened large]} name create?]
  (or (get @large name)
      (locking large
        (or (get @large name)
            (let [{:keys [conn]} (get @opened name)
                  config (lfs/beside (:config @conn))]
              (when (or create? (.exists (io/file (get-in config [:store :path]))))
                (get (swap! large assoc name (lfs/open! config)) name)))))))

(defn- close-repositories! [{:keys [opened large cache]}]
  (run! lfs/close! (vals @large))
  (doseq [[_ {:keys [conn] :as object-store}] @opened]
    (store/close! object-store)
    ;; An index that was stopped may have left a transaction on its way.
    (d/release conn {:sync? true}))
  (cache/close! cache))

(defn- checked-out?
  "Whether the files of a branch are in a directory, which would not follow a push."
  [{:keys [opened]} {:keys [repository ref]}]
  (let [{:keys [conn]} (get @opened repository)]
    (and (= ref (repo/current-ref conn)) (not (workspace/headless? @conn)))))

;; ---------------------------------------------------------------------------
;; Accounts

(defn- hash-of [^String token]
  (.formatHex (HexFormat/of)
              (.digest (MessageDigest/getInstance "SHA-256") (.getBytes token "UTF-8"))))

(defn- read-users [file]
  (if (.exists (io/file file)) (edn/read-string (slurp (io/file file))) {}))

(defn add-token!
  "Give `user` a new token, which replaces an old one, and return it. The `file`
  only has its hash."
  [file user]
  (let [token (.encodeToString (.withoutPadding (Base64/getUrlEncoder))
                               (let [bytes (byte-array 32)] (.nextBytes (SecureRandom.) bytes) bytes))]
    (when-not (re-matches #"[\w.+~-]+" user) (throw (ex-info "Not a user name" {:user user})))
    (io/make-parents (io/file file))
    (spit (io/file file) (str (pr-str (assoc-in (read-users file) [user :token] (hash-of token))) "\n"))
    token))

(defn- principal
  "The name of the user with the token that a request brings as its password."
  [file request]
  (when-let [{:keys [secret]} (server/credentials request)]
    (let [given (.getBytes ^String (hash-of secret))]
      (some (fn [[user {:keys [token]}]]
              (when (and token (MessageDigest/isEqual given (.getBytes ^String token))) user))
            (read-users file)))))

(defn- covers? [names repository]
  (boolean (some #(or (= % repository) (str/starts-with? repository (str % "/"))) names)))

(defn- may? [file public? {:keys [principal repository op]}]
  (let [{:keys [read write]} (get (read-users file) principal)
        write? (and principal (covers? (cons principal write) repository))]
    (case op
      :read (boolean (or public? write? (and principal (or (nil? read) (covers? read repository)))))
      :write (boolean write?)
      false)))

;; ---------------------------------------------------------------------------

(defn start!
  "Serve the repositories in `:directory`. Returns what `stop!` takes, with the
  `:port`. Options:

    :users    a file with `{\"ada\" {:token hash :read [name] :write [name]}}`,
              `users.edn` in the directory by default. A user may write to the
              repositories below their own name and those in `:write`, a name
              standing for all below it, too. They may read all, or those in `:read`
    :public?  whether everyone may read everything
    :index?   whether to answer questions about the code, true by default
    :host, :port  127.0.0.1 and a free port by default
    :max-pack-bytes  of a push, 2 GiB by default
    :origin  the address clients reach the server by if a proxy hides it, for Git LFS"
  [{:keys [directory users public? index? max-pack-bytes origin] :or {index? true} :as opts}]
  (let [users (or users (io/file directory "users.edn"))
        repositories (repositories directory)
        indexer (when index? (queries/indexer))
        handler (server/handler
                 {:open #(open-repository! repositories false %)
                  :create! #(open-repository! repositories true %)
                  :principal #(principal users %)
                  :may? #(may? users public? %)
                  :may-update? #(if (checked-out? repositories %) "the branch is checked out" true)
                  :readers (when index? queries/readers)
                  :indexer indexer
                  :lfs #(open-large! repositories %1 %2)
                  :origin origin
                  :max-pack-bytes (or max-pack-bytes (* 2 1024 1024 1024))})]
    (assoc (start-http! handler opts) :repositories repositories :indexer indexer)))

(defn stop! [{:keys [repositories indexer] :as running}]
  (stop-http! running)
  (try (some-> indexer queries/close!)
       (finally (close-repositories! repositories))))

(def ^:private options
  [["-d" "--dir DIRECTORY" "where the repositories are" :default "."]
   ["-p" "--port PORT" "port" :default 8080 :parse-fn parse-long]
   [nil "--host HOST" "address to listen at; 0.0.0.0 for all" :default "127.0.0.1"]
   [nil "--origin URL" "what clients reach the server by, if a proxy hides it, like https://git.example.org"]
   [nil "--users FILE" "accounts; users.edn in the directory by default"]
   [nil "--public" "let everyone read everything"]
   [nil "--no-index" "answer no questions about the code"]
   [nil "--token USER" "print a new token for a user and exit"]
   ["-h" "--help"]])

(defn -main [& args]
  (let [{:keys [errors summary] {:keys [dir port host origin users public no-index token help]} :options}
        (cli/parse-opts args options)
        users (io/file (or users (io/file dir "users.edn")))]
    (cond
      errors (do (run! println errors) (System/exit 1))
      help (println (str "Serve a directory of Geschichte repositories to Git clients.\n\n" summary))
      token (println (add-token! users token))
      :else
      (let [running (start! {:directory dir :port port :host host :origin origin :users users :public? public :index? (not no-index)})]
        (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable #(stop! running)))
        (println (str "Serving " (.getCanonicalPath (io/file dir)) " at http://" host ":" (:port running) "/"))
        (when (empty? (read-users users)) (println "Nobody may push yet: see --token"))
        @(promise)))))
