(ns geschichte.git-http-server
  "Runs a Ring handler on the JDK's HTTP server, for tests and measurements."
  (:require [clojure.string :as str])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.io InputStream]
           [java.net InetAddress InetSocketAddress]
           [java.util.concurrent Executors]))

(defn- exchange! [handler ^HttpExchange exchange]
  (with-open [exchange exchange]
    (let [uri (.getRequestURI exchange)
          {:keys [status headers ^InputStream body]}
          (handler {:request-method (keyword (str/lower-case (.getRequestMethod exchange)))
                    :uri (.getPath uri)
                    :query-string (.getRawQuery uri)
                    :headers (into {} (map (fn [[name values]]
                                             [(str/lower-case name) (str/join "," values)]))
                                   (.getRequestHeaders exchange))
                    :body (.getRequestBody exchange)})]
      (doseq [[name value] headers] (.set (.getResponseHeaders exchange) name value))
      (if body
        (with-open [body (if (string? body)
                           (java.io.ByteArrayInputStream. (.getBytes ^String body "UTF-8"))
                           body)]
          (.sendResponseHeaders exchange status 0)
          (.transferTo ^InputStream body (.getResponseBody exchange)))
        (.sendResponseHeaders exchange status -1)))))

(defn with-server
  "Call `f` with the URL of a server running `handler`."
  [handler f]
  (let [threads (Executors/newCachedThreadPool)
        server (HttpServer/create (InetSocketAddress. (InetAddress/getLoopbackAddress) 0) 0)]
    (.setExecutor server threads)
    (.createContext server "/" (reify HttpHandler (handle [_ exchange] (exchange! handler exchange))))
    (.start server)
    (try
      (f (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/repo.git"))
      (finally (.stop server 0) (.shutdownNow threads)))))
