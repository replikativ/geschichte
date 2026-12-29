(ns geschichte.server-test
  "A directory of repositories, used by native Git and over HTTP."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.projection :as projection]
            [geschichte.repo :as repo]
            [geschichte.server :as server]
            [geschichte.git.store :as store]
            [geschichte.server.queries :as queries]
            [geschichte.server.standalone :as standalone]
            [jsonista.core :as json])
  (:import [java.net URI URLEncoder]
           [java.net.http HttpClient HttpRequest HttpResponse$BodyHandlers]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]))

(defn- run-git [directory & args]
  (apply shell/sh "git" "-C" (str directory) "-c" "user.name=Grace" "-c" "user.email=grace@example.org"
         "-c" "commit.gpgsign=false" "-c" "credential.helper=" "-c" "core.askPass=true"
         "-c" "maintenance.auto=false" "-c" "gc.auto=0" args))

(defn- git [directory & args]
  (let [{:keys [exit out err]} (apply run-git directory args)]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    (str/trim out)))

(defn- commit! [work files message]
  (doseq [[path text] files]
    (io/make-parents (io/file work path))
    (spit (io/file work path) text))
  (git work "add" ".")
  (git work "commit" "-q" "-m" message)
  (git work "rev-parse" "HEAD"))

(defn- serving
  "Call `(f {:url :work :directory :tokens})` with a server for ada and bob, and a
  repository of ada's that is not pushed yet."
  [opts f]
  (let [directory (.toFile (Files/createTempDirectory "geschichte-server-" (make-array FileAttribute 0)))
        repositories (io/file directory "repositories")
        users (io/file repositories "users.edn")
        work (io/file directory "work")]
    (try
      (let [tokens (into {} (map (fn [user] [user (standalone/add-token! users user)])) ["ada" "bob"])
            running (standalone/start! (assoc opts :directory repositories))]
        (try
          (git directory "init" "-q" "-b" "main" "work")
          (f {:url (fn [user path]
                     (str "http://" (when user (str user ":" (tokens user "wrong") "@")) "127.0.0.1:" (:port running) path))
              :running running :directory directory :repositories repositories :users users :tokens tokens :work work})
          (finally (when-not (.isShutdown ^java.util.concurrent.ExecutorService (:threads running))
                     (standalone/stop! running)))))
      (finally (run! io/delete-file (reverse (file-seq directory)))))))

(defn- ask
  "The status, content type and body of an answer to `user`."
  [{:keys [url tokens]} user path & [accept]]
  (let [request (cond-> (HttpRequest/newBuilder (URI/create (url nil path)))
                  user (.header "Authorization" (str "Bearer " (tokens user "wrong")))
                  accept (.header "Accept" accept))
        response (.send (HttpClient/newHttpClient) (.build request) (HttpResponse$BodyHandlers/ofString))]
    {:status (.statusCode response) :body (.body response)
     :type (.orElse (.firstValue (.headers response) "content-type") nil)}))

(defn- question [server user what & parameters]
  (let [{:keys [status body]}
        (ask server user (str "/ada/app/-/" what "?"
                              (str/join "&" (for [[k v] (partition 2 parameters)]
                                              (str k "=" (URLEncoder/encode (str v) "UTF-8"))))))]
    (if (= 200 status) (json/read-value body json/keyword-keys-object-mapper) [status (str/trim body)])))

(deftest repositories-are-made-by-pushing
  (serving
   {}
   (fn [{:keys [url work directory repositories users] :as server}]
     (commit! work {"a" "1"} "one")
     (testing "only where one may write"
       (are [user path message] (let [{:keys [exit err]} (run-git work "push" "-q" (url user path) "main")]
                                  (and (not (zero? exit)) (str/includes? err message)))
         nil "/ada/app.git" "Authentication failed"
         "eve" "/ada/app.git" "Authentication failed"
         "bob" "/ada/app.git" "403"
         "ada" "/adams/app.git" "403"
         "ada" "/ada/../bob/app.git" "403"
         "ada" "/ada/.geschichte/app.git" "not found"))
     (is (= ["users.edn"] (seq (.list repositories))) "nothing was made")
     (git work "push" "-q" (url "ada" "/ada/app.git") "main" "main:refs/tags/v1")
     (git directory "clone" "-q" (url "bob" "/ada/app") "clone")
     (is (= "1" (slurp (io/file directory "clone" "a"))))
     (testing "reading takes an account as well"
       (is (= 401 (:status (ask server nil "/ada/app/-/refs"))))
       (is (= 401 (:status (ask server nil "/ada/none/-/refs"))) "which does not tell what there is")
       (is (= 404 (:status (ask server "bob" "/ada/none/-/refs")))))
     (testing "accounts can change while it runs"
       (spit users (pr-str (-> (edn/read-string (slurp users))
                               (assoc-in ["bob" :read] ["shared"])
                               (assoc-in ["bob" :write] ["shared"]))))
       (is (= 404 (:status (ask server "bob" "/ada/app/-/refs"))))
       (git work "push" "-q" (url "bob" "/shared/app") "main"))
     (testing "a branch that is checked out does not move"
       (let [root (io/file repositories "ada/app")
             conn (d/connect (:config (projection/read-marker (projection/marker-file root))))]
         (try
           (repo/set-config! conn "core.bare" "false")
           (commit! work {"a" "2"} "two")
           (is (str/includes? (:err (run-git work "push" (url "ada" "/ada/app") "main")) "the branch is checked out"))
           (git work "push" "-q" (url "ada" "/ada/app") "main:other")
           (finally (d/release conn))))))))

(deftest everyone-may-read-what-is-public
  (serving
   {:public? true}
   (fn [{:keys [url work directory] :as server}]
     (commit! work {"a" "1"} "one")
     (git work "push" "-q" (url "ada" "/ada/app") "main")
     (git directory "clone" "-q" (url nil "/ada/app") "clone")
     (is (= 200 (:status (ask server nil "/ada/app/-/refs"))))
     (is (str/includes? (:err (run-git work "push" "-q" (url nil "/ada/app") "main:x")) "Authentication failed")))))

(deftest stopping-waits-for-what-is-being-written
  (let [writing (promise)
        files (fn [directory] (into {} (map (juxt str #(.lastModified ^java.io.File %))) (file-seq directory)))]
    (with-redefs [code/index! (fn [conn _]
                                (dotimes [index 1000]
                                  (when (= 5 index) (deliver writing true))
                                  (d/transact! conn [{:db/ident :test/count :db/doc (str index)}]))
                                (Thread/sleep 60000))]
      (serving
       {}
       (fn [{:keys [url work repositories running]}]
         (commit! work {"a" "1"} "one")
         (git work "push" "-q" (url "ada" "/ada/app") "main")
         @writing
         (standalone/stop! running)
         (let [before (files repositories)]
           (Thread/sleep 500)
           (is (= before (files repositories)) "nothing changes any more")))))))

(deftest questions-are-answered
  (serving
   {}
   (fn [{:keys [url work] :as server}]
     (let [core "(ns app.core)\n\n(defn add [a b]\n  (+ a b))\n"
           one (commit! work {"src/app/core.clj" core "README.md" "# App\n"} "one")
           two (commit! work {"src/app/main.clj" "(ns app.main\n  (:require [app.core :as core]))\n\n(defn -main []\n  (core/add 1 2))\n"} "two")
           three (commit! work {"src/app/core.clj" (str/replace core "(+ a b)" "(+ b a)") "bin" "\u0000\u0001"} "three")
           ask* (partial question server "bob")]
       (git work "push" "-q" (url "ada" "/ada/app") "main" (str two ":refs/heads/old") "main:refs/tags/v1")
       (is (= {:head "refs/heads/main"
               :refs (update-keys {"refs/heads/main" three "refs/heads/old" two "refs/tags/v1" three} keyword)}
              (ask* "refs")))
       (testing "commits"
         (is (= ["three\n" "two\n" "one\n"] (map :message (ask* "commits"))))
         (is (= [{:commit two :parents [one] :author "Grace"}]
                (map #(-> (select-keys % [:commit :parents :author]) (update :author :name))
                     (ask* "commits" "rev" "old" "n" 1)))))
       (testing "files"
         (is (= [["README.md" "file"] ["bin" "file"] ["src" "directory"]] (map (juxt :name :kind) (ask* "tree"))))
         (is (= ["core.clj"] (map :name (ask* "tree" "path" "src/app" "rev" one))))
         (is (= {:status 200 :type "application/octet-stream" :body core}
                (ask server "bob" "/ada/app/-/file?path=src/app/core.clj&rev=old"))))
       (testing "what changed"
         (let [{:keys [files] :as diff} (ask* "diff")
               [bin core] files]
           (is (= [two three] ((juxt :from :to) diff)))
           (is (= ["bin" "added" nil] ((juxt :path :status :patch) bin)))
           (is (str/includes? (:patch core) "-  (+ a b))\n+  (+ b a))"))
           (is (= ["add" "(defn add [a b]\n  (+ a b))"] ((juxt :name :before) (first (get-in core [:code :changes]))))))
         (is (= ["bin" "src/app/main.clj"]
                (map :path (filter #(= "deleted" (:status %)) (:files (ask* "diff" "from" "main" "to" one)))))
             "from any commit to any other"))
       (testing "definitions and uses"
         (is (= [["src/app/core.clj" 3]] (map (juxt :path :line) (ask* "definitions" "name" "app.core/add"))))
         (is (= ["-main"] (map :name (ask* "uses" "name" "app.core/add"))))
         (is (= ["-main"] (map :name (ask* "uses" "name" "app.core/add" "ref" "old"))))
         (is (= [one three] (map :commit (ask* "history" "name" "app.core/add"))))
         (is (= [["(defn -main []" nil]] (map (juxt :summary :text) (ask* "uses" "name" "app.core/add"))))
         (is (= ["(defn -main []\n  (core/add 1 2))"] (map :text (ask* "uses" "name" "app.core/add" "text" "true"))))
         (testing "follow the next push"
           (commit! work {"src/app/more.clj" "(ns app.more (:require [app.core :refer [add]]))\n(def x (add 1 1))\n"} "four")
           (git work "push" "-q" (url "ada" "/ada/app") "main")
           (is (= #{"-main" "x" "app.more"} (into #{"app.more"} (map :name) (ask* "uses" "name" "app.core/add"))))))
       (testing "what a change may affect"
         (git work "checkout" "-q" "-b" "feature" one)
         (let [five (commit! work {"src/app/core.clj" (str/replace core "add" "sum")
                                   "src/app/total.clj" "(ns app.total (:require [app.core :refer [sum]]))\n(defn total [] (sum 1 2))\n"
                                   "test/app/total_test.clj" "(ns app.total-test (:require [app.total :as t] [clojure.test :refer [deftest is]]))\n(deftest adds (is (= 3 (t/total))))\n"}
                             "five")
               rows (fn [answer] (map (juxt :name :distance) (:rows answer)))]
           (git work "push" "-q" (url "ada" "/ada/app") "feature")
           (is (= {:rows [["total" 1] ["adds" 2]] :unknown []}
                  (-> (ask* "impact" "name" "app.core/sum" "ref" "feature") (as-> answer (assoc answer :rows (rows answer))))))
           (let [answer (ask* "affected" "from" "main" "to" "feature")]
             (is (= [one five] ((juxt :from :to) answer)) "since the branch left main")
             (is (= #{["sum" 0] ["total" 0] ["adds" 0]} (set (remove (comp nil? first) (rows answer))))))
           (is (= ["adds"] (keep first (rows (ask* "affected" "to" "feature" "tests" "true")))) "since its parent")
           (is (= {"add" 0 "x" 0 "-main" 1} (dissoc (into {} (rows (ask* "affected" "from" two "to" "main"))) nil)))))
       (testing "what a change may affect while someone pushes"
         (let [changed code/changed
               six (delay (commit! work {"test/app/total_test.clj" "(ns app.total-test (:require [app.total :as t] [clojure.test :refer [deftest is]]))\n(deftest adds (is (= 4 (t/total))))\n"} "six")
                          (git work "push" "-q" (url "ada" "/ada/app") "feature")
                          (ask* "uses" "name" "app.total/total" "ref" "feature"))]
           (with-redefs [code/changed (fn [& args] @six (apply changed args))]
             (is (= [["adds" 0]] (keep (fn [{:keys [name distance]}] (when name [name distance]))
                                       (:rows (ask* "affected" "to" "feature" "tests" "true"))))))))
       (testing "what the code does"
         (let [write #(commit! work {"src/app/web.clj" (str "(ns app.web (:require [app.total :as t]))\n(defn show [{:keys [params]}] " % ")\n")} "web")]
           (write "(t/total)")
           (git work "push" "-q" (url "ada" "/ada/app") "feature:refs/heads/safe")
           (let [unsafe (write "(slurp (:name params))")]
             (commit! work {"lesart.edn" "{:checks {:any {:about \"All\" :query [:find ?code :in $ % :where [?code :line _]] :reports \"(ns a) (def x 1)\" :passes \"(ns a)\"}} :without [:unused-private]}"} "own checks")
             (git work "push" "-q" (url "ada" "/ada/app") "feature")
             (let [{:keys [findings checks]} (ask* "check" "from" "safe" "to" "feature")]
               (is (= [["path-from-outside" "src/app/web.clj" 2]] (map (juxt :check :path :line) findings)) "and not the check of the repository")
               (is (str/includes? (:path-from-outside checks) "names a file")))
             (is (= [] (:findings (ask* "check" "to" "safe"))))
             (is (= [] (:findings (ask* "check" "from" unsafe "to" "feature")))))
           (is (= ["app.total/total" "app.web/show"]
                  (filter #{"app.total/total" "app.web/show"} (map :code (:rows (ask* "ask" "question" "affected" "name" "app.core/sum" "rev" "safe")))))))
         (testing "with what is missing, and settings that are wrong"
           (let [push (fn [files] (let [oid (commit! work files "more")] (git work "push" "-q" (url "ada" "/ada/app") "feature") oid))]
             (push {"src/app/bad.clj" "(ns app.bad)\n(def x 1))" "lesart.edn" ""})
             (is (= [["src/app/bad.clj" 2]] (map (juxt :path :line) (:unread (ask* "check" "to" "feature")))))
             (is (= [false 1] ((juxt :light (comp count :unread)) (ask* "ask" "question" "callers" "name" "app.bad/x" "rev" "feature"))))
             (push {"lesart.edn" "{:library 1}"})
             (is (= [400 "lesart.edn: :library is a map of names, as \"my.db/run\", and what they do, see lesart.clojure.library"] (ask* "check" "to" "feature")))
             (push {"lesart.edn" "{:parameters {:forbidden-dependency {:layers 5}}}"})
             (is (= 400 (first (ask* "check" "to" "feature"))))
             (with-redefs [queries/longest-ms -1]
               (push {"lesart.edn" "{}"})
               (is (= [422 "This program is too much for the server. Try `ges code` on your machine."] (ask* "check" "to" "feature"))))
             (is (= 422 (first (ask* "check" "to" "feature"))) "which is not tried again")
             (push (into {"lesart.edn" ""} (map (fn [i] [(str "src/large" i ".clj") (str "(ns large" i ")" (apply str (repeat 1000000 " ")))])) (range 17)))
             (is (= [422 "This program is too much for the server: there are more than 16000000 characters of code. Try `ges code` on your machine."]
                    (ask* "check" "to" "feature"))))))
       (testing "what cannot be answered"
         (are [expected actual] (= expected actual)
           [404 "Unknown question: nonsense"] (ask* "nonsense")
           [404 "Unknown revision: nowhere"] (ask* "commits" "rev" "nowhere")
           [404 "No such file: src/none"] (ask* "file" "path" "src/none")
           [404 "Not a file: src"] (ask* "file" "path" "src")
           [404 "Not a directory: README.md"] (ask* "tree" "path" "README.md")
           [404 "Unknown ref: nowhere"] (ask* "uses" "name" "x" "ref" "nowhere")
           [400 "The parameter 'name' is missing"] (ask* "uses")
           [404 "Unknown ref: nowhere"] (ask* "affected" "to" "nowhere")
           [404 "nothing is called 'nothing'"] (ask* "ask" "question" "callers" "name" "nothing")
           [400 "The parameter 'question' is one of affected, callees, callers, comes-from, does, ends-up, key-reads, key-writes"] (ask* "ask" "name" "x")
           [404 "Unknown revision: nowhere"] (ask* "affected" "from" "nowhere")))
       (testing "in EDN"
         (let [{:keys [type body]} (ask server "bob" "/ada/app/-/uses?name=app.core/add" "application/edn")]
           (is (= "application/edn; charset=utf-8" type))
           (is (= :defn (:kind (first (edn/read-string body)))))))))))

(deftest large-files-are-not-read-for-answers
  (serving
   {}
   (fn [{:keys [url work] :as server}]
     (commit! work {"README.md" "# App\n"} "one")
     (commit! work {"large.bin" (apply str (repeat 300000 "large"))
                    "src/large.clj" (str "(ns large)" (apply str (repeat 300000 "    ")))} "two")
     (git work "push" "-q" (url "ada" "/ada/app") "main")
     (let [read-object @#'store/read-object*
           ask* (partial question server "bob")
           largest (atom 0)]
       (with-redefs-fn {#'store/read-object* (fn [& args]
                                               (let [{:keys [^bytes payload] :as found} (apply read-object args)]
                                                 (when payload (swap! largest max (alength payload)))
                                                 found))
                        #'queries/max-file-bytes 1000000}
         #(do (is (= [["large.bin" "added" nil nil] ["src/large.clj" "added" nil {:after "Too large"}]]
                     (map (juxt :path :status :patch (comp :errors :code)) (:files (ask* "diff")))))
              (is (= [] (ask* "definitions" "name" "large")))
              (is (= [422 "This file is too large for the server to send. Clone the repository instead: large.bin"]
                     (ask* "file" "path" "large.bin")))))
       (is (< 0 @largest 1000000))))))

(deftest questions-about-code-do-not-hold-the-index
  (let [indexer (assoc (queries/indexer) :patience-ms 50)
        started (promise) go (promise) runs (atom 0)
        ask (fn [key f] (try (@#'queries/worked-out! indexer (constantly {}) key f) (catch clojure.lang.ExceptionInfo e (:status (ex-data e)))))]
    (try
      (is (= 503 (ask :slow #(do (swap! runs inc) (deliver started true) @go :done))) "it takes too long to wait for it")
      @started
      (is (= 503 (ask :slow #(swap! runs inc))))
      (is (= (repeat 20 503) (doall (for [i (range 20)] (ask i (constantly i))))))
      (is (= 16 (.size (.getQueue ^java.util.concurrent.ThreadPoolExecutor (:questions indexer)))) "nor do others pile up")
      (is (= 1 (.get ^java.util.concurrent.Future (.submit ^java.util.concurrent.ExecutorService (:threads indexer) ^Callable (constantly 1)) 5 java.util.concurrent.TimeUnit/SECONDS)))
      (deliver go true)
      (is (= :done (loop [n 0] (let [found (ask :slow #(swap! runs inc))] (if (and (= 503 found) (< n 100)) (recur (inc n)) found)))))
      (is (= 1 @runs) "the answer is kept")
      (finally (deliver go true) (queries/close! indexer)))))

(deftest a-slow-index-does-not-hold-the-client
  (let [slow (promise)
        indexer (assoc (queries/indexer) :patience-ms 50)]
    (try
      (with-redefs [code/index! (fn [& _] @slow {:commit nil})]
        (let [task (queries/index! indexer {:conn :c} (constantly []) "refs/heads/main")]
          (is (identical? task (queries/index! indexer {:conn :c} (constantly []) "refs/heads/main"))
              "one at a time for a ref")
          (deliver slow true)
          (.get task)))
      (finally (queries/close! indexer)))))

(deftest credentials-are-read-as-clients-send-them
  (let [of #(server/credentials {:headers {"authorization" %}})
        basic #(str "Basic " (.encodeToString (Base64/getEncoder) (.getBytes ^String % "UTF-8")))]
    (is (= {:scheme :basic :user "ada" :secret "a:b"} (of (basic "ada:a:b"))))
    (is (= {:scheme :bearer :secret "t"} (of "bearer t") (of "token t")))
    (is (every? nil? (map of [nil "" "Basic" "Basic ???" (basic "ada") "Digest x"])))))
