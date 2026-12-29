(ns geschichte.lfs-test
  "Large files beside the history: stored, read in parts, erased for good, and used
  by the real `git lfs`."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.content :as content]
            [geschichte.git.object :as object]
            [geschichte.lfs :as lfs]
            [geschichte.lfs.http :as lfs-http]
            [geschichte.lfs.store :as store]
            [geschichte.repo :as repo]
            [geschichte.server :as server]
            [geschichte.server.standalone :as standalone]
            [jsonista.core :as json])
  (:import [java.io ByteArrayInputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Arrays Random]))

(def ^:private small-chunks
  {:chunk-min-size 2048 :chunk-size 8192 :chunk-max-size 32768})

(defn- noise [size seed]
  (let [value (byte-array size)] (.nextBytes (Random. seed) value) value))

(defn- with-directory [f]
  (let [directory (.toFile (Files/createTempDirectory "geschichte-lfs-" (make-array FileAttribute 0)))]
    (try (f directory) (finally (run! io/delete-file (reverse (file-seq directory)))))))

(defn- put! [files ^bytes value & [opts]]
  (store/put! files (ByteArrayInputStream. value) (alength value) (merge small-chunks opts)))

(defn- failure [f] (try (f) nil (catch clojure.lang.ExceptionInfo error (:type (ex-data error)))))

(defn- same? [^bytes one ^bytes two] (Arrays/equals one two))

(defn- in-files?
  "Whether 64 bytes from `offset` of `value` are in some file of the directory."
  [directory ^bytes value offset]
  (let [wanted (String. value (int offset) 64 "ISO-8859-1")]
    (boolean (some #(str/includes? (String. (Files/readAllBytes (.toPath ^java.io.File %)) "ISO-8859-1") wanted)
                   (filter #(.isFile ^java.io.File %) (file-seq directory))))))

(deftest a-file-is-stored-read-and-erased
  (with-directory
    (fn [directory]
      (let [config {:store {:backend :file :path (str (io/file directory "store-lfs")) :id (random-uuid)}}
            files (store/open! config)
            one (noise 200000 1)
            two (byte-array (concat (take 150000 one) (noise 50000 2)))
            {:keys [oid] :as stored-file} (put! files one)
            other (delay (put! files two))]
        (try
          (is (= {:oid oid :size 200000} stored-file (put! files one) (put! files one {:oid oid})))
          (is (same? one (.readAllBytes (store/open-stream files oid))))
          (testing "again in other chunks, which do not stay"
            (let [stored #(count (filter (fn [^java.io.File file] (.isFile file)) (file-seq directory))) before (stored)]
              (is (= stored-file (put! files one {:chunk-min-size 1024 :chunk-size 2048 :chunk-max-size 4096})))
              (is (<= (stored) before))
              (is (same? one (.readAllBytes (store/open-stream files oid))))))
          (testing "in parts"
            (doseq [[from length] [[0 1] [0 0] [199999 1] [200000 0] [7 100000] [32768 32768]]]
              (is (same? (Arrays/copyOfRange ^bytes one (int from) (int (+ from length)))
                         (.readAllBytes (store/open-stream files oid from length)))))
            (is (thrown? clojure.lang.ExceptionInfo (store/open-stream files oid 1 200000))))
          (testing "only what a reader asks for is loaded"
            (let [read (atom 0) checked @#'content/checked-payload]
              (with-redefs-fn {#'content/checked-payload (fn [& args] (swap! read inc) (apply checked args))}
                #(with-open [in (store/open-stream files oid)] (.read in) (is (= 1 @read))))))
          (testing "an upload must be the file that it says"
            (is (= ::store/mismatch (failure #(put! files two {:oid (apply str (repeat 64 "0"))}))))
            (is (some? (failure #(store/put! files (ByteArrayInputStream. (byte-array 5)) 6))))
            (is (not (in-files? directory two 170000)) "and leaves nothing if it is not"))
          (testing "uploads at the same time, of which one fails"
            (let [values (mapv #(noise 60000 (+ 10 %)) (range 4))
                  results (doall (pmap #(failure (fn [] (put! files % (when (= % (first values)) {:oid (apply str (repeat 64 "0"))})))) values))]
              (is (= [::store/mismatch nil nil nil] results))
              (is (= [false true true true] (mapv #(in-files? directory % 50000) values)))
              (is (empty? (d/datoms @(:conn files) :aevt :geschichte.lfs/uploading)))))
          (testing "an empty file"
            (let [{:keys [oid size]} (put! files (byte-array 0))]
              (is (= 0 size (alength (.readAllBytes (store/open-stream files oid)))))))
          (testing "erased for good"
            @other
            (is (in-files? directory one 170000))
            (is (= {:oid oid :size 200000 :erased-by "Ada" :reason "Asked to"}
                   (dissoc (store/erase! files oid {:by "Ada" :reason "Asked to"}) :erased)))
            (is (not (in-files? directory one 170000)))
            (is (nil? (store/open-stream files oid)))
            (is (= ::store/erased (failure #(put! files one)) (failure #(put! files one {:oid oid}))))
            (is (not (in-files? directory one 170000)) "nor does a refused upload leave it")
            (is (some? (failure #(store/put! files (ByteArrayInputStream. one) 200001 small-chunks))))
            (is (not (in-files? directory one 170000)) "nor one that broke off")
            (is (nil? (store/erase! files (apply str (repeat 64 "0")))))
            (is (same? two (.readAllBytes (store/open-stream files (:oid @other)))) "a file with the same parts stays")
            (is (= #{[oid true] [(:oid @other) false]}
                   (set (map (juxt :oid (comp some? :erased)) (filter #(= 200000 (:size %)) (store/files files)))))))
          (finally (store/close! files)))
        (testing "an interrupted erasure is finished when the store is opened"
          (let [files (store/open! config)]
            (try
              (with-redefs [d/gc-storage (fn [& _] (throw (ex-info "Stopped" {:type ::stopped})))]
                (is (= ::stopped (failure #(store/erase! files (:oid @other))))))
              (is (in-files? directory two 170000))
              (finally (store/close! files))))
          (let [files (store/open! config)]
            (try
              (is (not (in-files? directory two 170000)))
              (is (some? (:erased (store/info files (:oid @other)))))
              (finally (store/close! files)))))
        (testing "what a stopped process left of an erased file goes when the store is opened"
          (let [files (store/open! config)]
            (try
              (with-redefs [d/gc-storage (fn [& _] (throw (ex-info "Stopped" {:type ::stopped})))]
                (is (= ::stopped (failure #(put! files one)))))
              (is (in-files? directory one 170000))
              (finally (store/close! files))))
          (store/close! (store/open! config))
          (is (not (in-files? directory one 170000))))
        (testing "one that is being read stops"
          (let [files (store/open! config) value (noise 5000 5) {:keys [oid]} (put! files value)]
            (try
              (with-open [in (store/open-stream files oid)]
                (.read in)
                (store/erase! files oid)
                (is (= ::store/erased (failure #(.read in)) (failure #(.readAllBytes in)))))
              (finally (store/close! files)))))
        (testing "and one that did not work says so"
          (let [files (store/open! config) {:keys [oid]} (put! files (noise 50000 3))]
            (try
              (with-redefs [d/gc-storage (fn [& _] nil)]
                (is (= ::store/not-erased (failure #(store/erase! files oid)))))
              (is (in-files? directory (noise 50000 3) 40000))
              (put! files (noise 5000 6))
              (is (not (in-files? directory (noise 50000 3) 40000)) "the next upload tries again")
              (is (some? (:erased (store/erase! files oid))))
              (finally (store/close! files)))))))))

(deftest pointers-are-not-merged-by-lines
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          write! #(:content (repo/write! conn "video" (.getBytes ^String %)))
          text (fn [digit size] (lfs/pointer {:oid (apply str (repeat 64 digit)) :size size}))
          entry (fn [text] {:content (write! text) :size (count text) :mode 33188})]
      (try
        (repo/init! conn)
        (is (nil? ((repo/content-merger conn) "video" (entry (text "a" 1)) (entry (str (text "a" 1) "x-one 1\n")) (entry (text "b" 1)))))
        (finally (d/release conn) (d/delete-database cfg))))))

(defn- git [directory & args]
  (let [{:keys [exit out err]}
        (apply shell/sh "git" "-C" (str directory) "-c" "user.name=Ada" "-c" "user.email=ada@example.org" "-c" "commit.gpgsign=false"
               (concat args [:env (assoc (into {} (System/getenv)) "GIT_TERMINAL_PROMPT" "0" "GIT_CONFIG_GLOBAL" "/dev/null" "GIT_CONFIG_NOSYSTEM" "1")]))]
    (when-not (zero? exit) (throw (ex-info (str out err) {:args args})))
    (str/trim out)))

(defn- request
  "The status, body and headers of an answer."
  [port token method path & [{:keys [body headers]}]]
  (let [builder (HttpRequest/newBuilder (URI/create (str "http://127.0.0.1:" port path)))
        _ (when token (.header builder "Authorization" (str "Bearer " token)))
        _ (doseq [[name value] headers] (.header builder name value))
        response (.send (HttpClient/newHttpClient)
                        (.build (.method builder method (if body (HttpRequest$BodyPublishers/ofByteArray body) (HttpRequest$BodyPublishers/noBody))))
                        (HttpResponse$BodyHandlers/ofByteArray))]
    {:status (.statusCode response) :body (.body response)
     :header #(.orElse (.firstValue (.headers response) %) nil)}))

(defn- with-server
  "Calls `f` with a directory, the server of the repositories in it, and the tokens of
  Ada, whose they are, and of Bob."
  [f]
  (with-directory
    (fn [directory]
      (let [repositories (io/file directory "repositories") users (io/file repositories "users.edn")
            [ada bob] (mapv #(standalone/add-token! users %) ["ada" "bob"])
            running (standalone/start! {:directory repositories :index? false :public? true})]
        (try (f directory running ada bob) (finally (standalone/stop! running)))))))

(deftest a-repository-may-be-called-lfs
  (is (= [{:repository "ada/info/lfs/project" :service "info/refs"} {:repository "ada" :lfs "objects/batch"}]
         (map (fn [path] (into {} (filter val) (#'server/route nil path)))
              ["/ada/info/lfs/project/info/refs" "/ada.git/info/lfs/objects/batch"]))))

(deftest nothing-is-read-of-the-body-of-a-stranger
  (let [read? (atom false)
        body (proxy [java.io.InputStream] [] (read ([] (reset! read? true) -1) ([_] (reset! read? true) -1) ([_ _ _] (reset! read? true) -1)))
        asked {:request-method :post :uri "/ada/app.git/info/lfs/objects/batch" :headers {} :body body}
        answer (fn [options] (:status ((server/handler (merge {:open (constantly nil) :principal (constantly nil)} options)) asked)))]
    (is (= 401 (answer {:may? (constantly false) :lfs (constantly nil)})))
    (is (= 404 (answer {:may? (constantly true)})) "nor without Git LFS")
    (is (not @read?))))

(deftest files-over-http
  (with-server
    (fn [_ {:keys [port] :as running} ada bob]
      (let [video (noise 5000000 4)
            oid (object/bytes->hex (.digest (MessageDigest/getInstance "SHA-256") video))
            pointer {:oid oid :size 5000000}
            nowhere (apply str (repeat 64 "0"))
            path (str "/ada/app.git/info/lfs/objects/" oid)
            other (str/replace path oid nowhere)
            batch (fn [token operation objects]
                    (let [{:keys [status body]} (request port token "POST" "/ada/app.git/info/lfs/objects/batch"
                                                         {:body (json/write-value-as-bytes {:operation operation :objects objects})})]
                      [status (when (#{200 422} status) (:objects (json/read-value body json/keyword-keys-object-mapper)))]))
            part #(request port bob "GET" path {:headers {"Range" (str "bytes=" %)}})]
        (testing "an upload"
          (is (= [200 (str "http://127.0.0.1:" port path)]
                 (update (batch ada "upload" [pointer]) 1 #(get-in (first %) [:actions :upload :href]))))
          (is (= [404] (map (comp :code :error) (second (batch bob "download" [pointer])))))
          (is (= 422 (:status (request port ada "PUT" other {:body video}))) "must be what it says")
          (is (= 200 (:status (request port ada "PUT" path {:body video})) (:status (request port ada "PUT" path {:body video}))))
          (is (nil? (:actions (first (second (batch ada "upload" [pointer]))))))
          (let [body (ByteArrayInputStream. video) files (get @(:large (:repositories running)) "ada/app")]
            (is (= [200 0] [(:status (lfs-http/handle {:store (constantly files)} (str "objects/" oid)
                                                      {:request-method :put :headers {"content-length" "5000000"} :body body}))
                            (.available body)])
                "all is read, also of a file that is there, or the client may see only that the connection is closed")))
        (testing "a download, whole and in parts"
          (is (same? video (:body (request port nil "GET" path))) "everyone may read here")
          (let [{:keys [status header body]} (part "10-19")]
            (is (= [206 "bytes 10-19/5000000"] [status (header "content-range")]))
            (is (same? (Arrays/copyOfRange ^bytes video 10 20) body)))
          (is (same? (Arrays/copyOfRange ^bytes video 4999990 5000000) (:body (part "-10"))))
          (is (same? (Arrays/copyOfRange ^bytes video 4000000 5000000) (:body (part "4000000-"))))
          (is (= 416 (:status (part "5000000-"))))
          (is (= [200 "5000000" 0] (let [{:keys [status header body]} (request port bob "HEAD" path)]
                                     [status (header "content-length") (alength ^bytes body)]))))
        (testing "who may write"
          (is (= 401 (:status (request port nil "PUT" path {:body (byte-array 5)})) (first (batch nil "upload" [pointer]))))
          (is (= 403 (:status (request port bob "PUT" path {:body (byte-array 5)})) (first (batch bob "upload" [pointer]))))
          (is (= 200 (first (batch nil "download" [pointer])))))
        (testing "what is not there and what makes no sense"
          (is (= [404 422] (map (comp :code :error) (second (batch bob "download" [{:oid nowhere :size 1} (assoc pointer :size 1)])))))
          (is (= 422 (first (batch ada "nonsense" [])) (first (batch ada "upload" [{:oid "../x" :size 1}]))))
          (is (= 404 (:status (request port ada "GET" other)) (:status (request port ada "POST" "/ada/app.git/info/lfs/locks/verify")))))
        (is (= [422 422 200]
               (mapv #(:status (request port bob "POST" "/ada/app.git/info/lfs/objects/batch"
                                        {:body (json/write-value-as-bytes {:operation "download" :objects [pointer] :transfers %})}))
                     [true ["tus"] ["tus" "basic"]])))
        (testing "a file that is erased while a download begins"
          (with-redefs [store/open-stream (fn [& _])]
            (is (= 410 (:status (request port bob "GET" path))))))
        (testing "an erased file is not there and does not come back"
          (store/erase! (get @(:large (:repositories running)) "ada/app") oid)
          (is (= 410 (:status (request port bob "GET" path)) (:status (request port ada "PUT" path {:body video}))
                 (:code (:error (first (second (batch bob "download" [pointer]))))))))))))

(deftest git-lfs-uses-the-server
  (if-not (try (zero? (:exit (shell/sh "git" "lfs" "version"))) (catch java.io.IOException _ false))
    (println "git-lfs is not installed: its test is left out")
    (with-server
      (fn [directory {:keys [port] :as running} ada bob]
        (let [url (fn [user token] (str "http://" user ":" token "@127.0.0.1:" port "/ada/app.git"))
              work (io/file directory "work") video (noise 5000000 4)
              pointer-in #(lfs/parse-pointer (slurp (io/file directory % "call.mp4")))]
          (git directory "init" "-q" "-b" "main" "work")
          (git work "lfs" "install" "--local")
          (spit (io/file work ".gitattributes") (lfs/attributes "*.mp4"))
          (io/copy video (io/file work "call.mp4"))
          (git work "add" ".")
          (git work "commit" "-qm" "A call")
          (git work "remote" "add" "origin" (url "ada" ada))
          (git work "push" "-q" "origin" "main")
          (let [{:keys [oid size] :as pointer} (lfs/parse-pointer (str (git work "show" "HEAD:call.mp4") "\n"))]
            (is (= 5000000 size))
            (testing "a clone has the file, and one without Git LFS the pointer"
              (git directory "clone" "-q" "-c" "filter.lfs.smudge=git-lfs smudge -- %f" "-c" "filter.lfs.process=git-lfs filter-process"
                   "-c" "filter.lfs.required=true" (url "bob" bob) "clone")
              (is (same? video (Files/readAllBytes (.toPath (io/file directory "clone" "call.mp4")))))
              (git directory "clone" "-q" (url "bob" bob) "plain")
              (is (= pointer (pointer-in "plain"))))
            (testing "the history stays when the file is erased"
              (store/erase! (get @(:large (:repositories running)) "ada/app") oid)
              (git directory "clone" "-q" (url "bob" bob) "later")
              (is (= pointer (pointer-in "later"))))))))))
