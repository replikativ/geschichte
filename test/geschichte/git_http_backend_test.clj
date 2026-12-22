(ns geschichte.git-http-backend-test
  "Native Git clients cloning and fetching from a Geschichte repository."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.git-http-server :as server]
            [geschichte.git.http :as http]
            [geschichte.git.http-backend :as backend]
            [geschichte.git.object :as object]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.ssh :as ssh]
            [geschichte.git.store :as store]
            [geschichte.merge :as merge]
            [geschichte.repo :as repo])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream IOException InputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.zip GZIPOutputStream]))

(defn- with-repository [f]
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
             :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn {:branch "refs/heads/main"})
        (f conn)
        (finally (d/release conn) (d/delete-database cfg))))))

(defn- with-directory [f]
  (let [directory (.toFile (Files/createTempDirectory "geschichte-serve-" (make-array FileAttribute 0)))]
    (try (f directory)
         (finally (run! io/delete-file (reverse (file-seq directory)))))))

(defn- run-git [directory & args]
  (apply shell/sh "git" "-C" (str directory) "-c" "user.name=Grace"
         "-c" "user.email=grace@example.org" "-c" "commit.gpgsign=false"
         "-c" "protocol.version=2" "-c" "maintenance.auto=false" "-c" "gc.auto=0" args))

(defn- git [directory & args]
  (let [{:keys [exit out err]} (apply run-git directory args)]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    (str/trim out)))

(defn- commit! [conn path content]
  (repo/write! conn path (object/utf8 content))
  (repo/stage-all! conn)
  (:geschichte.commit/id (repo/commit! conn {:message (str "Write " path)
                                             :author "Ada <ada@example.org>"})))

(defn- native-commit! [work path]
  (io/make-parents (io/file work path))
  (spit (io/file work path) path)
  (git work "add" ".")
  (git work "commit" "-q" "-m" path))

(defn- serving
  "Call `(f conn url directory)` while the repository is served."
  [f]
  (with-repository
    (fn [conn]
      (with-directory
        (fn [directory]
          (with-open [object-store (store/open conn)]
            (server/with-server (backend/handler object-store) #(f conn % directory))))))))

(defn- body-bytes [{:keys [body]}]
  (with-open [body ^InputStream body] (.readAllBytes body)))

(defn- post
  ([handler body] (post handler body nil))
  ([handler ^bytes body headers]
   (handler {:request-method :post :uri "/repo.git/git-upload-pack"
             :headers (merge {"content-type" "application/x-git-upload-pack-request"
                              "git-protocol" "version=2"} headers)
             :body (ByteArrayInputStream. body)})))

(defn- frames [response]
  (mapv #(if (bytes? %) (pkt/text %) %) (pkt/decode (body-bytes response))))

(defn- with-handler [f]
  (with-repository
    (fn [conn]
      (with-open [object-store (store/open conn)] (f conn (backend/handler object-store))))))

(defn- main-oid [handler]
  (subs (first (frames (post handler (protocol/ls-refs-request {:prefixes ["refs/heads/main"]}))))
        0 40))

(defn- refs-of [directory]
  (git directory "for-each-ref" "--format=%(refname) %(objectname)"))

(deftest native-clients-clone-and-follow-native-commits
  (serving
   (fn [conn url directory]
     (commit! conn "a.txt" "one")
     (commit! conn "dir/b.txt" "two")
     (repo/create-ref! conn "refs/tags/v1")
     (let [clone (io/file directory "clone")]
       (git directory "clone" "-q" url "clone")
       (testing "everything arrives, and Git finds nothing to complain about"
         (is (= "" (git clone "fsck" "--strict" "--no-dangling")))
         (is (= "two" (slurp (io/file clone "dir/b.txt"))))
         (is (= "main" (git clone "branch" "--show-current")))
         (is (= "2" (git clone "rev-list" "--count" "v1"))))
       (testing "a fetch brings a commit made after the clone, and only that"
         (commit! conn "dir/c.txt" "three")
         (let [objects #(parse-long (second (re-find #"in-pack: (\d+)" (git clone "count-objects" "-v"))))
               before (objects)]
           (git clone "-c" "fetch.unpackLimit=1" "pull" "-q" "--ff-only")
           (is (= 4 (- (objects) before)) "a commit, two trees, and a blob"))
         (is (= "three" (slurp (io/file clone "dir/c.txt"))))
         (is (= "" (git clone "fetch"))))
       (testing "local commits do not disturb a fetch"
         (dotimes [index 40] (native-commit! clone (str "local/" index)))
         (commit! conn "d.txt" "four")
         (git clone "pull" "-q" "--no-rebase" "--no-edit")
         (is (= "four" (slurp (io/file clone "d.txt"))))
         (is (= "" (git clone "fsck" "--strict" "--no-dangling"))))))))

(deftest an-empty-repository-can-be-cloned
  (serving
   (fn [conn url directory]
     (repo/create-ref! conn "refs/heads/trunk")
     (repo/checkout! conn "refs/heads/trunk")
     (git directory "clone" "-q" url "clone")
     (is (= "trunk" (git (io/file directory "clone") "branch" "--show-current"))
         "the unborn branch is named")
     (commit! conn "a" "one")
     (git (io/file directory "clone") "pull" "-q")
     (is (= "one" (slurp (io/file directory "clone/a")))))))

(deftest merges-and-branches-are-served
  (serving
   (fn [conn url directory]
     (commit! conn "base" "base")
     (repo/create-ref! conn "refs/heads/topic")
     (let [ours (commit! conn "ours" "ours")]
       (repo/checkout! conn "refs/heads/topic")
       (let [theirs (commit! conn "theirs" "theirs")]
         (repo/checkout! conn "refs/heads/main")
         (merge/prepare! conn ours theirs)
         (repo/commit! conn {:message "Merge" :author "Ada <ada@example.org>"})))
     (git directory "clone" "-q" url "clone")
     (let [clone (io/file directory "clone")]
       (is (= "" (git clone "fsck" "--strict" "--no-dangling")))
       (is (= 3 (count (str/split (git clone "rev-list" "--parents" "-1" "HEAD") #" ")))
           "a commit with two parents")
       (is (= "refs/remotes/origin/HEAD\nrefs/remotes/origin/main\nrefs/remotes/origin/topic"
              (git clone "for-each-ref" "--format=%(refname)" "refs/remotes")))
       (testing "one branch alone"
         (git directory "clone" "-q" "--single-branch" "-b" "topic" url "single")
         (is (= "2" (git (io/file directory "single") "rev-list" "--count" "--all"))))))))

(deftest imported-history-is-served-unchanged
  (with-directory
    (fn [upstream]
      (git upstream "init" "-q" "-b" "main")
      (run! #(native-commit! upstream %) ["a" "dir/b" "dir/c"])
      (git upstream "tag" "-a" "v1" "-m" "v1")
      (git upstream "tag" "-a" "again" "-m" "a tag of a tag" "v1")
      (git upstream "tag" "light" "HEAD~1")
      (serving
       (fn [conn url directory]
         (ssh/clone! conn "origin" #(ssh/local-argv {:path (str upstream) :service %}) nil)
         (git directory "clone" "-q" "--mirror" url "clone")
         (let [clone (io/file directory "clone")]
           (is (= (refs-of upstream) (refs-of clone)) "with annotated tags")
           (is (= "" (git clone "fsck" "--strict" "--no-dangling"))))
         (testing "ls-remote names what tags point at"
           (is (= (git upstream "ls-remote" ".") (git directory "ls-remote" url))))
         (testing "following a branch brings along the tags of its commits"
           (git directory "init" "-q" "following")
           (git (io/file directory "following") "remote" "add" "origin" url)
           (git (io/file directory "following") "fetch" "-q" "origin" "+main:refs/remotes/origin/main")
           (is (= (git upstream "tag") (git (io/file directory "following") "tag"))))
         (testing "commits made here continue it"
           (commit! conn "mine" "mine")
           (git directory "clone" "-q" url "second")
           (is (= (git upstream "rev-parse" "HEAD")
                  (git (io/file directory "second") "rev-parse" "HEAD~1")))))))))

(deftest annotated-tags-come-with-what-they-name
  (with-directory
    (fn [upstream]
      (git upstream "init" "-q" "-b" "main")
      (run! #(native-commit! upstream %) ["a" "b"])
      (git upstream "tag" "-a" "v1" "-m" "v1" "HEAD~1")
      (with-handler
        (fn [conn handler]
          (ssh/clone! conn "origin" #(ssh/local-argv {:path (str upstream) :service %}) nil)
          (let [head (git upstream "rev-parse" "HEAD")
                objects (fn [& options]
                          (->> (protocol/fetch-request {:wants [head] :haves (:haves (first options))
                                                        :options (:options (first options))})
                               (post handler) body-bytes protocol/parse-fetch-response :progress
                               (re-find #"\d+") parse-long))]
            (is (= 6 (objects)))
            (is (= 7 (objects {:options ["include-tag"]})))
            (is (= 3 (objects {:options ["include-tag"]
                               :haves [(git upstream "rev-parse" "HEAD~1")]}))
                "not when the receiver has the tagged commit")))))))

(deftest geschichte-clones-geschichte
  (serving
   (fn [conn url _]
     (commit! conn "a" "one")
     (commit! conn "b" "two")
     (with-repository
       (fn [other]
         (http/clone! other "origin" url)
         (is (= "two" (String. ^bytes (repo/read other "b") "UTF-8")))
         (is (:up-to-date? (http/fetch! other "origin" url)))
         (commit! conn "c" "three")
         (is (= 3 (:persisted (http/fetch! other "origin" url)))))))))

(deftest concurrent-clones-after-a-new-commit
  (serving
   (fn [conn url directory]
     (dotimes [index 20] (commit! conn (str "file" index) (str index)))
     (let [clones (doall (for [index (range 6)]
                           (future (git directory "clone" "-q" url (str index))
                                   (git (io/file directory (str index)) "rev-parse" "HEAD"))))]
       (is (= 1 (count (into #{} (map deref) clones))))
       (is (= 1 (count (d/datoms @conn :aevt :geschichte.git.pack/id)))
           "the commits are converted once")))))

(deftest unsupported-requests-say-so
  (serving
   (fn [conn url directory]
     (commit! conn "a" "one")
     (let [failure (fn [& args]
                     (let [{:keys [exit err]} (apply run-git directory args)]
                       (is (not (zero? exit)))
                       err))]
       (is (str/includes? (failure "-c" "protocol.version=0" "clone" url "old")
                          "remote error: this server requires Git protocol version 2"))
       (git directory "clone" "-q" url "clone")
       (native-commit! (io/file directory "clone") "mine")
       (is (str/includes? (failure "-C" "clone" "push" "origin" "main")
                          "403"))))))

(deftest http-requests-are-checked-like-git-does
  (with-handler
    (fn [_ handler]
      (let [ask (fn [method uri & {:as more}]
                  (handler (merge {:request-method method :uri uri :headers {}} more)))
            v2 {"git-protocol" "version=2"}]
        (is (= 404 (:status (ask :get "/repo.git/HEAD"))))
        (is (= 403 (:status (ask :get "/repo.git/info/refs"))) "the dumb protocol")
        (is (= 403 (:status (ask :get "/repo.git/info/refs" :query-string "service=git-receive-pack"))))
        (is (= 403 (:status (ask :post "/repo.git/git-receive-pack"))))
        (is (= [405 "POST"] ((juxt :status #(get-in % [:headers "Allow"]))
                             (ask :get "/repo.git/git-upload-pack"))))
        (is (= [405 "GET, HEAD"] ((juxt :status #(get-in % [:headers "Allow"]))
                                  (ask :post "/repo.git/info/refs"))))
        (is (= 415 (:status (post handler (byte-array 0) {"content-type" "text/plain"}))))
        (is (= 400 (:status (post handler (object/utf8 "00")))))
        (is (= 400 (:status (post handler (object/utf8 "not gzip") {"content-encoding" "gzip"}))))
        (is (= 413 (:status (post handler (byte-array (inc (* 10 1024 1024)))))))
        (let [response (ask :get "/repo.git/info/refs" :query-string "service=git-upload-pack" :headers v2)]
          (is (= "no-cache, max-age=0, must-revalidate" (get-in response [:headers "Cache-Control"])))
          (is (= ["version 2\n" "agent=geschichte\n" "ls-refs=unborn\n" "fetch=shallow wait-for-done\n"
                  "server-option\n" "object-format=sha1\n" :flush]
                 (frames response))))
        (is (nil? (:body (ask :head "/repo.git/info/refs"
                              :query-string "service=git-upload-pack" :headers v2))))))))

(deftest protocol-errors-are-reported
  (with-handler
    (fn [conn handler]
      (commit! conn "a" "one")
      (let [answer (fn [& lines] (frames (post handler (pkt/encode (concat lines [:flush])))))
            unknown (apply str (repeat 40 "a"))]
        (is (= [] (answer)))
        (is (= ["ERR no command requested"] (answer "agent=x\n")))
        (is (= ["ERR invalid command 'push'"] (answer "command=push\n")))
        (is (= ["ERR unknown capability 'nonsense'"] (answer "nonsense\n")))
        (is (= ["ERR unknown capability 'fetch'"] (answer "fetch\n")))
        (is (= ["ERR mismatched object format: server sha1; client sha256"]
               (answer "command=ls-refs\n" "object-format=sha256\n")))
        (is (= ["ERR unexpected line: 'nonsense'"] (answer "command=ls-refs\n" :delimiter "nonsense\n")))
        (is (= ["ERR unexpected line: 'filter blob:none'"] (answer "command=fetch\n" :delimiter "filter blob:none\n")))
        (is (= [(str "ERR upload-pack: not our ref " unknown)]
               (answer "command=fetch\n" :delimiter (str "want " unknown "\n") "done\n")))
        (is (= [] (answer "command=fetch\n" :delimiter "done\n")) "nothing wanted")))))

(deftest negotiation-follows-git
  (with-handler
    (fn [conn handler]
      (let [oids (mapv (fn [index]
                         (commit! conn "a" (str index))
                         (main-oid handler))
                       (range 4))
            unknown (apply str (repeat 40 "a"))
            ask (fn [opts] (frames (post handler (protocol/fetch-request (merge {:done? false} opts)))))
            tip (peek oids)]
        (is (= ["acknowledgments\n" "NAK\n" :flush] (ask {:wants [tip] :haves [unknown]})))
        (is (= ["acknowledgments\n" (str "ACK " (oids 1) "\n") "ready\n" :delimiter "packfile\n"]
               (take 5 (ask {:wants [tip] :haves [unknown (oids 1)]}))))
        (testing "parents of an acknowledged commit are implied"
          (is (= [(str "ACK " (oids 2) "\n") "ready\n"]
                 (subvec (ask {:wants [tip] :haves [(oids 2) (oids 1)]}) 1 3))))
        (testing "commits that do not lead to a want settle nothing"
          (is (= ["acknowledgments\n" (str "ACK " tip "\n") :flush]
                 (ask {:wants [(oids 1)] :haves [tip]}))))
        (testing "the client can ask to decide itself"
          (is (= ["acknowledgments\n" (str "ACK " (oids 1) "\n") :flush]
                 (ask {:wants [tip] :haves [(oids 1)] :options ["wait-for-done"]}))))
        (testing "a compressed request"
          (let [out (ByteArrayOutputStream.)]
            (with-open [gzip (GZIPOutputStream. out)]
              (.write gzip ^bytes (protocol/fetch-request {:wants [tip]})))
            (is (= "packfile\n" (first (frames (post handler (.toByteArray out)
                                                     {"content-encoding" "gzip"})))))))))))

(deftest large-packs-stream-and-stop-with-the-client
  (with-handler
    (fn [conn handler]
      (let [content (byte-array (* 4 1024 1024))]
        (.nextBytes (java.util.Random. 1) content)
        (repo/write! conn "large" content)
        (repo/stage-all! conn)
        (repo/commit! conn {:message "Large" :author "Ada <ada@example.org>"})
        (let [request (protocol/fetch-request {:wants [(main-oid handler)] :options ["no-progress"]})
              packets (pkt/decode (body-bytes (post handler request)))]
          (is (> (count packets) 60))
          (is (every? #(or (keyword? %) (<= (alength ^bytes %) pkt/max-payload-length)) packets)))
        (testing "closing the response ends the thread that writes it"
          (let [write! pack-write/write!
                ended (promise)
                body ^InputStream
                (:body (post handler (protocol/fetch-request {:wants [(main-oid handler)]})))]
            (with-redefs [pack-write/write!
                          (fn [& args]
                            (try (apply write! args)
                                 (catch IOException error (deliver ended error) (throw error))))]
              (is (= (int \0) (.read body)))
              (.readNBytes body 100000)
              (.close body)
              (is (instance? IOException (deref ended 10000 nil))))))))))

(deftest a-pack-that-fails-midway-is-not-taken-for-complete
  (serving
   (fn [conn url directory]
     (commit! conn "a" "one")
     (let [handler (Thread/getDefaultUncaughtExceptionHandler)
           reported (promise)]
       (Thread/setDefaultUncaughtExceptionHandler
        (reify Thread$UncaughtExceptionHandler
          (uncaughtException [_ _ error] (deliver reported error))))
       (try
         (with-redefs [pack-write/write! (fn [& _] (throw (ex-info "damaged" {})))]
           (let [{:keys [exit err]} (run-git directory "clone" url "clone")]
             (is (not (zero? exit)))
             (is (str/includes? err "aborting due to possible repository corruption"))
             (is (= "damaged" (ex-message (deref reported 5000 nil))))))
         (finally (Thread/setDefaultUncaughtExceptionHandler handler)))))))

;; Shallow clones

(defn- history
  "The commits of a bare clone, and where it is cut."
  [clone]
  {:commits (set (str/split-lines (git clone "rev-list" "--all")))
   :shallow (let [file (io/file clone "shallow")]
              (when (.exists file) (set (str/split-lines (slurp file)))))})

(defn- dated-commit! [work path day]
  (io/make-parents (io/file work path))
  (spit (io/file work path) path)
  (git work "add" ".")
  (let [{:keys [exit err]}
        (shell/sh "git" "-C" (str work) "-c" "user.name=Grace" "-c" "user.email=grace@example.org"
                  "-c" "commit.gpgsign=false" "commit" "-q" "-m" path
                  :env (assoc (into {} (System/getenv))
                              "GIT_COMMITTER_DATE" (format "2026-01-%02dT12:00:00Z" day)))]
    (when-not (zero? exit) (throw (ex-info err {})))))

(def ^:private shallow-scenarios
  "Options of a clone, then of the fetches that follow it."
  [[["--depth" "1"] ["--deepen" "1"] ["--deepen" "3"] ["--depth" "2"] ["--unshallow"]]
   [["--depth" "5"] ["--deepen" "2"] ["--depth" "100"]]
   [["--depth" "3"] ["--shallow-since" "2026-01-07T00:00:00Z"] ["--unshallow"]]
   [["--shallow-since" "2026-01-10T00:00:00Z"] ["--deepen" "1"]]
   [["--shallow-exclude" "v1"] ["--deepen" "1"] ["--unshallow"]]
   [["--shallow-exclude" "v1" "--shallow-since" "2026-01-08T00:00:00Z"]]
   [["--depth" "2" "--no-single-branch"] ["--tags"]]
   [[] ["--depth" "2"] ["--unshallow"]]])

(defn- git-deepens-correctly?
  "Git's own server cut wrongly for `--deepen`, across merges until 2.54 and in
  complete clones until 2.55."
  []
  (let [[_ major minor] (re-find #"(\d+)\.(\d+)" (:out (shell/sh "git" "--version")))]
    (nat-int? (compare [(parse-long major) (parse-long minor)] [2 55]))))

(deftest histories-are-cut-where-git-cuts-them
  (with-directory
    (fn [upstream]
      (let [commits! (fn [branch days]
                       (run! #(dated-commit! upstream (str branch "/" %) %) days))]
        (git upstream "init" "-q" "-b" "main")
        (commits! "main" (range 1 6))
        (git upstream "tag" "-a" "v1" "-m" "v1")
        (git upstream "switch" "-q" "-c" "topic" "HEAD~2")
        (commits! "topic" (range 6 9))
        (git upstream "switch" "-q" "main")
        (commits! "main" (range 9 12))
        (git upstream "merge" "-q" "--no-edit" "topic")
        ;; Geschichte serves its own branches, here only main.
        (git upstream "branch" "-q" "-D" "topic")
        (commits! "main" (range 12 15)))
      (serving
       (fn [conn url directory]
         (ssh/clone! conn "origin" #(ssh/local-argv {:path (str upstream) :service %}) nil)
         (doseq [[index [clone-options & fetches]] (map-indexed vector shallow-scenarios)]
           ;; Every step is taken by two clones, one of them served by Git.
           (let [clones (mapv (fn [[kind source]]
                                (let [name (str kind index)]
                                  (apply git directory
                                         (concat ["clone" "-q" "--bare"] clone-options [source name]))
                                  (io/file directory name)))
                              [["git" (str "file://" upstream)] ["ours" url]])
                 same! (fn [step]
                         (testing (str clone-options " " step)
                           (is (apply = (map history clones)))
                           (is (= "" (git (peek clones) "fsck" "--strict" "--no-dangling")))))]
             (same! "clone")
             (doseq [options fetches
                     :when (or (git-deepens-correctly?) (not= "--deepen" (first options)))]
               (run! #(apply git % (concat ["fetch" "-q"] options ["origin" "+main:main"])) clones)
               (same! options)))))))))

(deftest shallow-clones-follow-new-commits
  (serving
   (fn [conn url directory]
     (dotimes [index 5] (commit! conn (str "dir/file" index) (str index)))
     (git directory "clone" "-q" "--depth" "1" url "clone")
     (let [clone (io/file directory "clone")
           received #(parse-long (second (re-find #"in-pack: (\d+)" (git clone "count-objects" "-v"))))
           fetch! (fn [& options]
                    (let [before (received)]
                      (apply git clone (concat ["-c" "fetch.unpackLimit=1" "fetch" "-q"] options))
                      (- (received) before)))
           commits #(git clone "rev-list" "--count" "origin/main")]
       (is (= "1" (commits)))
       (is (= "4" (slurp (io/file clone "dir/file4"))))
       (commit! conn "dir/new" "new")
       (is (= 4 (fetch!)) "a commit, two trees, and a blob")
       (is (= "2" (commits)))
       (testing "a history cut anew does not bring held files again"
         (commit! conn "dir/newer" "newer")
         (is (= 4 (fetch! "--depth" "1")))
         (is (= "1" (commits))))
       (testing "a deeper one brings no more than the older commits"
         (is (>= 3 (fetch! "--deepen" "1")))
         (is (= "2" (commits))))
       (fetch! "--unshallow")
       (is (= "7" (commits)))
       (is (= "" (git clone "fsck" "--strict" "--no-dangling")))))))

(deftest impossible-limits-are-refused
  (with-handler
    (fn [conn handler]
      (commit! conn "a" "one")
      (let [oid (main-oid handler)
            tree (:tree (object/parse-commit (store/read-payload conn oid)))
            elsewhere (str "shallow " (apply str (repeat 40 "a")))
            answer (fn [& lines]
                     (first (frames (post handler (protocol/fetch-request
                                                   {:wants [oid] :options lines})))))]
        (is (= "ERR upload-pack: invalid deepen: deepen 0" (answer "deepen 0")))
        (is (= "ERR upload-pack: invalid deepen: deepen x" (answer "deepen x")))
        (is (= "ERR upload-pack: deepen and deepen-since (or deepen-not) cannot be used together"
               (answer "deepen 1" "deepen-since 5")))
        (is (= "ERR upload-pack: deepen-not is not a ref: nonsense" (answer "deepen-not nonsense")))
        (is (= "ERR no commits selected for shallow requests" (answer "deepen-not main")))
        (is (= (str "ERR upload-pack: invalid shallow object " tree) (answer (str "shallow " tree))))
        (is (= "shallow-info\n" (answer elsewhere "deepen 1")))
        (is (= "packfile\n" (answer elsewhere)) "a commit that is not stored here is ignored")))))
