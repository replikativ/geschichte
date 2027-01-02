(ns geschichte.git-http-backend-test
  "Native Git clients cloning and fetching from a Geschichte repository."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.git-http-server :as server]
            [geschichte.git.http :as http]
            [geschichte.git.http-backend :as backend]
            [geschichte.git.object :as object]
            [geschichte.git.pack :as pack]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.protocol-v2 :as protocol]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.receive-pack :as receive]
            [geschichte.git.ssh :as ssh]
            [geschichte.git.store :as store]
            [geschichte.merge :as merge]
            [geschichte.repo :as repo]
            [geschichte.workspace :as workspace])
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

(def ^:dynamic *protocol* 2)

(defn- run-git [directory & args]
  (apply shell/sh "git" "-C" (str directory) "-c" "user.name=Grace"
         "-c" "user.email=grace@example.org" "-c" "commit.gpgsign=false"
         "-c" (str "protocol.version=" *protocol*) "-c" "maintenance.auto=false" "-c" "gc.auto=0" args))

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
  ([f] (serving nil f))
  ([opts f]
   (with-repository
     (fn [conn]
       (with-directory
         (fn [directory]
           (with-open [object-store (store/open conn)]
             (server/with-server (backend/handler object-store opts) #(f conn % directory)))))))))

(def ^:private anyone {:authorize-push (constantly true)})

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
          (is (= ["version 2\n" "agent=geschichte\n" "ls-refs=unborn\n" "fetch=shallow wait-for-done filter\n"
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
        (is (= ["ERR invalid filter-spec 'blob:some'"] (answer "command=fetch\n" :delimiter "filter blob:some\n")))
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

;; Older protocols and partial clones

(deftest older-protocols-do-the-same
  (doseq [version [0 1]]
    (testing (str "version " version)
      (binding [*protocol* version]
        (native-clients-clone-and-follow-native-commits)
        (merges-and-branches-are-served)
        (imported-history-is-served-unchanged)
        (annotated-tags-come-with-what-they-name)
        (histories-are-cut-where-git-cuts-them)
        (shallow-clones-follow-new-commits)))))

(deftest negotiation-of-older-protocols-follows-git
  (with-handler
    (fn [conn handler]
      (let [oids (mapv (fn [index]
                         (commit! conn (str "f" index) "x")
                         (main-oid handler))
                       (range 3))
            [old middle new] oids
            unknown (apply str (repeat 40 "a"))
            answer (fn [features & sections]
                     (let [body (pkt/encode (concat [(str "want " new " " features "\n") :flush] sections))
                           text (String. ^bytes (body-bytes (post handler body {"git-protocol" ""})) "ISO-8859-1")]
                       ;; What precedes the pack, if one follows.
                       (map #(if (bytes? %) (str/trim (pkt/text %)) %)
                            (pkt/decode (.getBytes ^String (first (str/split text #"PACK|0[0-9a-f]{3}\u0002" 2)) "ISO-8859-1")))))]
        (testing "a client that takes no sideband and no ACK but the last"
          (is (= ["NAK"] (answer "" "done\n")))
          (is (= [(str "ACK " old)] (answer "" (str "have " old "\n") "done\n")))
          (is (= [(str "ACK " old)] (answer "" (str "have " old "\n") (str "have " middle "\n") :flush)))
          (is (= ["NAK"] (answer "" (str "have " unknown "\n") :flush))))
        (testing "detailed acknowledgments"
          (is (= [(str "ACK " old " common") (str "ACK " old " ready") "NAK"]
                 (answer "multi_ack_detailed" (str "have " old "\n") :flush)))
          (is (= [(str "ACK " old " common") (str "ACK " old " ready") "NAK" (str "ACK " old)]
                 (answer "multi_ack_detailed no-done side-band-64k" (str "have " old "\n") :flush)))
          (is (= [(str "ACK " old " common") (str "ACK " old)]
                 (answer "multi_ack_detailed side-band-64k" (str "have " old "\n") "done\n")))
          (is (= ["NAK"] (answer "multi_ack_detailed" (str "have " unknown "\n") :flush))))
        (is (= ["ERR upload-pack: expected SHA1 list, got 'nonsense'"] (answer "" "nonsense\n")))))))

(def ^:private filters
  ["blob:none" "blob:limit=0" "blob:limit=5" "blob:limit=1k" "blob:limit=1000k"
   "tree:0" "tree:1" "tree:2" "tree:3"
   "object:type=commit" "object:type=tree" "object:type=blob" "object:type=tag"
   "combine:blob:none+tree:2" "combine:blob:limit=1k+tree:2"])

(deftest partial-clones-lack-what-those-of-git-do
  (with-directory
    (fn [upstream]
      (git upstream "init" "-q" "-b" "main")
      (git upstream "config" "uploadpack.allowFilter" "true")
      (git upstream "config" "uploadpack.allowAnySHA1InWant" "true")
      (native-commit! upstream "a")
      (native-commit! upstream "dir/longer-name")
      (native-commit! upstream "dir/deep/er/file")
      (spit (io/file upstream "big") (apply str (range 2000)))
      (git upstream "add" ".")
      (git upstream "commit" "-q" "-m" "big")
      (spit (io/file upstream "big") (apply str (concat (range 1000) [\x] (range 1000 2000))))
      (git upstream "commit" "-q" "-a" "-m" "a delta")
      (git upstream "tag" "-a" "v1" "-m" "v1")
      (git upstream "gc" "-q")
      (serving
       anyone
       (fn [conn url directory]
         (git upstream "push" "-q" "--mirror" url)
         (doseq [version [0 2] [index spec] (map-indexed vector filters)]
           (binding [*protocol* version]
             (testing (str spec " in version " version)
               (let [[git's ours] (for [[kind source] [["git" (str "file://" upstream)] ["ours" url]]]
                                    (let [name (str kind version "-" index)]
                                      (git directory "clone" "-q" "--bare" "--filter" spec source name)
                                      (io/file directory name)))
                     objects #(set (str/split-lines (git % "cat-file" "--batch-all-objects" "--batch-check" "--unordered")))]
                 (is (= (objects git's) (objects ours)))
                 (is (= (git upstream "show" "HEAD:dir/deep/er/file")
                        (git ours "show" "HEAD:dir/deep/er/file"))
                     "what is missing is fetched when it is needed")))))
         (testing "a working clone keeps up"
           (git directory "clone" "-q" "--filter=blob:none" url "work")
           (let [work (io/file directory "work")]
             (native-commit! upstream "later")
             (git upstream "push" "-q" "--mirror" url)
             (git work "pull" "-q")
             (is (= "later" (slurp (io/file work "later"))))
             (native-commit! work "mine")
             (git work "push" "-q" "origin" "main")
             (is (= "mine" (String. ^bytes (repo/read conn "mine") "UTF-8"))))))))))

;; Pushes

(defn- push
  "Push natively. Returns the status of each ref, as `git push --porcelain`
  prints it, and what went to stderr."
  [clone & args]
  (let [{:keys [out err exit]} (apply run-git clone "push" "--porcelain" "origin" args)]
    {:exit exit :err err
     :refs (into {} (keep #(when-let [[_ flag refs summary] (re-matches #"(.)\t(\S+)\t(.*)" %)]
                             [(second (str/split refs #":")) [flag summary]]))
                 (str/split-lines out))}))

(defn- reason [pushed ref]
  (second (re-find #"\((.*)\)$" (second (get-in pushed [:refs ref] ["" ""])))))

(defn- text-at [conn path] (String. ^bytes (repo/read conn path) "UTF-8"))

(defn- cloned
  "Serve a repository with one commit and a native clone of it."
  ([f] (cloned anyone f))
  ([opts f]
   (serving opts
            (fn [conn url directory]
              (commit! conn "a.txt" "one")
              (git directory "clone" "-q" url "clone")
              (f conn url (io/file directory "clone"))))))

(defn- workspaces [conn] (remove #{workspace/canonical-branch} (d/branches conn)))

(deftest a-push-updates-the-repository-and-its-files
  (cloned
   (fn [conn url clone]
     (native-commit! clone "dir/b.txt")
     (native-commit! clone "c.txt")
     (git clone "rm" "-q" "a.txt")
     (git clone "commit" "-q" "-m" "drop a")
     (is (zero? (:exit (push clone "main"))))
     (is (:clean? (repo/status conn)))
     (is (= #{"dir/b.txt" "c.txt"} (set (keys (repo/worktree conn)))))
     (is (= "dir/b.txt" (text-at conn "dir/b.txt")))
     (is (= ["drop a" "c.txt" "dir/b.txt" "Write a.txt"]
            (map :geschichte.commit/message (repo/log conn))))
     (is (empty? (workspaces conn)) "nothing is left of the preparation")
     (testing "commits made here and there take turns"
       (commit! conn "d.txt" "here")
       (git clone "pull" "-q" "--ff-only")
       (native-commit! clone "e.txt")
       (is (zero? (:exit (push clone "main"))))
       (is (= "here" (text-at conn "d.txt")))
       (is (= (git clone "rev-parse" "HEAD") (subs (git clone "ls-remote" url "main") 0 40)))
       (is (= "" (git clone "fsck" "--strict" "--no-dangling"))))
     (testing "a native merge"
       (git clone "switch" "-q" "-c" "side" "HEAD~1")
       (native-commit! clone "side.txt")
       (git clone "switch" "-q" "main")
       (git clone "merge" "-q" "--no-edit" "side")
       (is (zero? (:exit (push clone "main"))))
       (is (= 2 (count (:geschichte.commit/parents (repo/commit-by-id conn (:geschichte.commit/id (repo/head-commit conn)))))))
       (is (= "side.txt" (text-at conn "side.txt")))))))

(deftest an-empty-repository-can-be-filled
  (serving
   anyone
   (fn [conn url directory]
     (git directory "init" "-q" "-b" "main" "work")
     (let [work (io/file directory "work")]
       (run! #(native-commit! work %) ["a" "b" "c"])
       (git work "tag" "-a" "v1" "-m" "v1" "HEAD~1")
       (git work "tag" "light")
       (git work "branch" "old" "HEAD~2")
       (git work "remote" "add" "origin" url)
       (is (zero? (:exit (push work "--all"))))
       (is (zero? (:exit (push work "--tags"))))
       (is (= #{"a" "b" "c"} (set (keys (repo/worktree conn)))))
       (git directory "clone" "-q" "--mirror" url "mirror")
       (is (= (str/replace (refs-of work) #"(?m)^refs/remotes.*\n" "")
              (refs-of (io/file directory "mirror"))))
       (testing "a branch at an older commit has that commit's files"
         (repo/checkout! conn "old")
         (is (= #{"a"} (set (keys (repo/worktree conn))))))))))

(deftest branches-and-tags-are-created-moved-and-deleted
  (cloned
   (fn [conn url clone]
     (let [served #(set (map second (re-seq #"(?m)\t(refs/\S+)$" (git clone "ls-remote" url))))]
       (git clone "tag" "-a" "v1" "-m" "v1")
       (native-commit! clone "b")
       (is (zero? (:exit (push clone "HEAD:refs/heads/topic" "v1" "HEAD:refs/tags/light"))))
       (is (= #{"refs/heads/main" "refs/heads/topic" "refs/tags/v1" "refs/tags/v1^{}" "refs/tags/light"}
              (served)))
       (is (= #{"a.txt"} (set (keys (repo/worktree conn)))) "another branch leaves the files alone")
       (testing "history can be replaced with force"
         (git clone "commit" "-q" "--amend" "-m" "amended")
         (is (= "non-fast-forward" (reason (push clone "HEAD:topic") "refs/heads/topic")))
         (is (= "+" (first (get-in (push clone "+HEAD:refs/heads/topic") [:refs "refs/heads/topic"]))))
         (is (zero? (:exit (push clone "+HEAD:refs/tags/v1"))))
         (is (= (git clone "rev-parse" "HEAD") (subs (git clone "ls-remote" url "refs/tags/v1") 0 40))))
       (testing "a tag made here can be replaced"
         (repo/create-ref! conn "refs/tags/ours")
         (is (zero? (:exit (push clone "+HEAD:refs/tags/ours"))))
         (is (= (git clone "rev-parse" "HEAD") (subs (git clone "ls-remote" url "refs/tags/ours") 0 40))))
       (is (zero? (:exit (push clone "--delete" "topic" "v1" "light" "ours"))))
       (is (= #{"refs/heads/main"} (served)))
       (testing "but not the current branch"
         (is (= "deletion of the current branch prohibited"
                (reason (push clone "--delete" "main") "refs/heads/main"))))))))

(deftest uncommitted-work-is-kept
  (cloned
   (fn [conn _ clone]
     (native-commit! clone "b.txt")
     (let [head (repo/head-commit conn)]
       (repo/write! conn "a.txt" (object/utf8 "mine"))
       (is (= "Working directory has uncommitted changes" (reason (push clone "main") "refs/heads/main")))
       (is (= "mine" (text-at conn "a.txt")))
       (repo/reset! conn (:geschichte.commit/id head) {:mode :hard})
       (repo/write! conn "b.txt" (object/utf8 "mine"))
       (is (= "Working directory has untracked files in the way" (reason (push clone "main") "refs/heads/main")))
       (is (= (:geschichte.commit/id head) (:geschichte.commit/id (repo/head-commit conn))))
       (testing "a repository without a checkout does not mind"
         (repo/set-config! conn "core.bare" "true")
         (is (zero? (:exit (push clone "main"))))
         (is (= "mine" (text-at conn "b.txt"))))
       (is (empty? (workspaces conn)))))))

(deftest the-host-decides-who-may-push
  (let [asked (atom [])
        answer (atom nil)]
    (cloned
     {:authorize-push (fn [update]
                        (swap! asked conj (assoc (dissoc update :request :old :new :object-store)
                                                 :uri (get-in update [:request :uri])))
                        (if (= "refs/heads/open" (:ref update)) true @answer))}
     (fn [conn _ clone]
       (let [packs #(count (d/datoms @conn :aevt :geschichte.git.pack/id))
             before (packs)]
         (native-commit! clone "b.txt")
         (doseq [[value message] {nil "hook declined" false "hook declined" :yes "hook declined"
                                  "main is\nprotected" "main is protected"}]
           (reset! answer value)
           (is (= message (reason (push clone "main") "refs/heads/main"))))
         (is (= before (packs)) "a refused push stores nothing")
         (is (= {:ref "refs/heads/main" :kind :update :fast-forward? true :uri "/repo.git/git-receive-pack"}
                (peek @asked)))
         (testing "one ref can be refused and another accepted"
           (let [pushed (push clone "main" "main:open")]
             (is (= "main is protected" (reason pushed "refs/heads/main")))
             (is (= "*" (first (get-in pushed [:refs "refs/heads/open"]))))))
         (git clone "commit" "-q" "--amend" "-m" "amended")
         (push clone "+HEAD:main" "+HEAD:open")
         (is (= [true false] (map :fast-forward? (take-last 2 @asked)))
             "main never got the first version, open did"))))))

(deftest unusable-pushes-change-nothing
  (with-repository
    (fn [conn]
      (commit! conn "a" "one")
      (with-open [object-store (store/open conn)]
        (let [handler (backend/handler object-store {:authorize-push (constantly true) :max-pack-bytes 5000})
              old (main-oid handler)
              zero (apply str (repeat 40 "0"))
              payload (object/utf8 "blob")
              blob (object/object-id :blob payload)
              parent (apply str (repeat 40 "a"))
              commit (object/commit-payload {:tree (:tree (object/parse-commit (store/read-payload conn old)))
                                             :parents [parent] :author "A <a@example.org> 1 +0000"
                                             :committer "A <a@example.org> 1 +0000" :message "lost"})
              orphan (object/object-id :commit commit)
              pack (pack/encode {blob {:type :blob :payload payload}
                                 orphan {:type :commit :payload commit}})
              send! (fn [body]
                      (handler {:request-method :post :uri "/repo.git/git-receive-pack"
                                :headers {"content-type" "application/x-git-receive-pack-request"}
                                :body (ByteArrayInputStream. body)}))
              push! (fn [old new ref pack]
                      (let [{:keys [unpack refs]}
                            (receive/parse-report
                             (body-bytes (send! (receive/request {:updates [{:old old :new new :ref ref}]
                                                                  :capabilities ["report-status"]
                                                                  :pack pack}))))]
                        [unpack (:reason (get refs ref))]))
              empty-pack (pack/encode {})
              before @conn]
          (are [expected actual] (= expected actual)
            ["ok" "missing necessary objects"] (push! zero orphan "refs/heads/x" pack)
            ["ok" "missing necessary objects"] (push! zero parent "refs/heads/x" empty-pack)
            ["ok" "invalid new value provided"] (push! zero blob "refs/heads/x" pack)
            ["ok" "funny refname"] (push! zero old "refs/heads/../x" empty-pack)
            ["ok" "funny refname"] (push! zero old "HEAD" empty-pack)
            ["ok" "deny updating a hidden ref"] (push! zero old "refs/notes/commits" empty-pack)
            ["ok" "refname conflict"] (push! zero old "refs/heads/main/x" empty-pack)
            ["ok" "reference already exists"] (push! zero old "refs/heads/main" empty-pack)
            ["ok" "reference does not exist"] (push! old old "refs/heads/x" empty-pack)
            ["ok" "incorrect old value provided"] (push! blob old "refs/heads/main" empty-pack))
          (is (= "unpacker error" (second (push! zero old "refs/heads/x" (byte-array 10)))))
          (is (= "unpacker error" (second (push! zero old "refs/heads/x" (byte-array 0)))))
          (is (= ["pack exceeds maximum allowed size" "unpacker error"]
                 (push! zero old "refs/heads/x" (byte-array 5001))))
          (is (= before @conn))
          (is (= 400 (:status (send! (pkt/encode ["nonsense" :flush])))))
          (is (= [200 0] ((juxt :status (comp count body-bytes)) (send! (pkt/encode [:flush]))))
              "Git asks this way whether it may push")
          (is (= 403 (:status ((backend/handler object-store)
                               {:request-method :post :uri "/repo.git/git-receive-pack"})))))))))

(deftest concurrent-pushes-do-not-lose-each-other
  (serving
   anyone
   (fn [conn url directory]
     (commit! conn "a" "one")
     (repo/set-config! conn "core.bare" "true")
     (let [clones (mapv (fn [index]
                          (git directory "clone" "-q" url (str index))
                          (let [clone (io/file directory (str index))]
                            (native-commit! clone (str "file" index))
                            clone))
                        (range 5))]
       (testing "to branches of their own"
         (is (every? (comp zero? :exit)
                     (mapv deref (mapv (fn [index clone]
                                         (future (push clone (str "HEAD:refs/heads/b" index))))
                                       (range) clones))))
         (is (= 6 (count (repo/refs conn)))))
       (testing "to the same branch only one wins"
         (is (= 1 (count (filter (comp zero? :exit)
                                 (mapv deref (mapv #(future (push % "HEAD:main")) clones)))))))
       (is (empty? (workspaces conn)))))))

(deftest other-transactions-do-not-keep-refs-from-moving
  (cloned
   (fn [conn _ clone]
     (repo/set-config! conn "core.bare" "true")
     (native-commit! clone "b")
     (let [busy? (atom true)
           other (future (while @busy? (repo/set-config! conn "user.name" (str (random-uuid)))))]
       (try (is (zero? (:exit (push clone "main" "main:topic" "main:refs/tags/t"))))
            (finally (reset! busy? false) @other))))))

(deftest geschichte-pushes-to-geschichte
  (serving
   anyone
   (fn [conn url _]
     (commit! conn "a" "one")
     (with-repository
       (fn [other]
         (http/clone! other "origin" url)
         (commit! other "b" "two")
         (is (= :ok (get-in (http/push! other url (:geschichte.commit/id (repo/head-commit other))
                                        {:ref "refs/heads/main"})
                            [:report :refs "refs/heads/main" :status])))
         (is (= "two" (text-at conn "b"))))))))

(deftest pushed-files-match-the-commit-whatever-changed
  (let [write-all! (fn [clone files]
                     (git clone "rm" "-q" "-r" "--ignore-unmatch" ".")
                     (doseq [[path content] files]
                       (io/make-parents (io/file clone path))
                       (spit (io/file clone path) content))
                     (git clone "add" "-A" ".")
                     (git clone "commit" "-q" "-m" "step"))
        steps [{"a" "1" "d/x" "1" "d/e/y" "1" "keep" "k"}
               {"a" "2" "d/x" "1" "d/e/y" "1" "keep" "k"}
               {"a/in" "2" "d" "file now" "keep" "k"}
               {"a" "file again" "d/e" "x" "keep" "k"}
               {"d/e/f/g" "deep" "keep" "k"}
               {"only" "one"}]]
    (doseq [dirty? [false true]]
      (cloned
       (fn [conn _ clone]
         (when dirty?
           (repo/set-config! conn "core.bare" "true")
           (repo/write! conn "a.txt" (object/utf8 "uncommitted"))
           (repo/write! conn "untracked" (object/utf8 "untracked")))
         (doseq [files steps]
           (write-all! clone files)
           (is (zero? (:exit (push clone "main"))))
           (let [head (repo/head-commit conn)]
             (is (= files (into {} (map (fn [path] [path (String. ^bytes (repo/read-at conn head path) "UTF-8")]))
                                (keys (repo/tree-at conn head))))))
           (when-not dirty? (is (:clean? (repo/status conn)))))
         (testing "file modes"
           (git clone "update-index" "--chmod=+x" "only")
           (git clone "commit" "-q" "-m" "executable")
           (is (zero? (:exit (push clone "main"))))
           (is (= 0100755 (:mode (get (repo/tree-at conn (repo/head-commit conn)) "only"))))))))))

(deftest an-atomic-push-moves-all-refs-or-none
  (cloned
   {:authorize-push #(or (not= "refs/heads/closed" (:ref %)) "closed")}
   (fn [conn url clone]
     (let [served #(git clone "ls-remote" url)
           before (served)
           packs #(count (d/datoms @conn :aevt :geschichte.git.pack/id))
           stored (packs)]
       (native-commit! clone "b")
       (let [pushed (push clone "--atomic" "main" "main:topic" "main:closed" "main:refs/tags/t")]
         (is (= 1 (:exit pushed)))
         (is (= {"refs/heads/main" "atomic push failure" "refs/heads/topic" "atomic push failure"
                 "refs/tags/t" "atomic push failure" "refs/heads/closed" "closed"}
                (into {} (map (fn [ref] [ref (reason pushed ref)])) (keys (:refs pushed))))))
       (is (= before (served)))
       (is (= stored (packs)))
       (testing "a checkout in the way holds back the others too"
         (repo/write! conn "a.txt" (object/utf8 "mine"))
         (let [pushed (push clone "--atomic" "main" "main:topic")]
           (is (= "Working directory has uncommitted changes" (reason pushed "refs/heads/main")))
           (is (= "atomic push failure" (reason pushed "refs/heads/topic"))))
         (is (= before (served)))
         (testing "but not without --atomic"
           (is (= "*" (first (get-in (push clone "main" "main:topic") [:refs "refs/heads/topic"])))))
         (repo/write! conn "a.txt" (object/utf8 "one")))
       (let [count-of #(or (:tx-count %) (:max-tx %)) ; 0.9 leaves gaps between ids
             before (count-of @conn)]
         (is (zero? (:exit (push clone "--atomic" "main" "main:refs/tags/t" "main:other" ":topic"))))
         (is (= 1 (- (count-of @conn) before))))
       (is (= "b" (text-at conn "b")))
       (is (= #{"refs/heads/main" "refs/heads/other" "refs/tags/t"}
              (set (map second (re-seq #"(?m)\t(refs/\S+)$" (served))))))))))

(deftest push-options-reach-the-host
  (let [options (atom [])]
    (cloned
     {:authorize-push #(do (swap! options conj (:push-options %)) true)}
     (fn [_ _ clone]
       (native-commit! clone "b")
       (is (zero? (:exit (push clone "-o" "title=A change" "-o" "draft" "main"))))
       (is (zero? (:exit (push clone "main:other"))))
       (is (= [["title=A change" "draft"] nil] @options))))))

(deftest the-host-can-look-at-pushed-files
  (let [seen (atom [])]
    (cloned
     {:authorize-push
      (fn [{:keys [object-store old new]}]
        (let [tree #(when % (:tree (reachable/commit object-store %)))
              files (into {} (map (fn [[path [_ blob]]] [path (when blob
                                                                (String. (store/read-payload object-store blob) "UTF-8"))]))
                          (code/changed-files object-store (constantly true) (tree old) (tree new)))]
          (swap! seen conj files)
          (or (not-any? #{"secret"} (vals files)) "no secrets, please")))}
     (fn [conn _ clone]
       (let [packs #(count (d/datoms @conn :aevt :geschichte.git.pack/id))
             before (packs)]
         (native-commit! clone "secret")
         (is (= "no secrets, please" (reason (push clone "main") "refs/heads/main")))
         (is (= before (packs)) "nothing was kept")
         (native-commit! clone "b")
         (git clone "rm" "-q" "secret")
         (git clone "commit" "-q" "-m" "better")
         (is (zero? (:exit (push clone "main"))))
         (is (= [{"secret" "secret"} {"b" "b"}] @seen)))))))

(deftest the-host-can-say-something-to-whoever-pushes
  (let [message (atom nil)
        said (fn [{:keys [err]}] (mapv str/trimr (re-seq #"(?m)(?<=^remote: ).*$" err)))]
    (cloned
     {:authorize-push #(not= "refs/heads/closed" (:ref %))
      :on-push (fn [_] (let [message @message] (if (fn? message) (message) message)))}
     (fn [_ _ clone]
       (native-commit! clone "b")
       (are [value lines] (do (reset! message value)
                              (= lines (said (push clone (str "main:" (random-uuid))))))
         "Proposal opened" ["Proposal opened"]
         ["Opened:" "https://example.org/ä\nsoon"] ["Opened:" "https://example.org/ä" "soon"]
         "\u001b[31mred\u009b1m" [" [31mred 1m"]
         {:some "value"} []
         nil [])
       (testing "not when nothing was pushed"
         (reset! message "Opened")
         (is (= [] (said (push clone "main:closed")))))
       (testing "and a failure is no failure of the push"
         (reset! message #(throw (Exception. "broken")))
         (let [handler (Thread/getDefaultUncaughtExceptionHandler)
               failure (promise)]
           (try
             (Thread/setDefaultUncaughtExceptionHandler
              (reify Thread$UncaughtExceptionHandler (uncaughtException [_ _ error] (deliver failure error))))
             (is (zero? (:exit (push clone "main:fine"))))
             (is (= "broken" (ex-message (deref failure 5000 nil))))
             (finally (Thread/setDefaultUncaughtExceptionHandler handler)))))))))

(deftest any-tree-can-be-pushed-where-nothing-is-checked-out
  (cloned
   (fn [conn url clone]
     (let [link (fn [branch path]
                  (git clone "switch" "-q" "-c" branch "origin/main")
                  (git clone "update-index" "--add" "--cacheinfo" (str "160000," (git clone "rev-parse" "HEAD") "," path))
                  (git clone "commit" "-q" "-m" "a submodule"))]
       (link "linked" "sub")
       (is (zero? (:exit (push clone "linked"))))
       (is (str/starts-with? (reason (push clone "linked:main") "refs/heads/main") "cannot check out: "))
       (is (= #{"a.txt"} (set (keys (repo/worktree conn)))))
       (repo/set-config! conn "core.bare" "true")
       (is (zero? (:exit (push clone "linked:main"))))
       (git (.getParentFile (io/file clone)) "clone" "-q" url "again")
       (is (= "" (git (io/file clone "../again") "fsck" "--strict" "--no-dangling")))))))

(deftest a-cut-history-cannot-be-pushed
  (cloned
   (fn [_ url clone]
     (native-commit! clone "b")
     (git clone "push" "-q" "origin" "main")
     (serving
      anyone
      (fn [_ other directory]
        (git directory "clone" "-q" "--depth" "1" url "cut")
        (let [cut (io/file directory "cut")]
          (git cut "remote" "set-url" "origin" other)
          (is (= "shallow update not allowed" (reason (push cut "main") "refs/heads/main")))))))))

(deftest a-long-push-shows-signs-of-life
  (with-redefs [backend/patience-ms 0]
    (a-push-updates-the-repository-and-its-files)
    (the-host-decides-who-may-push)
    (unusable-pushes-change-nothing))
  (with-redefs [pkt/keep-alive-ms 20]
    (let [out (ByteArrayOutputStream.)
          alive [48 48 48 53 1]]
      (pkt/keep-alive out (fn [out]
                            (Thread/sleep 200)
                            (.write ^java.io.OutputStream out (byte-array [7 8]))
                            (Thread/sleep 200)
                            (.write ^java.io.OutputStream out (byte-array [9]))))
      (let [written (vec (.toByteArray out))
            [before after] (split-with #(not= 7 %) written)]
        (is (= [7 8] (take 2 after)))
        (is (= 9 (peek written)))
        (is (= #{alive} (set (partition 5 before)) (set (partition 5 (butlast (drop 2 after)))))))
      (Thread/sleep 60)
      (is (= 9 (peek (vec (.toByteArray out)))) "nothing follows the end"))))
