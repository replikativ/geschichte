(ns geschichte.git-large-files-test
  "Large files made in Geschichte are stored once, in chunks, and native Git
  clients are sent those."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.budget :as budget]
            [geschichte.code :as code]
            [geschichte.code.project :as project-code]
            [geschichte.content :as content]
            [geschichte.git-http-server :as server]
            [geschichte.git.budget :as import-budget]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.http-backend :as backend]
            [geschichte.git.object :as object]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.project :as project]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.receive-pack-server :as receive-pack]
            [geschichte.git.store :as store]
            [geschichte.git.transfer :as transfer]
            [geschichte.merge :as merge]
            [geschichte.query :as query]
            [geschichte.repo :as repo]
            [geschichte.store.blob :as payload]
            [geschichte.workspace :as workspace]
            [konserve.core :as k])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Arrays Random]))

(def ^:private small-chunks
  {:chunk-threshold 20000 :chunk-min-size 2048 :chunk-size 8192 :chunk-max-size 32768})

(defn- noise [size seed]
  (let [value (byte-array size)]
    (.nextBytes (Random. seed) value)
    value))

(defn- joined [& parts] (apply object/concat-bytes parts))

(defn- with-repository [f]
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
             :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn {:branch "refs/heads/main"})
        (f conn)
        (finally (d/release conn) (d/delete-database cfg))))))

(defn- commit! [conn path value]
  (repo/write! conn path value small-chunks)
  (repo/stage-all! conn)
  (:geschichte.commit/id (repo/commit! conn {:message path :author "Ada <ada@example.org>"})))

(defn- persist! [conn id]
  (with-open [objects (store/open conn)] (:oid (project/persist-missing! conn objects id))))

(defn- git [directory & args]
  (let [{:keys [exit out err]}
        (apply shell/sh "git" "-C" (str directory) "-c" "user.name=Grace"
               "-c" "user.email=grace@example.org" "-c" "commit.gpgsign=false" "-c" "gc.auto=0" args)]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    (str/trim out)))

(defn- with-workspace
  "Call `f` with a connection to the new workspace `name`."
  [conn name f]
  (workspace/fork! conn name)
  (let [work (d/connect (assoc (:config @conn) :branch (workspace/branch-key name)))]
    (try (f work) (finally (d/release work)))))

(defn- serving [conn f]
  (let [directory (.toFile (Files/createTempDirectory "geschichte-large-" (make-array FileAttribute 0)))]
    (try
      (with-open [objects (store/open conn)]
        (server/with-server (backend/handler objects {:authorize-push (constantly true)})
          #(f % directory)))
      (finally (run! io/delete-file (reverse (file-seq directory)))))))

(defn- cloned-versions
  "The bytes of `path` in every commit of a fresh native clone, oldest first."
  [conn path]
  (serving conn
           (fn [url directory]
             (git directory "clone" "-q" url "clone")
             (let [clone (io/file directory "clone")]
               (is (= "" (git clone "fsck" "--strict" "--no-dangling")))
               (mapv (fn [oid]
                       (git clone "checkout" "-q" oid)
                       (Files/readAllBytes (.toPath (io/file clone path))))
                     (str/split-lines (git clone "rev-list" "--reverse" "main" "--" path)))))))

(defn- same? [expected actual]
  (and (= (count expected) (count actual)) (every? true? (map #(Arrays/equals ^bytes %1 ^bytes %2) expected actual))))

(defn- packed-bytes [conn]
  (reduce + 0 (map first (d/q '[:find ?size ?p :where [?p :geschichte.git.pack/size ?size]] @conn))))

(defn- chunk-count [conn id]
  (count (d/q '[:find ?chunk :in $ ?id :where [?c :geschichte.content/id ?id]
                [?c :geschichte.content/chunks ?chunk]] @conn id)))

(defn- content-of [conn path]
  (:content (get (repo/tree conn :head) path)))

(deftest a-large-file-is-stored-once
  (with-repository
    (fn [conn]
      (let [one (noise 200000 1)
            two (joined (object/utf8 "a longer beginning") one)
            text (object/utf8 (apply str (repeat 5000 "a line that shrinks\n")))]
        (commit! conn "video" one)
        (commit! conn "video" two)
        (commit! conn "text" text)
        (is (nil? (:geschichte.content/blob-oid (content/info conn (content-of conn "video")))))
        (is (same? [one two] (cloned-versions conn "video")))
        (is (= (object/object-id :blob two)
               (:geschichte.content/blob-oid (content/info conn (content-of conn "video"))))
            "Git's id is recorded once Git knows the file")
        (is (same? [text] (cloned-versions conn "text")))
        (is (< (packed-bytes conn) 5000) "only commits and trees went into packs")
        (testing "and is found like any other object"
          (with-open [objects (store/open conn)]
            (let [oid (object/object-id :blob one)
                  found (get (store/locate objects [oid]) oid)]
              (is (= :blob (store/stored-type objects oid) (:geschichte.git.object/type (store/object objects oid))))
              (is (= 200000 (store/stored-size objects found)))
              (is (Arrays/equals ^bytes one ^bytes (store/read-payload objects oid)))
              (is (= ::store/object-too-large
                     (:type (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                                  (#'store/assemble objects (assoc found :geschichte.git.object/size 3000000000) nil))))))))))))))

(deftest a-partial-clone-fetches-a-large-file-when-it-is-read
  (with-repository
    (fn [conn]
      (let [value (noise 100000 2)]
        (commit! conn "video" value)
        (commit! conn "note" (object/utf8 "small"))
        (serving conn
                 (fn [url directory]
                   (git directory "clone" "-q" "--no-checkout" "--filter=blob:limit=1k" url "clone")
                   (let [clone (io/file directory "clone")]
                     (is (str/includes? (git clone "rev-list" "--objects" "--missing=print" "main")
                                        (str "?" (object/object-id :blob value))))
                     (with-redefs-fn {#'store/assemble (fn [& _] (throw (ex-info "Read as a whole" {})))}
                       #(git clone "checkout" "-q" "main"))
                     (is (Arrays/equals ^bytes value (Files/readAllBytes (.toPath (io/file clone "video"))))))))))))

(deftest every-published-version-arrives
  (let [one (noise 100000 3) two (noise 110000 4) three (joined two (noise 500 5))]
    (testing "from a workspace, also those that only its earlier commits have"
      (with-repository
        (fn [conn]
          (commit! conn "note" (object/utf8 "small"))
          (workspace/fork! conn "work")
          (let [work (d/connect (assoc (:config @conn) :branch (workspace/branch-key "work")))]
            (try
              (persist! work (commit! work "video" one))
              (commit! work "video" two)
              (persist! work (commit! work "video" three))
              (repo/write! work "draft" (noise 90000 6) small-chunks)
              (workspace/publish! conn work)
              (is (nil? (content/info conn (:content (get (repo/tree work :worktree) "draft"))))
                  "but nothing that was never committed")
              (finally (d/release work))))
          (workspace/remove! conn "work")
          (is (same? [one two three] (cloned-versions conn "video"))))))
    (testing "in a workspace that follows"
      (with-repository
        (fn [conn]
          (commit! conn "note" (object/utf8 "small"))
          (workspace/fork! conn "follower")
          (persist! conn (commit! conn "video" one))
          (commit! conn "video" two)
          (persist! conn (commit! conn "video" three))
          (let [work (d/connect (assoc (:config @conn) :branch (workspace/branch-key "follower")))]
            (try
              (workspace/advance! conn work)
              (is (same? [one two three] (cloned-versions work "video")))
              (finally (d/release work)))))))))

(deftest a-large-file-that-the-target-has-already
  (with-repository
    (fn [conn]
      (let [value (noise 100000 7)
            id (do (commit! conn "video" value) (content-of conn "video"))
            chunks (chunk-count conn id)]
        (with-workspace
          conn "work"
          (fn [work]
            (persist! work (commit! work "copy" value))
            (workspace/publish! conn work)))
        (is (same? [value] (cloned-versions conn "copy")))
        (repo/write! conn "again" value small-chunks)
        (is (= chunks (chunk-count conn id)) "is not stored again")))))

(defn- copy-commit!
  "Copy the commit `id` of `source`, projected to Git, and point `branch` of `conn` at it."
  [conn source id branch]
  (let [tip (persist! source id)]
    (with-open [from (store/open source) to (store/open conn)]
      (let [{:keys [oids known?]} (reachable/missing from [tip] [])
            _ (is (not-any? #(store/stored? to %) oids))
            copied (transfer/copy! to from oids {:known known?})
            update {:ref (str "refs/heads/" branch) :old nil :new tip}]
        (is (every? #(store/stored? to %) oids))
        (is (= [update] (:updates (receive-pack/update-refs! to [update]))))
        copied))))

(defn- reading
  "What `f` returns, and the size of the largest payload that it read or wrote."
  [f]
  (let [largest (atom 0)
        note (fn [^bytes value] (when value (swap! largest max (alength value))) value)
        [get-bytes assemble transact] [payload/get-bytes @#'store/assemble content/transact-content!]]
    [(with-redefs-fn {#'payload/get-bytes (fn [& args] (note (apply get-bytes args)))
                      #'store/assemble (fn [& args] (doto (apply assemble args) (-> :payload note)))
                      #'content/transact-content! (fn [conn value & more] (note value) (apply transact conn value more))}
       f)
     @largest]))

(deftest a-large-file-moves-between-branches-of-a-store
  (with-repository
    (fn [conn]
      (commit! conn "note" (object/utf8 "small"))
      (let [one (noise 200000 41) two (joined one (noise 300 42))]
        (with-workspace
          conn "work"
          (fn [work]
            (commit! work "video" one)
            (let [id (commit! work "video" two)
                  chunks (chunk-count work (content-of work "video"))
                  [[copied id] largest]
                  (reading (fn []
                             (let [copied (copy-commit! conn work id "proposal")
                                   id (get (repo/refs conn) "refs/heads/proposal")]
                               (repo/fast-forward! conn id)
                               [copied id])))]
              (is (= 2 (:shared copied)))
              (is (<= largest 32768) "only chunks are read, and nothing is written whole")
              (is (= chunks (chunk-count conn (content-of conn "video"))))
              (is (= (sort (map :geschichte.chunk/payload (:geschichte.content/chunks (content/stored @work (content-of work "video")))))
                     (sort (map :geschichte.chunk/payload (:geschichte.content/chunks (content/stored @conn (content-of conn "video")))))))
              (is (Arrays/equals ^bytes two ^bytes (repo/read-at conn id "video"))))))
        (is (< (packed-bytes conn) 5000))
        (is (same? [one two] (cloned-versions conn "video")))))))

(deftest nothing-is-shared-with-a-closed-store
  (with-repository
    (fn [conn]
      (with-workspace
        conn "work"
        (fn [work]
          (let [value (noise 100000 47) _ (persist! work (commit! work "video" value))
                to (doto (store/open conn) store/close!)]
            (with-open [from (store/open work)]
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"closed"
                                    (transfer/copy! to from [(object/object-id :blob value)]))))
            (is (nil? (content/stored @conn (content-of work "video"))))))))))

(deftest a-large-file-moves-to-another-store
  (with-repository
    (fn [conn]
      (with-repository
        (fn [other]
          (let [value (noise 200000 43) id (commit! other "video" value)]
            (is (= 0 (:shared (copy-commit! conn other id "main"))))
            (is (same? [value] (cloned-versions conn "video")))))))))

(deftest a-checkout-of-stored-chunks-has-the-same-limits
  (with-repository
    (fn [conn]
      (let [tip (persist! conn (commit! conn "video" (noise 200000 46)))
            limited {:limits {:object-bytes 100000}}]
        (is (= :object-bytes
               (:metric (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                              (checkout/materialize! conn tip {:force? true :import-budget (import-budget/create limited)})))))))
        (testing "and new bytes of an entry count, not what it was before"
          (repo/materialize-bytes! conn {"video" (assoc (repo/worktree-entry @conn "video") :bytes (object/utf8 "new"))} {:force? true})
          (is (= [3 "new"] [(:size (repo/worktree-entry @conn "video")) (String. ^bytes (repo/read conn "video"))])))))))

(deftest a-checkout-from-the-objects-of-another-store
  (with-repository
    (fn [conn]
      (with-repository
        (fn [other]
          (let [value (noise 200000 45) tip (persist! other (commit! other "video" value))]
            (with-open [objects (store/open other)]
              (checkout/materialize! conn tip {:object-store objects :copy-contents? true}))
            (is (Arrays/equals ^bytes value ^bytes (repo/read conn "video")))))))))

(deftest an-old-large-file-is-restored-without-reading-it
  (with-repository
    (fn [conn]
      (let [value (noise 200000 44) content (do (commit! conn "video" value) (content-of conn "video"))]
        (with-workspace
          conn "work"
          (fn [work]
            ;; As a branch that was made before the file was.
            (let [db @work]
              (repo/remove! work "video")
              (d/transact work [[:db/retractEntity [:geschichte.content/id content]]])
              (is (nil? (content/stored @work content)))
              (let [[_ largest] (reading #(repo/ensure-tree-content! work {"video" {:content content :size 200000}} (constantly db)))]
                (is (= 0 largest)))
              (d/transact work [[:db/retractEntity [:geschichte.content/id content]]])
              (is (= :content-parts
                     (:metric (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                                    (repo/ensure-tree-content!
                                                     work {"video" {:content content :size 200000}} (constantly db)
                                                     {:merge-budget (budget/create (assoc-in (merge/recommended-budget-policy)
                                                                                             [:limits :content-parts] 2))})))))))
              (is (nil? (content/stored @work content)))
              (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown content"
                                    (content/transact-content-batch! work [{:id content :tx-fn (constantly [])}])))
              (repo/ensure-tree-content! work {"video" {:content content :size 200000}} (constantly db)))
            (is (Arrays/equals ^bytes value ^bytes (content/read-by-id work content)))))))))

(deftest git-changes-a-large-file
  (with-repository
    (fn [conn]
      (let [value (noise 300000 8)]
        (commit! conn "video" value)
        (serving conn
                 (fn [url directory]
                   (git directory "clone" "-q" url "clone")
                   (let [clone (io/file directory "clone") file (io/file clone "video")]
                     (with-open [out (io/output-stream file :append true)] (.write out (noise 300 9)))
                     (git clone "commit" "-qam" "Append")
                     (git clone "push" "-q" "origin" "main")
                     (is (< (packed-bytes conn) 10000) "a delta against what is stored in chunks arrived"))))
        (is (same? [value (joined value (noise 300 9))] (cloned-versions conn "video")))))))

(deftest packs-with-deltas-both-ways
  (with-repository
    (fn [conn]
      (let [one (noise 200000 22) two (joined one (noise 300 23))]
        (commit! conn "video" one)
        (serving conn
                 (fn [url directory]
                   (git directory "clone" "-q" url "clone")
                   (let [clone (io/file directory "clone")
                         delta! (fn [base wanted]
                                  (let [{:keys [out]} (shell/sh "git" "-C" (str clone) "pack-objects" "--stdout" "-q"
                                                                :in (str "-" base "\n" (git clone "rev-parse" (str wanted ":video")) " video\n")
                                                                :out-enc :bytes)]
                                    (is (< 0 (alength ^bytes out) 5000))
                                    (with-open [objects (store/open conn)] (store/import-pack! objects out))))]
                     (io/copy two (io/file clone "video"))
                     (git clone "commit" "-qam" "Append")
                     (delta! (git clone "rev-parse" "HEAD~1") "HEAD")
                     (delta! (git clone "rev-parse" "HEAD") "HEAD~1"))))
        (with-open [objects (store/open conn)]
          (doseq [value [one two]]
            (is (Arrays/equals ^bytes value ^bytes (store/read-payload objects (object/object-id :blob value))))))
        (is (same? [one] (cloned-versions conn "video")))))))

(deftest a-damaged-file-is-not-sent
  (with-repository
    (fn [conn]
      (let [value (noise 100000 10)]
        (persist! conn (commit! conn "video" value))
        (let [chunk (:geschichte.chunk/payload
                     (second (sort-by :geschichte.chunk/index
                                      (:geschichte.content/chunks (content/info conn (content-of conn "video"))))))]
          (doseq [damage! [#(k/bassoc (:store @conn) chunk (noise 100 11) {:sync? true})
                           #(k/dissoc (:store @conn) chunk {:sync? true})]]
            (damage!)
            (with-open [objects (store/open conn)]
              (is (thrown? clojure.lang.ExceptionInfo
                           (pack-write/write! objects [(object/object-id :blob value)] (ByteArrayOutputStream.)))))
            (serving conn (fn [url directory]
                            (is (thrown? clojure.lang.ExceptionInfo (git directory "clone" "-q" url "clone")))))))))))

(deftest chunks-in-a-wrong-order-get-no-git-id
  (with-repository
    (fn [conn]
      (let [value (noise 100000 24)
            content (do (commit! conn "video" value) (content-of conn "video"))
            [one two] (d/q '[:find [?chunk ...] :in $ ?id [?index ...]
                             :where [?content :geschichte.content/id ?id] [?content :geschichte.content/chunks ?chunk]
                             [?chunk :geschichte.chunk/index ?index]] @conn content [0 1])
            index #(:geschichte.chunk/index (d/entity @conn %))]
        (is (= (object/object-id :blob value) (content/blob-oid conn content)))
        (d/transact conn [{:db/id one :geschichte.chunk/index (index two)} {:db/id two :geschichte.chunk/index (index one)}])
        (is (thrown-with-msg? clojure.lang.ExceptionInfo #"hash mismatch" (content/blob-oid conn content)))))))

(deftest a-file-that-changes-while-it-is-saved
  (with-repository
    (fn [conn]
      (let [path (java.io.File/createTempFile "geschichte-large-" "")]
        (try
          (io/copy (noise 100000 25) path)
          (is (= ::content/file-changed
                 (:type (ex-data (is (thrown? clojure.lang.ExceptionInfo
                                              (repo/write-file! conn "video" (proxy [java.io.File] [(str path)] (length [] 100001))
                                                                small-chunks)))))))
          (is (nil? (content-of conn "video")))
          (repo/write-file! conn "video" path small-chunks)
          (repo/stage-all! conn)
          (repo/commit! conn {:message "Video"})
          (let [id (content-of conn "video")]
            (is (string? (content/blob-oid conn id)))
            (d/transact conn [{:geschichte.content/id id :geschichte.content/size 100001}])
            (is (thrown-with-msg? clojure.lang.ExceptionInfo #"size mismatch" (content/blob-oid conn id))))
          (finally (io/delete-file path)))))))

(deftest an-interrupted-projection-is-completed
  (with-repository
    (fn [conn]
      (let [value (noise 100000 26) id (commit! conn "video" value)]
        ;; As a bounded push records it, without storing the objects.
        (d/transact conn (for [[id oid] (:commits (project/project conn id))]
                           {:geschichte.commit/id id :geschichte.commit/git-oid oid}))
        (with-redefs-fn {#'store/commit-mapping-tx (fn [& _] (throw (ex-info "Interrupted" {})))}
          #(is (thrown-with-msg? clojure.lang.ExceptionInfo #"Interrupted" (persist! conn id))))
        (is (same? [value] (cloned-versions conn "video")))))))

(deftest a-long-history-of-large-files-is-stored-in-batches
  (with-repository
    (fn [conn]
      (let [values (mapv #(noise 30000 (+ 30 %)) (range 8))
            transactions (atom 0) persist store/persist-graph!]
        (run! #(commit! conn "video" %) values)
        (with-redefs-fn {#'project/batch-bytes 8192
                         #'store/persist-graph! (fn [& args] (swap! transactions inc) (apply persist args))}
          #(persist! conn (:geschichte.commit/id (repo/head-commit conn))))
        (is (< 1 @transactions))
        (is (same? values (cloned-versions conn "video")))))))

(deftest a-file-with-very-many-chunks
  (with-repository
    (fn [conn]
      (let [value (noise 200000 12)
            id (content/transact-stream! conn (ByteArrayInputStream. value) (alength value) (constantly [])
                                         {:chunk-min-size 64 :chunk-size 128 :chunk-max-size 256})]
        (is (< 1000 (chunk-count conn id)) "Datahike pulls a thousand unless told otherwise")
        (is (Arrays/equals ^bytes value ^bytes (content/read-by-id conn id)))
        (persist! conn (commit! conn "video" value))
        (with-open [objects (store/open conn)]
          (is (Arrays/equals ^bytes value ^bytes (store/read-payload objects (object/object-id :blob value)))))))))

(deftest imported-commits-that-reuse-a-large-file-are-published
  (with-repository
    (fn [conn]
      (commit! conn "note" (object/utf8 "small"))
      (let [value (noise 100000 13)]
        (with-workspace
          conn "work"
          (fn [work]
            (repo/create-ref! work "refs/heads/side")
            (repo/checkout! work "refs/heads/side")
            (persist! work (commit! work "video" value))
            (repo/checkout! work "refs/heads/main")
            (repo/write! work "draft" (noise 90000 14) small-chunks)
            (serving work
                     (fn [url directory]
                       (git directory "clone" "-q" url "clone")
                       (let [clone (io/file directory "clone")]
                         (git clone "checkout" "-q" "origin/side" "--" "video")
                         (git clone "commit" "-qm" "Take the video")
                         (git clone "rm" "-q" "video")
                         (git clone "commit" "-qm" "Drop it")
                         (git clone "push" "-q" "origin" "main"))))
            (workspace/publish! conn work)
            (is (nil? (content/info conn (:content (get (repo/tree work :worktree) "draft")))))))
        (serving conn
                 (fn [url directory]
                   (git directory "clone" "-q" url "clone")
                   (let [clone (io/file directory "clone")]
                     (is (= "" (git clone "fsck" "--strict" "--no-dangling")))
                     (git clone "checkout" "-q" "main~1")
                     (is (Arrays/equals ^bytes value (Files/readAllBytes (.toPath (io/file clone "video"))))))))))))

(deftest a-target-may-store-the-same-bytes-otherwise
  (doseq [mapped? [true false]]
    (with-repository
      (fn [conn]
        (commit! conn "note" (object/utf8 "small"))
        (let [value (noise 30000 15)]
          (with-workspace
            conn "work"
            (fn [work]
              (let [id (commit! work "video" value)] (when mapped? (persist! work id)))
              (repo/write! conn "mine" value {:delta-ratio 0})
              (is (= :full (:geschichte.content/kind (content/info conn (content-of work "video")))))
              (workspace/publish! conn work)))
          (is (same? [value] (cloned-versions conn "video")))
          (is (Arrays/equals ^bytes value ^bytes (repo/read conn "video"))))))))

(deftest a-pack-with-a-delta-against-an-unpublished-large-file
  (with-repository
    (fn [conn]
      (commit! conn "note" (object/utf8 "small"))
      (let [value (noise 200000 18) changed (joined value (noise 300 19))]
        (with-workspace
          conn "work"
          (fn [work]
            (repo/create-ref! work "refs/heads/side")
            (repo/checkout! work "refs/heads/side")
            (persist! work (commit! work "video" value))
            (repo/checkout! work "refs/heads/main")
            (serving work
                     (fn [url directory]
                       (git directory "clone" "-q" url "clone")
                       (let [clone (io/file directory "clone")]
                         (io/copy changed (io/file clone "video"))
                         (git clone "add" "video")
                         (git clone "commit" "-qm" "Another video")
                         (let [{:keys [out]} (shell/sh "git" "-C" (str clone) "pack-objects" "--stdout" "-q"
                                                       :in (str "-" (git clone "rev-parse" "origin/side") "\n"
                                                                (git clone "rev-parse" "HEAD:video") " video\n")
                                                       :out-enc :bytes)]
                           (is (< 0 (alength ^bytes out) 5000))
                           (with-open [objects (store/open work)] (store/import-pack! objects out)))
                         (git clone "push" "-q" "origin" "main"))))
            (workspace/publish! conn work)))
        (is (same? [changed] (cloned-versions conn "video")))))))

(deftest history-that-git-knows-only-after-it-was-published
  (with-repository
    (fn [conn]
      (commit! conn "note" (object/utf8 "small"))
      (let [value (noise 100000 21)]
        (with-workspace
          conn "work"
          (fn [work]
            (commit! work "video" value)
            (repo/remove! work "video")
            (commit! work "note" (object/utf8 "without it"))
            (workspace/publish! conn work)
            (persist! work (commit! work "note" (object/utf8 "later")))
            ;; As a bounded push does, without storing the objects.
            (d/transact conn (for [{:geschichte.commit/keys [id git-oid]} (query/commits @work)
                                   :let [published (repo/commit-by-id conn id)]
                                   :when (and published (nil? (:geschichte.commit/git-oid published)))]
                               {:geschichte.commit/id id :geschichte.commit/git-oid git-oid}))
            (workspace/publish! conn work)))
        (serving conn
                 (fn [url directory]
                   (git directory "clone" "-q" url "clone")
                   (let [clone (io/file directory "clone")]
                     (is (= "" (git clone "fsck" "--strict" "--no-dangling")))
                     (git clone "checkout" "-q" "main~2")
                     (is (Arrays/equals ^bytes value (Files/readAllBytes (.toPath (io/file clone "video"))))))))))))

(deftest an-empty-streamed-file
  (with-repository
    (fn [conn]
      (let [id (content/transact-stream! conn (ByteArrayInputStream. (byte-array 0)) 0 (constantly []))]
        (commit! conn "empty" (byte-array 0))
        (is (= id (content-of conn "empty")))
        (is (= [0] (map alength (cloned-versions conn "empty"))))
        (testing "that the target has in the other form"
          (with-repository
            (fn [conn]
              (commit! conn "note" (object/utf8 "small"))
              (with-workspace
                conn "work"
                (fn [work]
                  (content/transact-stream! work (ByteArrayInputStream. (byte-array 0)) 0 (constantly []))
                  (persist! work (commit! work "empty" (byte-array 0)))
                  (repo/write! conn "mine" (byte-array 0))
                  (workspace/publish! conn work)))
              (is (= [0] (map alength (cloned-versions conn "empty")))))))))))

(deftest an-unreadable-older-snapshot-does-not-stop-a-publication
  (with-repository
    (fn [conn]
      (commit! conn "note" (object/utf8 "small"))
      (let [one (noise 100000 16) two (noise 100000 17)]
        (with-workspace
          conn "work"
          (fn [work]
            (let [id (commit! work "video" one)]
              (persist! work id)
              (persist! work (commit! work "video" two))
              (k/dissoc (:store @work) (:geschichte.commit/snapshot (repo/commit-by-id work id)) {:sync? true})
              (workspace/publish! conn work))))
        (is (same? [one two] (cloned-versions conn "video")))))))

(deftest the-same-file-is-saved-several-times-at-once
  (dotimes [round 5]
    (with-repository
      (fn [conn]
        (let [value (noise 100000 (+ 20 round))
              saves (mapv #(future (if (even? %)
                                     (repo/write! conn (str "copy-" %) value small-chunks)
                                     (content/transact-stream! conn (ByteArrayInputStream. value) (alength value)
                                                               (constantly []) (dissoc small-chunks :chunk-threshold))))
                          (range 6))]
          (run! deref saves)
          (is (Arrays/equals ^bytes value ^bytes (repo/read conn "copy-0"))))))))

(def ^:private code-versions
  [{"src/a.clj" (str "(ns a)\n" (apply str (map #(str "(defn f" % " [x] (inc x))\n") (range 200)))
                     "(defn g [x] (f7 x))\n(defn- lone [x] x)")
    "src/b.clj" "(ns b (:require [a :as other]))\n(defn h [x] (other/g x))"
    "tool.py" "import hashlib\n\ndef mark(x):\n    return hashlib.md5(x)\n"}
   {"src/a.clj" (str "(ns a)\n" (apply str (map #(str "(defn f" % " [x] (dec x))\n") (range 200)))
                     "(defn g [x] (f8 x))\n(defn- lone [x] x)\n(defn- newer [x] x)")}])

(defn- analysis
  "What the code index and lesart say about `code-versions`, saved with `options`."
  [options]
  (with-repository
    (fn [conn]
      (let [ids (vec (for [[index files] (map-indexed vector code-versions)]
                       (do (doseq [[path text] files] (repo/write! conn path (object/utf8 text) options))
                           (repo/stage-all! conn)
                           (:geschichte.commit/id (repo/commit! conn {:message (str "Version " index) :author "Ada <ada@example.org>"})))))
            kind (:geschichte.content/kind (content/info conn (content-of conn "src/a.clj")))
            indexed (select-keys (code/index! conn) [:commits :unreadable])
            forms #(mapv (juxt :path :line :name :text) %)]
        (with-open [project (project-code/of conn)]
          [kind
           {:ids (count ids) :indexed indexed
            :definitions (forms (code/definitions conn "a/f7"))
            :uses (forms (code/uses conn "a/f8"))
            :history (mapv :message (code/history @conn "a/f7"))
            :project-uses (forms (project-code/uses project "a/f8"))
            :check (project-code/check project)
            :check-since (project-code/check project (str (first ids)))
            :python (project-code/check project nil {:python? true})}])))))

(deftest code-analysis-does-not-depend-on-how-a-file-is-stored
  (let [[kind whole] (analysis {:delta-ratio 0})
        [chunked-kind chunked] (analysis (assoc small-chunks :chunk-threshold 1 :chunk-min-size 64 :chunk-size 128 :chunk-max-size 256))]
    (is (= [:full :chunks] [kind chunked-kind]))
    (is (= whole chunked))
    (is (= ["src/a.clj" 9 "f7"] (take 3 (first (:definitions chunked)))))
    (is (= 2 (count (:history chunked))))
    (is (seq (:uses chunked)))
    (is (seq (:project-uses chunked)))
    (is (= [["a/lone" "a/newer"] ["a/newer"]] (map #(map :code (% chunked)) [:check :check-since])))
    (is (= ["tool.py"] (distinct (map :path (:python chunked)))))))
