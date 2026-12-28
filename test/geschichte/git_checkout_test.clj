(ns geschichte.git-checkout-test
  (:require [clojure.core.async :as async]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [geschichte.budget :as budget]
            [geschichte.content :as content]
            [geschichte.git.client :as client]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.object :as object]
            [geschichte.git.pack :as pack]
            [geschichte.git.project :as project]
            [geschichte.git.store :as store]
            [geschichte.query :as query]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema]
            [geschichte.workspace :as workspace])
  (:import [java.util Arrays]))

(defn- config []
  {:store {:backend :memory :id (random-uuid)}
   :schema-flexibility :write :keep-history? true :commit-graph? true})

(defn- utf8 [s] (.getBytes ^String s "UTF-8"))

(defn- graph-for-root [root-payload objects]
  (let [tree-oid (object/object-id :tree root-payload)
        commit-payload (object/commit-payload
                        {:tree tree-oid :author "Fixture <fixture@example.test> 0 +0000"
                         :committer "Fixture <fixture@example.test> 0 +0000" :message "fixture"})
        commit-oid (object/object-id :commit commit-payload)]
    {:oid commit-oid :commits {}
     :objects (assoc objects tree-oid {:type :tree :payload root-payload}
                     commit-oid {:type :commit :payload commit-payload})}))

(defn- raw-leaf-tree [name-bytes blob-oid]
  (object/concat-bytes (utf8 "100644 ") name-bytes (byte-array [0]) (object/hex->bytes blob-oid)))

(deftest unsupported-git-components-refuse-instead-of-being-normalized
  (doseq [name-bytes [(utf8 (str "a" (char 92) "b")) (utf8 "a/b") (utf8 " ") (utf8 "")
                      (utf8 ".") (utf8 "..") (utf8 ".git") (utf8 ".Geschichte")
                      (byte-array [(unchecked-byte 0x80)]) (byte-array [(unchecked-byte 0x81)])]]
    (let [cfg (config)]
      (d/create-database cfg)
      (let [conn (d/connect cfg)]
        (try
          (repo/init! conn)
          (let [payload (utf8 "original bytes") oid (object/object-id :blob payload)
                graph (graph-for-root (raw-leaf-tree name-bytes oid) {oid {:type :blob :payload payload}})]
            (store/persist-graph! conn graph)
            (let [failure (try (checkout/materialize! conn (:oid graph)) nil (catch Exception error error))]
              (is (= ::checkout/unsupported-entry-name (:type (ex-data failure))))
              (is (empty? (repo/files conn)))
              (is (nil? (repo/head-commit conn)))))
          (finally (d/release conn) (d/delete-database cfg)))))))

(deftest supported-git-component-spelling-is-preserved
  (doseq [name ["研究.md" " readable .md " "replacement-�.md"]]
    (let [cfg (config)]
      (d/create-database cfg)
      (let [conn (d/connect cfg)]
        (try
          (repo/init! conn)
          (let [payload (utf8 "faithful") oid (object/object-id :blob payload)
                graph (graph-for-root (object/tree-payload [{:mode "100644" :name name :oid oid}])
                                      {oid {:type :blob :payload payload}})]
            (store/persist-graph! conn graph)
            (checkout/materialize! conn (:oid graph))
            (is (= [name] (repo/files conn)))
            (is (= "faithful" (String. ^bytes (repo/read conn name) "UTF-8"))))
          (finally (d/release conn) (d/delete-database cfg)))))))

(deftest literal-backslash-entry-cannot-overwrite-a-nested-file
  (let [cfg (config)]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn)
        (let [literal (utf8 "literal filename") nested (utf8 "nested filename")
              literal-oid (object/object-id :blob literal) nested-oid (object/object-id :blob nested)
              subtree (object/tree-payload [{:mode "100644" :name "b" :oid nested-oid}])
              subtree-oid (object/object-id :tree subtree)
              root (object/tree-payload [{:mode "40000" :name "a" :oid subtree-oid}
                                         {:mode "100644" :name (str "a" (char 92) "b") :oid literal-oid}])
              graph (graph-for-root root {literal-oid {:type :blob :payload literal}
                                          nested-oid {:type :blob :payload nested}
                                          subtree-oid {:type :tree :payload subtree}})]
          (store/persist-graph! conn graph)
          (let [failure (try (checkout/materialize! conn (:oid graph)) nil (catch Exception error error))]
            (is (= ::checkout/unsupported-entry-name (:type (ex-data failure))))
            ;; Private streamed preparation may contain earlier valid entries;
            ;; none may be overwritten by a normalized alias or published tip.
            (when-let [actual (repo/read conn "a/b")]
              (is (= "nested filename" (String. ^bytes actual "UTF-8"))))
            (is (nil? (repo/head-commit conn)))))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest imported-history-materializes-only-selected-snapshot
  (let [source-cfg (config)
        target-cfg (config)]
    (d/create-database source-cfg)
    (d/create-database target-cfg)
    (let [source (d/connect source-cfg)
          target (d/connect target-cfg)]
      (try
        (repo/init! source)
        (repo/write! source "README.md" (utf8 "one\n"))
        (repo/stage-all! source)
        (repo/commit! source {:message "first" :author "Ada"
                              :time (java.util.Date. 0)})
        (repo/write! source "README.md" (utf8 "two\n"))
        (repo/write! source "src/a.txt" (utf8 "a\n"))
        (repo/stage-all! source)
        (let [second (repo/commit! source {:message "second" :author "Ada"
                                           :time (java.util.Date. 1000)})
              graph (project/project source (:geschichte.commit/id second))
              oid (:oid graph)]
          (repo/init! target)
          (store/import-pack! target (pack/encode (:objects graph)))
          (let [transactions (atom [])
                transact d/transact
                result (with-redefs [d/transact
                                     (fn [conn tx-data]
                                       (swap! transactions conj tx-data)
                                       (transact conn tx-data))]
                         (client/checkout-fetched!
                          target
                          {:refs [{:ref "HEAD" :oid oid
                                   :attributes
                                   {:symref-target "refs/heads/main"}}
                                  {:ref "refs/heads/from-git" :oid oid}]}
                          {:branch "from-git"}))
                graph-transactions
                (filterv #(some :geschichte.commit/git-oid %) @transactions)
                history (repo/log target)]
            (is (= 2 (:files result)))
            (is (= 2 (:imported-commits result)))
            (is (= 1 (count graph-transactions)))
            (is (some :geschichte.ref/name (first graph-transactions))
                "commit graph and selected ref publish atomically")
            (is (= "refs/heads/from-git" (repo/current-ref target)))
            (is (= "two\n" (String. ^bytes (repo/read target "README.md")
                                    "UTF-8")))
            (is (= ["second" "first"]
                   (mapv :geschichte.commit/message history)))
            (is (:clean? (repo/status target)))
            (is (nil? (:geschichte.commit/snapshot (second history))))
            (repo/write! target "README.md" (utf8 "three\n"))
            (repo/stage-all! target)
            (let [local (repo/commit! target {:message "local third"
                                              :author "Ada"
                                              :time (java.util.Date. 2000)})
                  projected (project/project
                             target (:geschichte.commit/id local))
                  root-payload (get-in projected
                                       [:objects (:oid projected) :payload])]
              (is (= oid (get-in projected
                                 [:commits (:commit result)]))
                  "the imported tip remains an exact Git-OID boundary")
              (is (.contains (String. ^bytes root-payload "UTF-8")
                             (str "parent " oid)))
              (is (contains? (:objects projected) oid)
                  "the exact imported graph is included for a new remote")
              (is (every? (fn [[object-oid {:keys [type payload]}]]
                            (= object-oid (object/object-id type payload)))
                          (:objects projected))))))
        (finally
          (d/release source)
          (d/release target)
          (d/delete-database source-cfg)
          (d/delete-database target-cfg))))))

(deftest requested-logical-ids-ignore-unrelated-oid-mappings
  (let [cfg (config)]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn)
        (let [rows (mapv (fn [n] {:geschichte.commit/id (random-uuid)
                                  :geschichte.commit/git-oid (format "%040x" n)}) (range 120))
              _ (d/transact conn rows)
              requested [(:geschichte.commit/git-oid (first rows)) (format "%040x" 999)]
              db @conn reads (atom 0) calls (atom []) query d/q
              source (reify clojure.lang.IDeref (deref [_] (swap! reads inc) db))
              result (with-redefs [d/q (fn [form snapshot oid]
                                         (swap! calls conj oid)
                                         (query form snapshot oid))]
                       (#'checkout/logical-ids source requested))]
          (is (= (:geschichte.commit/id (first rows)) (get result (first requested))))
          (is (= (java.util.UUID/nameUUIDFromBytes
                  (.getBytes (str "geschichte:git:sha1:" (second requested)) "UTF-8"))
                 (get result (second requested))))
          (is (= 1 @reads))
          (is (= requested @calls))
          (is (= (set requested) (set (keys result)))))
        (finally (d/release conn) (d/delete-database cfg))))))

(defn- commit-files
  "A Git graph of one commit of `files`, from names to bytes."
  [files]
  (let [blobs (into {} (map (fn [[name payload]] [name [(object/object-id :blob payload) payload]])) files)]
    (graph-for-root (object/tree-payload (mapv (fn [[name [oid]]] {:mode "100644" :name name :oid oid})
                                               (sort-by key blobs)))
                    (into {} (map (fn [[oid payload]] [oid {:type :blob :payload payload}])) (vals blobs)))))

(defn- content [conn path]
  (content/info conn (get-in (repo/worktree conn) [path :content])))

(deftest checkout-decodes-blobs-only-as-the-writer-consumes-them
  ;; Cross a Clojure sequence chunk and a transaction boundary. Counting
  ;; reads ahead of consumption makes this independent of heap size and GC.
  (let [cfg (config)
        graph (commit-files (into {} (for [n (range 260)] [(str n) (utf8 (str n))])))
        read-object store/read-object
        transact content/transact-content-batch!
        pending (atom 0)
        peak (atom 0)
        batches (atom 0)]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn)
        (store/persist-graph! conn graph)
        (with-redefs [store/read-object
                      (fn [& args]
                        (let [obj (apply read-object args)]
                          (when (= :blob (:geschichte.git.object/type obj))
                            (swap! peak max (swap! pending inc)))
                          obj))
                      content/transact-content-batch!
                      (fn [conn items]
                        (swap! batches inc)
                        (transact conn (eduction (map (fn [item] (swap! pending dec) item)) items) nil))]
          (is (= 260 (:files (checkout/materialize! conn (:oid graph))))))
        (is (= 2 @batches))
        (is (= 1 @peak))
        (is (zero? @pending))
        (is (= "259" (String. ^bytes (repo/read conn "259") "UTF-8")))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest checked-out-files-stay-in-their-pack
  ;; Storage GC needs flushed indices. The memory backend cannot mark them.
  (let [id (random-uuid)
        path (java.io.File. (System/getProperty "java.io.tmpdir") (str "geschichte-checkout-" id))
        cfg (assoc (config) :store {:backend :file :id id :path (str path)})
        text (str/join (map #(str "line " % "\n") (range 100)))
        binary (byte-array (map unchecked-byte (range -128 128)))
        large (byte-array (* 5 1024 1024) (byte 7))]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          graph (commit-files {"a.txt" (utf8 text) "b.bin" binary "empty" (byte-array 0) "large" large})]
      (try
        (repo/init! conn)
        (store/persist-graph! conn graph)
        (checkout/materialize! conn (:oid graph))
        (is (= {"a.txt" :git "b.bin" :git "empty" :git "large" :chunks}
               (into {} (map #(vector % (:geschichte.content/kind (content conn %)))) ["a.txt" "b.bin" "empty" "large"])))
        (is (nil? (:geschichte.content/payload (content conn "a.txt"))))
        (is (= text (String. ^bytes (repo/read conn "a.txt") "UTF-8")))
        (is (Arrays/equals binary ^bytes (repo/read conn "b.bin")))
        (is (zero? (alength ^bytes (repo/read conn "empty"))))
        (is (Arrays/equals large ^bytes (repo/read conn "large")))
        (is (:clean? (repo/status conn)))
        (let [slice (atom nil)]
          (content/consume-range-by-id! conn (:geschichte.content/id (content conn "a.txt")) 5 3 #(reset! slice (String. ^bytes %)))
          (is (= (subs text 5 8) @slice)))
        (is (= text (String. ^bytes (content/read-by-id conn (:geschichte.content/id (content conn "a.txt"))
                                                        {:merge-budget (budget/create {:limits {:object-bytes 100000} :timeout-ms 10000})})
                             "UTF-8")))
        (is (thrown-with-msg? Exception #"resource bound"
                              (content/read-by-id conn (:geschichte.content/id (content conn "a.txt"))
                                                  {:merge-budget (budget/create {:limits {:object-bytes 10} :timeout-ms 10000})})))
        ;; An edit is stored as a change of the file in the pack.
        (repo/write! conn "a.txt" (utf8 (str text "one more\n")))
        (is (= :line-delta (:geschichte.content/kind (content conn "a.txt"))))
        (is (= (str text "one more\n") (String. ^bytes (repo/read conn "a.txt") "UTF-8")))
        (is (set? (async/<!! (d/gc-storage conn (java.util.Date.)))))
        (is (= (str text "one more\n") (String. ^bytes (repo/read conn "a.txt") "UTF-8")))
        (is (Arrays/equals binary ^bytes (repo/read conn "b.bin")))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest contents-are-copied-on-request
  (let [cfg (config)]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          graph (commit-files {"a.txt" (utf8 "text")})]
      (try
        (repo/init! conn)
        (store/persist-graph! conn graph)
        (checkout/materialize! conn (:oid graph) {:copy-contents? true})
        (is (= :full (:geschichte.content/kind (content conn "a.txt"))))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest publishing-brings-the-packs-of-its-files
  (let [cfg (config)]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn)
        ;; A repository from before contents could be in packs
        (d/transact conn (mapv (fn [{:db/keys [ident]}] [:db/retractEntity ident]) schema/git-content))
        (workspace/fork! conn "worker")
        (let [worker (d/connect (assoc cfg :branch (workspace/branch-key "worker")))
              graph (commit-files {"a.txt" (utf8 "from Git")})]
          (try
            (store/persist-graph! worker graph)
            (checkout/materialize! worker (:oid graph) {:ref "refs/heads/main" :force? true})
            (is (empty? (query/git-packs @conn)))
            (workspace/publish! conn worker)
            (finally (d/release worker))))
        (workspace/remove! conn "worker")
        (is (= 1 (count (query/git-packs @conn))))
        (is (= "from Git" (String. ^bytes (repo/read conn "a.txt") "UTF-8")))
        (is (= :git (:geschichte.content/kind (content conn "a.txt"))))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest advancing-brings-git-history-even-without-new-file-contents
  (let [cfg (config)]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn)
        (workspace/fork! conn "reader")
        (let [reader (d/connect (assoc cfg :branch (workspace/branch-key "reader")))
              graph (commit-files {})]
          (try
            (store/persist-graph! conn graph)
            (checkout/materialize! conn (:oid graph) {:ref "refs/heads/main" :force? true})
            (workspace/advance! conn reader)
            (let [tip (:geschichte.commit/id (repo/head-commit reader))]
              (is (= (:oid graph) (:geschichte.commit/git-oid (repo/commit-by-id reader tip)))))
            (is (= :commit (:geschichte.git.object/type (store/read-object reader (:oid graph)))))
            (finally (d/release reader))))
        (finally (d/release conn) (d/delete-database cfg))))))
