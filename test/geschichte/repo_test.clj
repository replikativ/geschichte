(ns geschichte.repo-test
  (:refer-clojure :exclude [read remove])
  (:require [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.repo :as repo]
            [geschichte.content :as content]
            [geschichte.fs :as fs]
            [geschichte.workspace :as workspace]))

(defn- ->bytes [s] (.getBytes ^String s "UTF-8"))
(defn- text [bs] (when bs (String. ^bytes bs "UTF-8")))

(defn- fixture
  ([] (fixture {}))
  ([options]
   (let [cfg (merge {:store {:backend :memory :id (random-uuid)}
                     :schema-flexibility :write
                     :keep-history? true
                     :commit-graph? true} options)]
     (d/create-database cfg)
     {:cfg cfg :conn (d/connect cfg)})))

(defn- cleanup [{:keys [cfg conn]}]
  (d/release conn)
  (d/delete-database cfg))

(deftest path-range-guards-support-both-attribute-storage-modes
  (doseq [attribute-refs? [false true]]
    (let [{:keys [conn] :as f} (fixture {:attribute-refs? attribute-refs?})]
      (try
        (repo/init! conn)
        ;; index-range's inclusive upper bound is only a neighboring name.
        (repo/write! conn "a0" (->bytes "neighbor"))
        (repo/write! conn "a" (->bytes "file"))
        (is (= "file" (text (repo/read conn "a"))))
        (let [before @conn]
          (is (= :geschichte.tree/path-conflict
                 (try (repo/write! conn "a/child" (byte-array 0)) nil
                      (catch Exception error (:type (ex-data error))))))
          (is (= before @conn)))
        (repo/remove! conn "a")
        (repo/write! conn "a/child" (->bytes "nested"))
        (let [before @conn]
          (is (= :geschichte.tree/path-conflict
                 (try (repo/write! conn "a" (byte-array 0)) nil
                      (catch Exception error (:type (ex-data error))))))
          (is (= before @conn)))
        ;; Leave only a nested explicit directory: there is no exact parent
        ;; directory record, so the directory-prefix range must detect it.
        (fs/write! conn "branch/seed" (byte-array 0))
        (fs/mkdir! conn "branch/kept")
        (fs/delete! conn "branch/seed")
        (is (= :dir (:type (fs/stat conn "branch"))))
        (let [before @conn]
          (is (= :geschichte.tree/path-conflict
                 (try (repo/write! conn "branch" (byte-array 0)) nil
                      (catch Exception error (:type (ex-data error))))))
          (is (= before @conn)))
        (fs/mkdir! conn "directory0")
        (repo/write! conn "directory" (->bytes "neighbor of explicit directory"))
        (is (= "neighbor of explicit directory" (text (repo/read conn "directory"))))
        (finally (cleanup f))))))

(deftest amend-preserves-root-and-linear-topology
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "a.txt" (->bytes "one\n"))
      (repo/stage-all! conn)
      (let [root (:geschichte.commit/id (repo/commit! conn {:message "root"}))
            amended-root (:geschichte.commit/id (repo/commit! conn {:message "root amended" :amend? true}))]
        (is (empty? (:geschichte.commit/parents (repo/commit-by-id conn amended-root))))
        (is (= "one\n" (text (repo/read-at conn root "a.txt"))))
        (repo/write! conn "a.txt" (->bytes "two\n"))
        (repo/stage-all! conn)
        (let [second (:geschichte.commit/id (repo/commit! conn {:message "second"}))
              amended (:geschichte.commit/id (repo/commit! conn {:message "second amended" :amend? true}))]
          (is (= #{amended-root}
                 (set (map :geschichte.commit/id (:geschichte.commit/parents (repo/commit-by-id conn amended))))))
          (is (= [amended amended-root] (mapv :geschichte.commit/id (repo/log conn))))
          (is (= "two\n" (text (repo/read-at conn second "a.txt"))))
          (is (= "two\n" (text (repo/read-at conn amended "a.txt"))))))
      (finally (cleanup f)))))

(deftest init-write-stage-commit-status
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn {:name "demo"})
      (is (= "refs/heads/main" (repo/current-ref conn)))
      (is (= {:branch "refs/heads/main" :head nil :staged [] :unstaged []
              :untracked [] :clean? true}
             (repo/status conn)))

      (repo/write! conn "src/a.txt" (->bytes "one\n"))
      (is (= ["src/a.txt"] (:untracked (repo/status conn))))
      (is (= [{:path "src/a.txt" :worktree :untracked}]
             (repo/status-entries conn)))
      (repo/stage! conn ["src/a.txt"])
      (is (= ["src/a.txt"] (:staged (repo/status conn))))
      (is (= :added (:kind (first (repo/changes conn :head :index)))))
      (is (= "one\n"
             (text (repo/read-entry
                    conn (:after (first (repo/changes conn :head :index)))))))
      (let [c1 (repo/commit! conn {:message "initial" :author "Ada"})]
        (is (= (:geschichte.commit/id c1) (:head (repo/status conn))))
        (is (:clean? (repo/status conn)))
        (is (= "one\n" (text (repo/read-at conn
                                           (:geschichte.commit/id c1)
                                           "src/a.txt"))))
        (is (= ["initial"] (mapv :geschichte.commit/message (repo/log conn)))))

      (repo/write! conn "src/a.txt" (->bytes "two\n"))
      (is (= ["src/a.txt"] (:unstaged (repo/status conn))))
      (is (= [{:path "src/a.txt" :worktree :modified}]
             (repo/status-entries conn)))
      (repo/stage-all! conn)
      (is (= ["src/a.txt"] (:staged (repo/status conn))))
      (repo/commit! conn {:message "second" :author "Ada"})
      (is (= ["second" "initial"]
             (mapv :geschichte.commit/message (repo/log conn))))
      (finally (cleanup f)))))

(deftest prepared-commit-publishes-with-an-application-receipt
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (d/transact conn [{:db/ident :test/publication :db/valueType :db.type/uuid
                         :db/cardinality :db.cardinality/one :db/unique :db.unique/identity}
                        {:db/ident :test/commit :db/valueType :db.type/uuid
                         :db/cardinality :db.cardinality/one}])
      (repo/write! conn "wiki/brief.md" (->bytes "# Brief"))
      (repo/stage! conn ["wiki/brief.md"])
      (repo/write! conn "private-draft.txt" (->bytes "Unstaged work"))
      (let [before (d/commit-id @conn)
            plan (repo/prepare-commit conn {:message "Publish brief" :author "Ada"})
            operation (random-uuid)
            commit-id (get-in plan [:commit :geschichte.commit/id])
            publish (fn [db plan operation]
                      ;; Dedup first: a lost acknowledgement can be recovered
                      ;; even when the DB has moved since publication.
                      (if (d/entity db [:test/publication operation])
                        []
                        (conj (repo/prepared-commit-tx db plan)
                              {:test/publication operation :test/commit commit-id})))]
        (is (= before (d/commit-id @conn)) "Preparation is read-only")
        (is (false? (:noop? plan)))
        (d/transact conn [[:db.fn/call publish plan operation]])
        (is (= commit-id (:geschichte.commit/id (repo/head-commit conn))))
        (is (= commit-id (:test/commit (d/entity @conn [:test/publication operation]))))
        (is (= "# Brief" (text (repo/read-at conn commit-id "wiki/brief.md"))))
        (is (= "Unstaged work" (text (repo/read conn "private-draft.txt"))))
        (is (nil? (repo/read-at conn commit-id "private-draft.txt")))
        (repo/set-config! conn "later" "change")
        (d/transact conn [[:db.fn/call publish plan operation]])
        (is (= commit-id (:geschichte.commit/id (repo/head-commit conn)))))
      (finally (cleanup f)))))

(deftest prepared-commit-refuses-any-intervening-transaction
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "a.md" (->bytes "one"))
      (repo/stage-all! conn)
      (let [plan (repo/prepare-commit conn {:message "One"})]
        (repo/set-config! conn "unrelated" "still invalidates")
        (is (thrown? Exception
                     (d/transact conn [[:db.fn/call repo/prepared-commit-tx plan]])))
        (is (nil? (repo/head-commit conn))))
      (finally (cleanup f)))))

(deftest prepared-publication-refuses-provisional-transactions-sharing-a-checkpoint
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "a.md" (->bytes "one"))
      (repo/stage-all! conn)
      (let [plan (repo/prepare-commit conn {:message "One"})
            provisional (:db-after (d/with @conn [{:geschichte.config/key "unrelated"
                                                   :geschichte.config/value "changed"}]))]
        (is (= (:checkpoint plan) (d/commit-id provisional))
            "Batched input can retain the persisted checkpoint metadata")
        (is (< (:max-tx plan) (:max-tx provisional)))
        (is (thrown? Exception (repo/prepared-commit-tx provisional plan)))
        (is (seq (repo/prepared-commit-tx @conn plan))))
      (finally (cleanup f)))))

(deftest prepared-changes-do-not-depend-on-the-commit-id-a-transaction-sees
  ;; Datahike's writer may apply a transaction to the result of the one before,
  ;; which has all its data but not the id of its commit yet.
  (let [{:keys [conn] :as f} (fixture)
        chained #(assoc-in % [:meta :datahike/commit-id] (random-uuid))]
    (try
      (repo/init! conn)
      (repo/write! conn "a.md" (->bytes "one"))
      (repo/stage-all! conn)
      (let [plan (repo/prepare-commit conn {:message "One"})]
        (is (= (repo/prepared-commit-tx @conn plan) (repo/prepared-commit-tx (chained @conn) plan))))
      (let [basis (#'workspace/advance-basis @conn)
            {:keys [checkpoint max-tx]} basis
            later (:db-after (d/with @conn [{:geschichte.config/key "a" :geschichte.config/value "b"}]))]
        (is (= [] (#'workspace/guarded-advance-tx (chained @conn) basis [])))
        (is (= [] (#'workspace/guarded-publication-tx (chained @conn) checkpoint max-tx [])))
        (testing "and changes that came in between are still seen, whatever that id is"
          (is (= checkpoint (d/commit-id later)))
          (is (thrown? Exception (#'workspace/guarded-advance-tx later basis [])))
          (is (thrown? Exception (#'workspace/guarded-publication-tx later checkpoint max-tx [])))))
      (finally (cleanup f)))))

(deftest prepared-publication-is-bound-to-its-physical-workspace
  (let [{:keys [conn cfg] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "a.md" (->bytes "one"))
      (repo/stage-all! conn)
      (let [plan (repo/prepare-commit conn {:message "One"})]
        (workspace/fork! conn "other")
        (let [other (d/connect (assoc cfg :branch :geschichte.workspace/other))]
          (try
            (is (= (d/commit-id @conn) (d/commit-id @other)))
            (is (thrown? Exception (repo/prepared-commit-tx @other plan)))
            (is (seq (repo/prepared-commit-tx @conn plan)))
            (finally (d/release other)))))
      (finally (cleanup f)))))

(deftest prepared-publication-with-existing-head-and-merge-refusal
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "a.md" (->bytes "one"))
      (repo/stage-all! conn)
      (let [base (repo/commit! conn {:message "Base"})
            noop (repo/prepare-commit conn {:message "Unchanged"})]
        (is (:noop? noop))
        (is (= [] (repo/prepared-commit-tx @conn noop)))
        (repo/write! conn "a.md" (->bytes "two"))
        (repo/stage-all! conn)
        (let [plan (repo/prepare-commit conn {:message "Second"})]
          (is (= [[:geschichte.commit/id (:geschichte.commit/id base)]]
                 (get-in plan [:commit :geschichte.commit/parents])))
          (d/transact conn [[:db.fn/call repo/prepared-commit-tx plan]])
          (is (= "two" (text (repo/read-at conn (get-in plan [:commit :geschichte.commit/id]) "a.md")))))
        (d/transact conn [[:db/add [:geschichte.repo/id (:geschichte.repo/id
                                                         (d/q '[:find (pull ?r [*]) . :where [?r :geschichte.repo/id]] @conn))]
                           :geschichte.repo/merge-parent [:geschichte.commit/id (:geschichte.commit/id base)]]])
        (is (thrown? Exception (repo/prepare-commit conn {:message "Not a merge"}))))
      (finally (cleanup f)))))

(deftest prepared-noop-validates-without-creating-a-logical-commit
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (let [plan (repo/prepare-commit conn {:message "No changes"})]
        (is (:noop? plan))
        (is (nil? (:commit plan)))
        (is (= [] (repo/prepared-commit-tx @conn plan)))
        (repo/set-config! conn "unrelated" "change")
        (is (thrown? Exception (repo/prepared-commit-tx @conn plan))))
      (is (nil? (repo/head-commit conn)))
      (is (thrown? Exception (repo/prepare-commit conn {:message "Amend" :amend? true})))
      (finally (cleanup f)))))

(defn- states [conn]
  {:head (into {} (repo/tree conn :head)) :index (into {} (repo/index-tree conn))
   :work (into {} (repo/worktree conn))})

(defn- failure [f] (try (f) nil (catch Exception error (:type (ex-data error)))))

(defn- transactions
  "How many transactions `db` had. Datahike 0.9 counts them, and its transaction
  ids leave gaps."
  [db]
  (or (:tx-count db) (:max-tx db)))

(deftest files-are-committed-in-one-step
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (let [one (repo/commit-files! conn {"a.md" (->bytes "one") "/docs/b.md" (->bytes "b")}
                                    {:message "One" :author "Ada" :basis nil})]
        (is (= "refs/heads/main" (:geschichte.ref/name one)))
        (is (:clean? (repo/status conn)))
        (is (= ["a.md" "docs/b.md"] (keys (repo/tree conn :head))))
        (testing "only the named files change, in two transactions"
          (repo/write! conn "draft.txt" (->bytes "local"))
          (d/transact conn [{:geschichte.work/path "a.md" :geschichte.work/mode 33261}])
          (repo/stage! conn ["a.md"])
          (repo/write! conn "docs/b.md" (->bytes "local edit"))
          (let [before (transactions @conn)
                two (repo/commit-files! conn {"a.md" (->bytes "two") "c.md" (->bytes "two") "gone.md" nil}
                                        {:message "Two" :basis (:geschichte.commit/id one)})]
            (is (= 2 (- (transactions @conn) before)))
            (is (= [[:geschichte.commit/id (:geschichte.commit/id one)]] (:geschichte.commit/parents two)))
            (is (= "two" (text (repo/read-at conn (:geschichte.commit/id two) "a.md"))
                   (text (repo/read-at conn (:geschichte.commit/id two) "c.md"))))
            (is (= "b" (text (repo/read-at conn (:geschichte.commit/id two) "docs/b.md"))))
            (is (= 33261 (get-in (repo/tree conn :head) ["a.md" :mode])) "The mode stays")
            (is (= {:staged [] :unstaged ["docs/b.md"] :untracked ["draft.txt"]}
                   (select-keys (repo/status conn) [:staged :unstaged :untracked])))))
        (testing "nothing to commit"
          (let [before (transactions @conn)]
            (is (nil? (repo/commit-files! conn {"a.md" (->bytes "two") "gone.md" nil} {:message "Same"})))
            (is (= before (transactions @conn)))))
        (testing "a file becomes a directory"
          (repo/commit-files! conn {"a.md" nil "a.md/x" (->bytes "x")} {:message "Three"})
          (is (= ["a.md/x" "c.md" "docs/b.md"] (keys (repo/tree conn :head))))
          (is (nil? (repo/read conn "a.md"))))
        (testing "refusals write nothing"
          (let [before @conn]
            (is (= ::repo/stale-basis (failure #(repo/commit-files! conn {"a" (->bytes "x")} {:message "m" :basis nil}))))
            (is (= :geschichte.tree/path-conflict
                   (failure #(repo/commit-files! conn {"c.md/y" (->bytes "x")} {:message "m"}))))
            (is (= ::repo/invalid-preparation (failure #(repo/commit-files! conn {"a" (->bytes "x")} {:message " "}))))
            (is (thrown? Exception (repo/commit-files! conn {"n" (->bytes "x") "/n" nil} {:message "m"})))
            (is (= before @conn)))
          (repo/stage! conn ["draft.txt"])
          (is (= ::repo/staged-changes (failure #(repo/commit-files! conn {"c.md" (->bytes "x")} {:message "m"}))))
          (is (repo/commit-files! conn {"c.md" (->bytes "x") "draft.txt" (->bytes "x")} {:message "m"}))))
      (finally (cleanup f)))))

(deftest planning-files-does-not-stage
  (let [{:keys [conn cfg] :as f} (fixture)]
    (try
      (repo/init! conn)
      (let [opts {:message "From a snapshot"}
            before @conn
            input (->bytes "original")
            {:keys [index stage!]} (repo/plan-files conn {"a" input} opts)]
        (aset-byte input 0 (byte 0))
        (is (identical? before @conn))
        (is (empty? (workspace/list conn)))
        (is (nil? (repo/read conn "a")))
        (workspace/fork! conn "other")
        (let [other (d/connect (assoc cfg :branch :geschichte.workspace/other))]
          (try
            (is (= ::repo/stale-preparation (failure #(stage! other))))
            (is (nil? (repo/read other "a")))
            (finally (d/release other))))
        (let [plan (stage! conn)]
          (is (= index (repo/index-tree conn)))
          (is (= "original" (text (repo/read conn "a"))))
          (is (nil? (repo/head-commit conn)))
          (d/transact conn [[:db.fn/call repo/prepared-commit-tx plan]])
          (is (= "original" (text (repo/read-at conn (get-in plan [:commit :geschichte.commit/id]) "a")))))
        (let [same (repo/plan-files conn {"a" (->bytes "original")} opts)
              delete (repo/plan-files conn {"a" nil} opts)]
          (is (:noop? ((:stage! same) conn)))
          (is (empty? (:index delete)))
          (repo/set-config! conn "x" "y")
          (is (= ::repo/stale-preparation (failure #((:stage! same) conn))))
          (is (= ::repo/stale-preparation (failure #((:stage! delete) conn))))
          (is (= "original" (text (repo/read conn "a"))))))
      (finally (cleanup f)))))

(deftest an-interrupted-commit-of-files-leaves-nothing-behind
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (let [opts {:message "m" :discard-changes? true}]
        ;; Also before the first commit.
        (repo/prepare-files conn {"lost" (->bytes "1")} opts)
        (repo/commit-files! conn {"a" (->bytes "a") "b" (->bytes "b")} opts)
        (is (= ["a" "b"] (keys (repo/tree conn :head))))
        (repo/prepare-files conn {"a" (->bytes "2") "b" nil "new" (->bytes "2")} opts)
        (repo/write! conn "untracked" (->bytes "3"))
        (let [before (transactions @conn)]
          (repo/commit-files! conn {"c" (->bytes "c")} opts)
          (is (= 2 (- (transactions @conn) before))))
        (is (:clean? (repo/status conn)))
        (is (= {"a" "a" "b" "b" "c" "c"}
               (into {} (map (fn [path] [path (text (repo/read conn path))])) (repo/files conn))))
        (testing "another transaction in between refuses the plan"
          (let [plan (repo/prepare-files conn {"a" (->bytes "4")} opts)]
            (repo/set-config! conn "x" "y")
            (is (thrown? Exception (d/transact conn [[:db.fn/call repo/prepared-commit-tx plan]]))))))
      (finally (cleanup f)))))

(deftest files-committed-in-one-step-are-as-if-staged-and-committed
  (let [one (fixture) steps (fixture) random (java.util.Random. 7)
        pick #(nth % (.nextInt random (count %)))]
    (try
      (doseq [{:keys [conn]} [one steps]] (repo/init! conn))
      (dotimes [n 60]
        (let [files (into {} (for [_ (range (inc (.nextInt random 4)))]
                               [(pick ["a" "b" "d/a" "d/b" "e"])
                                (when (pos? (.nextInt random 3)) (->bytes (str (.nextInt random 5))))]))
              commit (repo/commit-files! (:conn one) files {:message (str n)})
              conn (:conn steps)]
          (doseq [[path value] files] (if value (repo/write! conn path value) (repo/remove! conn path)))
          (repo/stage! conn (keys files))
          (when-not (:clean? (repo/status conn)) (repo/commit! conn {:message (str n)}))
          (is (= (states (:conn one)) (states conn)))
          (is (= (some? commit) (= (str n) (:geschichte.commit/message (first (repo/log conn))))))))
      (is (= (map :geschichte.commit/message (repo/log (:conn one)))
             (map :geschichte.commit/message (repo/log (:conn steps)))))
      (finally (cleanup one) (cleanup steps)))))

(deftest branches-checkout-and-deletion
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "a" (->bytes "base"))
      (repo/stage-all! conn)
      (repo/commit! conn {:message "base"})
      (repo/branch! conn "feature")

      (repo/checkout! conn "feature")
      (repo/write! conn "a" (->bytes "feature"))
      (repo/write! conn "b" (->bytes "new"))
      (repo/stage-all! conn)
      (repo/commit! conn {:message "feature"})
      (is (= "feature" (text (repo/read conn "a"))))

      (repo/checkout! conn "main")
      (is (= "base" (text (repo/read conn "a"))))
      (is (nil? (repo/read conn "b")))

      (repo/remove! conn "a")
      (repo/stage-all! conn)
      (is (= ["a"] (:staged (repo/status conn))))
      (repo/commit! conn {:message "delete a"})
      (is (:clean? (repo/status conn)))
      (is (nil? (repo/read conn "a")))
      (finally (cleanup f)))))

(deftest checkout-preserves-non-conflicting-untracked-files
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "tracked.txt" (->bytes "main"))
      (repo/stage-all! conn)
      (repo/commit! conn {:message "main"})
      (repo/branch! conn "feature")
      (repo/write! conn "build/output.log" (->bytes "untracked"))
      (repo/checkout! conn "feature")
      (is (= "untracked" (text (repo/read conn "build/output.log"))))
      (is (= "refs/heads/feature" (repo/current-ref conn)))
      (finally (cleanup f)))))

(deftest restaging-deleted-paths-is-idempotent-before-and-after-commit
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "removed.txt" (->bytes "original"))
      (repo/stage-all! conn)
      (repo/commit! conn {:message "base"})
      (repo/remove! conn "removed.txt")
      (repo/stage! conn ["removed.txt"])
      (is (= ["removed.txt"] (:staged (repo/status conn))))
      (repo/stage! conn ["removed.txt"])
      (repo/stage-all! conn)
      (is (= ["removed.txt"] (:staged (repo/status conn))))
      (is (= :deleted (:index (first (repo/status-entries conn)))))
      (repo/commit! conn {:message "delete"})
      (is (:clean? (repo/status conn)))
      ;; The index retains the deletion marker after commit. Neither named
      ;; staging nor the next `git add .` may retract [:content/id nil].
      (repo/stage! conn ["removed.txt" "never-existed.txt"])
      (repo/stage-all! conn)
      (is (:clean? (repo/status conn)))
      (is (nil? (repo/read conn "removed.txt")))
      (repo/write! conn "new.txt" (->bytes "new"))
      (repo/stage-all! conn)
      (is (= ["new.txt"] (:staged (repo/status conn))))
      (repo/commit! conn {:message "next"})
      (is (:clean? (repo/status conn)))
      (is (= #{"new.txt"} (set (keys (repo/tree conn :head)))))
      (repo/write! conn "removed.txt" (->bytes "restored"))
      (repo/stage-all! conn)
      (repo/commit! conn {:message "restore"})
      (is (= "restored" (text (repo/read conn "removed.txt"))))
      (is (:clean? (repo/status conn)))
      (finally (cleanup f)))))

(deftest restore-reset-and-delete-branch
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "tracked.txt" (->bytes "one"))
      (repo/stage-all! conn)
      (let [first-commit (repo/commit! conn {:message "one"})]
        (repo/write! conn "tracked.txt" (->bytes "work"))
        (repo/restore-paths! conn ["tracked.txt"])
        (is (= "one" (text (repo/read conn "tracked.txt"))))

        (repo/write! conn "tracked.txt" (->bytes "two"))
        (repo/stage-all! conn)
        (repo/restore-paths! conn ["tracked.txt"] {:staged? true
                                                   :worktree? false})
        (is (= [] (:staged (repo/status conn))))
        (is (= ["tracked.txt"] (:unstaged (repo/status conn))))
        (repo/stage-all! conn)
        (let [second-commit (repo/commit! conn {:message "two"})]
          (repo/branch! conn "discard")
          (repo/write! conn "untracked.log" (->bytes "keep"))
          (repo/reset! conn first-commit {:mode :soft})
          (is (= (:geschichte.commit/id first-commit)
                 (:head (repo/status conn))))
          (is (= ["tracked.txt"] (:staged (repo/status conn))))
          (repo/reset! conn second-commit {:mode :hard})
          (is (= "two" (text (repo/read conn "tracked.txt"))))
          (is (= "keep" (text (repo/read conn "untracked.log"))))
          (is (= [] (:staged (repo/status conn))))
          (is (= [] (:unstaged (repo/status conn))))
          (is (= ["untracked.log"] (:untracked (repo/status conn))))
          (repo/delete-branch! conn "discard")
          (is (not (contains? (repo/refs conn) "refs/heads/discard")))))
      (finally (cleanup f)))))

(deftest datahike-workspace-branch-is-separate
  (let [{:keys [conn cfg] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/fork-workspace! conn :agent-one)
      (is (contains? (d/branches conn) :agent-one))
      (is (= #{"refs/heads/main"} (set (keys (repo/refs conn)))))
      (let [fork (d/connect (assoc cfg :branch :agent-one))]
        (try
          (is (= "refs/heads/main" (repo/current-ref fork)))
          (repo/branch! fork "logical")
          (is (contains? (set (keys (repo/refs fork))) "refs/heads/logical"))
          (is (not (contains? (set (keys (repo/refs conn))) "refs/heads/logical")))
          (finally (d/release fork))))
      (finally (cleanup f)))))

(deftest writes-preserve-file-tree-structure
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "a0" (->bytes "adjacent range boundary"))
      (repo/write! conn "a" (->bytes "parent file"))
      (let [before @conn]
        (is (thrown? Exception (repo/write! conn "a/child" (byte-array 0))))
        (is (= before @conn)))
      (repo/remove! conn "a")
      (repo/write! conn "a/child" (byte-array 0))
      (let [before @conn]
        (is (thrown? Exception (repo/write! conn "a" (byte-array 0))))
        (is (= before @conn)))
      (fs/mkdir! conn "explicit")
      (let [before @conn]
        (is (thrown? Exception (repo/write! conn "explicit" (byte-array 0))))
        (is (thrown? Exception (repo/write! conn "." (byte-array 0))))
        (is (= before @conn)))
      (finally (cleanup f)))))

(deftest implicit-directory-file-transitions-remain-representable
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (fs/write! conn "a/b" (->bytes "child"))
      (repo/stage-all! conn)
      (repo/commit! conn {:message "directory"})
      (repo/branch! conn "directory")
      (fs/delete! conn "a/b")
      (fs/write! conn "a" (->bytes "file"))
      (repo/stage-all! conn)
      (repo/commit! conn {:message "file"})
      (repo/checkout! conn "directory")
      (is (= ["a/b"] (repo/files conn)))
      (repo/checkout! conn "main")
      (is (= ["a"] (repo/files conn)))
      (is (= "file" (text (repo/read conn "a"))))
      (finally (cleanup f)))))

(deftest concurrent-parent-write-invalidates-child-publication
  (let [{:keys [conn] :as f} (fixture)
        original content/transact-content!
        injected? (atom false)
        after-parent (atom nil)]
    (try
      (repo/init! conn)
      (let [failure (with-redefs [content/transact-content!
                                  (fn [c value base callback opts]
                                    (when (compare-and-set! injected? false true)
                                      (repo/write! conn "parent" (->bytes "winner"))
                                      (reset! after-parent @conn))
                                    (original c value base callback opts))]
                      (try (repo/write! conn "parent/child" (->bytes "loser")) nil
                           (catch Exception error error)))]
        (is (= :geschichte.tree/path-conflict (:type (ex-data failure))))
        (is (= @after-parent @conn))
        (is (= ["parent"] (repo/files conn))))
      (finally (cleanup f)))))

(deftest bulk-restoration-refuses-prefix-collisions-before-mutation
  (let [{:keys [conn] :as f} (fixture)]
    (try
      (repo/init! conn)
      (repo/write! conn "parent" (->bytes "tracked"))
      (repo/stage-all! conn)
      (let [parent-commit (repo/commit! conn {:message "parent"})]
        (repo/branch! conn "parent")
        (repo/remove! conn "parent")
        (repo/stage-all! conn)
        (repo/commit! conn {:message "remove"})
        (repo/write! conn "parent/child" (->bytes "untracked"))
        (let [before @conn]
          (doseq [operation [#(repo/restore-paths! conn ["parent"] {:source (:geschichte.commit/id parent-commit)})
                             #(repo/reset! conn parent-commit {:mode :hard})
                             #(repo/checkout! conn "parent" {:force? true})
                             #(repo/materialize-bytes! conn {"a" {:bytes (byte-array 0)}
                                                             "a/b" {:bytes (byte-array 0)}} {:force? true})]]
            (is (thrown? Exception (operation)))
            (is (= before @conn)))))
      (finally (cleanup f)))))
