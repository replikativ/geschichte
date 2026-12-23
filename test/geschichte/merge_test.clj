(ns geschichte.merge-test
  (:require [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [geschichte.merge :as merge]
            [geschichte.query :as query]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema]))

(defn- utf8 [s] (.getBytes ^String s "UTF-8"))

(defn- pending-fixture []
  (let [cfg {:store {:backend :memory :id (random-uuid)}
             :schema-flexibility :write :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn)
        (repo/write! conn "base.txt" (utf8 "base"))
        (repo/stage-all! conn)
        (let [base (:geschichte.commit/id (repo/commit! conn {:message "base"}))]
          (repo/branch! conn "base")
          (repo/branch! conn "feature")
          (repo/write! conn "main.txt" (utf8 "main"))
          (repo/stage-all! conn)
          (let [main (:geschichte.commit/id (repo/commit! conn {:message "main"}))]
            (repo/checkout! conn "feature")
            (repo/write! conn "feature.txt" (utf8 "feature"))
            (repo/stage-all! conn)
            (let [feature (:geschichte.commit/id (repo/commit! conn {:message "feature"}))]
              (repo/checkout! conn "main")
              (merge/prepare! conn main feature)
              {:cfg cfg :conn conn :base base :main main :feature feature})))
        (catch Exception error (d/release conn) (d/delete-database cfg) (throw error))))))

(defn- pending? [conn]
  (some? (:geschichte.repo/merge-parent (query/repository @conn))))

(deftest reset-cancels-or-preserves-merge-intent-like-native-git
  (doseq [mode [:soft :mixed :hard]]
    (let [{:keys [cfg conn main]} (pending-fixture)]
      (try
        (is (pending? conn))
        (let [before @conn work (repo/worktree conn)]
          (if (= :soft mode)
            (let [failure (try (repo/reset! conn main {:mode mode}) nil (catch Exception error error))]
              (is (= :geschichte.repo/pending-merge-soft-reset (:type (ex-data failure))))
              (is (= before @conn)))
            (do
              (repo/reset! conn main {:mode mode})
              (is (not (pending? conn)))
              (is (= (repo/tree-at conn main) (repo/tree conn :index)))
              (is (= (if (= :mixed mode) work (repo/tree-at conn main)) (repo/worktree conn)))
              (repo/write! conn "after.txt" (utf8 "after"))
              (repo/stage-all! conn)
              (let [commit (repo/commit! conn {:message "ordinary after reset"})]
                (is (= #{main} (set (map second (:geschichte.commit/parents commit)))))))))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest successful-checkout-clears-pending-merge
  (doseq [branch ["base" "main"]]
    (let [{:keys [cfg conn base main]} (pending-fixture)]
      (try
        (repo/checkout! conn branch {:force? true})
        (is (not (pending? conn)))
        (repo/write! conn "after.txt" (utf8 "after"))
        (repo/stage-all! conn)
        (let [commit (repo/commit! conn {:message "ordinary after checkout"})]
          (is (= #{(if (= branch "base") base main)}
                 (set (map second (:geschichte.commit/parents commit))))))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest failed-reset-and-checkout-preserve-the-pending-merge
  (let [{:keys [cfg conn]} (pending-fixture)]
    (try
      (let [before @conn]
        (doseq [operation [#(repo/checkout! conn "missing" {:force? true})
                           #(repo/checkout! conn "base")
                           #(repo/reset! conn (random-uuid) {:mode :hard})]]
          (is (thrown? Exception (operation)))
          (is (= before @conn))
          (is (pending? conn))))
      (finally (d/release conn) (d/delete-database cfg)))))

(deftest a-merge-does-not-bring-back-what-was-reverted
  (let [cfg {:store {:backend :memory :id (random-uuid)}
             :schema-flexibility :write :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)
          commit! (fn [path content]
                    (repo/write! conn path (utf8 content))
                    (repo/stage-all! conn)
                    (:geschichte.commit/id (repo/commit! conn {:message path})))]
      (try
        (repo/init! conn)
        (commit! "setting" "off")
        (repo/branch! conn "side")
        (let [base (commit! "setting" "on")]
          (repo/branch! conn "feature")
          (repo/checkout! conn "side")
          (let [side (commit! "side" "1")]
            (repo/checkout! conn "feature")
            (let [before (last (mapv #(commit! "feature" (str %)) (range 5)))]
              (merge/prepare! conn before side)
              (let [feature (:geschichte.commit/id (repo/commit! conn {:message "merge side"}))]
                (repo/checkout! conn "main")
                (let [main (commit! "setting" "off")
                      plan (merge/plan conn main feature)]
                  (is (= base (merge/merge-base conn main feature) (:base plan)))
                  (is (= (get (repo/tree-at conn main) "setting")
                         (get (:tree plan) "setting"))))))))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest merge-base-clean-merge-and-conflict-plan
  (let [cfg {:store {:backend :memory :id (random-uuid)}
             :schema-flexibility :write :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn)
        (repo/write! conn "a" (utf8 "base a\n"))
        (repo/write! conn "b" (utf8 "base b\n"))
        (repo/stage-all! conn)
        (let [base (:geschichte.commit/id
                    (repo/commit! conn {:message "base"}))]
          (repo/branch! conn "feature")
          (repo/checkout! conn "feature")
          (repo/write! conn "a" (utf8 "feature a\n"))
          (repo/stage-all! conn)
          (let [feature (:geschichte.commit/id
                         (repo/commit! conn {:message "feature"}))]
            (repo/checkout! conn "main")
            (repo/write! conn "b" (utf8 "main b\n"))
            (repo/stage-all! conn)
            (let [main (:geschichte.commit/id
                        (repo/commit! conn {:message "main"}))
                  clean (merge/plan conn main feature)]
              (is (= base (merge/merge-base conn main feature)))
              (is (:clean? clean))
              (is (= #{"a" "b"} (set (keys (:tree clean)))))

              (merge/prepare! conn main feature)
              (let [before @conn
                    failure (try (repo/commit! conn {:message "Cannot amend during merge" :amend? true})
                                 nil (catch Exception error error))]
                (is (= :geschichte.repo/amend-during-merge (:type (ex-data failure))))
                (is (= before @conn)))
              (let [merged (repo/commit! conn {:message "merge feature"})
                    parents (:geschichte.commit/parents
                             (repo/commit-by-id conn
                                                (:geschichte.commit/id merged)))]
                (is (= #{main feature}
                       (set (map :geschichte.commit/id parents))))
                (let [amended (repo/commit! conn {:message "merge amended" :amend? true})]
                  (is (= #{main feature}
                         (set (map :geschichte.commit/id
                                   (:geschichte.commit/parents
                                    (repo/commit-by-id conn (:geschichte.commit/id amended)))))))))

              (repo/checkout! conn "feature")
              (repo/write! conn "b" (utf8 "feature b conflict\n"))
              (repo/stage-all! conn)
              (let [feature-2 (:geschichte.commit/id
                               (repo/commit! conn {:message "feature conflict"}))
                    conflict (merge/plan conn main feature-2)]
                (is (not (:clean? conflict)))
                (is (= #{"b"} (set (keys (:conflicts conflict)))))))))
        (finally
          (d/release conn)
          (d/delete-database cfg))))))

(defn- with-conflict
  "Call `f` with a connection on main and two commits that changed `f` and `g`
  alike, but `f` differently."
  [f]
  (let [cfg {:store {:backend :memory :id (random-uuid)}
             :schema-flexibility :write :keep-history? true :commit-graph? true}
        _ (d/create-database cfg)
        conn (d/connect cfg)
        commit! (fn [files message]
                  (doseq [[path text] files] (repo/write! conn path (utf8 text)))
                  (repo/stage-all! conn)
                  (:geschichte.commit/id (repo/commit! conn {:message message})))]
    (try
      ;; A repository from before conflicts were stored.
      (with-redefs [schema/schema (vec (remove (set schema/pending-merge) schema/schema))]
        (repo/init! conn))
      (commit! {"f" "old\n" "g" "g\n"} "base")
      (repo/branch! conn "feature")
      (let [ours (commit! {"f" "ours\n"} "ours")]
        (repo/checkout! conn "feature")
        (let [theirs (commit! {"f" "theirs\n" "g" "G\n"} "theirs")]
          (repo/checkout! conn "main")
          (f {:conn conn :ours ours :theirs theirs})))
      (finally (d/release conn) (d/delete-database cfg)))))

(defn- text [conn path] (some-> (repo/read conn path) (String. "UTF-8")))

(deftest conflicts-are-refused-unless-asked-for
  (with-conflict
    (fn [{:keys [conn ours theirs]}]
      (is (= {} (repo/unmerged conn)) "also without the attributes")
      (is (nil? (repo/pending-merge conn)))
      (let [before @conn
            plan (merge/prepare! conn ours theirs)]
        (is (not (:clean? plan)))
        (is (not (:prepared? plan)))
        (is (thrown? Exception (repo/prepare-merge! conn plan)))
        (is (= before @conn))))))

(deftest open-conflicts-are-settled-by-staging
  (with-conflict
    (fn [{:keys [conn ours theirs]}]
      (let [plan (merge/prepare! conn ours theirs {:keep-conflicts? true :message "Both"
                                                   :labels {:theirs "feature"}})]
        (is (= [{:path "f" :conflict :content}]
               (mapv #(select-keys % [:path :conflict]) (:open plan)))))
      (is (= "<<<<<<< HEAD\nours\n=======\ntheirs\n>>>>>>> feature\n" (text conn "f")))
      (let [{:keys [parent message unmerged]} (repo/pending-merge conn)]
        (is (= [theirs "Both" ["f"]] [parent message (keys unmerged)]))
        (is (= :both-modified (get-in unmerged ["f" :kind])))
        (is (= ["old\n" "ours\n" "theirs\n"]
               (mapv #(String. ^bytes (repo/read-entry conn (get-in unmerged ["f" %])) "UTF-8")
                     [:base :ours :theirs]))))
      (is (= [{:path "f" :unmerged :both-modified} {:path "g" :index :modified}]
             (repo/status-entries conn)))
      (is (= {:staged ["g"] :unstaged ["f"] :unmerged ["f"] :untracked [] :clean? false}
             (select-keys (repo/status conn) [:staged :unstaged :unmerged :untracked :clean?])))
      (let [before @conn
            refused (fn [f] (try (f) nil (catch Exception error (:type (ex-data error)))))]
        (is (= ::repo/unmerged-files (refused #(repo/commit! conn {:message "early"}))))
        (is (= ::repo/unmerged-files (refused #(repo/checkout! conn "feature"))))
        (is (= ::repo/unmerged-files (refused #(repo/restore-paths! conn ["f"]))))
        (is (= ::repo/pending-merge (refused #(merge/prepare! conn ours theirs
                                                              {:keep-conflicts? true}))))
        (is (= before @conn)))
      (repo/checkout-side! conn ["f"] :theirs)
      (is (= "theirs\n" (text conn "f")))
      (is (seq (repo/unmerged conn)) "a choice is not yet a decision")
      (repo/stage! conn ["f"])
      (is (= {} (repo/unmerged conn)))
      (let [commit (repo/commit! conn {})]
        (is (= "Both" (:geschichte.commit/message commit)))
        (is (= #{ours theirs} (set (map second (:geschichte.commit/parents commit)))))
        (is (nil? (repo/pending-merge conn)))
        (is (:clean? (repo/status conn)))
        (is (empty? (d/q '[:find ?e :where [?e :geschichte.stage/content]
                           (not [?e :geschichte.stage/path])] @conn))
            "the stored sides are gone")))))

(deftest everything-that-leaves-a-merge-forgets-its-conflicts
  (doseq [leave! [#(repo/abort-merge! (:conn %))
                  #(repo/reset! (:conn %) (:ours %) {:mode :hard})
                  #(repo/checkout! (:conn %) "main" {:force? true})]]
    (with-conflict
      (fn [{:keys [conn ours theirs] :as fixture}]
        (merge/prepare! conn ours theirs {:keep-conflicts? true})
        (leave! fixture)
        (is (nil? (repo/pending-merge conn)))
        (is (= {} (repo/unmerged conn)))
        (is (:clean? (repo/status conn)))
        (is (= ["ours\n" "g\n"] [(text conn "f") (text conn "g")]))
        (is (:prepared? (merge/prepare! conn ours theirs {:keep-conflicts? true}))
            "and it can start again")))))
