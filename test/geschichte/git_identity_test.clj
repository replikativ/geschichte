(ns geschichte.git-identity-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.git.budget :as budget]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.identity :as identity]
            [geschichte.git.object :as object]
            [geschichte.git.project :as project]
            [geschichte.git.push :as push]
            [geschichte.git.receive-pack :as receive]
            [geschichte.git.revision :as revision]
            [geschichte.git.store :as store]
            [geschichte.query :as query]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema]
            [geschichte.workspace :as workspace]))

(def ^:private new-attributes (set (map :db/ident schema/commit-identity)))

(defn- fixture
  "Call `f` with a repository. `:old?` leaves out the attributes that existing
  repositories lack."
  [{:keys [old?]} f]
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
             :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (with-redefs [schema/schema (if old?
                                      (into [] (remove (comp new-attributes :db/ident))
                                            schema/schema)
                                      schema/schema)]
          (repo/init! conn {:branch "refs/heads/main"}))
        (f conn)
        (finally (d/release conn) (d/delete-database cfg))))))

(defn- commit! [conn path opts]
  (repo/write! conn path (object/utf8 path))
  (repo/stage-all! conn)
  (:geschichte.commit/id
   (repo/commit! conn (merge {:message path :author "Ada <ada@example.org>"
                              :time (java.util.Date. 1000000)} opts))))

(defn- merge!
  "Merge a branch whose commit is OLDER than the main commit, so entity order
  and Git's parent order disagree."
  ([conn] (merge! conn "Ada <ada@example.org>"))
  ([conn author]
   (commit! conn "base" {:author author})
   (repo/create-ref! conn "refs/heads/feature")
   (repo/checkout! conn "refs/heads/feature")
   (let [feature (commit! conn "feature" {:author author})]
     (repo/checkout! conn "refs/heads/main")
     (let [main (commit! conn "main" {:author author})
           tree (merge (repo/tree-at conn feature) (repo/tree-at conn main))]
       (repo/prepare-merge! conn {:ours main :theirs feature :tree tree
                                  :conflicts [] :clean? true})
       {:feature feature :main main
        :merge (:geschichte.commit/id
                (repo/commit! conn {:message "merge" :author author
                                    :time (java.util.Date. 2000000)}))}))))

(defn- exported [conn id]
  (let [{:keys [oid objects commits]} (project/project conn id)]
    (assoc (object/parse-commit (get-in objects [oid :payload]))
           :oid oid :commits commits)))

(defn- pushed-oid [conn id]
  (:new (push/prepare conn id {:ref "refs/heads/main"
                               :expected-remote-oid receive/zero-oid
                               :operation (budget/create (push/recommended-policy 30000))})))

(defn- parent-ids [commit]
  (mapv :geschichte.commit/id (:geschichte.commit/parents commit)))

(defn- forget-identity!
  "Rewrite a commit as an older version recorded it."
  [conn id]
  (let [{:geschichte.commit/keys [committer first-parent]} (query/commit @conn id)
        entity [:geschichte.commit/id id]]
    (d/transact conn (cond-> [[:db/retract entity :geschichte.commit/committer committer]]
                       first-parent
                       (conj [:db/retract entity :geschichte.commit/first-parent
                              [:geschichte.commit/id (:geschichte.commit/id first-parent)]])))))

(deftest merges-export-the-checked-out-commit-as-first-parent
  (fixture
   {}
   (fn [conn]
     (let [{:keys [feature main merge]} (merge! conn)
           {:keys [parents oid commits]} (exported conn merge)]
       (is (= [(commits main) (commits feature)] parents))
       (is (= oid (pushed-oid conn merge)) "both exporters produce one identity")
       (testing "readers see the same order"
         (is (= [main feature] (parent-ids (query/commit @conn merge))))
         (is (= [main feature] (parent-ids (first (repo/log conn)))))
         (is (= main (:geschichte.commit/id (revision/resolve conn "HEAD^1"))))
         (is (= feature (:geschichte.commit/id (revision/resolve conn "HEAD^2")))))
       (testing "amending keeps it"
         (let [amended (:geschichte.commit/id
                        (repo/commit! conn {:message "again" :amend? true}))]
           (is (= [main feature] (parent-ids (query/commit @conn amended))))))))))

(deftest author-and-committer-addresses-survive-export
  (fixture
   {}
   (fn [conn]
     (let [id (commit! conn "a" {:committer "Grace <grace@example.org>"})
           {:keys [author committer oid]} (exported conn id)]
       (is (= "Ada <ada@example.org> 1000 +0000" author))
       (is (= "Grace <grace@example.org> 1000 +0000" committer))
       (is (= oid (pushed-oid conn id))))
     (let [id (commit! conn "b" {})]
       (is (= "Ada <ada@example.org> 1000 +0000" (:committer (exported conn id))))))))

(deftest identities-without-an-address-get-a-placeholder
  (is (= "Ada <ada@geschichte.invalid>" (identity/person "Ada")))
  (is (= "unknown <unknown@geschichte.invalid>" (identity/person nil)))
  (is (= "Ada <>" (identity/person "Ada <>")))
  (is (not (str/includes? (identity/person "Ada\ncommitter x <y>") "\n")))
  (is (not (identity/well-formed? "Ada <ada@example.org> <again@example.org>"))))

(deftest commits-from-older-versions-keep-their-exported-form
  ;; These OIDs were produced by the version before committers were recorded.
  (doseq [[author projected pushed]
          [["Ada" "5f3fee753043d2c5528b078c4a9611af63c5f4e7"
            "5f3fee753043d2c5528b078c4a9611af63c5f4e7"]
           ["Ada <ada@example.org>" "d54ce4f65edbf7e41e22540e3618385ae236d3df"
            :invalid-commit]]]
    (fixture
     {}
     (fn [conn]
       (let [{:keys [feature main merge]} (merge! conn author)]
         (run! #(forget-identity! conn %)
               (map :geschichte.commit/id (query/commits @conn)))
         (is (= #{feature main} (set (parent-ids (query/commit @conn merge)))))
         (is (= projected (:oid (exported conn merge))))
         (is (= pushed
                (try (pushed-oid conn merge)
                     (catch clojure.lang.ExceptionInfo error
                       (:reason (ex-data error)))))))))))

(deftest imported-merges-keep-git-parent-order
  (fixture
   {}
   (fn [source]
     (let [{:keys [merge]} (merge! source)
           {:keys [oid commits] :as graph} (project/project source merge)
           subject (fn [conn revision]
                     (:geschichte.commit/message (revision/resolve conn revision)))]
       (is (= 4 (count commits)))
       (doseq [old? [false true]]
         (fixture
          {:old? old?}
          (fn [target]
            (store/persist-graph! target graph)
            (checkout/materialize! target oid)
            (is (= "main" (subject target "HEAD~1")))
            (is (= "feature" (subject target "HEAD^2"))))))))))

(deftest older-repositories-gain-the-attributes-with-their-next-commit
  (doseq [commit-with [(fn [conn] (commit! conn "a" {}))
                       (fn [conn]
                         (repo/write! conn "a" (object/utf8 "a"))
                         (repo/stage-all! conn)
                         (let [plan (repo/prepare-commit conn {:message "a" :author "Ada <ada@example.org>"})]
                           (d/transact conn [[:db.fn/call repo/prepared-commit-tx plan]])
                           (get-in plan [:commit :geschichte.commit/id])))]]
    (fixture
     {:old? true}
     (fn [conn]
       (is (empty? (query/commits @conn)) "reads work before the upgrade")
       (is (not-any? (d/schema @conn) new-attributes))
       (let [id (commit-with conn)]
         (is (every? (d/schema @conn) new-attributes))
         (is (= "Ada <ada@example.org>"
                (:geschichte.commit/committer (query/commit @conn id)))))))))

(deftest workspaces-carry-commit-identity-into-older-repositories
  (doseq [guarded? [false true]]
    (fixture
     {:old? true}
     (fn [conn]
       (workspace/fork! conn "work")
       (let [work (d/connect (assoc (:config @conn) :branch :geschichte.workspace/work))]
         (try
           (let [{:keys [feature main merge]} (merge! work)]
             (is (not-any? (d/schema @conn) new-attributes))
             (workspace/publish! conn work
                                 (cond-> {:ref "refs/heads/main" :create? true}
                                   guarded? (assoc :expected-checkpoint (d/commit-id @conn))))
             (is (= [main feature] (parent-ids (query/commit @conn merge))))
             (is (= (:oid (exported work merge)) (:oid (exported conn merge)))))
           (finally (d/release work))))))))
