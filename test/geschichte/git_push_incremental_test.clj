(ns geschichte.git-push-incremental-test
  "Pushes to native Git repositories through the stateful transport."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.git.client :as client]
            [geschichte.git.object :as object]
            [geschichte.git.pack :as pack]
            [geschichte.git.project :as project]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.ssh :as ssh]
            [geschichte.git.store :as store]
            [geschichte.merge :as merge]
            [geschichte.query :as query]
            [geschichte.repo :as repo])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]))

(defn- with-repository [f]
  (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
             :keep-history? true :commit-graph? true}]
    (d/create-database cfg)
    (let [conn (d/connect cfg)]
      (try
        (repo/init! conn {:branch "refs/heads/main"})
        (f conn)
        (finally (d/release conn) (d/delete-database cfg))))))

(defn- git [directory & args]
  (let [{:keys [exit out err]}
        (apply shell/sh "git" "-C" (str directory) "-c" "user.name=Grace"
               "-c" "user.email=grace@example.org" "-c" "commit.gpgsign=false" args)]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    (str/trim out)))

(defn- with-remote [f]
  (let [directory (.toFile (Files/createTempDirectory "geschichte-push-" (make-array FileAttribute 0)))
        remote (io/file directory "remote.git")]
    (try
      (git directory "init" "-q" "--bare" "-b" "main" (str remote))
      (git remote "config" "receive.fsckObjects" "true")
      (f remote)
      (finally (run! io/delete-file (reverse (file-seq directory)))))))

(defn- argv-fn [remote]
  #(ssh/local-argv {:path (str remote) :service %}))

(defn- commit!
  ([conn path] (commit! conn path path))
  ([conn path text]
   (repo/write! conn path (object/utf8 text))
   (repo/stage-all! conn)
   (:geschichte.commit/id
    (repo/commit! conn {:message text :author "Ada <ada@example.org>"}))))

(defn- push!
  ([conn remote id] (push! conn remote id nil))
  ([conn remote id opts]
   (ssh/push! conn id (argv-fn remote) (merge {:ref "refs/heads/main"} opts))))

(defn- refusal [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo error (:reason (ex-data error)))))

(defn- commit-elsewhere!
  "A commit pushed to `remote` by a native client."
  [remote path]
  (let [work (io/file (.getParentFile (io/file remote)) (str "work-" path))]
    (git (.getParentFile work) "clone" "-q" (str remote) (str work))
    (spit (io/file work path) path)
    (git work "add" ".")
    (git work "commit" "-q" "-m" path)
    (git work "push" "-q")
    (git work "rev-parse" "HEAD")))

(deftest pushes-send-only-what-the-remote-lacks
  (with-remote
    (fn [remote]
      (with-repository
        (fn [conn]
          (dotimes [index 5] (commit! conn (str "dir/file-" index)))
          (let [text (str/join "\n" (range 5000))
                first-id (commit! conn "large" text)
                full (push! conn remote first-id)
                second-id (commit! conn "dir/small")
                reads (atom 0)
                read-by-id @#'geschichte.content/read-by-id
                update (with-redefs [geschichte.content/read-by-id
                                     (fn [& args]
                                       (when (= 2 (count args)) (swap! reads inc))
                                       (apply read-by-id args))]
                         (push! conn remote second-id))]
            (is (= {:refs {"refs/heads/main" {:status :ok}} :other [] :unpack "ok"} (:report full)))
            (is (= (+ 6 6 6 5) (:objects full)) "commits, root trees, blobs, dir trees")
            (is (= 4 (:objects update)) "commit, two trees, one blob")
            (is (= 1 @reads) "only the new file is read")
            (is (< (:pack-bytes update) 1000))
            (is (= (:oid update) (git remote "rev-parse" "main")))
            (is (= "7" (git remote "rev-list" "--count" "main")))
            (is (= text (git remote "show" "main:large")))
            (git remote "fsck" "--strict")
            (testing "pushing again sends nothing"
              (let [again (push! conn remote second-id)]
                (is (:up-to-date? again))
                (is (= (:oid update) (:oid again)))
                (is (nil? (:report again)))))
            (testing "the full projection agrees"
              (is (= (:oid update) (:oid (project/project conn second-id))))
              (is (= (:oid update) (:geschichte.commit/git-oid (query/commit @conn second-id)))))
            (testing "a new branch reuses what other branches have"
              (is (zero? (:objects (push! conn remote first-id {:ref "refs/heads/other"})))))))))))

(deftest pushes-do-not-discard-remote-commits
  (with-remote
    (fn [remote]
      (with-repository
        (fn [conn]
          (push! conn remote (commit! conn "base"))
          (let [theirs (commit-elsewhere! remote "theirs")
                ours (commit! conn "ours")]
            (is (= :unknown-remote-commit (refusal #(push! conn remote ours))))
            (is (= theirs (git remote "rev-parse" "main")))
            (let [fetched (ssh/fetch! conn "origin" (argv-fn remote))]
              (is (= :diverged (refusal #(push! conn remote ours))))
              (is (= theirs (git remote "rev-parse" "main")))
              (testing "a merge makes it a fast-forward"
                (is (= :merge-prepared
                       (:pull/status (client/apply-pull! conn "origin" fetched {:policy :merge}))))
                (let [merged (:geschichte.commit/id
                              (repo/commit! conn {:message "merge" :author "Ada <ada@example.org>"}))]
                  (is (= 5 (:objects (push! conn remote merged)))
                      "two commits with their trees, one blob")
                  (is (= "ours" (git remote "log" "-1" "--format=%s" "main^1")))
                  (is (= theirs (git remote "rev-parse" "main^2")))
                  (git remote "fsck" "--strict")))
              (testing "force overrides it"
                (is (= "ok" (get-in (push! conn remote ours {:force? true}) [:report :unpack])))
                (is (= "ours" (git remote "log" "-1" "--format=%s" "main")))))))))))

(deftest missing-objects-match-native-git
  ;; A history with merges, a tag, a reverted file and equal commit dates.
  (with-remote
    (fn [remote]
      (let [work (io/file (.getParentFile (io/file remote)) "work")
            change! (fn [path text]
                      (io/make-parents (io/file work path))
                      (spit (io/file work path) text)
                      (git work "add" ".")
                      (git work "commit" "-q" "--date=1000000000 +0000" "-m" (str path text)))]
        (git (.getParentFile work) "init" "-q" "-b" "main" (str work))
        (change! "a/x" "1") (change! "a/y" "1") (change! "b/z" "1")
        (git work "switch" "-q" "-c" "side" "HEAD~1")
        (change! "c/s" "1") (change! "a/x" "2")
        (git work "switch" "-q" "main")
        (change! "a/y" "2")
        (git work "merge" "-q" "--no-edit" "side")
        (git work "tag" "-a" "v1" "-m" "v1")
        (change! "a/x" "1")
        (with-repository
          (fn [conn]
            (ssh/fetch! conn "origin" (argv-fn (io/file work ".git")))
            (store/with-store
              conn
              (fn [object-store]
                (let [oid #(git work "rev-parse" %)
                      listed (fn [& args]
                               (set (map #(subs % 0 40)
                                         (remove str/blank?
                                                 (str/split-lines (apply git work "rev-list" "--objects" args))))))]
                  (doseq [[want & haves] [["main"] ["v1"] ["main" "main~1"] ["main" "main~1^1"]
                                          ["main" "side"] ["main" "main~1^1" "side"] ["side" "main~2"]
                                          ["v1" "side~1"] ["main" "main"] ["side" "main"]]]
                    (let [{:keys [oids known?]} (reachable/missing object-store [(oid want)] (map oid haves))
                          needed (apply listed want (map #(str "^" %) haves))
                          held (if (seq haves) (apply listed haves) #{})]
                      (is (= (count oids) (count (set oids))))
                      (is (every? (set oids) (remove held needed)) [want haves])
                      (is (every? (listed want) oids) [want haves])
                      (is (empty? (filter known? oids)))
                      (is (every? held (filter known? (listed "--all"))) [want haves])))
                  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"incomplete"
                                        (reachable/missing object-store [(apply str (repeat 40 "1"))] [])))
                  (is (reachable/ancestor? object-store (oid "side") (oid "main")))
                  (is (not (reachable/ancestor? object-store (oid "main") (oid "side")))))))))))))

(deftest later-packs-cannot-make-an-object-unreadable
  (with-repository
    (fn [conn]
      (let [[a b] (map object/utf8 ["aaaa" "bbbb"])
            [a-oid b-oid] (map #(object/object-id :blob %) [a b])
            thin (fn [base ^bytes payload]
                   (let [delta (object/concat-bytes (byte-array [4 4 4]) payload)
                         body (object/concat-bytes (pack/header 1) (pack/entry-header :ref-delta 7)
                                                   (object/hex->bytes base) (pack/deflate delta))]
                     (object/concat-bytes body (.digest (MessageDigest/getInstance "SHA-1") body))))]
        (store/import-pack! conn (pack/encode {a-oid {:type :blob :payload a}
                                               b-oid {:type :blob :payload b}}))
        (store/import-pack! conn (thin b-oid a))
        (store/import-pack! conn (thin a-oid b))
        (is (= ["aaaa" "bbbb"]
               (map #(String. ^bytes (store/read-payload conn %)) [a-oid b-oid])))
        (store/with-store
          conn
          #(is (apply < (map :db/id (:packs (#'store/known-manifest %))))
               "the first copy is read first"))))))
