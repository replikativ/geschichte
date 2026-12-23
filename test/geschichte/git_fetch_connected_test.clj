(ns geschichte.git-fetch-connected-test
  "What a fetch asks for, and what it accepts, against native repositories."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.git.client :as client]
            [geschichte.git.object :as object]
            [geschichte.git.pack :as pack]
            [geschichte.git.pkt-line :as pkt]
            [geschichte.git.ssh :as ssh]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo]
            [geschichte.schema :as schema])
  (:import [java.io ByteArrayInputStream]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- with-repository
  ([f] (with-repository schema/schema f))
  ([attributes f]
   (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
              :keep-history? true :commit-graph? true}]
     (d/create-database cfg)
     (let [conn (d/connect cfg)]
       (try
         (with-redefs [schema/schema attributes]
           (repo/init! conn {:branch "refs/heads/main"}))
         (f conn)
         (finally (d/release conn) (d/delete-database cfg)))))))

(defn- git [directory & args]
  (let [{:keys [exit out err]}
        (apply shell/sh "git" "-C" (str directory) "-c" "user.name=Grace"
               "-c" "user.email=grace@example.org" "-c" "commit.gpgsign=false" args)]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    (str/trim out)))

(defn- commit! [work path]
  (io/make-parents (io/file work path))
  (spit (io/file work path) path)
  (git work "add" ".")
  (git work "commit" "-q" "-m" path)
  (git work "rev-parse" "HEAD"))

(defn- with-work
  "Call `f` with a native repository of three commits."
  [f]
  (let [work (.toFile (Files/createTempDirectory "geschichte-fetch-" (make-array FileAttribute 0)))]
    (try
      (git work "init" "-q" "-b" "main")
      (run! #(commit! work %) ["a" "dir/b" "dir/c"])
      (f work)
      (finally (run! io/delete-file (reverse (file-seq work)))))))

(defn- fetch!
  "Fetch, and report how many times the server was asked."
  ([conn work] (fetch! conn work nil))
  ([conn work opts]
   (let [calls (atom 0)]
     (assoc (ssh/fetch! conn "origin"
                        (fn [service]
                          (swap! calls inc)
                          (ssh/local-argv {:path (str work) :service service}))
                        opts)
            :calls @calls))))

(defn- pack-count [conn]
  (count (d/datoms @conn :aevt :geschichte.git.pack/id)))

(deftest fetches-only-ask-for-what-is-missing
  (with-work
    (fn [work]
      (with-repository
        (fn [conn]
          (is (= 11 (:persisted (fetch! conn work))) "commits, trees, and blobs")
          (testing "nothing new needs no pack"
            (is (= {:objects 0 :persisted 0 :up-to-date? true :calls 1}
                   (select-keys (fetch! conn work) [:objects :persisted :up-to-date? :calls]))))
          (testing "a new branch at a known commit needs none either"
            (git work "branch" "other" "HEAD~1")
            (is (:up-to-date? (fetch! conn work)))
            (is (= (git work "rev-parse" "HEAD~1")
                   (get-in (store/refs conn) ["refs/remotes/origin/other" :geschichte.git.ref/oid]))))
          (testing "a new tag brings only itself"
            (git work "tag" "-a" "v1" "-m" "v1")
            (is (= 1 (:persisted (fetch! conn work)))))
          (testing "a new commit brings only its objects"
            (commit! work "dir/d")
            (is (= 4 (:persisted (fetch! conn work))))
            (is (= 3 (pack-count conn))))
          (testing "history rewritten on the server still builds on what is held"
            (git work "reset" "-q" "--hard" "HEAD~2")
            (git work "branch" "-D" "other")
            (git work "reflog" "expire" "--expire=now" "--all")
            (git work "gc" "-q" "--prune=now")
            (commit! work "dir/e")
            (is (= 4 (:persisted (fetch! conn work))))
            (is (empty? (:unchecked (store/ref-connections conn))))))))))

(deftest local-commits-do-not-hide-shared-history
  (with-work
    (fn [work]
      (with-repository
        (fn [conn]
          (ssh/clone! conn "origin" #(ssh/local-argv {:path (str work) :service %}) nil)
          (repo/write! conn "mine" (object/utf8 "mine"))
          (repo/stage-all! conn)
          (repo/commit! conn {:message "mine" :author "Ada <ada@example.org>"})
          (commit! work "theirs")
          (let [fetched (fetch! conn work)]
            (is (= 3 (:persisted fetched)))
            (is (= :merge-prepared
                   (:pull/status (client/apply-pull! conn "origin" fetched {:policy :merge}))))))))))

(defn- objects-of [work revision]
  (with-repository
    (fn [conn]
      (fetch! conn work)
      (into {} (map (fn [line]
                      (let [oid (subs line 0 40)
                            {:geschichte.git.object/keys [type] :keys [payload]}
                            (store/read-object conn oid)]
                        [oid {:type type :payload payload}])))
            (str/split-lines (git work "rev-list" "--objects" revision))))))

(defn- receive!
  "Fetch from a server that answers with exactly `objects`."
  [conn oid objects]
  (client/fetch-refs!
   conn "origin" [{:ref "refs/heads/main" :oid oid :attributes {}}] [] nil
   (fn [_ consume!]
     (consume! (ByteArrayInputStream.
                (pkt/encode [(object/utf8 "packfile\n")
                             (object/concat-bytes (byte-array [1]) (pack/encode objects))
                             :flush]))))))

(deftest incomplete-transfers-change-nothing
  (with-work
    (fn [work]
      (let [objects (objects-of work "main")
            head (git work "rev-parse" "main")]
        (doseq [revision ["main:dir/b" "main:dir" "main~1" "main^{tree}" "main~2:a"]
                attributes [schema/schema
                            (into [] (remove (set schema/ref-connection)) schema/schema)]
                :let [missing (git work "rev-parse" revision)]]
          (with-repository
            attributes
            (fn [conn]
              (let [failure (try (receive! conn head (dissoc objects missing)) nil
                                 (catch clojure.lang.ExceptionInfo error (ex-data error)))]
                (is (= {:type ::client/incomplete-fetch :oid missing}
                       (select-keys failure [:type :oid])) revision))
              (is (zero? (pack-count conn)))
              (is (empty? (store/refs conn)))
              (is (nil? (store/read-object conn head)))
              (testing "a complete answer is accepted afterwards"
                (is (= 11 (:persisted (receive! conn head objects))))
                (is (= #{head} (:connected (store/ref-connections conn))))))))))))

(deftest unchecked-refs-are-checked-before-they-count
  (with-work
    (fn [work]
      (let [objects (objects-of work "main")
            head (git work "rev-parse" "main")
            refs [{:ref "refs/heads/main" :oid head :attributes {}}]
            attributes (into [] (remove (set schema/ref-connection)) schema/schema)]
        (testing "complete history of an older version"
          (with-repository
            attributes
            (fn [conn]
              (store/import-pack! conn (pack/encode objects) {:remote "origin" :refs refs})
              (is (= {"refs/remotes/origin/main" head} (:unchecked (store/ref-connections conn))))
              (commit! work "new")
              (is (= 3 (:persisted (fetch! conn work))))
              (is (empty? (:unchecked (store/ref-connections conn)))))))
        (testing "incomplete history is fetched again in full"
          (with-repository
            attributes
            (fn [conn]
              (store/import-pack! conn (pack/encode (dissoc objects (git work "rev-parse" "main:a")))
                                  {:remote "origin" :refs refs})
              (is (= 14 (:persisted (fetch! conn work))))
              (is (= "a" (String. ^bytes (store/read-payload conn (git work "rev-parse" "main:a"))))))))
        (testing "refs recorded without objects"
          (with-repository
            (fn [conn]
              (store/record-refs! conn "origin" refs)
              (is (= 14 (:persisted (fetch! conn work)))))))
        (testing "a ref that moves without a check loses its trust"
          (with-repository
            (fn [conn]
              (fetch! conn work)
              (store/record-refs! conn "origin" refs)
              (is (= {"refs/remotes/origin/main" head} (:unchecked (store/ref-connections conn))))
              (is (:up-to-date? (fetch! conn work))))))))))

(deftest exact-ref-selects-before-fetch-and-tracking
  (with-work
    (fn [work]
      (git work "switch" "-qc" "main-draft")
      (let [draft (commit! work "draft")
            main (git work "rev-parse" "main")
            opts {:prefixes ["refs/heads/main"] :exact-ref "refs/heads/main"}]
        (with-repository
          (fn [conn]
            (let [result (fetch! conn work opts)]
              (is (= [main] (mapv :oid (:refs result))))
              (is (= [main] (mapv :geschichte.git.ref/oid (vals (store/refs conn)))))
              (with-open [objects (store/open conn)]
                (is (not (store/stored? objects draft))))
              (is (:up-to-date? (fetch! conn work opts))))
            (let [before @conn]
              (doseq [name [nil "refs/heads/mai" "refs/heads/missing"]]
                (is (thrown-with-msg? clojure.lang.ExceptionInfo #"exactly one"
                                      (fetch! conn work (assoc opts :exact-ref name)))))
              (is (= before @conn)))))))))
