(ns geschichte.fs-test
  (:refer-clojure :exclude [read])
  (:require [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.fs :as fs]
            [geschichte.query :as query]
            [geschichte.repo :as repo]))

(defn- connection []
  (let [cfg {:store {:backend :memory :id (random-uuid)}
             :schema-flexibility :write
             :keep-history? true}]
    (d/create-database cfg)
    (d/connect cfg)))

(deftest virtual-filesystem-operations
  (let [conn (connection)]
    (repo/init! conn)
    (testing "empty and implicit directories"
      (is (= "src" (fs/mkdir! conn "/src")))
      (is (= :dir (:type (fs/stat conn "src"))))
      (fs/mkdir! conn "src/demo")
      (fs/write! conn "src/demo/core.clj" (.getBytes "(ns demo.core)\n" "UTF-8"))
      (is (= #{["src" :dir]}
             (set (map (juxt :name :type) (fs/list-dir conn "/")))))
      (is (= #{["demo" :dir]}
             (set (map (juxt :name :type) (fs/list-dir conn "src")))))
      (is (= "(ns demo.core)\n"
             (String. ^bytes (fs/read conn "/src/demo/core.clj") "UTF-8"))))
    (testing "rename retains content identity"
      (let [before (:content (fs/stat conn "src/demo/core.clj"))]
        (fs/rename! conn "src/demo" "src/lib")
        (is (nil? (fs/stat conn "src/demo/core.clj")))
        (is (= before (:content (fs/stat conn "src/lib/core.clj"))))))
    (testing "non-empty directories are protected"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"not empty"
                            (fs/delete! conn "src/lib")))
      (is (true? (fs/delete! conn "src/lib/core.clj")))
      (is (true? (fs/delete! conn "src/lib")))
      (is (= [] (fs/list-dir conn "src"))))))

(deftest paths-are-clamped
  (let [conn (connection)]
    (repo/init! conn)
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"escapes"
                          (fs/write! conn "../secret" (byte-array 0))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"does not exist"
                          (fs/mkdir! conn "missing/child")))))

(deftest inferred-parents-and-file-collisions
  (let [conn (connection)]
    (try
      (repo/init! conn)
      (fs/write! conn "derived/deep/file" (.getBytes "value" "UTF-8"))
      (is (= :dir (:type (fs/stat conn "derived"))))
      (is (empty? (d/q '[:find ?p :where [_ :geschichte.work-dir/path ?p]] @conn)))
      (fs/delete! conn "derived/deep/file")
      (is (nil? (fs/stat conn "derived")))
      (fs/write! conn "derived" (.getBytes "file now" "UTF-8"))
      (let [before @conn]
        (is (thrown? Exception (fs/write! conn "derived/child" (byte-array 0))))
        (is (thrown? Exception (fs/mkdir! conn (str "bad" (char 0) "dir"))))
        (is (thrown? Exception (fs/rename! conn "derived" (str "bad" (char 0) "file"))))
        (is (= before @conn)))
      (fs/mkdir! conn "authored")
      (fs/write! conn "authored/file" (byte-array 0))
      (fs/delete! conn "authored/file")
      (is (= :dir (:type (fs/stat conn "authored"))))
      (fs/write! conn "parent/seed" (byte-array 0))
      (fs/mkdir! conn "parent/kept")
      (fs/delete! conn "parent/seed")
      (is (= :dir (:type (fs/stat conn "parent"))))
      (is (= ["kept"] (mapv :name (fs/list-dir conn "parent"))))
      (fs/delete! conn "parent/kept")
      (is (nil? (fs/stat conn "parent")))
      (finally (let [cfg (:config @conn)] (d/release conn) (d/delete-database cfg))))))

(defn- slow-stat
  "What `stat` means, read off the whole worktree."
  [conn path]
  (if-let [entry (get (repo/worktree conn) path)]
    (assoc entry :path path :type :file)
    (when (contains? (fs/directories conn) path)
      {:path path :type :dir :size 0})))

(deftest listings-agree-with-the-whole-worktree
  (doseq [attribute-refs? [false true]]
    (let [cfg {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
               :keep-history? true :attribute-refs? attribute-refs?}
          _ (d/create-database cfg)
          conn (d/connect cfg)]
      (try
        (repo/init! conn)
        ;; Neighbours of `a/` in path order must not count as its children.
        (doseq [path ["a/b/c.md" "a/b/d/e.md" "a/z.md" "a-b/x" "a0" "ab/c" "top.md"]]
          (fs/write! conn path (.getBytes ^String path "UTF-8")))
        (fs/mkdir! conn "empty")
        (fs/mkdir! conn "a/kept")
        (let [paths (conj (into (fs/directories conn) (repo/files conn)) "a/b/c" "missing" "a/")]
          (doseq [path paths :let [path (fs/normalize path)]]
            (is (= (slow-stat conn path) (fs/stat conn path)) path)))
        (is (= ["b" "kept" "z.md"] (mapv :name (fs/list-dir conn "a"))))
        (is (= ["a" "a-b" "ab" "empty" "a0" "top.md"] (mapv :name (fs/list-dir conn "/"))))
        (is (= [] (fs/list-dir conn "empty")))
        (doseq [path (fs/directories conn) entry (fs/list-dir conn path)]
          (is (= (slow-stat conn (:path entry)) (dissoc entry :name)) (:path entry)))
        (is (= (disj (into (fs/directories conn) (repo/files conn)) "")
               (letfn [(descend [path] (mapcat #(cons (:path %) (when (= :dir (:type %)) (descend (:path %))))
                                               (fs/list-dir conn path)))]
                 (into (sorted-set) (descend "")))) "nothing is missing or listed twice")
        (doseq [path ["top.md" "missing"]]
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Not a Geschichte directory" (fs/list-dir conn path))))
        (finally (d/release conn) (d/delete-database cfg))))))

(deftest a-listing-reads-the-worktree-once
  (let [conn (connection) reads (atom 0) worktree query/worktree]
    (repo/init! conn)
    (doseq [i (range 30)] (fs/write! conn (str "d" (mod i 3) "/f" i) (byte-array 1)))
    (with-redefs [query/worktree (fn [& args] (when-not (next args) (swap! reads inc)) (apply worktree args))]
      (is (= 10 (count (fs/list-dir conn "d1"))))
      (is (= 1 @reads))
      (fs/stat conn "d1/f1")
      (fs/stat conn "d1")
      (is (= 1 @reads) "one path needs no worktree"))))
