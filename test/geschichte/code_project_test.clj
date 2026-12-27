(ns geschichte.code-project-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.bytes :as bytes]
            [geschichte.cli :as cli]
            [geschichte.code.checks :as checks]
            [geschichte.code.project :as project]
            [geschichte.repo :as repo]))

(defn- directory []
  (.getCanonicalFile (.toFile (java.nio.file.Files/createTempDirectory
                               "geschichte-code-project-" (make-array java.nio.file.attribute.FileAttribute 0)))))

(defn- git [root & args]
  (let [{:keys [exit out err]} (apply shell/sh "git" "-c" "user.name=A" "-c" "user.email=a@example.org" (concat args [:dir (str root)]))]
    (when-not (zero? exit) (throw (ex-info err {:args args})))
    (str/trim out)))

(defn- ges [root & args]
  (let [{:keys [exit stderr stdout] :as result} (cli/run (into ["-C" (str root) "-c" "user.name=A" "-c" "user.email=a@example.org"] args))]
    (when-not (zero? exit) (throw (ex-info stderr result)))
    stdout))

(def ^:private clock (atom (- (System/currentTimeMillis) (* 24 60 60 1000))))

(defn- write!
  "Files as if written yesterday, each a second after the one before: Git and the
  index tell by their times that they changed."
  [root files]
  (doseq [[path text] files :let [file (io/file root path)]]
    (if text
      (do (io/make-parents file)
          (spit file text)
          (.setLastModified file (swap! clock + 1000)))
      (io/delete-file file))))

(def ^:private files
  {".gitignore" "target/\n"
   "src/a.clj" "(ns a)\n(defn f [x] x)\n(defn g [x] (f x))\n(defn- lone [x] x)"
   "src/b.clj" "(ns b (:require [a :as other]))\n(defn h [x] (other/g x))"
   "test/b_test.clj" "(ns b-test (:require [clojure.test :refer [deftest is]] [a] [b]))\n(deftest h-test (is (b/h 1)))\n(deftest g-test (is (a/g 1)))"
   "target/built.clj" "(ns built (:require [a]))\n(def x (a/f 1))"})

(def ^:private where (juxt :path :line :name))
(def ^:private what (juxt :change :path :name))

(def ^:private kinds
  [["Git" #(git % "init" "-q" "-b" "main") #(do (git %1 "add" "-A") (git %1 "commit" "-qm" %2))]
   ["Geschichte" #(ges % "init") #(do (ges %1 "add" "-A") (ges %1 "commit" "-m" %2))]])

(deftest answers-are-about-the-files-as-they-are
  (doseq [[kind init! commit!] kinds
          :let [root (directory)]]
    (testing kind
      (init! root)
      (write! root files)
      (with-open [project (project/open (io/file root "src"))]
        (testing "before the first commit"
          (is (= [["src/a.clj" 3 "g"]] (map where (project/uses project "a/f"))) "not what is ignored")
          (is (= #{:added} (set (map :change (project/changed project)))))
          (is (= [] (project/history project "a/f"))))
        (commit! root "One")
        (is (= [] (project/changed project)))
        (testing "an edit"
          (write! root {"src/a.clj" "(ns a)\n\n(defn f [x] (inc x))\n(defn g [x] (f x))"
                        "src/c.clj" "(ns c (:require [a]))\n(def y (a/f 2))"})
          (is (= [["src/a.clj" 4 "g"] ["src/c.clj" 2 "y"]] (map where (project/uses project "a/f"))))
          (is (= "(defn f [x] (inc x))" (:text (first (project/definitions project "a/f")))))
          (is (= [[:removed "src/a.clj" "lone"] [:edited "src/a.clj" "f"] [:added "src/c.clj" "c"] [:added "src/c.clj" "y"]]
                 (map what (project/changed project))))
          (is (= #{"src/c.clj"} (set (map :path (project/changed project "HEAD" {:wanted? #{"src/c.clj"}})))))
          (is (= [[0 "f"] [0 "y"] [1 "g"] [2 "h"] [2 "g-test"] [3 "h-test"]]
                 (map (juxt :distance :name) (project/affected project))))
          (is (= ["g-test" "h-test"] (map :name (project/affected project "HEAD" {:tests? true})))))
        (testing "only what changed is read again"
          (let [read (atom [])
                watched (update project :read (fn [f] (fn [path] (swap! read conj path) (f path))))]
            (project/refresh! watched)
            (is (= [] @read))
            (write! root {"src/b.clj" "(ns b (:require [c :as other]))\n(defn h [x] (other/g x))"})
            (project/refresh! watched)
            (is (= #{"src/b.clj"} (set @read)))))
        (testing "what names mean can change while the text does not"
          (is (= [[:edited "b"] [:retargeted "h"]]
                 (map (juxt :change :name) (project/changed project "HEAD" {:wanted? #{"src/b.clj"}}))))
          (is (= ["h-test"] (filter #{"h-test"} (map :name (project/affected project "HEAD" {:tests? true :wanted? #{"src/b.clj"}}))))))
        (testing "a file that is gone"
          (write! root {"src/c.clj" nil})
          (is (= [["src/a.clj" 4 "g"]] (map where (project/uses project "a/f")))))
        (commit! root "Two")
        (is (= [] (project/changed project)))
        (is (= [[:removed "src/a.clj" "lone"] [:edited "src/a.clj" "f"] [:edited "src/b.clj" "b"] [:retargeted "src/b.clj" "h"]]
               (map what (project/changed project "HEAD~1"))
               (map what (project/changed project "HEAD~1.."))))
        (is (= ["One" "Two"] (map (comp str/trim :message) (project/history project "a/f"))))
        (is (= [] (project/unused project)))
        (is (thrown-with-msg? Exception #"unknown revision 'nope'" (project/changed project "nope")))))))

(deftest beside-git
  (let [root (directory)
        code (fn [& args] (cli/run (into ["-C" (str root) "code"] args)))]
    (git root "init" "-q" "-b" "main")
    (write! root files)
    (git root "add" "-A")
    (git root "commit" "-qm" "One")
    (git root "tag" "v1")
    (git root "switch" "-qc" "topic")
    (write! root {"src/a.clj" "(ns a)\n(defn f [x] (dec x))\n(defn g [x] (f x))\n(defn- lone [x] x)"})
    (git root "commit" "-qam" "Two")
    (git root "switch" "-q" "main")
    (write! root {"src/d.clj" "(ns d)"})
    (git root "add" "-A")
    (git root "commit" "-qm" "Three")
    (git root "switch" "-q" "topic")
    (write! root {"src/b.clj" "(ns b (:require [a :as other]))\n(defn h [x] (other/g (other/f x)))"})
    (testing "on the command line"
      (is (= {:exit 0 :stderr "" :stdout "src/a.clj:3: (defn g [x] (f x))\nsrc/b.clj:2: (defn h [x] (other/g (other/f x)))\n"}
             (code "uses" "a/f")))
      (is (= "M src/b.clj:2: b/h\n" (:stdout (code "changed"))))
      (is (= "M src/a.clj:2: a/f\nM src/b.clj:2: b/h\nD src/d.clj: d\n" (:stdout (code "changed" "main"))))
      (is (= "M src/a.clj:2: a/f\nM src/b.clj:2: b/h\n"
             (:stdout (code "changed" "--merge-base" "main")) (:stdout (code "changed" "v1"))))
      (is (= "M src/a.clj:2: a/f\n" (:stdout (code "changed" "main...")) (:stdout (code "changed" "main...topic"))
             (:stdout (code "changed" "v1" "src/a.clj")) (:stdout (code "changed" "v1" "--" "./src/a.clj"))))
      (is (= "1 test/b_test.clj:2: (deftest h-test (is (b/h 1)))\n" (:stdout (code "affected" "--tests"))))
      (is (= 129 (:exit (code "affected" "--tests" "topic..main"))))
      (is (= "src/a.clj:4: (defn- lone [x] x)\n" (:stdout (code "unused"))))
      (is (= "src/a.clj:4: (defn- lone [x] x) ; never used\n" (:stdout (code "unused" "--since"))))
      (is (re-matches #"\w{10} \S+ src/a.clj: One\n\w{10} \S+ src/a.clj: Two\n" (:stdout (code "history" "a/f"))))
      (is (= "\"h\"\n" (:stdout (cli/run ["-C" (str root) "db" "query" "[:find ?name . :in $ % :where (uses \"worktree\" ?form \"a/g\") [?form :code.form/name ?name] [?form :code.form/kind :defn]]"]))))
      (is (= 128 (:exit (cli/run ["-C" (str root) "status"]))) "the rest needs a Geschichte repository"))
    (testing "Git sees nothing of it"
      (is (= "M src/b.clj" (git root "status" "--porcelain"))))
    (testing "a linked work tree has its own files"
      (let [linked (io/file (directory) "linked")]
        (git root "worktree" "add" "-q" "--detach" (str linked) "main")
        (is (= "src/a.clj:3: (defn g [x] (f x))\n" (:stdout (cli/run ["-C" (str linked) "code" "uses" "a/f"]))))))
    (testing "a shallow clone has the history that it has"
      (let [shallow (io/file (directory) "shallow")]
        (git root "clone" "-q" "--depth" "1" "--branch" "topic" (str "file://" root) (str shallow))
        (is (re-matches #"\w{10} \S+ src/a.clj: Two\n" (:stdout (cli/run ["-C" (str shallow) "code" "history" "a/f"]))))
        (git shallow "fetch" "-q" "--unshallow")
        (is (= 2 (count (str/split-lines (:stdout (cli/run ["-C" (str shallow) "code" "history" "a/f"]))))))))
    (testing "packed objects are found"
      (git root "gc" "-q")
      (is (= "M src/a.clj:2: a/f\nM src/b.clj:2: b/h\n" (:stdout (code "changed" "v1")))))
    (testing "the index can be deleted"
      (doseq [file (reverse (file-seq (io/file root ".git" "geschichte")))] (io/delete-file file))
      (is (= "M src/b.clj:2: b/h\n" (:stdout (code "changed")))))))

(deftest a-changed-method-affects-who-calls-the-multimethod
  (let [root (directory)
        area "(ns area)\n(defmulti area :shape)\n(defmethod area :square [x] (* (:a x) (:a x)))\n(defmethod area :line [_] 0)"]
    (git root "init" "-q")
    (write! root {"src/area.clj" area
                  "test/area_test.clj" "(ns area-test (:require [clojure.test :refer [deftest is]] [area]))\n(deftest area-test (is (area/area {:shape :line})))\n(deftest other-test (is true))"})
    (git root "add" "-A")
    (git root "commit" "-qm" "One")
    (with-open [project (project/open root)]
      (doseq [[text there] [[(str/replace area "[_] 0" "[_] 0.0") [[0 "area"]]]
                            [(str/replace area "(defmethod area :line [_] 0)" "") []]]]
        (write! root {"src/area.clj" text})
        ;; The other methods use the multimethod as well.
        (is (= (conj there [1 "area"] [1 "area-test"]) (map (juxt :distance :name) (project/affected project))))))))

(deftest an-index-of-a-later-version
  (let [root (directory)
        connect d/connect
        ;; What an older version says to the database that is there.
        older (fn [f] (let [known (atom #{})
                            create d/create-database]
                        (with-redefs [d/create-database (fn [config] (swap! known conj (get-in config [:store :id])) (create config))
                                      d/connect (fn [config]
                                                  (when-not (@known (get-in config [:store :id]))
                                                    (throw (ex-info "newer" {:type :db-was-written-with-newer-datahike-version})))
                                                  (connect config))]
                          (f))))
        names #(with-open [project (project/open root)] (mapv :name (project/uses project "a/f")))]
    (git root "init" "-q")
    (write! root files)
    (is (= ["g"] (names)))
    (is (= ["g"] (older names)) "is made anew")
    (with-open [project (project/open root)]
      (is (= :newer-index (try (older names) (catch clojure.lang.ExceptionInfo e (:kind (ex-data e))))) "but not while it is in use")
      (is (= ["g"] (mapv :name (project/uses project "a/f")))))
    (is (= ["g"] (older names)))))

(deftest a-connection-with-a-worktree
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write}
        _ (d/create-database config)
        conn (d/connect config)]
    (try
      (repo/init! conn)
      (doseq [[path text] (dissoc files "target/built.clj")] (repo/write! conn path (bytes/utf8 text)))
      (repo/stage-all! conn)
      (repo/commit! conn {:message "One" :author "Ada <ada@example.org>"})
      (with-open [project (project/of conn)]
        (is (= [] (project/changed project)))
        (repo/write! conn "src/a.clj" (bytes/utf8 "(ns a)\n(defn f [x] (dec x))\n(defn g [x] (f x))\n(defn- lone [x] x)"))
        (is (= [[:edited "src/a.clj" "f"]] (map what (project/changed project))))
        (is (= ["g-test" "h-test"] (map :name (project/affected project "HEAD" {:tests? true})))))
      (with-open [committed (project/of-commits conn)]
        (is (= "(defn f [x] x)" (:text (first (project/definitions committed "a/f"))))))
      (finally (d/release conn) (d/delete-database config)))))

(deftest files-from-anywhere
  (let [files (assoc (dissoc files "target/built.clj" ".gitignore")
                     "test/b_test.clj" "(ns b-test (:require [clojure.test :refer [deftest is]] [a] [b]))\n(deftest h-test (is (b/h 1)))")
        now (atom files) reads (atom [])
        ids #(update-vals % (comp str hash))
        read-in (fn [files] (fn [path] (swap! reads conj path) (some-> (files path) bytes/utf8)))]
    (with-open [project (project/of-files {:files #(ids @now) :read #((read-in @now) %)
                                           :revision {"HEAD" {:files (ids files) :read (read-in files)}}})]
      (is (= ["g"] (mapv :name (project/uses project "a/f"))))
      (is (= [] (project/changed project) (project/check project "HEAD")))
      (swap! now assoc "src/a.clj" "(ns a)\n(defn f [x] (dec x))\n(defn g [x] (f x))\n(defn- lone [x] x)\n(defn- other [] 1)")
      (reset! reads [])
      (is (= ["g"] (mapv :name (project/uses project "a/f"))))
      (is (= ["src/a.clj"] (distinct @reads)) "only what has another id")
      (is (= [[:edited "src/a.clj" "f"] [:added "src/a.clj" "other"]] (map what (project/changed project))))
      (is (= ["h-test"] (map :name (project/affected project "HEAD" {:tests? true}))))
      (is (= ["a/other"] (map :code (project/check project "HEAD"))))
      (is (= ["a/lone" "a/other"] (map :code (project/check project))))
      (is (= ["a/g"] (map :code (project/ask project :callers "a/f"))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown revision 'main'" (project/changed project "main")))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no merge base" (project/changed project "HEAD" {:merge-base? true})))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"no history" (project/history project "a/f"))))
    (with-open [project (project/of-files {:files #(ids @now) :read #((read-in @now) %)})]
      (is (= [1 2] [(count (project/ask project :callers "a/f")) (count (project/check project))]) "without anything to compare with"))))

(deftest questions-of-somebody-else
  (let [program (checks/program (checks/settings nil nil) [["a.clj" (str "(ns a)\n" (apply str (for [n (range 40)] (str "(defn f" n " [x] x)\n"))))]] nil)
        all-pairs '[:find ?a ?b :where [?x :name ?a] [?y :name ?b] [(not= ?a ?b)]]]
    (is (< 1000 (count (checks/q all-pairs program))))
    (binding [checks/*limits* {:most 1000}]
      (is (= :too-much (try (checks/q all-pairs program) (catch clojure.lang.ExceptionInfo e (:kind (ex-data e)))))
          "and not all memory of a server"))))

(deftest what-the-code-does
  (doseq [[kind init! commit!] kinds
          :let [root (directory)]]
    (testing kind
      (init! root)
      (write! root (assoc files "src/web.clj" "(ns web (:require [a]))\n(defn page [{:keys [params]}]\n  (slurp (a/g (:name params))))"))
      (commit! root "One")
      (with-open [project (project/open root)]
        (testing "questions"
          (is (= [["src/a.clj" 3 "a/g"] ["src/b.clj" 2 "b/h"] ["src/web.clj" 2 "web/page"]]
                 (map (juxt :path :line :code) (project/ask project :affected "a/f"))))
          (is (= ["a/g" "b/h" "web/page" "b-test/h-test" "b-test/g-test"] (map :code (project/ask project :affected "a/f" {:tests? true}))))
          (is (= [{:library "clojure.core/slurp" :code "web/page" :path "src/web.clj" :line 3}]
                 (project/ask project '[:find ?library ?code ?site :in $ % ?effect :where [?l :effect ?effect] [?site :names ?l] [?l :name ?library] [?site :in ?code]] ["io"])))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"nothing is called 'g', but a/g" (project/ask project :callers "g")))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"unknown question 'who'" (project/ask project :who "g")))
          (is (some #{["web/page" :line 2]} (project/facts project "src/web.clj"))))
        (testing "checks"
          (is (= [[:path-from-outside "src/web.clj" 3 "web/page"] [:unused-private "src/a.clj" 4 "a/lone"]]
                 (map (juxt :check :path :line :code) (project/check project))))
          (is (= [] (project/check project "HEAD")))
          (write! root {"src/b.clj" "(ns b (:require [a :as other]))\n\n(defn h [x] (other/g x))\n(defn- old [] 1)"})
          (let [found (project/check project "HEAD")]
            (is (= [[:unused-private "b/old"]] (map (juxt :check :code) found)) "only what is new")
            (is (= "A private definition that nothing uses." (get-in (meta found) [:checks :unused-private :about])))))
        (testing "checks of the project"
          (write! root {"lesart.edn" (pr-str {:without [:unused-private]
                                              :checks {:slurp {:about "Use the store." :query '[:find ?code ?site :in $ % :where [?l :name "clojure.core/slurp"] [?site :names ?l] [?site :in ?code]]
                                                               :reports "(ns a) (slurp \"a\")" :passes "(ns a) (println 1)"}}})})
          (is (= [[:path-from-outside 3] [:slurp 3]] (map (juxt :check :line) (project/check project))))
          (is (= [[:slurp 3]] (map (juxt :check :line) (filter (comp #{:slurp} :check) (project/check project)))))
          (is (= [] (project/check project "HEAD")) "are run on both versions")
          (is (contains? (project/checks project) :slurp)))
        (testing "what a change adds"
          (write! root {"lesart.edn" "" "src/c.clj" "(ns c)\n(defn- away [q] q)\n(defn store [{:keys [params]}] (away (:p params)) (slurp (:p params)))"})
          (commit! root "Two")
          (write! root {"src/c.clj" "(ns c (:require [clojure.java.io :as io]))\n(defn- away [q] (io/delete-file q))\n(defn store [{:keys [params]}] (away (:p params)) (slurp (:p params)))"})
          (is (= [:path-from-outside] (map :check (project/check project "HEAD"))) "also where the same text did harm before")
          (.delete (io/file root "src/c.clj"))
          (write! root {"src/c.cljc" "(ns c)\n\n(defn- away [q] q)\n(defn store [{:keys [params]}] (away (:p params)) (slurp (:p params)))"})
          (is (= [] (project/check project "HEAD")) "a file can move")
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"name the revision" (project/check project nil {:merge-base? true}))))
        (testing "what is not read"
          (write! root {"src/d.clj" "(ns d)\n(defn f [] (slurp 1))\n)"})
          (is (= [["src/d.clj" 3]] (map (juxt :path :line) (:unread (meta (project/check project)))) (map (juxt :path :line) (:unread (meta (project/ask project :callers "d/f"))))))
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"is no Clojure file" (project/facts project "lesart.edn")))
          (is (= [] (:unread (meta (project/check project "HEAD~1..HEAD")))) "in the versions that are compared")
          (commit! root "Three")
          (write! root {"src/d.clj" "(ns d)\n(defn f [] (slurp 1))\n"})
          (is (= [{:path "src/d.clj" :line 3 :before? true}] (map #(dissoc % :message) (:unread (meta (project/check project "HEAD"))))))
          (write! root {"src/d.clj" (str "(ns d)\n" (apply str (repeat 1100000 " ")))})
          (is (= [["src/d.clj" "Larger than 1 MB"]] (map (juxt :path :message) (:unread (meta (project/check project))))))
          (.delete (io/file root "src/d.clj")))
        (testing "that cannot be run"
          (doseq [[query message] {'[:find ?code :in $ % :where [?code :line _]] #"lesart.edn: the check :own reports its example of what it :passes"
                                   '[:find ?code :in $ % :where [?code :line 7]] #"lesart.edn: the check :own finds nothing in its example of what it :reports"
                                   ;; Whose code this is may be somebody else.
                                   '[:find ?code :in $ % :where [?code :line _] [(slurp "/etc/passwd") ?x]] #"lesart.edn: Unknown function 'slurp"
                                   '[:find ?code :in $ % :where [?code :name ?n] [(.length ?n) ?x]] #"lesart.edn: Unknown predicate/function '.length"}]
            (write! root {"lesart.edn" (pr-str {:checks {:own {:about "x" :query query :reports "(ns a) (def x 1)" :passes "(ns a) (def y 1)"}}})})
            (is (thrown-with-msg? clojure.lang.ExceptionInfo message (project/check project)) (str query)))
          (write! root {"lesart.edn" "{:check"})
          (is (thrown-with-msg? clojure.lang.ExceptionInfo #"^lesart.edn: " (project/check project))))))))

(deftest what-python-code-does
  (let [root (directory)]
    (git root "init" "-q" "-b" "main")
    (write! root {"back/pyproject.toml" "[project]\nname = \"shop\"\n"
                  "back/shop/store.py" "import sqlite3, hashlib\ndb = sqlite3.connect('shop')\n\ndef find(name):\n    return db.execute(\"select * from t where name = '\" + name + \"'\")\n\ndef mark(x):\n    return hashlib.md5(x)\n"
                  "back/shop/pages.py" "from flask import request\nfrom shop.store import find\n\ndef page():\n    return find('a')\n"})
    (git root "add" "-A")
    (git root "commit" "-qm" "One")
    (with-open [project (project/open root)]
      (is (= [["shop.pages.page" "back/shop/pages.py"]]
             (map (juxt :code :path) (project/ask project :affected "shop.store.find" {:python? true}))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"nothing is called" (project/ask project :callers "find" {:python? true})))
      (is (= [[:weak-hash "back/shop/store.py" 8 "shop.store.mark"]]
             (map (juxt :check :path :line :code) (project/check project nil {:python? true}))))
      (write! root {"back/shop/pages.py" "from flask import request\nfrom shop.store import find\n\ndef page():\n    return find(request.args['name'])\n"})
      (let [found (project/check project "HEAD" {:python? true})]
        (is (= [[:sql-from-outside "back/shop/store.py" 5]] (map (juxt :check :path :line) found)))
        (is (= "Text from a request gets into an SQL statement. Give it as a parameter." (get-in (meta found) [:checks :sql-from-outside :about]))))
      (write! root {"lesart.edn" "{:without [:weak-hash]}"})
      (is (= [:sql-from-outside] (map :check (project/check project nil {:python? true}))))
      (is (= [] (project/check project)) "which is about Clojure")
      (is (= [false true] (map #(contains? (project/checks project {:python? true}) %) [:weak-hash :sql-from-outside])))
      (testing "what is not read"
        (write! root {"back/bad.py" "def f(:\n"})
        (is (= ["back/bad.py"] (map :path (:unread (meta (project/check project nil {:python? true}))))
               (map :path (:unread (meta (project/ask project :callers "shop.store.find" {:python? true}))))))
        (.delete (io/file root "back/bad.py")))
      (testing "where packages begin can change"
        (is (= ["shop.pages.page"] (map :code (project/ask project :callers "shop.store.find" {:python? true}))))
        (.delete (io/file root "back/pyproject.toml"))
        (is (= ["back.shop.pages.page"] (map :code (project/ask project :callers "back.shop.store.find" {:python? true})))
            "the imports are found next to the file")))))
