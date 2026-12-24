(ns geschichte.code-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [datahike.api :as d]
            [geschichte.code :as code]
            [geschichte.git.checkout :as checkout]
            [geschichte.git.command :as command]
            [geschichte.git.ls-refs :as ls-refs]
            [geschichte.git.pack-write :as pack-write]
            [geschichte.git.reachable :as reachable]
            [geschichte.git.receive-pack-server :as server]
            [geschichte.git.store :as store]
            [geschichte.repo :as repo])
  (:import [java.io ByteArrayInputStream ByteArrayOutputStream]))

(defn- with-repository [f]
  (let [config {:store {:backend :memory :id (random-uuid)} :schema-flexibility :write
                :keep-history? true :commit-graph? true}]
    (d/create-database config)
    (let [conn (d/connect config)]
      (try
        (repo/init! conn)
        (f conn)
        (finally (d/release conn) (d/delete-database config))))))

(defn- git! [conn & args]
  (let [{:keys [exit] :as result} (command/execute {:conn conn :config (atom {})} (vec args))]
    (when-not (zero? exit) (throw (ex-info "Command failed" result)))
    result))

(defn- commit!
  "Commit `files`, a map of paths to the lines of text or nil to delete."
  [conn message files & [options]]
  (doseq [[path lines] files]
    (if lines
      (repo/write! conn path (.getBytes ^String (str/join "\n" lines) "UTF-8"))
      (repo/remove! conn path)))
  (repo/stage-all! conn)
  (repo/commit! conn (merge {:message message :author "Ada <ada@example.org>"} options)))

(def ^:private a ["(ns app.a)" "" "(defn f [x] (inc x))" "(defn g [] (f 1))"])
(def ^:private b ["(ns app.b (:require [app.a :as a]))" "(defn h [] (a/f 2))"])

(defn- places [found] (mapv (juxt :path :line :name) found))
(defn- messages [db var] (mapv :message (code/history db var)))

(defn- all-forms
  "The definitions in the files of an indexed ref."
  [db ref]
  (set (d/q '[:find [?defined ...] :in $ ?name
              :where [?ref :code.ref/name ?name] [?file :code.file/ref ?ref]
              [?file :code.file/forms ?form] [?form :code.form/defines ?defined]]
            db ref)))

(def ^:private main "refs/heads/main")

(deftest an-empty-repository
  (with-repository
    (fn [conn]
      (is (= {:ref main :commit nil :commits 0 :unreadable {}} (code/index! conn)))
      (is (= [] (code/uses conn "app.a/f"))))))

(deftest follows-a-repository
  (with-repository
    (fn [conn]
      (commit! conn "one" {"src/app/a.clj" a "README.md" ["(not code)"]})
      (commit! conn "two" {"src/app/b.clj" b})
      (is (= 2 (:commits (code/index! conn))))
      (is (= [["src/app/a.clj" 4 "g"] ["src/app/b.clj" 2 "h"]] (places (code/uses conn "app.a/f"))))
      (is (= [["src/app/a.clj" 3 "f"]] (places (code/definitions conn "app.a/f"))))
      (is (= [["src/app/b.clj" 1 "app.b"]] (places (code/uses conn "app.a"))))
      (testing "and does nothing without new commits"
        (let [before (d/commit-id @conn)]
          (is (zero? (:commits (code/index! conn))))
          (is (= before (d/commit-id @conn)))
          (is (= #{"app.a" "app.a/f" "app.a/g" "app.b" "app.b/h"} (all-forms @conn main)))))
      (testing "when a definition changes, moves within its file and goes away"
        (commit! conn "three" {"src/app/a.clj" (assoc a 1 "\n\n" 2 "(defn f [x] (dec x))")})
        (is (= 1 (:commits (code/index! conn))))
        (is (= [["src/app/a.clj" 5 "f"]] (places (code/definitions conn "app.a/f"))))
        (is (str/includes? (:text (first (code/definitions conn "app.a/f"))) "dec"))
        (commit! conn "four" {"src/app/a.clj" (subvec a 0 1)})
        (code/index! conn)
        (is (= [] (code/definitions conn "app.a/f")))
        (is (= ["one" "three" "four"] (messages @conn "app.a/f")))
        (is (= [[nil "(defn f [x] (inc x))"]
                ["(defn f [x] (inc x))" "(defn f [x] (dec x))"]
                ["(defn f [x] (dec x))" nil]]
               (map (juxt :before :after) (code/history @conn "app.a/f")))))
      (testing "when a file is deleted"
        (commit! conn "five" {"src/app/b.clj" nil})
        (code/index! conn)
        (is (= #{"app.a"} (all-forms @conn main)))
        (is (= ["two" "five"] (messages @conn "app.b/h")))))))

(deftest history-follows-ancestry-not-time
  (with-repository
    (fn [conn]
      ;; As after a rebase, which keeps the times of the authors.
      (doseq [[message time] [["1" 5000] ["2" 3000] ["3" 3000] ["4" 1000] ["5" 3000]]]
        (commit! conn message {"a.clj" ["(ns a)" (str "(def v " message ")")]}
                 {:time (java.util.Date. (long time))}))
      (code/index! conn)
      (is (= ["1" "2" "3" "4" "5"] (messages @conn "a/v")))
      (commit! conn "6" {"a.clj" ["(ns a)" "(def v 6)"]} {:time (java.util.Date. 0)})
      (code/index! conn)
      (let [history (code/history @conn "a/v")]
        (is (= "6" (:message (peek history))))
        (is (= (map :after (butlast history)) (map :before (rest history))))))))

(deftest keywords-lead-to-the-code-using-an-attribute
  (with-repository
    (fn [conn]
      ;; Two keywords, the first naming a unique attribute of the database.
      (commit! conn "one" {"a.clj" ["(ns a)" "(def q '[:geschichte.commit/id :user/name])"]
                           "b.clj" ["(ns b)" "(def q #:user{:name 1})"]})
      (code/index! conn)
      (is (= [["a.clj" 2 "q"]] (places (code/uses conn :geschichte.commit/id))))
      (is (= [["a.clj" 2 "q"] ["b.clj" 2 "q"]] (places (code/uses conn :user/name)))))))

(deftest branches-and-merges
  (with-repository
    (fn [conn]
      (commit! conn "base" {"a.clj" a})
      (git! conn "switch" "-c" "topic")
      (commit! conn "on topic" {"b.clj" b})
      (git! conn "switch" "main")
      (commit! conn "on main" {"c.clj" ["(ns app.c)" "(def c 1)"]})
      (git! conn "merge" "topic" "-m" "merge")
      (is (= 4 (:commits (code/index! conn))))
      (testing "a merge did not make what it brings together"
        (is (= ["on topic"] (messages @conn "app.b/h")))
        (is (= ["on main"] (messages @conn "app.c/c"))))
      (testing "refs are indexed next to each other"
        (is (= 0 (:commits (code/index! conn {:ref "refs/heads/topic"}))))
        (is (= [] (code/definitions conn "app.c/c" {:ref "refs/heads/topic"})))
        (is (= 1 (count (code/definitions conn "app.b/h" {:ref "refs/heads/topic"}))))
        (is (= 1 (count (code/definitions conn "app.b/h")))))
      (testing "and leave the index when they are deleted"
        (git! conn "branch" "-D" "topic")
        (is (nil? (:commit (code/index! conn {:ref "refs/heads/topic"}))))
        (is (= #{} (all-forms @conn "refs/heads/topic")))
        (is (contains? (all-forms @conn main) "app.b/h"))))))

(deftest unreadable-files-are-reported
  (with-repository
    (fn [conn]
      (commit! conn "one" {"a.clj" (conj a "(defn broken")})
      (is (= {"a.clj" "Unclosed bracket"} (:unreadable (code/index! conn))))
      (is (= 1 (count (code/definitions conn "app.a/f"))))
      (commit! conn "two" {"a.clj" a})
      (is (= {} (:unreadable (code/index! conn)))))))

(deftest continues-after-an-interruption
  (with-repository
    (fn [conn]
      (commit! conn "one" {"a.clj" a})
      (commit! conn "two" {"b.clj" b})
      (is (thrown? Exception
                   (with-redefs [code/index-files! (fn [& _] (throw (Exception. "stopped")))]
                     (code/index! conn))))
      (is (= [] (code/definitions conn "app.a/f")))
      (is (= 0 (:commits (code/index! conn))))
      (is (= 1 (count (code/definitions conn "app.a/f"))))
      (is (= ["one"] (messages @conn "app.a/f"))))))

(deftest received-commits-need-no-checkout
  (with-repository
    (fn [ours]
      (with-repository
        (fn [theirs]
          (with-open [our-objects (store/open ours) their-objects (store/open theirs)]
            (commit! ours "one" {"a.clj" a})
            (commit! ours "two" {"b.clj" b})
            (let [tip (get-in (ls-refs/served-refs our-objects #{main}) [main :oid])
                  out (ByteArrayOutputStream.)]
              (pack-write/write! our-objects (:oids (reachable/missing our-objects [tip] [])) out {})
              (server/update-refs! their-objects [{:ref "refs/heads/topic" :old nil :new tip}]
                                   {:pack (ByteArrayInputStream. (.toByteArray out))})
              (with-redefs [checkout/materialize! (fn [& _] (throw (Exception. "Not needed")))]
                (is (= {:ref "refs/heads/topic" :commit tip :commits 2 :unreadable {}}
                       (code/index! theirs {:ref "refs/heads/topic" :object-store their-objects})))
                (is (= [["a.clj" 4 "g"] ["b.clj" 2 "h"]]
                       (places (code/uses theirs "app.a/f" {:ref "refs/heads/topic"})))))
              (is (= ["one"] (messages @theirs "app.a/f"))))))))))

(deftest files-are-read-ahead
  (let [asked (atom []) threads (atom #{})
        text (fn [i] (str "(ns a)\n(def x " i ")"))
        slow {:name :clojure :version 1 :extensions #{"clj"}
              :read (fn [path payload]
                      (swap! threads conj (Thread/currentThread))
                      (swap! asked conj (String. ^bytes payload "UTF-8"))
                      (Thread/sleep (long (rand-int 5)))
                      ((:read code/clojure) path payload))}]
    (with-repository
      (fn [conn]
        (doseq [i (range 40)] (commit! conn (str i) {"a.clj" [(text i)]}))
        (is (= 40 (:commits (code/index! conn {:readers [slow]}))))
        (is (= (map text (range 40)) (sort-by #(parse-long (re-find #"\d+" %)) @asked)) "each once")
        (is (or (< 1 (count @threads)) (= 1 (.availableProcessors (Runtime/getRuntime)))))
        (is (= (map str (range 40)) (map :message (code/history @conn "a/x"))) "in the order of the commits")
        (testing "and what a reader throws is what the index does"
          (commit! conn "bad" {"a.clj" [(text 41)]})
          (is (thrown? OutOfMemoryError
                       (code/index! conn {:readers [(assoc slow :read (fn [_ _] (throw (OutOfMemoryError. "test"))))]})))
          (is (= 1 (:commits (code/index! conn {:readers [slow]})))))
        (doseq [^Thread thread @threads] (.join thread 5000))
        (is (not-any? #(.isAlive ^Thread %) @threads) "The threads end with the index")))))
